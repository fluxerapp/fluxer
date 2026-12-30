// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import {Readable} from 'node:stream';
import type {ReadableStream as WebReadableStream} from 'node:stream/web';
import {ownAttachmentLocation} from '@app/api/attachment/AttachmentPublicUrl';
import {
	type AttachmentID,
	createAttachmentID,
	createChannelID,
	createFavoriteItemID,
	createMessageID,
	type FavoriteItemID,
	type UserID,
	userIdToChannelId,
} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {ChannelService} from '@app/api/channel/services/ChannelService';
import {makeAttachmentCdnKey} from '@app/api/channel/services/message/MessageHelpers';
import {createMessageResponseDataService} from '@app/api/channel/services/message/MessageResponseDataService';
import {Db} from '@app/api/database/CassandraTypes';
import type {FavoriteItemRow, FavoritesSourceRow, FavoritesStateRow} from '@app/api/database/types/FavoritesTypes';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import {
	FavoritesSurface,
	hasStoredFile,
	hasSurface,
	kindFor,
	mapFavoriteItemToFavoriteMeme,
	mapFavoriteItemToResponse,
	parseMediaFormats,
	referencedAttachmentId,
	storedFileKey,
} from '@app/api/favorites/FavoriteItem';
import {FAVORITES_RAM_LIMIT, FAVORITES_SEARCH_SCAN_LIMIT} from '@app/api/favorites/FavoritesConfig';
import {FavoritesCopyDecay, favoriteCopyGraceFloor} from '@app/api/favorites/FavoritesCopyDecay';
import {
	enqueueFavoritesReindex,
	enqueueFavoritesResolve,
	enqueueFavoritesSourceCheck,
} from '@app/api/favorites/FavoritesJobs';
import {
	attachmentIdFromStorageKey,
	bucketForItemId,
	compareBigInt,
	filenameFromUrl,
	keysForSource,
	nameFromFilename,
	slugWords,
} from '@app/api/favorites/FavoritesKeys';
import type {FavoritesRepository} from '@app/api/favorites/FavoritesRepository';
import {favoritesSearchDocument, favoritesSearchFallback} from '@app/api/favorites/FavoritesSearch';
import {type FavoritesStateStore, stateToResponse} from '@app/api/favorites/FavoritesStateStore';
import {MessageMediaFinder} from '@app/api/favorites/MessageMediaFinder';
import type {NatsGifProvider} from '@app/api/gif/NatsGifProvider';
import type {IPurgeQueue} from '@app/api/infrastructure/CachePurgeQueue';
import {contentModerationService, type ModerationContext} from '@app/api/infrastructure/ContentModerationService';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {IMediaService, MediaProxyMetadataResponse} from '@app/api/infrastructure/IMediaService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import type {IUnfurlerService} from '@app/api/infrastructure/IUnfurlerService';
import {hashFileSha256} from '@app/api/infrastructure/StorageObjectHelpers';
import {isApiProxiedAttachments} from '@app/api/instance/AttachmentAccessMode';
import {Logger} from '@app/api/Logger';
import {resolveAttachmentMaxFileSize} from '@app/api/limits/AttachmentFileSizeLimit';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {resolveLimitSafe} from '@app/api/limits/LimitConfigUtils';
import {createLimitMatchContext} from '@app/api/limits/LimitMatchContextBuilder';
import {fileShaCache} from '@app/api/middleware/FileShaCache';
import {getChannelRepository} from '@app/api/middleware/ServiceSingletons';
import type {User} from '@app/api/models/User';
import {getFavoritesSearchService} from '@app/api/SearchFactory';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {MAX_FAVORITE_TAGS} from '@fluxer/constants/src/LimitConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {ContentBlockedError} from '@fluxer/errors/src/domains/content/ContentBlockedError';
import {FileSizeTooLargeError} from '@fluxer/errors/src/domains/core/FileSizeTooLargeError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MediaMetadataError} from '@fluxer/errors/src/domains/core/MediaMetadataError';
import {FavoriteFileMismatchError} from '@fluxer/errors/src/domains/favorites/FavoriteFileMismatchError';
import {FavoriteItemUnavailableError} from '@fluxer/errors/src/domains/favorites/FavoriteItemUnavailableError';
import {UnknownFavoriteItemError} from '@fluxer/errors/src/domains/favorites/UnknownFavoriteItemError';
import {FluxerError} from '@fluxer/errors/src/FluxerError';
import {MESSAGE_MARKDOWN_PARSER_FLAGS} from '@fluxer/markdown_parser/ts/ParserFlags';
import {resolveLinkUrl} from '@fluxer/markdown_parser/ts/ResolveLinkUrl';
import type {
	FavoriteItemListResponse,
	FavoriteKind,
	FavoriteSourceRequest,
	FavoritesSearchResponse,
	FavoritesStateResponse,
	ListFavoritesQuery,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {GifMediaFormat} from '@fluxer/schema/src/domains/gif/GifSchemas';
import {normalizeFilename} from '@fluxer/schema/src/primitives/FileValidators';
import {
	attachmentStorageKeyFromUrl,
	stripAttachmentSignature,
} from '@pkgs/media_proxy_utils/src/AttachmentUrlSignature';
import {isSupportedMediaContentType} from '@pkgs/mime_utils/src/ContentTypeUtils';
import mime from 'mime';
import {temporaryFile} from 'tempy';

const EVENT_BATCH = 100;
const RESYNC_THRESHOLD = 200;
const LIST_SCAN_LIMIT = 5000;
const MAX_TOUCHED_URLS = 10;
const BOOT_PAGE = 500;
const SOURCE_CHECK_CONCURRENCY = 8;

interface FavoritesPreview {
	width?: number | null;
	height?: number | null;
	content_type?: string | null;
	proxy_url?: string | null;
	placeholder?: string | null;
	media?: Record<string, GifMediaFormat> | null;
}

export interface FavoriteUpload {
	body: Readable;
	contentType: string | null;
	filename: string | null;
	maxBytes: number;
}

interface StoredUpload {
	attachmentId: AttachmentID;
	filename: string;
	key: string;
	metadata: MediaProxyMetadataResponse;
}

export type FavoriteSource =
	| FavoriteSourceRequest
	| {type: 'message'; channel_id: bigint; message_id: bigint}
	| {type: 'upload'; file: StoredUpload};

export interface FavoriteInput {
	source: FavoriteSource;
	name?: string | null;
	altText?: string | null;
	tags?: Array<string> | null;
	preview?: FavoritesPreview | null;
	nonce?: string | null;
	kind?: 'sticker' | 'link' | null;
	surfaces?: number;
	viewer?: ThreadViewer;
	resolveNow?: boolean;
	requireReady?: boolean;
	batched?: boolean;
	favoritedAt?: Date;
}

export interface FavoriteResult {
	row: FavoriteItemRow;
	created: boolean;
	addedSurfaces: number;
}

export interface FavoritesServiceDeps {
	repository: FavoritesRepository;
	state: FavoritesStateStore;
	snowflake: ISnowflakeService;
	gateway: IGatewayService;
	storage: IStorageService;
	purgeQueue: IPurgeQueue;
	media: IMediaService;
	unfurler: IUnfurlerService;
	gifService: NatsGifProvider;
	limitConfigService: LimitConfigService;
	channelService: ChannelService;
	findUser: (userId: UserID) => Promise<User | null>;
	ensureReady: (userId: UserID) => Promise<FavoritesStateRow>;
}

function sortNewestFirst(rows: Array<FavoriteItemRow>): Array<FavoriteItemRow> {
	return rows.sort((a, b) => compareBigInt(b.item_id, a.item_id));
}

export function emptyItemRow(userId: UserID, itemId: FavoriteItemID, favoritedAt: Date): FavoriteItemRow {
	return {
		user_id: userId,
		bucket: bucketForItemId(itemId),
		item_id: itemId,
		kind: 'image',
		surfaces: 0,
		status: 'resolving',
		source_type: 'url',
		source_url: null,
		source_channel_id: null,
		source_message_id: null,
		source_attachment_id: null,
		source_embed_index: null,
		source_embed_media: null,
		provider: null,
		provider_slug: null,
		name: '',
		alt_text: null,
		tags: [],
		search_terms: [],
		filename: null,
		content_type: null,
		content_hash: null,
		size: null,
		width: null,
		height: null,
		duration: null,
		is_gifv: false,
		nsfw: false,
		placeholder: null,
		proxy_url: null,
		media_formats: null,
		dedupe_keys: new Set(),
		stored_attachment_id: null,
		stored_filename: null,
		stored_size: null,
		stored_expires_at: null,
		favorited_at: favoritedAt,
		last_used_at: null,
		use_count: 0,
		updated_at: favoritedAt,
	};
}

export class FavoritesService {
	readonly mediaFinder: MessageMediaFinder;
	readonly copyDecay = new FavoritesCopyDecay();

	constructor(private readonly deps: FavoritesServiceDeps) {
		this.mediaFinder = new MessageMediaFinder(deps.gifService);
	}

	get repository(): FavoritesRepository {
		return this.deps.repository;
	}

	get stateStore(): FavoritesStateStore {
		return this.deps.state;
	}

	newVersion(): Promise<bigint> {
		return this.deps.snowflake.generate();
	}

	tagLimitFor(user: User): number {
		const ctx = createLimitMatchContext({user});
		return resolveLimitSafe(
			this.deps.limitConfigService.getConfigSnapshot(),
			ctx,
			'max_favorite_tags',
			MAX_FAVORITE_TAGS,
		);
	}

	assertTagLimit(user: User, tags: ReadonlyArray<string> | null | undefined): void {
		const limit = this.tagLimitFor(user);
		if ((tags?.length ?? 0) > limit) {
			throw InputValidationError.fromCode('tags', ValidationErrorCodes.MAX_FAVORITE_MEME_TAGS_EXCEEDED, {limit});
		}
	}

	async getState(user: User): Promise<FavoritesStateResponse> {
		const state = await this.deps.ensureReady(user.id);
		enqueueFavoritesSourceCheck(user.id);
		return stateToResponse(state);
	}

	async readyState(userId: UserID): Promise<FavoritesStateRow> {
		return this.deps.ensureReady(userId);
	}

	async getItem(userId: UserID, itemId: FavoriteItemID): Promise<FavoriteItemRow> {
		const row = await this.deps.repository.getItem(userId, itemId);
		if (!row) throw new UnknownFavoriteItemError();
		return row;
	}

	async favorite(user: User, input: FavoriteInput): Promise<FavoriteResult> {
		await this.deps.ensureReady(user.id);
		this.assertTagLimit(user, input.tags);
		const draft = await this.draftFromSource(user, input);
		const keys = keysForSource({
			provider: draft.provider,
			slug: draft.provider_slug,
			urls: [draft.source_url],
			attachmentId: draft.source_attachment_id,
			contentHash: draft.content_hash,
		});
		const surfaces = input.surfaces ?? defaultSurfaces(input.kind, draft);
		const existing = await this.deps.repository.findByKeys(user.id, keys);
		if (existing) {
			const addedSurfaces = surfaces & ~existing.surfaces;
			const moved = latestMessageSource(existing, draft);
			if (addedSurfaces === 0 && moved === null) return {row: existing, created: false, addedSurfaces: 0};
			const updated: FavoriteItemRow = {...existing, ...moved, surfaces: existing.surfaces | addedSurfaces};
			await this.deps.repository.patchItem(user.id, existing.item_id, {
				...(addedSurfaces !== 0 ? {surfaces: Db.set(updated.surfaces)} : {}),
				...(moved
					? {
							source_channel_id: Db.set(moved.source_channel_id),
							source_message_id: Db.set(moved.source_message_id),
							source_attachment_id: Db.set(moved.source_attachment_id),
							source_embed_index: Db.set(moved.source_embed_index),
							source_embed_media: Db.set(moved.source_embed_media),
							updated_at: Db.set(moved.updated_at),
						}
					: {}),
			});
			if (moved) {
				const state = await this.deps.state.touchCollection(user.id);
				await this.dispatch(user.id, 'FAVORITE_ITEM_UPDATE', {
					item: mapFavoriteItemToResponse(updated),
					version: state.collection_version!.toString(),
				});
				await this.afterLegacyMemeUpdate(updated);
			}
			await this.onSurfacesAdded(updated, addedSurfaces);
			return {row: updated, created: false, addedSurfaces};
		}
		const itemId = createFavoriteItemID(await this.deps.snowflake.generate());
		const favoritedAt = input.favoritedAt ?? new Date();
		const row: FavoriteItemRow = {
			...emptyItemRow(user.id, itemId, favoritedAt),
			...draft,
			surfaces,
			tags: input.tags ?? [],
			alt_text: input.altText?.trim() || draft.alt_text || null,
			dedupe_keys: new Set(keys),
		};
		row.name = input.name?.trim() || row.name || 'Favorite';
		row.kind = kindFor({
			contentType: row.content_type,
			isGifv: row.is_gifv,
			provider: row.provider,
			current: input.kind ?? null,
		});
		if (row.kind === 'link' && row.status === 'resolving') row.status = 'ready';
		if (hasStoredFile(row)) row.stored_expires_at = await this.copyDecay.track(row);
		await this.deps.repository.writeItem(row, keys);
		const winner = keys.length > 0 ? await this.deps.repository.findKey(user.id, keys[0]!) : itemId;
		if (winner !== null && winner !== itemId) {
			const other = await this.deps.repository.getItem(user.id, winner);
			if (other) {
				await this.deps.repository.deleteItemRow(row);
				return {row: other, created: false, addedSurfaces: 0};
			}
		}
		if (hasStoredFile(row)) {
			await this.deps.repository.writeMany(
				this.deps.repository.storedFileWrites({
					user_id: user.id,
					item_id: itemId,
					attachment_id: row.stored_attachment_id!,
					filename: row.stored_filename!,
				}),
			);
		}
		if (input.resolveNow && row.status === 'resolving') {
			const resolved = await this.resolveItem(user.id, itemId, {silent: true});
			if (resolved) Object.assign(row, resolved);
			if (input.requireReady && resolved?.status === 'unavailable') {
				await this.deps.repository.deleteItem(row);
				throw new MediaMetadataError('URL');
			}
		} else if (row.status === 'resolving') {
			enqueueFavoritesResolve(user.id, itemId);
		}
		this.index(row);
		if (!input.batched) {
			const nextState = await this.deps.state.touchCollection(user.id, {itemDelta: 1});
			await this.dispatch(user.id, 'FAVORITE_ITEM_CREATE', {
				item: mapFavoriteItemToResponse(row),
				version: nextState.collection_version!.toString(),
				nonce: input.nonce ?? null,
			});
		}
		await this.onSurfacesAdded(row, row.surfaces);
		return {row, created: true, addedSurfaces: row.surfaces};
	}

	private async afterLegacyMemeUpdate(row: FavoriteItemRow): Promise<void> {
		if (!hasSurface(row, FavoritesSurface.MEMES)) return;
		await this.dispatch(row.user_id, 'FAVORITE_MEME_UPDATE', mapFavoriteItemToFavoriteMeme(row));
	}

	private async onSurfacesAdded(row: FavoriteItemRow, added: number): Promise<void> {
		if ((added & FavoritesSurface.MEMES) !== 0) {
			await this.dispatch(row.user_id, 'FAVORITE_MEME_CREATE', mapFavoriteItemToFavoriteMeme(row));
		}
	}

	private async draftFromSource(user: User, input: FavoriteInput): Promise<Partial<FavoriteItemRow>> {
		const preview = input.preview ?? null;
		const previewFields: Partial<FavoriteItemRow> = {
			width: preview?.width ?? null,
			height: preview?.height ?? null,
			content_type: preview?.content_type ?? null,
			proxy_url: preview?.proxy_url ?? null,
			placeholder: preview?.placeholder ?? null,
			media_formats: preview?.media && Object.keys(preview.media).length > 0 ? JSON.stringify(preview.media) : null,
		};
		const source = input.source;
		switch (source.type) {
			case 'attachment':
			case 'embed':
			case 'message':
				return this.draftFromMessage(user, input, source);
			case 'provider': {
				const provider = source.provider.toLowerCase();
				const slug = source.slug.trim();
				const words = slugWords(slug);
				return {
					...previewFields,
					source_type: 'provider',
					provider,
					provider_slug: slug,
					source_url:
						source.url ??
						(provider === this.deps.gifService.meta.name ? this.deps.gifService.buildShareUrl(slug) : null),
					is_gifv: true,
					name: words.length > 0 ? words.join(' ').slice(0, 100) : 'GIF',
					search_terms: words,
					status: 'resolving',
				};
			}
			case 'upload':
				return draftFromUpload(source.file);
			case 'url': {
				const detected = await this.mediaFinder.detectGif(source.url).catch(() => null);
				const filename = filenameFromUrl(source.url)?.slice(0, 200) ?? null;
				const words = detected ? slugWords(detected.slug) : [];
				return {
					...previewFields,
					proxy_url: previewFields.proxy_url === source.url ? null : previewFields.proxy_url,
					source_type: detected ? 'provider' : 'url',
					source_url: source.url,
					provider: detected?.provider.meta.name ?? null,
					provider_slug: detected?.slug ?? null,
					is_gifv: detected !== null || previewFields.content_type === 'image/gif',
					filename,
					name: (words.length > 0 ? words.join(' ') : nameFromFilename(filename)) ?? 'Favorite',
					search_terms: words,
					status: 'resolving',
				};
			}
		}
	}

	private async draftFromMessage(
		user: User,
		input: FavoriteInput,
		source: Extract<FavoriteSource, {type: 'attachment' | 'embed' | 'message'}>,
	): Promise<Partial<FavoriteItemRow>> {
		const channelId = createChannelID(source.channel_id);
		const messageId = createMessageID(source.message_id);
		const viewer = input.viewer ?? {kind: 'user', userId: user.id, bot: false, capable: true};
		await this.deps.channelService.channelData.auth.getChannelAuthenticated({userId: user.id, channelId, viewer});
		const message = await this.deps.channelService.messages.retrieval.getMessage({
			userId: user.id,
			viewer,
			channelId,
			messageId,
		});
		if (!message) throw new UnknownMessageError();
		const media = await this.mediaFinder.find(
			message,
			source.type === 'attachment' ? source.attachment_id.toString() : undefined,
			source.type === 'embed' ? source.embed_index : undefined,
			source.type === 'embed' ? source.media : undefined,
		);
		if (!media) throw InputValidationError.fromCode('media', ValidationErrorCodes.NO_VALID_MEDIA_IN_MESSAGE);
		const known = !media.isExternal && media.contentHash !== null && media.size > 0n;
		return {
			source_type: media.attachmentId !== null ? 'attachment' : 'embed',
			source_url: media.isExternal ? media.url : stripAttachmentSignature(media.url),
			source_channel_id: channelId,
			source_message_id: messageId,
			source_attachment_id: media.attachmentId,
			source_embed_index: source.type === 'embed' ? source.embed_index : null,
			source_embed_media: source.type === 'embed' ? (source.media ?? null) : null,
			provider: media.gifProvider,
			provider_slug: media.gifSlug,
			filename: media.filename,
			content_type: media.contentType,
			content_hash: media.contentHash,
			size: media.size > 0n ? media.size : null,
			width: media.width,
			height: media.height,
			duration: media.duration,
			is_gifv: media.isGifv,
			nsfw: media.nsfw,
			placeholder: media.placeholder,
			alt_text: media.altText,
			name: nameFromFilename(media.filename) ?? (media.gifSlug ? slugWords(media.gifSlug).join(' ') : 'Favorite'),
			search_terms: slugWords(media.gifSlug),
			status: known ? 'ready' : 'resolving',
		};
	}

	async resolveItem(
		userId: UserID,
		itemId: FavoriteItemID,
		options: {silent?: boolean} = {},
	): Promise<FavoriteItemRow | null> {
		const row = await this.deps.repository.getItem(userId, itemId);
		if (!row) return null;
		const patch = await this.resolvePatch(row);
		const next: FavoriteItemRow = {...row, ...patch, updated_at: new Date()};
		next.kind = kindFor({
			contentType: next.content_type,
			isGifv: next.is_gifv,
			provider: next.provider,
			current: patch.kind ?? row.kind,
		});
		const newKeys = keysForSource({
			provider: next.provider,
			slug: next.provider_slug,
			urls: [next.source_url],
			attachmentId: next.source_attachment_id,
			contentHash: next.content_hash,
		}).filter((key) => !(row.dedupe_keys ?? new Set()).has(key));
		const freeKeys: Array<string> = [];
		for (const key of newKeys) {
			if ((await this.deps.repository.findKey(userId, key)) === null) freeKeys.push(key);
		}
		next.dedupe_keys = new Set([...(row.dedupe_keys ?? []), ...freeKeys]);
		await this.deps.repository.patchItem(userId, itemId, {
			status: Db.set(next.status),
			kind: Db.set(next.kind),
			source_url: Db.set(next.source_url),
			filename: Db.set(next.filename),
			content_type: Db.set(next.content_type),
			content_hash: Db.set(next.content_hash),
			size: Db.set(next.size),
			width: Db.set(next.width),
			height: Db.set(next.height),
			duration: Db.set(next.duration),
			is_gifv: Db.set(next.is_gifv),
			nsfw: Db.set(next.nsfw),
			placeholder: Db.set(next.placeholder),
			proxy_url: Db.set(next.proxy_url),
			media_formats: Db.set(next.media_formats),
			name: Db.set(next.name),
			search_terms: Db.set(next.search_terms),
			provider: Db.set(next.provider),
			provider_slug: Db.set(next.provider_slug),
			dedupe_keys: Db.set(next.dedupe_keys),
			updated_at: Db.set(next.updated_at),
		});
		if (freeKeys.length > 0) await this.deps.repository.addKeys(userId, itemId, freeKeys);
		this.index(next);
		if (!options.silent) {
			const state = await this.deps.state.touchCollection(userId);
			await this.dispatch(userId, 'FAVORITE_ITEM_UPDATE', {
				item: mapFavoriteItemToResponse(next),
				version: state.collection_version!.toString(),
			});
			await this.afterLegacyMemeUpdate(next);
		}
		return next;
	}

	private async resolvePatch(row: FavoriteItemRow): Promise<Partial<FavoriteItemRow>> {
		if (row.source_type === 'provider' && row.provider === 'tenor' && row.provider_slug) {
			return this.tenorPatch(row, row.provider_slug);
		}
		if (row.source_type === 'provider' && row.provider && row.provider_slug) {
			const gif = await this.deps.gifService
				.resolveByUrl({
					url: this.deps.gifService.buildShareUrl(row.provider_slug),
					locale: 'en-US',
					country: 'US',
				})
				.catch(() => null);
			const terms = new Set([...(row.search_terms ?? []), ...slugWords(row.provider_slug)]);
			for (const word of (gif?.title ?? '').toLowerCase().split(/\s+/)) if (word.length > 1) terms.add(word);
			const display = gif ? pickDisplayFormat(gif.media) : null;
			const metadata = display
				? await this.deps.media.getMetadata({type: 'external', url: display.src, nsfw: 'allow'}).catch(() => null)
				: null;
			return {
				status: gif || row.proxy_url ? 'ready' : 'unavailable',
				name: row.name && row.name !== 'GIF' ? row.name : gif?.title?.trim().slice(0, 100) || row.name || 'GIF',
				search_terms: [...terms].slice(0, 64),
				media_formats: gif?.media ? JSON.stringify(gif.media) : row.media_formats,
				proxy_url: display?.proxy_src ?? gif?.proxy_src ?? row.proxy_url,
				width: display?.width ?? gif?.width ?? row.width,
				height: display?.height ?? gif?.height ?? row.height,
				placeholder: gif?.placeholder ?? row.placeholder,
				content_type: metadata?.content_type ?? row.content_type ?? 'video/mp4',
				content_hash: metadata?.content_hash ?? row.content_hash,
				size: metadata ? BigInt(metadata.size) : row.size,
				nsfw: metadata?.nsfw === true || row.nsfw === true,
				is_gifv: true,
			};
		}
		if (!row.source_url) return {status: hasStoredFile(row) ? 'ready' : 'unavailable'};
		const patch = await this.mediaPatch(row, row.source_url);
		if (patch.status === 'unavailable' && neverHadFile(row)) return this.pagePatch(row, row.source_url);
		return patch;
	}

	private async tenorPatch(row: FavoriteItemRow, slug: string): Promise<Partial<FavoriteItemRow>> {
		if (hasStoredFile(row)) return {status: 'ready'};
		const sources = [() => Promise.resolve(tenorUrlFromFilename(row.filename)), () => this.tenorPageMediaUrl(slug)];
		for (const source of sources) {
			const mediaUrl = await source();
			if (!mediaUrl) continue;
			const patch = await this.mediaPatch({...row, source_url: mediaUrl, proxy_url: null}, mediaUrl);
			if (patch.status === 'ready') return {...patch, source_url: mediaUrl, is_gifv: true};
		}
		return {status: row.proxy_url ? 'ready' : 'unavailable'};
	}

	private async tenorPageMediaUrl(slug: string): Promise<string | null> {
		const path = slug.startsWith('view/') ? slug : `view/${slug}`;
		const [embed] = await this.deps.unfurler.unfurl(`https://tenor.com/${path}`, 'allow').catch(() => []);
		if (embed?.type !== 'gifv') return null;
		return (embed.video ?? embed.image ?? embed.thumbnail)?.url ?? null;
	}

	private async pagePatch(row: FavoriteItemRow, url: string): Promise<Partial<FavoriteItemRow>> {
		const [embed] = await this.deps.unfurler.unfurl(url, 'allow').catch(() => []);
		const media = embed?.type === 'gifv' ? (embed.image ?? embed.video ?? embed.thumbnail) : undefined;
		if (media?.url) {
			const gif = await this.mediaPatch({...row, source_url: media.url, proxy_url: null, is_gifv: true}, media.url);
			if (gif.status === 'ready') {
				return {...gif, source_url: media.url, filename: filenameFromUrl(media.url)?.slice(0, 200) ?? null};
			}
		}
		const preview = embed?.image ?? embed?.thumbnail;
		return {
			status: 'ready',
			kind: 'link',
			content_type: null,
			is_gifv: false,
			nsfw: embed?.nsfw === true || row.nsfw === true,
			proxy_url: preview?.proxy_url ?? null,
			width: preview?.width ?? null,
			height: preview?.height ?? null,
			placeholder: preview?.placeholder ?? null,
		};
	}

	private async mediaPatch(row: FavoriteItemRow, sourceUrl: string): Promise<Partial<FavoriteItemRow>> {
		const ownKey = await this.readableSourceKey(row);
		const metadata = ownKey
			? await this.deps.media
					.getMetadata({type: 's3', bucket: Config.s3.buckets.cdn, key: ownKey, nsfw: 'allow'})
					.catch(() => null)
			: await this.deps.media.getMetadata({type: 'external', url: sourceUrl, nsfw: 'allow'}).catch(() => null);
		if (!metadata) return {status: hasStoredFile(row) ? 'ready' : 'unavailable'};
		return {
			status: 'ready',
			content_type: metadata.content_type,
			content_hash: metadata.content_hash,
			size: BigInt(metadata.size),
			width: metadata.width ?? row.width,
			height: metadata.height ?? row.height,
			duration: metadata.duration && metadata.duration > 0 ? Math.round(metadata.duration) : row.duration,
			placeholder: metadata.placeholder ?? row.placeholder,
			nsfw: metadata.nsfw === true || row.nsfw === true,
			is_gifv: row.is_gifv === true || metadata.animated === true,
			proxy_url: row.proxy_url ?? (ownKey ? null : this.deps.media.getExternalMediaProxyURL(sourceUrl)),
		};
	}

	async restoreFile(user: User, itemId: FavoriteItemID, upload: FavoriteUpload): Promise<FavoriteItemRow> {
		let row = await this.getItem(user.id, itemId);
		if (hasStoredFile(row)) return row;
		if (row.kind === 'link') throw new FavoriteItemUnavailableError();
		if (row.status !== 'unavailable') {
			const patch = await this.resolvePatch(row);
			if (patch.status !== 'unavailable') return row;
			row = {...row, status: 'unavailable'};
		}
		const stored = await this.storeUpload(user, upload, row, row.content_hash);
		if (stored === null) throw new FavoriteFileMismatchError();
		return this.attachStoredFile(user.id, itemId, stored);
	}

	async keepCopy(user: User, row: FavoriteItemRow): Promise<FavoriteItemRow> {
		if (hasStoredFile(row) || row.kind === 'link' || !row.source_url) return row;
		const attachmentId = createAttachmentID(await this.deps.snowflake.generate());
		const filename = storedFilename(row, row.filename, row.content_type);
		const bucket = Config.s3.buckets.cdn;
		const key = makeAttachmentCdnKey(userIdToChannelId(user.id), attachmentId, filename);
		const maxBytes = resolveAttachmentMaxFileSize(this.deps.limitConfigService.getConfigSnapshot(), {user});
		const sourceKey = await this.readableSourceKey(row);
		if (sourceKey) {
			const source = await this.deps.storage.getObjectMetadata(bucket, sourceKey);
			if (!source) throw new FavoriteItemUnavailableError();
			if (source.contentLength > maxBytes) throw new FileSizeTooLargeError(maxBytes);
			await this.deps.storage.copyObject({
				sourceBucket: bucket,
				sourceKey,
				destinationBucket: bucket,
				destinationKey: key,
				newContentType: row.content_type ?? undefined,
			});
		} else if (sourceStorageKey(row) !== null) {
			throw new FavoriteItemUnavailableError();
		} else {
			await streamFavoriteSource(this.deps.storage, this.deps.media, row, key, maxBytes).catch((error) => {
				throw error instanceof FavoriteSourceGoneError ? new FavoriteItemUnavailableError() : error;
			});
		}
		const metadata = await this.deps.media.getMetadata({type: 's3', bucket, key, nsfw: 'allow'}).catch(() => null);
		if (metadata === null || fileShaCache.isBanned(metadata.content_hash)) {
			await this.deps.storage.deleteObject(bucket, key).catch(() => undefined);
			throw metadata === null ? new MediaMetadataError('URL') : new ContentBlockedError();
		}
		return this.attachStoredFile(user.id, row.item_id, {attachmentId, filename, key, metadata});
	}

	private async attachStoredFile(
		userId: UserID,
		itemId: FavoriteItemID,
		file: {
			attachmentId: AttachmentID;
			filename: string;
			key: string;
			metadata: {
				size: number;
				content_type: string;
				content_hash: string;
				width?: number | null;
				height?: number | null;
			};
		},
	): Promise<FavoriteItemRow> {
		const {attachmentId, filename, key, metadata} = file;
		const bucket = Config.s3.buckets.cdn;
		const current = await this.deps.repository.getItem(userId, itemId);
		if (!current || hasStoredFile(current)) {
			await this.deps.storage.deleteObject(bucket, key).catch(() => undefined);
			if (!current) throw new UnknownFavoriteItemError();
			return current;
		}
		const next: FavoriteItemRow = {
			...current,
			stored_attachment_id: attachmentId,
			stored_filename: filename,
			stored_size: BigInt(metadata.size),
			stored_expires_at: null,
			content_type: metadata.content_type,
			content_hash: metadata.content_hash,
			size: current.size ?? BigInt(metadata.size),
			width: current.width ?? metadata.width ?? null,
			height: current.height ?? metadata.height ?? null,
			status: 'ready',
			updated_at: new Date(),
		};
		next.stored_expires_at = await this.copyDecay.track(next);
		await this.deps.repository.writeMany(
			this.deps.repository.storedFileWrites({user_id: userId, item_id: itemId, attachment_id: attachmentId, filename}),
		);
		await this.deps.repository.patchItem(userId, itemId, {
			stored_attachment_id: Db.set(attachmentId),
			stored_filename: Db.set(filename),
			stored_size: Db.set(next.stored_size),
			stored_expires_at: Db.set(next.stored_expires_at),
			content_type: Db.set(next.content_type),
			content_hash: Db.set(next.content_hash),
			size: Db.set(next.size),
			width: Db.set(next.width),
			height: Db.set(next.height),
			status: Db.set('ready'),
			updated_at: Db.set(next.updated_at),
		});
		this.index(next);
		const state = await this.deps.state.touchCollection(userId);
		await this.dispatch(userId, 'FAVORITE_ITEM_UPDATE', {
			item: mapFavoriteItemToResponse(next),
			version: state.collection_version!.toString(),
		});
		await this.afterLegacyMemeUpdate(next);
		return next;
	}

	async favoriteUpload(user: User, upload: FavoriteUpload): Promise<FavoriteResult> {
		await this.deps.ensureReady(user.id);
		const stored = await this.storeUpload(user, upload, {filename: null, name: ''}, null);
		if (stored === null) throw new MediaMetadataError('file');
		const discard = () => this.deps.storage.deleteObject(Config.s3.buckets.cdn, stored.key).catch(() => undefined);
		try {
			const result = await this.favorite(user, {
				source: {type: 'upload', file: stored},
				surfaces: FavoritesSurface.MEMES,
			});
			if (!result.created) await discard();
			return result;
		} catch (error) {
			await discard();
			throw error;
		}
	}

	private async storeUpload(
		user: User,
		upload: FavoriteUpload,
		named: Pick<FavoriteItemRow, 'filename' | 'name'>,
		expectedHash: string | null,
	): Promise<StoredUpload | null> {
		const attachmentId = createAttachmentID(await this.deps.snowflake.generate());
		const filename = storedFilename(named, upload.filename, upload.contentType);
		const bucket = Config.s3.buckets.cdn;
		const key = makeAttachmentCdnKey(userIdToChannelId(user.id), attachmentId, filename);
		await uploadCapped(this.deps.storage, {
			bucket,
			key,
			body: upload.body,
			contentType: upload.contentType ?? undefined,
			maxBytes: upload.maxBytes,
		});
		const discard = () => this.deps.storage.deleteObject(bucket, key).catch(() => undefined);
		const metadata = await this.deps.media.getMetadata({type: 's3', bucket, key, nsfw: 'allow'}).catch(() => null);
		if (metadata === null) {
			await discard();
			return null;
		}
		const moderation: ModerationContext = {
			userId: user.id,
			guildId: null,
			channelId: null,
			messageId: null,
			surface: 'favorite_file',
		};
		try {
			contentModerationService.scanSha256(metadata.content_hash, moderation);
		} catch (error) {
			await discard();
			throw error;
		}
		if (expectedHash === null || metadata.content_hash === expectedHash) {
			return {attachmentId, filename, key, metadata};
		}
		const stripped = await this.storeStrippedMatch(key, metadata.content_type, expectedHash, moderation).catch(
			async (error) => {
				if (!(error instanceof ContentBlockedError)) return null;
				await discard();
				throw error;
			},
		);
		if (stripped === null) {
			await discard();
			return null;
		}
		return {attachmentId, filename, key, metadata: {...metadata, ...stripped}};
	}

	private async storeStrippedMatch(
		key: string,
		contentType: string,
		expectedHash: string,
		moderation: ModerationContext,
	): Promise<Pick<MediaProxyMetadataResponse, 'content_hash' | 'content_type' | 'size'> | null> {
		if (!isSupportedMediaContentType(contentType)) return null;
		const bucket = Config.s3.buckets.cdn;
		const strippedPath = temporaryFile();
		try {
			const stripped = await this.deps.media.stripObjectMetadata({bucket, key}, contentType, strippedPath);
			if (!stripped) return null;
			const [contentHash, {size}] = await Promise.all([hashFileSha256(strippedPath), fs.promises.stat(strippedPath)]);
			if (contentHash !== expectedHash) return null;
			contentModerationService.scanSha256(contentHash, moderation);
			await this.deps.storage.uploadObjectFromFile({
				bucket,
				key,
				filePath: strippedPath,
				contentType: stripped.contentType,
				contentLength: size,
			});
			return {content_hash: contentHash, content_type: stripped.contentType, size};
		} finally {
			await fs.promises.unlink(strippedPath).catch(() => undefined);
		}
	}

	async keepOwnCopiesBeforeDelete(userId: UserID, storageKeys: Iterable<string>): Promise<void> {
		const rows: Array<FavoriteItemRow> = [];
		for (const key of new Set(storageKeys)) {
			const raw = attachmentIdFromStorageKey(key);
			if (raw === null) continue;
			const attachmentId = createAttachmentID(raw);
			for (const ref of await this.deps.repository.sourceRefs(attachmentId)) {
				if (ref.user_id !== userId) continue;
				const row = await this.deps.repository.getItem(userId, ref.item_id);
				if (row !== null && referencedAttachmentId(row) === attachmentId) rows.push(row);
			}
		}
		if (rows.length === 0) return;
		const user = await this.deps.findUser(userId);
		if (!user) return;
		for (const row of rows) {
			await this.keepCopy(user, row).catch((error) =>
				Logger.warn(
					{error, itemId: row.item_id.toString()},
					'Failed to keep a favorite before its message was deleted',
				),
			);
		}
	}

	async readableSourceKey(row: FavoriteItemRow): Promise<string | null> {
		const key = sourceStorageKey(row);
		if (key === null) return null;
		if (!isApiProxiedAttachments() || row.source_type === 'attachment' || row.source_type === 'embed') return key;
		if (key.startsWith(`attachments/${userIdToChannelId(row.user_id)}/`)) return key;
		return (await this.canReadAttachment(row.user_id, key)) ? key : null;
	}

	private async canReadAttachment(userId: UserID, key: string): Promise<boolean> {
		const [prefix, channelSegment, attachmentSegment, ...rest] = key.split('/');
		const filename = rest.join('/');
		if (prefix !== 'attachments' || !/^\d+$/.test(channelSegment ?? '') || !/^\d+$/.test(attachmentSegment ?? '')) {
			return false;
		}
		const channelId = createChannelID(BigInt(channelSegment!));
		const attachmentId = createAttachmentID(BigInt(attachmentSegment!));
		const messageId = await getChannelRepository().messages.lookupAttachmentByChannelAndFilename(
			channelId,
			attachmentId,
			filename,
		);
		if (messageId === null) return false;
		const viewer: ThreadViewer = {kind: 'user', userId, bot: false, capable: true};
		try {
			await this.deps.channelService.channelData.auth.getChannelAuthenticated({userId, channelId, viewer});
			const message = await this.deps.channelService.messages.retrieval.getMessage({
				userId,
				viewer,
				channelId,
				messageId,
			});
			return message?.attachments.some((item) => item.id === attachmentId && item.filename === filename) ?? false;
		} catch (error) {
			if (error instanceof FluxerError && (error.status === 403 || error.status === 404)) return false;
			throw error;
		}
	}

	async update(
		user: User,
		itemId: FavoriteItemID,
		patch: {name?: string | null; altText?: string | null; tags?: Array<string> | null},
	): Promise<FavoriteItemRow> {
		const row = await this.getItem(user.id, itemId);
		if (patch.tags) this.assertTagLimit(user, patch.tags);
		const next: FavoriteItemRow = {
			...row,
			name: patch.name?.trim() || row.name,
			alt_text: patch.altText === undefined ? row.alt_text : patch.altText?.trim() || null,
			tags: patch.tags ?? row.tags,
			updated_at: new Date(),
		};
		await this.deps.repository.patchItem(user.id, itemId, {
			name: Db.set(next.name),
			alt_text: Db.set(next.alt_text),
			tags: Db.set(next.tags),
			updated_at: Db.set(next.updated_at),
		});
		this.index(next);
		const state = await this.deps.state.touchCollection(user.id);
		await this.dispatch(user.id, 'FAVORITE_ITEM_UPDATE', {
			item: mapFavoriteItemToResponse(next),
			version: state.collection_version!.toString(),
		});
		await this.afterLegacyMemeUpdate(next);
		return next;
	}

	async unfavorite(
		userId: UserID,
		itemId: FavoriteItemID,
		options: {surface?: number; batched?: boolean} = {},
	): Promise<boolean> {
		const row = await this.deps.repository.getItem(userId, itemId);
		if (!row) return false;
		if (options.surface !== undefined) {
			const remaining = row.surfaces & ~options.surface;
			if (remaining !== 0 && remaining !== row.surfaces) {
				await this.deps.repository.patchItem(userId, itemId, {surfaces: Db.set(remaining)});
				await this.onSurfacesRemoved({...row, surfaces: remaining}, row.surfaces & options.surface);
				return true;
			}
			if (remaining === row.surfaces) return false;
		}
		await this.removeRows([row]);
		if (!options.batched) {
			const state = await this.deps.state.touchCollection(userId, {itemDelta: -1});
			await this.dispatch(userId, 'FAVORITE_ITEM_DELETE', {
				item_ids: [row.item_id.toString()],
				version: state.collection_version!.toString(),
			});
		}
		await this.onSurfacesRemoved(row, row.surfaces);
		return true;
	}

	async bulkUnfavorite(userId: UserID, itemIds: ReadonlyArray<FavoriteItemID>): Promise<number> {
		const rows = await this.deps.repository.getItems(userId, itemIds);
		if (rows.length === 0) return 0;
		await this.removeRows(rows);
		const state = await this.deps.state.touchCollection(userId, {itemDelta: -rows.length});
		await this.dispatch(userId, 'FAVORITE_ITEM_DELETE', {
			item_ids: rows.map((row) => row.item_id.toString()),
			version: state.collection_version!.toString(),
		});
		for (const row of rows) await this.onSurfacesRemoved(row, row.surfaces);
		return rows.length;
	}

	private async removeRows(rows: ReadonlyArray<FavoriteItemRow>): Promise<void> {
		for (const row of rows) {
			await this.copyDecay.forget(row);
			await this.deleteStoredObject(row);
			await this.deps.repository.deleteItem(row);
		}
		this.unindex(rows);
	}

	private async deleteStoredObject(row: FavoriteItemRow): Promise<void> {
		const key = storedFileKey(row);
		if (!key) return;
		await this.deps.storage.deleteObject(Config.s3.buckets.cdn, key).catch((error) => {
			Logger.warn({error, itemId: row.item_id.toString()}, 'Failed to delete the stored file of a favorite');
		});
		await this.deps.purgeQueue.addUrls([`${Config.endpoints.media}/${key}`]);
	}

	private async onSurfacesRemoved(row: FavoriteItemRow, removed: number): Promise<void> {
		if ((removed & FavoritesSurface.MEMES) !== 0) {
			await this.dispatch(row.user_id, 'FAVORITE_MEME_DELETE', {meme_id: row.item_id.toString()});
		}
	}

	async recordUse(userId: UserID, row: FavoriteItemRow): Promise<void> {
		const now = new Date();
		await this.deps.repository
			.patchItem(userId, row.item_id, {last_used_at: Db.set(now), use_count: Db.set((row.use_count ?? 0) + 1)})
			.catch((error) => Logger.warn({error}, 'Failed to record favorite use'));
		this.index({...row, last_used_at: now});
	}

	async touchSentCopies(userId: UserID, content: string | null | undefined): Promise<void> {
		if (!content?.includes(':')) return;
		const storageChannelId = userIdToChannelId(userId);
		const attachmentIds = new Set<AttachmentID>();
		const [refs] = await createMessageResponseDataService().analyzeContents([content], MESSAGE_MARKDOWN_PARSER_FLAGS);
		for (const link of refs?.links.slice(0, MAX_TOUCHED_URLS) ?? []) {
			const url = link.escaped ? null : resolveLinkUrl(link.raw_url, link.text_plain ?? '');
			const location = url === null ? null : ownAttachmentLocation(url);
			if (location !== null && location.channelId === storageChannelId) attachmentIds.add(location.attachmentId);
		}
		for (const attachmentId of attachmentIds) {
			const file = await this.deps.repository.getFile(userId, attachmentId);
			if (!file) continue;
			const row = await this.deps.repository.getItem(userId, file.item_id);
			if (!row || row.stored_attachment_id !== attachmentId) continue;
			await this.recordUse(userId, row);
			const keptUntil =
				row.stored_expires_at === null
					? await this.copyDecay.track(row, favoriteCopyGraceFloor())
					: await this.copyDecay.renew(row);
			if (keptUntil !== null) await this.setCopyExpiry(row, keptUntil);
		}
	}

	async trackCopies(rows: ReadonlyArray<FavoriteItemRow>, floor: Date): Promise<number> {
		let tracked = 0;
		for (const row of rows) {
			if (!hasStoredFile(row) || row.stored_expires_at !== null) continue;
			const keptUntil = await this.copyDecay.track(row, floor);
			if (keptUntil === null) continue;
			await this.deps.repository.patchItem(row.user_id, row.item_id, {stored_expires_at: Db.set(keptUntil)});
			tracked++;
		}
		return tracked;
	}

	private async setCopyExpiry(row: FavoriteItemRow, keptUntil: Date): Promise<void> {
		const next: FavoriteItemRow = {...row, stored_expires_at: keptUntil};
		await this.deps.repository.patchItem(row.user_id, row.item_id, {stored_expires_at: Db.set(keptUntil)});
		const state = await this.deps.state.touchCollection(row.user_id);
		await this.dispatch(row.user_id, 'FAVORITE_ITEM_UPDATE', {
			item: mapFavoriteItemToResponse(next),
			version: state.collection_version!.toString(),
		});
	}

	async expireStoredCopy(userId: UserID, attachmentId: AttachmentID): Promise<boolean> {
		const file = await this.deps.repository.getFile(userId, attachmentId);
		if (!file) return false;
		const row = await this.deps.repository.getItem(userId, file.item_id);
		if (!row || row.stored_attachment_id !== attachmentId) {
			await this.deps.repository.deleteStoredFile(userId, attachmentId);
			return false;
		}
		const fallsBack = row.kind === 'link' || (row.provider !== null && row.provider_slug !== null) || !!row.source_url;
		const next: FavoriteItemRow = {
			...row,
			stored_attachment_id: null,
			stored_filename: null,
			stored_size: null,
			status: fallsBack ? 'resolving' : 'unavailable',
			updated_at: new Date(),
		};
		await this.deps.repository.patchItem(userId, row.item_id, {
			stored_attachment_id: Db.clear(),
			stored_filename: Db.clear(),
			stored_size: Db.clear(),
			status: Db.set(next.status),
			updated_at: Db.set(next.updated_at),
		});
		await this.deps.repository.deleteStoredFile(userId, attachmentId);
		this.index(next);
		const state = await this.deps.state.touchCollection(userId);
		await this.dispatch(userId, 'FAVORITE_ITEM_UPDATE', {
			item: mapFavoriteItemToResponse(next),
			version: state.collection_version!.toString(),
		});
		await this.afterLegacyMemeUpdate(next);
		if (fallsBack) enqueueFavoritesResolve(userId, row.item_id);
		return true;
	}

	async markUnavailable(row: FavoriteItemRow): Promise<void> {
		if (row.status === 'unavailable') return;
		await this.markManyUnavailable(row.user_id, [row]);
	}

	private async markManyUnavailable(userId: UserID, rows: ReadonlyArray<FavoriteItemRow>): Promise<void> {
		if (rows.length === 0) return;
		const updatedAt = new Date();
		await this.deps.repository.writeMany(
			rows.map((row) =>
				this.deps.repository.patchItemQuery(userId, row.item_id, {
					status: Db.set('unavailable'),
					updated_at: Db.set(updatedAt),
				}),
			),
		);
		const next = rows.map((row) => ({...row, status: 'unavailable', updated_at: updatedAt}));
		const state = await this.deps.state.touchCollection(userId);
		await this.dispatchItemsChanged(userId, next, state);
	}

	private async sourceGone(row: FavoriteItemRow): Promise<boolean> {
		const key = sourceStorageKey(row);
		if (key === null) return false;
		return (await this.deps.storage.getObjectMetadata(Config.s3.buckets.cdn, key)) === null;
	}

	async markSourcesGone(attachmentIds: ReadonlyArray<AttachmentID>): Promise<void> {
		const gone = new Map<UserID, Array<FavoriteItemRow>>();
		for (const attachmentId of attachmentIds) {
			const settled: Array<FavoritesSourceRow> = [];
			for (const ref of await this.deps.repository.sourceRefs(attachmentId)) {
				const row = await this.deps.repository.getItem(ref.user_id, ref.item_id);
				if (row === null || referencedAttachmentId(row) !== attachmentId) {
					settled.push(ref);
					continue;
				}
				if (!(await this.sourceGone(row))) continue;
				settled.push(ref);
				if (row.status !== 'unavailable') gone.set(row.user_id, [...(gone.get(row.user_id) ?? []), row]);
			}
			await this.deps.repository.deleteSourceRefs(settled);
		}
		for (const [userId, rows] of gone) await this.markManyUnavailable(userId, rows);
	}

	async checkSources(userId: UserID): Promise<number> {
		const missing: Array<FavoriteItemRow> = [];
		for await (const page of this.deps.repository.walkItems(userId)) {
			for (const row of page) {
				if (row.status === 'unavailable' && neverHadFile(row)) enqueueFavoritesResolve(userId, row.item_id);
			}
			const referenced = page.filter((row) => row.status !== 'unavailable' && referencedAttachmentId(row) !== null);
			const gone = await mapWithConcurrency(referenced, SOURCE_CHECK_CONCURRENCY, (row) => this.sourceGone(row));
			await this.deps.repository.writeSourceRefs(referenced.filter((_, index) => !gone[index]));
			missing.push(...referenced.filter((_, index) => gone[index]));
		}
		await this.markManyUnavailable(userId, missing);
		return missing.length;
	}

	async list(userId: UserID, query: ListFavoritesQuery): Promise<FavoriteItemListResponse> {
		await this.deps.ensureReady(userId);
		const limit = query.limit ?? 200;
		const kinds = query.kind && query.kind.length > 0 ? new Set<string>(query.kind) : null;
		const matches = (row: FavoriteItemRow) => kinds === null || kinds.has(row.kind);
		const items: Array<FavoriteItemRow> = [];
		let before = query.cursor ? createFavoriteItemID(query.cursor) : null;
		let scanned = 0;
		const buckets = await this.deps.repository.listBuckets(userId);
		for (;;) {
			const page = await this.deps.repository.pageItems(userId, {before, limit: Math.max(limit, 200), buckets});
			for (const row of page.rows) {
				scanned++;
				before = row.item_id;
				if (matches(row)) items.push(row);
				if (items.length >= limit) break;
			}
			if (items.length >= limit || page.exhausted || page.rows.length === 0 || scanned >= LIST_SCAN_LIMIT) {
				const more = items.length >= limit || (!page.exhausted && page.rows.length > 0);
				return {
					items: items.map(mapFavoriteItemToResponse),
					next_cursor: more && before !== null ? before.toString() : null,
				};
			}
		}
	}

	async boot(userId: UserID, cursor: string | null): Promise<FavoriteItemListResponse> {
		const state = await this.deps.ensureReady(userId);
		const [beforeRaw, takenRaw] = (cursor ?? '').split(':');
		const before = beforeRaw ? createFavoriteItemID(BigInt(beforeRaw)) : null;
		const taken = takenRaw ? Number.parseInt(takenRaw, 10) || 0 : 0;
		const budget = state.mode === 'server' ? Math.max(0, FAVORITES_RAM_LIMIT - taken) : BOOT_PAGE;
		const limit = Math.min(BOOT_PAGE, budget);
		if (limit === 0) return {items: [], next_cursor: null};
		const page = await this.deps.repository.pageItems(userId, {before, limit});
		const rows = sortNewestFirst(page.rows);
		const nextTaken = taken + rows.length;
		const done = page.exhausted || rows.length === 0 || (state.mode === 'server' && nextTaken >= FAVORITES_RAM_LIMIT);
		return {
			items: rows.map(mapFavoriteItemToResponse),
			next_cursor: done ? null : `${rows.at(-1)!.item_id}:${nextTaken}`,
		};
	}

	async search(
		userId: UserID,
		query: {q: string; kinds?: Array<FavoriteKind>; limit?: number; cursor?: string},
	): Promise<FavoritesSearchResponse> {
		await this.deps.ensureReady(userId);
		const limit = query.limit ?? 25;
		const service = getFavoritesSearchService();
		if (service) {
			try {
				await service.ready();
				const result = await service.search(
					query.q,
					{userId: userId.toString(), kinds: query.kinds},
					{limit, cursor: query.cursor ? decodeCursor(query.cursor) : undefined},
				);
				const rows = await this.deps.repository.getItems(
					userId,
					result.hits.map((hit) => createFavoriteItemID(BigInt(hit.id))),
				);
				const byId = new Map(rows.map((row) => [row.item_id.toString(), row]));
				const items = result.hits
					.map((hit) => byId.get(hit.id))
					.filter((row): row is FavoriteItemRow => row !== undefined);
				return {
					items: items.map(mapFavoriteItemToResponse),
					next_cursor: result.hits.length >= limit && result.cursor ? encodeCursor(result.cursor) : null,
					partial: false,
					scanned: 0,
				};
			} catch (error) {
				Logger.warn({error}, 'Favorites search failed, scanning instead');
			}
		}
		return favoritesSearchFallback(this.deps.repository, userId, query.q, {
			kinds: query.kinds,
			limit,
			scanLimit: FAVORITES_SEARCH_SCAN_LIMIT,
		});
	}

	index(row: FavoriteItemRow): void {
		const service = getFavoritesSearchService();
		if (!service) return;
		const userId = row.user_id;
		void service
			.ready()
			.then(() => service.indexDocument(favoritesSearchDocument(row)))
			.catch((error) => this.onIndexFailure(userId, error));
	}

	indexMany(rows: ReadonlyArray<FavoriteItemRow>): Promise<void> {
		const service = getFavoritesSearchService();
		if (!service || rows.length === 0) return Promise.resolve();
		return service.ready().then(() => service.bulkIndexDocuments(rows.map(favoritesSearchDocument)));
	}

	unindex(rows: ReadonlyArray<FavoriteItemRow>): void {
		const service = getFavoritesSearchService();
		if (!service || rows.length === 0) return;
		const userId = rows[0]!.user_id;
		void service
			.ready()
			.then(() => service.deleteDocuments(rows.map((row) => row.item_id.toString())))
			.catch((error) => this.onIndexFailure(userId, error));
	}

	private onIndexFailure(userId: UserID, error: unknown): void {
		Logger.warn({error, userId: userId.toString()}, 'Favorites index write failed, marking the user for a reindex');
		void this.deps.state
			.markSearchDirty(userId)
			.then(() => enqueueFavoritesReindex(userId))
			.catch(() => undefined);
	}

	async dispatch(
		userId: UserID,
		event:
			| 'FAVORITE_ITEM_CREATE'
			| 'FAVORITE_ITEM_UPDATE'
			| 'FAVORITE_ITEMS_UPDATE'
			| 'FAVORITE_ITEM_DELETE'
			| 'FAVORITES_STATE_UPDATE'
			| 'FAVORITE_MEME_CREATE'
			| 'FAVORITE_MEME_UPDATE'
			| 'FAVORITE_MEME_DELETE',
		data: unknown,
	): Promise<void> {
		await this.deps.gateway.dispatchPresence({userId, event, data}).catch((error) => {
			Logger.warn({error, event}, 'Failed to dispatch a favorites event');
		});
	}

	async dispatchItemsChanged(
		userId: UserID,
		rows: ReadonlyArray<FavoriteItemRow>,
		state: FavoritesStateRow,
	): Promise<void> {
		if (rows.length === 0) return;
		if (rows.length > RESYNC_THRESHOLD) {
			await this.dispatch(userId, 'FAVORITES_STATE_UPDATE', {...stateToResponse(state), resync: true});
			return;
		}
		const version = (state.collection_version ?? 0n).toString();
		for (let i = 0; i < rows.length; i += EVENT_BATCH) {
			await this.dispatch(userId, 'FAVORITE_ITEMS_UPDATE', {
				items: rows.slice(i, i + EVENT_BATCH).map(mapFavoriteItemToResponse),
				version,
			});
		}
	}

	async dispatchState(userId: UserID, state: FavoritesStateRow, resync = false): Promise<void> {
		await this.dispatch(userId, 'FAVORITES_STATE_UPDATE', {...stateToResponse(state), resync});
	}

	async deleteAccountData(userId: UserID): Promise<void> {
		const stored = await this.deps.repository.deleteUserRows(userId);
		for (const row of stored) await this.deleteStoredObject(row);
		await this.deps.state.deleteState(userId);
		const search = getFavoritesSearchService();
		if (search) {
			await search
				.ready()
				.then(() => search.deleteUserDocuments(userId.toString()))
				.catch((error) => Logger.warn({error}, 'Failed to delete favorites search documents of a deleted account'));
		}
	}
}

function neverHadFile(row: FavoriteItemRow): boolean {
	return row.source_type === 'url' && row.kind !== 'link' && !row.content_type && !hasStoredFile(row);
}

function tenorUrlFromFilename(filename: string | null): string | null {
	const encoded = filename?.replace(/\.[^.]*$/, '');
	if (!encoded || !/^[\w-]+$/.test(encoded)) return null;
	const url = Buffer.from(encoded, 'base64url').toString('utf8');
	return url.startsWith('https://media.tenor.com/') ? url : null;
}

function defaultSurfaces(kind: FavoriteInput['kind'], draft: Partial<FavoriteItemRow>): number {
	if (kind === 'link') return 0;
	return draft.provider || draft.is_gifv ? FavoritesSurface.GIFS : FavoritesSurface.MEMES;
}

function pickDisplayFormat(media: Record<string, GifMediaFormat> | null | undefined): GifMediaFormat | null {
	if (!media) return null;
	for (const key of ['mp4', 'webm', 'tinymp4', 'gif', 'tinygif']) {
		const format = media[key];
		if (format?.src) return format;
	}
	return Object.values(media).find((format) => format?.src) ?? null;
}

async function uploadCapped(
	storage: IStorageService,
	upload: {bucket: string; key: string; body: Readable; contentType: string | undefined; maxBytes: number},
): Promise<void> {
	let seen = 0;
	const limited = upload.body.map((chunk: Uint8Array) => {
		seen += chunk.byteLength;
		if (seen > upload.maxBytes) throw new FileSizeTooLargeError(upload.maxBytes);
		return chunk;
	});
	try {
		await storage.uploadObject({
			bucket: upload.bucket,
			key: upload.key,
			body: limited,
			contentType: upload.contentType,
		});
	} catch (error) {
		await storage.deleteObject(upload.bucket, upload.key).catch(() => undefined);
		throw error instanceof FileSizeTooLargeError ? error : (upload.body.errored ?? error);
	}
}

export class FavoriteSourceGoneError extends Error {
	constructor() {
		super('The source of the favorite is gone');
		this.name = 'FavoriteSourceGoneError';
	}
}

export async function streamFavoriteSource(
	storage: IStorageService,
	media: IMediaService,
	item: FavoriteItemRow,
	destKey: string,
	maxBytes: number,
): Promise<void> {
	const display = item.source_type === 'provider' ? pickDisplayFormat(parseMediaFormats(item.media_formats)) : null;
	const url = display?.src ?? item.source_url;
	if (!url) throw new FavoriteSourceGoneError();
	const response = await fetch(media.getExternalMediaProxyURL(url), {signal: AbortSignal.timeout(60_000)});
	if (response.status === 404 || response.status === 410 || !response.body) throw new FavoriteSourceGoneError();
	if (!response.ok) throw new Error(`Media proxy returned ${response.status}`);
	const declared = Number(response.headers.get('content-length') ?? '0');
	if (declared > maxBytes) throw new FileSizeTooLargeError(maxBytes);
	await uploadCapped(storage, {
		bucket: Config.s3.buckets.cdn,
		key: destKey,
		body: Readable.fromWeb(response.body as WebReadableStream<Uint8Array>),
		contentType: response.headers.get('content-type') ?? item.content_type ?? undefined,
		maxBytes,
	});
}

function latestMessageSource(
	existing: FavoriteItemRow,
	draft: Partial<FavoriteItemRow>,
): Pick<
	FavoriteItemRow,
	| 'source_channel_id'
	| 'source_message_id'
	| 'source_attachment_id'
	| 'source_embed_index'
	| 'source_embed_media'
	| 'updated_at'
> | null {
	const channelId = draft.source_channel_id ?? null;
	const messageId = draft.source_message_id ?? null;
	if (channelId === null || messageId === null || existing.source_message_id === messageId) return null;
	const located = existing.source_type === 'attachment' || existing.source_type === 'embed';
	if (located && existing.source_type !== draft.source_type) return null;
	return {
		source_channel_id: channelId,
		source_message_id: messageId,
		source_attachment_id:
			existing.source_type === 'attachment' ? (draft.source_attachment_id ?? null) : existing.source_attachment_id,
		source_embed_index: draft.source_embed_index ?? null,
		source_embed_media: draft.source_embed_media ?? null,
		updated_at: new Date(),
	};
}

export function sourceStorageKey(row: FavoriteItemRow): string | null {
	if (!row.source_url) return null;
	return attachmentStorageKeyFromUrl(row.source_url, Config.endpoints.media);
}

function draftFromUpload(file: StoredUpload): Partial<FavoriteItemRow> {
	const {metadata} = file;
	return {
		source_type: 'upload',
		filename: file.filename,
		content_type: metadata.content_type,
		content_hash: metadata.content_hash,
		size: BigInt(metadata.size),
		width: metadata.width ?? null,
		height: metadata.height ?? null,
		duration: metadata.duration && metadata.duration > 0 ? Math.round(metadata.duration) : null,
		placeholder: metadata.placeholder ?? null,
		nsfw: metadata.nsfw,
		is_gifv: metadata.animated === true,
		name: nameFromFilename(file.filename) ?? 'Favorite',
		stored_attachment_id: file.attachmentId,
		stored_filename: file.filename,
		stored_size: BigInt(metadata.size),
		status: 'ready',
	};
}

function storedFilename(
	row: Pick<FavoriteItemRow, 'filename' | 'name'>,
	uploaded: string | null,
	contentType: string | null,
): string {
	const extension = (contentType && mime.getExtension(contentType)) || null;
	const base = normalizeFilename(uploaded || row.filename || '') || null;
	if (base?.includes('.')) return base.slice(-128);
	const stem = (base || row.name || 'favorite').replace(/[^\w.-]+/g, '_').slice(0, 64) || 'favorite';
	return extension ? `${stem}.${extension}` : stem;
}

export function encodeCursor(cursor: Array<string>): string {
	return Buffer.from(JSON.stringify(cursor)).toString('base64url');
}

export function decodeCursor(cursor: string): Array<string> | undefined {
	try {
		const parsed = JSON.parse(Buffer.from(cursor, 'base64url').toString('utf8')) as unknown;
		return Array.isArray(parsed) && parsed.every((part) => typeof part === 'string') ? parsed : undefined;
	} catch {
		return undefined;
	}
}
