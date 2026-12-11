// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {Readable} from 'node:stream';
import type {ReadableStream as WebReadableStream} from 'node:stream/web';
import type {ChannelID, MessageID, UserID} from '@app/api/BrandedTypes';
import {
	createAttachmentID,
	createChannelID,
	createFavoriteItemID,
	createMemeID,
	createMessageID,
	type FavoriteItemID,
} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {MESSAGE_NONCE_TTL, makeAttachmentCdnKey} from '@app/api/channel/services/message/MessageHelpers';
import type {FavoriteItemRow} from '@app/api/database/types/FavoritesTypes';
import type {MessageAttachment} from '@app/api/database/types/MessageTypes';
import type {FavoriteMemeRepository} from '@app/api/favorite_meme/FavoriteMemeRepository';
import {storedFileKey} from '@app/api/favorites/FavoriteItem';
import {favoritesActiveForUser, favoritesIsTruth} from '@app/api/favorites/FavoritesConfig';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import {sourceStorageKey, uploadCapped} from '@app/api/favorites/FavoritesService';
import type {IMediaService} from '@app/api/infrastructure/IMediaService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import {type IStorageService, isStorageObjectMissing} from '@app/api/infrastructure/IStorageService';
import {Logger} from '@app/api/Logger';
import {resolveAttachmentMaxFileSize} from '@app/api/limits/AttachmentFileSizeLimit';
import {fileShaCache} from '@app/api/middleware/FileShaCache';
import {getLimitConfigService} from '@app/api/middleware/ServiceSingletons';
import type {FavoriteMeme} from '@app/api/models/FavoriteMeme';
import type {Message} from '@app/api/models/Message';
import type {User} from '@app/api/models/User';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {MessageAttachmentFlags} from '@fluxer/constants/src/ChannelConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {UnknownMessageError} from '@fluxer/errors/src/domains/channel/UnknownMessageError';
import {FileSizeTooLargeError} from '@fluxer/errors/src/domains/core/FileSizeTooLargeError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {ThrottledError} from '@fluxer/errors/src/domains/core/ThrottledError';
import {FavoriteItemUnavailableError} from '@fluxer/errors/src/domains/favorites/FavoriteItemUnavailableError';
import {FavoritesUnavailableError} from '@fluxer/errors/src/domains/favorites/FavoritesUnavailableError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import mime from 'mime';

interface MessageOperationsHelpersDeps {
	channelRepository: ChannelRepository;
	cacheService: ICacheService;
	storageService: IStorageService;
	snowflakeService: ISnowflakeService;
	favoriteMemeRepository: FavoriteMemeRepository;
	mediaService: IMediaService;
}

const ANIMATION_PROBE_CONTENT_TYPES = new Set(['image/webp', 'image/apng', 'image/avif', 'image/png']);
const MESSAGE_NONCE_CLAIM_TTL_SECONDS = 10;
const MESSAGE_NONCE_WAIT_MS = 30_000;
const MESSAGE_NONCE_POLL_MS = 100;

class FavoriteSourceGoneError extends Error {
	constructor() {
		super('The source of the favorite is gone');
		this.name = 'FavoriteSourceGoneError';
	}
}

function favoritesFallbackFilename(item: FavoriteItemRow): string {
	const extension = (item.content_type && mime.getExtension(item.content_type)) || 'bin';
	return `favorite.${extension}`;
}

function messageNonceKey(userId: UserID, nonce: string): string {
	return `message-nonce:${userId}:${nonce}`;
}

function messageNonceClaimKey(userId: UserID, nonce: string): string {
	return `message-nonce-claim:${userId}:${createHash('sha256').update(nonce).digest('hex')}`;
}

type RecordMessageNonce = (messageId: MessageID) => Promise<void>;

export class MessageOperationsHelpers {
	constructor(private readonly deps: MessageOperationsHelpersDeps) {}

	private async findExistingMessage({
		userId,
		nonce,
		expectedChannelId,
		forumParentId,
	}: {
		userId: UserID;
		nonce?: string;
		expectedChannelId: ChannelID;
		forumParentId?: ChannelID;
	}): Promise<Message | null> {
		if (!nonce) return null;
		const existingNonce = await this.deps.cacheService.get<{
			channel_id: string;
			message_id: string;
		}>(messageNonceKey(userId, nonce));
		if (!existingNonce) return null;
		const cachedChannelId = createChannelID(BigInt(existingNonce.channel_id));
		if (cachedChannelId !== expectedChannelId && !(await this.isForumPost(cachedChannelId, forumParentId))) {
			throw new UnknownMessageError();
		}
		return this.deps.channelRepository.messages.getMessage(
			cachedChannelId,
			createMessageID(BigInt(existingNonce.message_id)),
		);
	}

	private async isForumPost(channelId: ChannelID, forumParentId: ChannelID | undefined): Promise<boolean> {
		if (forumParentId === undefined) return false;
		const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
		return channel?.parentId === forumParentId;
	}

	async sendOncePerNonce<T>({
		userId,
		nonce,
		expectedChannelId,
		forumParentId,
		existing,
		send,
	}: {
		userId: UserID;
		nonce?: string;
		expectedChannelId: ChannelID;
		forumParentId?: ChannelID;
		existing: (message: Message) => T;
		send: (recordNonce: RecordMessageNonce) => Promise<T>;
	}): Promise<T> {
		if (!nonce) return send(async () => {});
		const claimKey = messageNonceClaimKey(userId, nonce);
		const deadline = Date.now() + MESSAGE_NONCE_WAIT_MS;
		while (true) {
			const existingMessage = await this.findExistingMessage({userId, nonce, expectedChannelId, forumParentId});
			if (existingMessage) return existing(existingMessage);
			const token = await this.deps.cacheService.acquireLock(claimKey, MESSAGE_NONCE_CLAIM_TTL_SECONDS);
			if (token) {
				return this.sendWithNonceClaim({
					userId,
					nonce,
					expectedChannelId,
					forumParentId,
					claimKey,
					token,
					existing,
					send,
				});
			}
			if (Date.now() >= deadline) {
				throw new ThrottledError({
					code: APIErrorCodes.RESOURCE_LOCKED,
					retryAfterSeconds: 1,
					data: {retry_after: 1},
				});
			}
			await new Promise((resolve) => setTimeout(resolve, MESSAGE_NONCE_POLL_MS));
		}
	}

	private async sendWithNonceClaim<T>({
		userId,
		nonce,
		expectedChannelId,
		forumParentId,
		claimKey,
		token,
		existing,
		send,
	}: {
		userId: UserID;
		nonce: string;
		expectedChannelId: ChannelID;
		forumParentId?: ChannelID;
		claimKey: string;
		token: string;
		existing: (message: Message) => T;
		send: (recordNonce: RecordMessageNonce) => Promise<T>;
	}): Promise<T> {
		const keepAlive = setInterval(
			() => {
				this.deps.cacheService.extendLock(claimKey, token, MESSAGE_NONCE_CLAIM_TTL_SECONDS).catch(() => {});
			},
			(MESSAGE_NONCE_CLAIM_TTL_SECONDS * 1000) / 3,
		);
		let keepClaim = false;
		try {
			const existingMessage = await this.findExistingMessage({userId, nonce, expectedChannelId, forumParentId});
			if (existingMessage) return existing(existingMessage);
			return await send(async (messageId) => {
				try {
					await this.deps.cacheService.set(
						messageNonceKey(userId, nonce),
						{channel_id: expectedChannelId.toString(), message_id: messageId.toString()},
						MESSAGE_NONCE_TTL,
					);
				} catch (error) {
					keepClaim = true;
					Logger.warn(
						{
							userId: userId.toString(),
							channelId: expectedChannelId.toString(),
							messageId: messageId.toString(),
							error,
						},
						'Message was persisted but nonce cache failed',
					);
				}
			});
		} finally {
			clearInterval(keepAlive);
			if (!keepClaim) await this.deps.cacheService.releaseLock(claimKey, token).catch(() => {});
		}
	}

	async processFavoriteMeme({
		user,
		channelId,
		favoriteMemeId,
		viaFavorites = false,
	}: {
		user: User;
		channelId: ChannelID;
		favoriteMemeId: bigint;
		viaFavorites?: boolean;
	}): Promise<MessageAttachment> {
		if (viaFavorites && !(await favoritesActiveForUser(user.id))) throw new FavoritesUnavailableError();
		if (viaFavorites || (favoritesIsTruth() && (await getFavorites().legacy.backfilled(user.id)))) {
			return this.processFavoriteItem({user, channelId, itemId: createFavoriteItemID(favoriteMemeId), viaFavorites});
		}
		const memeId = createMemeID(favoriteMemeId);
		const favoriteMeme = await this.deps.favoriteMemeRepository.findById(user.id, memeId);
		if (!favoriteMeme) {
			throw InputValidationError.fromCode('favorite_meme_id', ValidationErrorCodes.FAVORITE_MEME_NOT_FOUND);
		}
		const memeAttachmentId = createAttachmentID(await this.deps.snowflakeService.generate());
		const sourceKey = favoriteMeme.storageKey;
		const destKey = makeAttachmentCdnKey(channelId, memeAttachmentId, favoriteMeme.filename);
		try {
			await this.deps.storageService.copyObject({
				sourceBucket: Config.s3.buckets.cdn,
				sourceKey,
				destinationBucket: Config.s3.buckets.cdn,
				destinationKey: destKey,
				newContentType: favoriteMeme.contentType,
			});
		} catch (error) {
			if (isStorageObjectMissing(error)) {
				throw InputValidationError.fromCode('favorite_meme_id', ValidationErrorCodes.FAVORITE_MEME_NOT_FOUND);
			}
			throw error;
		}
		const needsAnimationProbe =
			!favoriteMeme.isGifv &&
			favoriteMeme.contentType !== 'image/gif' &&
			favoriteMeme.contentType !== 'image/apng' &&
			ANIMATION_PROBE_CONTENT_TYPES.has(favoriteMeme.contentType);
		const metadata =
			needsAnimationProbe || favoriteMeme.placeholder == null
				? await this.probeFavoriteMemeMetadata(favoriteMeme)
				: null;
		const placeholder = favoriteMeme.placeholder ?? metadata?.placeholder ?? null;
		if (placeholder != null && favoriteMeme.placeholder == null) {
			await this.repairFavoriteMemePlaceholder(favoriteMeme, placeholder);
		}
		let flags = 0;
		if (this.isFavoriteMemeAnimated(favoriteMeme, metadata)) {
			flags |= MessageAttachmentFlags.IS_ANIMATED;
		}
		if (favoriteMeme.nsfw === true) {
			flags |= MessageAttachmentFlags.CONTAINS_EXPLICIT_MEDIA;
		}
		return {
			attachment_id: memeAttachmentId,
			filename: favoriteMeme.filename,
			size: favoriteMeme.size,
			title: null,
			description: favoriteMeme.altText,
			width: favoriteMeme.width,
			height: favoriteMeme.height,
			content_type: favoriteMeme.contentType,
			content_hash: favoriteMeme.contentHash,
			placeholder,
			flags,
			duration: favoriteMeme.duration,
			nsfw: favoriteMeme.nsfw === true ? true : null,
			waveform: null,
		};
	}

	private async processFavoriteItem({
		user,
		channelId,
		itemId,
		viaFavorites,
	}: {
		user: User;
		channelId: ChannelID;
		itemId: FavoriteItemID;
		viaFavorites: boolean;
	}): Promise<MessageAttachment> {
		const field = viaFavorites ? 'favorite_item_id' : 'favorite_meme_id';
		const unavailable = () =>
			viaFavorites
				? new FavoriteItemUnavailableError()
				: InputValidationError.fromCode(field, ValidationErrorCodes.FAVORITE_MEME_NOT_FOUND);
		const favorites = getFavorites().service;
		const item = await favorites.repository.getItem(user.id, itemId);
		if (!item) throw InputValidationError.fromCode(field, ValidationErrorCodes.FAVORITE_MEME_NOT_FOUND);
		if (item.kind === 'link') throw unavailable();
		const attachmentId = createAttachmentID(await this.deps.snowflakeService.generate());
		const filename = item.stored_filename ?? item.filename ?? favoritesFallbackFilename(item);
		const destKey = makeAttachmentCdnKey(channelId, attachmentId, filename);
		const sourceKey = storedFileKey(item) ?? (await favorites.readableSourceKey(item));
		if (sourceKey === null && sourceStorageKey(item) !== null) throw unavailable();
		try {
			if (sourceKey) {
				await this.deps.storageService.copyObject({
					sourceBucket: Config.s3.buckets.cdn,
					sourceKey,
					destinationBucket: Config.s3.buckets.cdn,
					destinationKey: destKey,
					newContentType: item.content_type ?? undefined,
				});
			} else {
				await this.streamFavoritesSource(
					item,
					destKey,
					resolveAttachmentMaxFileSize(getLimitConfigService().getConfigSnapshot(), {user}),
				);
			}
		} catch (error) {
			if (isStorageObjectMissing(error) || error instanceof FavoriteSourceGoneError) {
				await favorites.markUnavailable(item);
				throw unavailable();
			}
			throw error;
		}
		const metadata = await this.deps.mediaService
			.getMetadata({type: 's3', bucket: Config.s3.buckets.cdn, key: destKey, nsfw: 'allow'})
			.catch(() => null);
		const sentHash = metadata?.content_hash ?? item.content_hash;
		if (sentHash && fileShaCache.isBanned(sentHash)) {
			await this.deps.storageService.deleteObject(Config.s3.buckets.cdn, destKey).catch(() => undefined);
			throw unavailable();
		}
		const contentType = metadata?.content_type ?? item.content_type ?? 'application/octet-stream';
		let flags = 0;
		if (item.is_gifv || metadata?.animated === true || contentType === 'image/gif') {
			flags |= MessageAttachmentFlags.IS_ANIMATED;
		}
		if (item.nsfw === true || metadata?.nsfw === true) flags |= MessageAttachmentFlags.CONTAINS_EXPLICIT_MEDIA;
		void favorites.recordUse(user.id, item);
		return {
			attachment_id: attachmentId,
			filename,
			size: metadata ? BigInt(metadata.size) : (item.stored_size ?? item.size ?? 0n),
			title: null,
			description: item.alt_text,
			width: metadata?.width ?? item.width,
			height: metadata?.height ?? item.height,
			content_type: contentType,
			content_hash: metadata?.content_hash ?? item.content_hash,
			placeholder: item.placeholder ?? metadata?.placeholder ?? null,
			flags,
			duration: item.duration,
			nsfw: flags & MessageAttachmentFlags.CONTAINS_EXPLICIT_MEDIA ? true : null,
			waveform: null,
		};
	}

	private async streamFavoritesSource(item: FavoriteItemRow, destKey: string, maxBytes: number): Promise<void> {
		const url = item.source_url;
		if (!url) throw new FavoriteSourceGoneError();
		const response = await fetch(this.deps.mediaService.getExternalMediaProxyURL(url), {
			signal: AbortSignal.timeout(60_000),
		});
		if (response.status === 404 || response.status === 410 || !response.body) throw new FavoriteSourceGoneError();
		if (!response.ok) throw new Error(`Media proxy returned ${response.status}`);
		const declared = Number(response.headers.get('content-length') ?? '0');
		if (declared > maxBytes) throw new FileSizeTooLargeError(maxBytes);
		await uploadCapped(this.deps.storageService, {
			bucket: Config.s3.buckets.cdn,
			key: destKey,
			body: Readable.fromWeb(response.body as WebReadableStream<Uint8Array>),
			contentType: response.headers.get('content-type') ?? item.content_type ?? undefined,
			maxBytes,
		});
	}

	private async probeFavoriteMemeMetadata(favoriteMeme: FavoriteMeme) {
		try {
			return await this.deps.mediaService.getMetadata({
				type: 's3',
				bucket: Config.s3.buckets.cdn,
				key: favoriteMeme.storageKey,
				nsfw: 'allow',
			});
		} catch {
			return null;
		}
	}

	private async repairFavoriteMemePlaceholder(favoriteMeme: FavoriteMeme, placeholder: string): Promise<void> {
		try {
			await this.deps.favoriteMemeRepository.updatePlaceholder(favoriteMeme.userId, favoriteMeme.id, placeholder);
		} catch (error) {
			Logger.warn({error, memeId: favoriteMeme.id.toString()}, 'Failed to backfill favorite meme placeholder');
		}
	}

	private isFavoriteMemeAnimated(favoriteMeme: FavoriteMeme, metadata: {animated?: boolean | null} | null): boolean {
		if (favoriteMeme.isGifv) return true;
		if (favoriteMeme.contentType === 'image/gif' || favoriteMeme.contentType === 'image/apng') return true;
		if (!ANIMATION_PROBE_CONTENT_TYPES.has(favoriteMeme.contentType)) return false;
		return metadata?.animated === true;
	}
}
