// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type ChannelID,
	createFavoriteItemID,
	type FavoriteItemID,
	type MemeID,
	type MessageID,
	type UserID,
} from '@app/api/BrandedTypes';
import {Db} from '@app/api/database/CassandraTypes';
import type {FavoriteItemRow} from '@app/api/database/types/FavoritesTypes';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import {mapFavoriteMemeToResponse} from '@app/api/favorite_meme/FavoriteMemeModel';
import type {FavoriteMemeRepository} from '@app/api/favorite_meme/FavoriteMemeRepository';
import {
	FavoritesSurface,
	hasStoredFile,
	hasSurface,
	isGifvItem,
	mapFavoriteItemToFavoriteMeme,
	parseMediaFormats,
} from '@app/api/favorites/FavoriteItem';
import {memeToFavoritesRow} from '@app/api/favorites/FavoritesBackfill';
import {
	favoritesActiveForUser,
	favoritesWritesThroughToLegacy,
	getFavoritesConfig,
} from '@app/api/favorites/FavoritesConfig';
import {favoriteCopyGraceFloor} from '@app/api/favorites/FavoritesCopyDecay';
import type {FavoriteResult, FavoriteSource, FavoritesService} from '@app/api/favorites/FavoritesService';
import {isBackfilled} from '@app/api/favorites/FavoritesStateStore';
import {Logger} from '@app/api/Logger';
import type {FavoriteMeme} from '@app/api/models/FavoriteMeme';
import type {User} from '@app/api/models/User';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {UnknownFavoriteMemeError} from '@fluxer/errors/src/domains/core/UnknownFavoriteMemeError';
import type {GifMediaFormat} from '@fluxer/schema/src/domains/gif/GifSchemas';
import type {FavoriteMemeResponse} from '@fluxer/schema/src/domains/meme/MemeSchemas';

function isLegacyMeme(row: FavoriteItemRow): boolean {
	return row.kind !== 'link' && hasSurface(row, FavoritesSurface.MEMES);
}

function legacyMessageSource(
	channelId: ChannelID,
	messageId: MessageID,
	data: {attachment_id?: bigint | null; embed_index?: number | null},
): FavoriteSource {
	if (data.embed_index != null) {
		return {type: 'embed', channel_id: channelId, message_id: messageId, embed_index: data.embed_index};
	}
	if (data.attachment_id != null) {
		return {type: 'attachment', channel_id: channelId, message_id: messageId, attachment_id: data.attachment_id};
	}
	return {type: 'message', channel_id: channelId, message_id: messageId};
}

export class FavoritesLegacyBridge {
	constructor(
		private readonly service: () => FavoritesService,
		private readonly favoriteMemeRepository: FavoriteMemeRepository,
	) {}

	async backfilled(userId: UserID): Promise<boolean> {
		return isBackfilled(await this.service().readyState(userId));
	}

	async memesView(userId: UserID): Promise<Array<FavoriteItemRow>> {
		const limit = getFavoritesConfig().legacy_view_limit;
		if (!(await this.backfilled(userId))) {
			return (await this.favoriteMemeRepository.findByUserId(userId)).slice(0, limit).map(memeToFavoritesRow);
		}
		const rows: Array<FavoriteItemRow> = [];
		for await (const page of this.service().repository.walkItems(userId)) {
			for (const row of page) {
				if (!isLegacyMeme(row)) continue;
				rows.push(row);
				if (rows.length >= limit) return rows;
			}
		}
		return rows;
	}

	async list(userId: UserID): Promise<Array<FavoriteMemeResponse>> {
		return (await this.memesView(userId)).map(mapFavoriteItemToFavoriteMeme);
	}

	async get(userId: UserID, memeId: MemeID): Promise<FavoriteMemeResponse> {
		if (!(await this.backfilled(userId))) {
			const meme = await this.favoriteMemeRepository.findById(userId, memeId);
			if (!meme) throw new UnknownFavoriteMemeError();
			return mapFavoriteMemeToResponse(meme);
		}
		const row = await this.service().repository.getItem(userId, createFavoriteItemID(BigInt(memeId)));
		if (!row || !isLegacyMeme(row)) throw new UnknownFavoriteMemeError();
		return mapFavoriteItemToFavoriteMeme(row);
	}

	async createFromUrl(
		user: User,
		data: {
			url: string;
			name?: string | null;
			alt_text?: string | null;
			tags?: Array<string> | null;
			gif_slug?: string | null;
			gif_provider?: string | null;
			media?: Record<string, GifMediaFormat> | null;
		},
	): Promise<FavoriteMemeResponse> {
		const result = await this.service().favorite(user, {
			source:
				data.gif_slug && data.gif_provider
					? {type: 'provider', provider: data.gif_provider, slug: data.gif_slug, url: data.url}
					: {type: 'url', url: data.url},
			name: data.name,
			altText: data.alt_text,
			tags: data.tags,
			preview: data.media ? {media: data.media} : null,
			surfaces: FavoritesSurface.MEMES,
			resolveNow: true,
			requireReady: true,
		});
		return this.finishCreate(user, result);
	}

	async createFromMessage(
		user: User,
		viewer: ThreadViewer,
		channelId: ChannelID,
		messageId: MessageID,
		data: {
			attachment_id?: bigint | null;
			embed_index?: number | null;
			name: string;
			alt_text?: string | null;
			tags?: Array<string> | null;
		},
	): Promise<FavoriteMemeResponse> {
		const source = legacyMessageSource(channelId, messageId, data);
		const result = await this.service().favorite(user, {
			source,
			name: data.name,
			altText: data.alt_text,
			tags: data.tags,
			surfaces: FavoritesSurface.MEMES,
			viewer,
			resolveNow: true,
			requireReady: true,
		});
		return this.finishCreate(user, result);
	}

	private async finishCreate(user: User, result: FavoriteResult): Promise<FavoriteMemeResponse> {
		if (!result.created && result.addedSurfaces === 0) {
			throw InputValidationError.fromCode('media', ValidationErrorCodes.MEDIA_ALREADY_IN_FAVORITE_MEMES);
		}
		return mapFavoriteItemToFavoriteMeme(await this.keepLegacyCopy(user, result));
	}

	private async keepLegacyCopy(user: User, result: FavoriteResult): Promise<FavoriteItemRow> {
		if (await favoritesActiveForUser(user.id)) return result.row;
		try {
			return await this.service().keepCopy(user, result.row);
		} catch (error) {
			if (!result.created) {
				Logger.warn({error, itemId: result.row.item_id.toString()}, 'Failed to keep a copy of a saved media item');
				return result.row;
			}
			await this.service().unfavorite(user.id, result.row.item_id);
			throw error;
		}
	}

	async update(
		user: User,
		memeId: MemeID,
		data: {name?: string | null; alt_text?: string | null; tags?: Array<string> | null},
	): Promise<FavoriteMemeResponse> {
		const itemId = createFavoriteItemID(BigInt(memeId));
		const row = await this.service().repository.getItem(user.id, itemId);
		if (!row || !hasSurface(row, FavoritesSurface.MEMES)) throw new UnknownFavoriteMemeError();
		const next = await this.service().update(user, itemId, {
			name: data.name,
			altText: data.alt_text,
			tags: data.tags,
		});
		return mapFavoriteItemToFavoriteMeme(next);
	}

	async delete(userId: UserID, memeId: MemeID): Promise<void> {
		await this.service().unfavorite(userId, createFavoriteItemID(BigInt(memeId)), {surface: FavoritesSurface.MEMES});
	}

	async writeThrough(row: FavoriteItemRow, change: 'upsert' | 'delete'): Promise<void> {
		if (!favoritesWritesThroughToLegacy()) return;
		const memeId = BigInt(row.item_id) as unknown as MemeID;
		if (change === 'delete' || !hasStoredFile(row) || !hasSurface(row, FavoritesSurface.MEMES)) {
			await this.favoriteMemeRepository.delete(row.user_id, memeId);
			return;
		}
		await this.favoriteMemeRepository.update(row.user_id, memeId, {
			user_id: row.user_id,
			meme_id: memeId,
			name: row.name,
			alt_text: row.alt_text,
			tags: row.tags ?? [],
			attachment_id: row.stored_attachment_id!,
			filename: row.stored_filename ?? row.filename ?? 'media',
			content_type: row.content_type ?? 'application/octet-stream',
			content_hash: row.content_hash,
			size: row.stored_size ?? row.size ?? 0n,
			width: row.width,
			height: row.height,
			duration: row.duration,
			is_gifv: isGifvItem(row),
			gif_slug: row.provider_slug,
			gif_provider: row.provider,
			media_formats: parseMediaFormats(row.media_formats),
			placeholder: row.placeholder,
			nsfw: row.nsfw,
		});
	}

	async mirrorCreated(meme: FavoriteMeme): Promise<void> {
		const service = this.service();
		const state = await service.stateStore.read(meme.userId);
		if (!isBackfilled(state)) return;
		const row = memeToFavoritesRow(meme);
		const existing = await service.repository.findByKeys(meme.userId, [...row.dedupe_keys!]);
		if (existing) {
			if (!hasSurface(existing, FavoritesSurface.MEMES)) {
				await service.repository.patchItem(meme.userId, existing.item_id, {
					surfaces: Db.set(existing.surfaces | FavoritesSurface.MEMES),
				});
			}
			return;
		}
		await service.repository.writeItem(row, [...row.dedupe_keys!]);
		await service.repository.writeMany(
			service.repository.storedFileWrites({
				user_id: meme.userId,
				item_id: row.item_id,
				attachment_id: meme.attachmentId,
				filename: meme.filename,
			}),
		);
		await service.trackCopies([row], favoriteCopyGraceFloor());
		await service.stateStore.touchCollection(meme.userId, {itemDelta: 1});
		service.index(row);
	}

	async mirrorUpdated(meme: FavoriteMeme): Promise<void> {
		const service = this.service();
		const itemId = createFavoriteItemID(BigInt(meme.id));
		const row = await service.repository.getItem(meme.userId, itemId);
		if (!row) return;
		await service.repository.patchItem(meme.userId, itemId, {
			name: Db.set(meme.name),
			alt_text: Db.set(meme.altText),
			tags: Db.set(meme.tags),
		});
		await service.stateStore.touchCollection(meme.userId);
		service.index({...row, name: meme.name, alt_text: meme.altText, tags: meme.tags});
	}

	async mirrorDeleted(userId: UserID, memeId: MemeID): Promise<void> {
		const service = this.service();
		const itemId: FavoriteItemID = createFavoriteItemID(BigInt(memeId));
		const row = await service.repository.getItem(userId, itemId);
		if (!row) return;
		if (hasSurface(row, FavoritesSurface.GIFS)) {
			if (row.stored_attachment_id !== null)
				await service.repository.deleteStoredFile(userId, row.stored_attachment_id);
			await service.repository.patchItem(userId, itemId, {
				surfaces: Db.set(row.surfaces & ~FavoritesSurface.MEMES),
				stored_attachment_id: Db.clear(),
				stored_filename: Db.clear(),
				stored_size: Db.clear(),
			});
			await service.stateStore.touchCollection(userId);
			return;
		}
		await service.repository.deleteItem(row);
		await service.stateStore.touchCollection(userId, {itemDelta: -1});
	}
}
