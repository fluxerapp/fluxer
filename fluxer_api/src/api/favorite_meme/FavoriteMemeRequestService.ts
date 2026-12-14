// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, MemeID, MessageID, UserID} from '@app/api/BrandedTypes';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import {mapFavoriteMemeToResponse} from '@app/api/favorite_meme/FavoriteMemeModel';
import type {FavoriteMemeService} from '@app/api/favorite_meme/FavoriteMemeService';
import {favoritesIsTruth, favoritesIsWritten} from '@app/api/favorites/FavoritesConfig';
import type {FavoritesModule} from '@app/api/favorites/FavoritesModule';
import {Logger} from '@app/api/Logger';
import type {FavoriteMeme} from '@app/api/models/FavoriteMeme';
import type {User} from '@app/api/models/User';
import {UnknownFavoriteMemeError} from '@fluxer/errors/src/domains/core/UnknownFavoriteMemeError';
import type {
	CreateFavoriteMemeBodySchema,
	CreateFavoriteMemeFromUrlBodySchema,
	FavoriteMemeListResponse,
	FavoriteMemeResponse,
	UpdateFavoriteMemeBodySchema,
} from '@fluxer/schema/src/domains/meme/MemeSchemas';

interface FavoriteMemeListParams {
	userId: UserID;
}

interface FavoriteMemeCreateFromUrlParams {
	user: User;
	data: CreateFavoriteMemeFromUrlBodySchema;
}

interface FavoriteMemeCreateFromMessageParams {
	viewer: ThreadViewer;
	user: User;
	channelId: ChannelID;
	messageId: MessageID;
	data: CreateFavoriteMemeBodySchema;
}

interface FavoriteMemeGetParams {
	userId: UserID;
	memeId: MemeID;
}

interface FavoriteMemeUpdateParams {
	user: User;
	memeId: MemeID;
	data: UpdateFavoriteMemeBodySchema;
}

interface FavoriteMemeDeleteParams {
	userId: UserID;
	memeId: MemeID;
}

export class FavoriteMemeRequestService {
	constructor(
		private readonly favoriteMemeService: FavoriteMemeService,
		private readonly favorites: () => FavoritesModule,
	) {}

	private async favoritesHold(userId: UserID): Promise<boolean> {
		return favoritesIsTruth() && (await this.favorites().legacy.backfilled(userId));
	}

	private mirror(run: (module: FavoritesModule) => Promise<void>): void {
		if (!favoritesIsWritten()) return;
		void run(this.favorites()).catch((error) =>
			Logger.warn({error}, 'Failed to copy a Saved Media change into Favorites'),
		);
	}

	private mirrorCreated(meme: FavoriteMeme): void {
		this.mirror((module) => module.legacy.mirrorCreated(meme));
	}

	async listFavoriteMemes(params: FavoriteMemeListParams): Promise<FavoriteMemeListResponse> {
		if (favoritesIsTruth()) return this.favorites().legacy.list(params.userId);
		const memes = await this.favoriteMemeService.listFavoriteMemes(params.userId);
		return memes.map((meme) => mapFavoriteMemeToResponse(meme));
	}

	async createFromUrl(params: FavoriteMemeCreateFromUrlParams): Promise<FavoriteMemeResponse> {
		const {user, data} = params;
		if (favoritesIsTruth()) return this.favorites().legacy.createFromUrl(user, data);
		const meme = await this.favoriteMemeService.createFromUrl({
			user,
			url: data.url,
			name: data.name,
			altText: data.alt_text ?? undefined,
			tags: data.tags ?? undefined,
			gifSlug: data.gif_slug ?? undefined,
			gifProvider: data.gif_provider ?? undefined,
			media: data.media ?? undefined,
		});
		this.mirrorCreated(meme);
		return mapFavoriteMemeToResponse(meme);
	}

	async createFromMessage(params: FavoriteMemeCreateFromMessageParams): Promise<FavoriteMemeResponse> {
		const {user, viewer, channelId, messageId, data} = params;
		if (favoritesIsTruth()) {
			return this.favorites().legacy.createFromMessage(user, viewer, channelId, messageId, data);
		}
		const meme = await this.favoriteMemeService.createFromMessage({
			user,
			viewer,
			channelId,
			messageId,
			attachmentId: data.attachment_id?.toString(),
			embedIndex: data.embed_index ?? undefined,
			name: data.name,
			altText: data.alt_text ?? undefined,
			tags: data.tags ?? undefined,
		});
		this.mirrorCreated(meme);
		return mapFavoriteMemeToResponse(meme);
	}

	async getFavoriteMeme(params: FavoriteMemeGetParams): Promise<FavoriteMemeResponse> {
		if (favoritesIsTruth()) return this.favorites().legacy.get(params.userId, params.memeId);
		const meme = await this.favoriteMemeService.getFavoriteMeme(params.userId, params.memeId);
		if (!meme) {
			throw new UnknownFavoriteMemeError();
		}
		return mapFavoriteMemeToResponse(meme);
	}

	async updateFavoriteMeme(params: FavoriteMemeUpdateParams): Promise<FavoriteMemeResponse> {
		const {user, memeId, data} = params;
		if (await this.favoritesHold(user.id)) return this.favorites().legacy.update(user, memeId, data);
		const meme = await this.favoriteMemeService.update({
			user,
			memeId,
			name: data.name ?? undefined,
			altText: data.alt_text === undefined ? undefined : data.alt_text,
			tags: data.tags ?? undefined,
		});
		this.mirror((module) => module.legacy.mirrorUpdated(meme));
		return mapFavoriteMemeToResponse(meme);
	}

	async deleteFavoriteMeme(params: FavoriteMemeDeleteParams): Promise<void> {
		if (await this.favoritesHold(params.userId)) return this.favorites().legacy.delete(params.userId, params.memeId);
		await this.favoriteMemeService.delete(params.userId, params.memeId);
		this.mirror((module) => module.legacy.mirrorDeleted(params.userId, params.memeId));
	}
}
