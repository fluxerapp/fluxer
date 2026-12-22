// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, MemeID, MessageID, UserID} from '@app/api/BrandedTypes';
import type {ThreadViewer} from '@app/api/experiment/ChannelThreadsGate';
import {mapFavoriteMemeToResponse} from '@app/api/favorite_meme/FavoriteMemeModel';
import type {FavoriteMemeService} from '@app/api/favorite_meme/FavoriteMemeService';
import type {FavoritesModule} from '@app/api/favorites/FavoritesModule';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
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

	private mirror(run: (module: FavoritesModule) => Promise<void>): void {
		void run(this.favorites()).catch((error) =>
			Logger.warn({error}, 'Failed to copy a Saved Media change into Favorites'),
		);
	}

	async listFavoriteMemes(params: FavoriteMemeListParams): Promise<FavoriteMemeListResponse> {
		return this.favorites().legacy.list(params.userId);
	}

	async createFromUrl(params: FavoriteMemeCreateFromUrlParams): Promise<FavoriteMemeResponse> {
		return this.favorites().legacy.createFromUrl(params.user, params.data);
	}

	async createFromMessage(params: FavoriteMemeCreateFromMessageParams): Promise<FavoriteMemeResponse> {
		const {user, viewer, channelId, messageId, data} = params;
		return this.favorites().legacy.createFromMessage(user, viewer, channelId, messageId, data);
	}

	async getFavoriteMeme(params: FavoriteMemeGetParams): Promise<FavoriteMemeResponse> {
		return this.favorites().legacy.get(params.userId, params.memeId);
	}

	async updateFavoriteMeme(params: FavoriteMemeUpdateParams): Promise<FavoriteMemeResponse> {
		const {user, memeId, data} = params;
		if (await this.favorites().legacy.backfilled(user.id)) return this.favorites().legacy.update(user, memeId, data);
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
		if (await this.favorites().legacy.backfilled(params.userId)) {
			return this.favorites().legacy.delete(params.userId, params.memeId);
		}
		await this.favoriteMemeService.delete(params.userId, params.memeId);
		this.mirror((module) => module.legacy.mirrorDeleted(params.userId, params.memeId));
	}
}
