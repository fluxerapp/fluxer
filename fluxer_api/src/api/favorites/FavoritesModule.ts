// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {ChannelService} from '@app/api/channel/services/ChannelService';
import {FavoritesBackfillRunner} from '@app/api/favorites/FavoritesBackfill';
import {FavoritesGifSync} from '@app/api/favorites/FavoritesGifSync';
import {FavoritesLegacyBridge} from '@app/api/favorites/FavoritesLegacy';
import {FavoritesRepository} from '@app/api/favorites/FavoritesRepository';
import {FavoritesService} from '@app/api/favorites/FavoritesService';
import {FavoritesStateStore} from '@app/api/favorites/FavoritesStateStore';
import {getGatewayService, getMediaService, getSnowflakeService} from '@app/api/middleware/ServiceRegistry';
import {
	getFavoriteMemeRepository,
	getGifService,
	getLimitConfigService,
	getPurgeQueue,
	getStorageService,
	getUnfurlerService,
	getUserRepository,
} from '@app/api/middleware/ServiceSingletons';
import {mapUserSettingsToResponse} from '@app/api/user/UserMappers';

export interface FavoritesModule {
	service: FavoritesService;
	backfill: FavoritesBackfillRunner;
	gifSync: FavoritesGifSync;
	legacy: FavoritesLegacyBridge;
}

let channelServiceRef: ChannelService | null = null;
let cached: FavoritesModule | null = null;

function channelService(): ChannelService {
	if (channelServiceRef === null) throw new Error('Favorites needs a channel service before favoriting from a message');
	return channelServiceRef;
}

async function findUser(userId: UserID) {
	return getUserRepository().findUnique(userId);
}

function build(): FavoritesModule {
	const repository = new FavoritesRepository();
	const snowflake = getSnowflakeService();
	const state = new FavoritesStateStore(repository, () => snowflake.generate());
	const legacy = new FavoritesLegacyBridge(() => built.service, getFavoriteMemeRepository());
	let backfill: FavoritesBackfillRunner | null = null;
	const service = new FavoritesService({
		repository,
		state,
		snowflake,
		gateway: getGatewayService(),
		storage: getStorageService(),
		purgeQueue: getPurgeQueue(),
		media: getMediaService(),
		unfurler: getUnfurlerService(),
		gifService: getGifService(),
		limitConfigService: getLimitConfigService(),
		get channelService() {
			return channelService();
		},
		findUser,
		ensureReady: (userId) => backfill!.ensureReady(userId),
	});
	const gifSync = new FavoritesGifSync(service, findUser, async (userId) => {
		const settings = await getUserRepository().findSettings(userId);
		if (!settings) return;
		await getGatewayService().dispatchPresence({
			userId,
			event: 'USER_SETTINGS_UPDATE',
			data: mapUserSettingsToResponse({settings}),
		});
	});
	backfill = new FavoritesBackfillRunner({
		service,
		gifSync,
		legacy,
		favoriteMemeRepository: getFavoriteMemeRepository(),
		gifService: getGifService(),
		findUser,
	});
	const built: FavoritesModule = {service, backfill, gifSync, legacy};
	return built;
}

export function getFavorites(channel?: ChannelService): FavoritesModule {
	if (channel && channelServiceRef === null) channelServiceRef = channel;
	cached ??= build();
	return cached;
}

export function resetFavoritesForTesting(): void {
	channelServiceRef = null;
	cached = null;
}
