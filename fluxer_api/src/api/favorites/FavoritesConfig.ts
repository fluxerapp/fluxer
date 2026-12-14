// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {resolveExperimentMemberGuildIds} from '@app/api/experiment/ExperimentTargeting';
import {
	DEFAULT_FAVORITES_CONFIG,
	type FavoritesConfig,
	favoritesUserActive,
} from '@fluxer/schema/src/domains/admin/FavoritesConfigSchemas';

let cachedConfig: FavoritesConfig = DEFAULT_FAVORITES_CONFIG;

export function setCachedFavoritesConfig(config: FavoritesConfig | null): void {
	cachedConfig = config ?? DEFAULT_FAVORITES_CONFIG;
}

export function getFavoritesConfig(): FavoritesConfig {
	return cachedConfig;
}

export function favoritesIsTruth(): boolean {
	return cachedConfig.phase === 'primary' || cachedConfig.phase === 'final';
}

export function favoritesShadowsLegacy(): boolean {
	return cachedConfig.phase === 'shadow';
}

export function favoritesWritesThroughToLegacy(): boolean {
	return cachedConfig.phase === 'primary';
}

export function favoritesEverWritten(): boolean {
	return cachedConfig.phase !== 'legacy' || cachedConfig.backfill_epoch > 0;
}

export function favoritesIsWritten(): boolean {
	return cachedConfig.phase !== 'legacy';
}

export async function favoritesActiveForUser(userId: UserID): Promise<boolean> {
	const memberGuildIds = await resolveExperimentMemberGuildIds(userId, [cachedConfig]);
	return favoritesUserActive(cachedConfig, userId.toString(), {memberGuildIds, premium: false, countryCode: null});
}
