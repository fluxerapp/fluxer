// SPDX-License-Identifier: AGPL-3.0-or-later

import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {StageChannelsUnavailableError} from '@fluxer/errors/src/domains/stage/StageChannelsUnavailableError';
import {
	DEFAULT_STAGE_CHANNELS_CONFIG,
	type StageChannelsConfig,
} from '@fluxer/schema/src/domains/admin/StageChannelsSchemas';

let cachedConfig: StageChannelsConfig = DEFAULT_STAGE_CHANNELS_CONFIG;

export function setCachedStageChannelsConfig(config: StageChannelsConfig | null): void {
	cachedConfig = config ?? DEFAULT_STAGE_CHANNELS_CONFIG;
}

export function getCachedStageChannelsConfig(): StageChannelsConfig {
	return cachedConfig;
}

export function guildHasStageChannels(features: Iterable<string> | null | undefined): boolean {
	if (!cachedConfig.enabled || features == null) return false;
	const set = features instanceof Set ? features : new Set(features);
	if (set.has(GuildFeatures.STAGE_CHANNELS_DISABLED)) return false;
	return cachedConfig.everyone || set.has(GuildFeatures.STAGE_CHANNELS);
}

export function assertGuildHasStageChannels(features: Iterable<string> | null | undefined): void {
	if (!guildHasStageChannels(features)) {
		throw new StageChannelsUnavailableError();
	}
}
