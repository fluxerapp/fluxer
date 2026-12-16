// SPDX-License-Identifier: AGPL-3.0-or-later

import {type GuildFeature, GuildFeatures} from '@fluxer/constants/src/GuildConstants';

export function mapGuildFeatures(features: ReadonlySet<string>): Array<GuildFeature> {
	return Array.from(features) as Array<GuildFeature>;
}

export function mapClientGuildFeatures(features: ReadonlySet<string>): Array<GuildFeature> {
	const mapped = mapGuildFeatures(features);
	if (!features.has(GuildFeatures.STAGE_CHANNELS) && !features.has(GuildFeatures.STAGE_CHANNELS_DISABLED)) {
		mapped.push(GuildFeatures.STAGE_CHANNELS);
	}
	return mapped;
}
