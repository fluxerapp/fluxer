// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {getUserRepository} from '@app/api/middleware/ServiceSingletons';
import type {User} from '@app/api/models/User';
import type {ExperimentTargeting} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';

interface TargetableExperimentConfig {
	readonly enabled: boolean;
	readonly included_guild_ids: ReadonlyArray<string>;
}

const NO_GUILDS: ReadonlySet<string> = new Set();

export async function resolveExperimentMemberGuildIds(
	userId: UserID,
	configs: ReadonlyArray<TargetableExperimentConfig>,
): Promise<ReadonlySet<string>> {
	const needsGuilds = configs.some((config) => config.enabled && config.included_guild_ids.length > 0);
	if (!needsGuilds) return NO_GUILDS;
	return new Set((await getUserRepository().getUserGuildIds(userId)).map((guildId) => guildId.toString()));
}

export async function resolveExperimentTargeting(
	user: User,
	countryCode: string | null,
	configs: ReadonlyArray<TargetableExperimentConfig>,
): Promise<ExperimentTargeting> {
	const memberGuildIds = await resolveExperimentMemberGuildIds(user.id, configs);
	return {memberGuildIds, premium: !user.isBot && user.isPremium(), countryCode};
}
