// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {resolveExperimentMemberGuildIds} from '@app/api/experiment/ExperimentTargeting';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {type PollsConfig, PollsConfigSchema, pollsUserActive} from '@fluxer/schema/src/domains/admin/PollsSchemas';
import {
	EXPERIMENT_BUCKET_RESOLUTION,
	experimentActiveForUserOrGuild,
} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';

type GuildFeatureList = Iterable<string> | null | undefined;

const DEFAULT_CONFIG: PollsConfig = PollsConfigSchema.parse({});

let cachedConfig: PollsConfig = DEFAULT_CONFIG;

export function setCachedPollsConfig(config: PollsConfig | null): void {
	cachedConfig = config ?? DEFAULT_CONFIG;
}

async function userPollsActive(userId: UserID): Promise<boolean> {
	const memberGuildIds = await resolveExperimentMemberGuildIds(userId, [cachedConfig]);
	return pollsUserActive(cachedConfig, userId.toString(), {memberGuildIds, premium: false, countryCode: null});
}

async function accountAssigned(account: {id: UserID; isBot: boolean}): Promise<boolean> {
	if (!account.isBot) return userPollsActive(account.id);
	const id = account.id.toString();
	if (!cachedConfig.enabled || cachedConfig.excluded_user_ids.includes(id)) return false;
	return cachedConfig.included_user_ids.includes(id) || pollsFullyRolledOut();
}

function pollsFullyRolledOut(): boolean {
	return (
		cachedConfig.enabled &&
		cachedConfig.excluded_user_ids.length === 0 &&
		cachedConfig.user_basis_points >= EXPERIMENT_BUCKET_RESOLUTION
	);
}

async function webhookCreatorAssigned(creatorId: UserID | null | undefined): Promise<boolean> {
	return creatorId == null ? pollsFullyRolledOut() : userPollsActive(creatorId);
}

export async function accountPollsActive(
	account: {id: UserID; isBot: boolean},
	guildFeatures: GuildFeatureList,
): Promise<boolean> {
	return experimentActiveForUserOrGuild({
		experimentEnabled: cachedConfig.enabled,
		userAssigned: await accountAssigned(account),
		guildFeatures,
		guildFeature: GuildFeatures.POLLS,
	});
}

export async function webhookPollsActive(
	creatorId: UserID | null | undefined,
	guildFeatures: GuildFeatureList,
): Promise<boolean> {
	return experimentActiveForUserOrGuild({
		experimentEnabled: cachedConfig.enabled,
		userAssigned: await webhookCreatorAssigned(creatorId),
		guildFeatures,
		guildFeature: GuildFeatures.POLLS,
	});
}
