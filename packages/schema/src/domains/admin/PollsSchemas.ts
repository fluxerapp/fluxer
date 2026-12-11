// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	EXPERIMENT_BUCKET_RESOLUTION,
	type ExperimentTargeting,
	experimentAudienceIncludes,
	experimentBucket,
} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {z} from 'zod';

const POLLS_MAX_TARGETED_IDS = 1000;
const DEFAULT_POLLS_USER_SALT = 'polls-v1';

const PollsUserIdsSchema = z.array(z.string().regex(/^\d{1,20}$/u)).max(POLLS_MAX_TARGETED_IDS);

const pollsConfigFields = {
	enabled: z
		.boolean()
		.describe('Whether polls can be created at all. While false, nobody can create polls, even in POLLS guilds'),
	user_basis_points: z
		.number()
		.int()
		.min(0)
		.max(EXPERIMENT_BUCKET_RESOLUTION)
		.describe('Share of people who can use polls, in basis points where 10000 is everyone'),
	user_salt: z
		.string()
		.trim()
		.min(1)
		.max(64)
		.regex(/^[\x20-\x7e]+$/u)
		.describe('Text mixed into the rollout pick, where a new value picks a different set of people'),
	included_user_ids: PollsUserIdsSchema.describe('People who can always use polls'),
	included_guild_ids: PollsUserIdsSchema.describe('Communities whose members can always use polls'),
	excluded_user_ids: PollsUserIdsSchema.describe('People who can never use polls, checked before the included lists'),
};

export const PollsConfigSchema = z.object({
	enabled: pollsConfigFields.enabled.default(false),
	user_basis_points: pollsConfigFields.user_basis_points.default(0),
	user_salt: pollsConfigFields.user_salt.default(DEFAULT_POLLS_USER_SALT),
	included_user_ids: pollsConfigFields.included_user_ids.default([]),
	included_guild_ids: pollsConfigFields.included_guild_ids.default([]),
	excluded_user_ids: pollsConfigFields.excluded_user_ids.default([]),
});

export type PollsConfig = z.infer<typeof PollsConfigSchema>;

export const PollsConfigResponse = PollsConfigSchema;

export const PollsConfigUpdateRequest = z.object(pollsConfigFields).partial();

export type PollsConfigUpdateRequest = z.infer<typeof PollsConfigUpdateRequest>;

export const PollsAssignmentResponse = z.object({
	enabled: z.boolean().describe('Whether this person can create polls outside guilds with the POLLS feature'),
	experiment_enabled: z
		.boolean()
		.default(false)
		.describe('Whether polls are on for the instance. While false, nobody can create polls, even in POLLS guilds'),
});

export type PollsAssignmentResponse = z.infer<typeof PollsAssignmentResponse>;

export function pollsUserActive(config: PollsConfig, userId: string, targeting: ExperimentTargeting): boolean {
	if (!config.enabled) return false;
	if (config.excluded_user_ids.includes(userId)) return false;
	if (config.included_user_ids.includes(userId)) return true;
	if (experimentAudienceIncludes({...config, include_premium_users: false}, targeting)) return true;
	return config.user_basis_points > 0 && experimentBucket(userId, config.user_salt) < config.user_basis_points;
}
