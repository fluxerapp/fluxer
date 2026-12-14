// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	EXPERIMENT_BUCKET_RESOLUTION,
	type ExperimentTargeting,
	experimentAudienceIncludes,
	experimentBucket,
} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {z} from 'zod';

const SELF_ASSIGNABLE_ROLES_MAX_TARGETED_IDS = 1000;
const DEFAULT_SELF_ASSIGNABLE_ROLES_USER_SALT = 'self-assignable-roles-v1';

const SelfAssignableRolesUserIdsSchema = z
	.array(z.string().regex(/^\d{1,20}$/u))
	.max(SELF_ASSIGNABLE_ROLES_MAX_TARGETED_IDS);

const selfAssignableRolesConfigFields = {
	enabled: z
		.boolean()
		.describe(
			'Whether self-assignable roles can be set up at all. While false, nobody can set them up, even in SELF_ASSIGNABLE_ROLES guilds',
		),
	user_basis_points: z
		.number()
		.int()
		.min(0)
		.max(EXPERIMENT_BUCKET_RESOLUTION)
		.describe('Share of people who can set up self-assignable roles, in basis points where 10000 is everyone'),
	user_salt: z
		.string()
		.trim()
		.min(1)
		.max(64)
		.regex(/^[\x20-\x7e]+$/u)
		.describe('Text mixed into the rollout pick, where a new value picks a different set of people'),
	included_user_ids: SelfAssignableRolesUserIdsSchema.describe('People who can always set up self-assignable roles'),
	included_guild_ids: SelfAssignableRolesUserIdsSchema.describe(
		'Guilds whose members can always set up self-assignable roles',
	),
	excluded_user_ids: SelfAssignableRolesUserIdsSchema.describe(
		'People who can never set up self-assignable roles, checked before the included list',
	),
};

export const SelfAssignableRolesConfigSchema = z.object({
	enabled: selfAssignableRolesConfigFields.enabled.default(false),
	user_basis_points: selfAssignableRolesConfigFields.user_basis_points.default(0),
	user_salt: selfAssignableRolesConfigFields.user_salt.default(DEFAULT_SELF_ASSIGNABLE_ROLES_USER_SALT),
	included_user_ids: selfAssignableRolesConfigFields.included_user_ids.default([]),
	included_guild_ids: selfAssignableRolesConfigFields.included_guild_ids.default([]),
	excluded_user_ids: selfAssignableRolesConfigFields.excluded_user_ids.default([]),
});

export type SelfAssignableRolesConfig = z.infer<typeof SelfAssignableRolesConfigSchema>;

export const SelfAssignableRolesConfigResponse = SelfAssignableRolesConfigSchema;

export const SelfAssignableRolesConfigUpdateRequest = z.object(selfAssignableRolesConfigFields).partial();

export type SelfAssignableRolesConfigUpdateRequest = z.infer<typeof SelfAssignableRolesConfigUpdateRequest>;

export const SelfAssignableRolesAssignmentResponse = z.object({
	enabled: z
		.boolean()
		.describe(
			'Whether this person can set up self-assignable roles outside guilds with the SELF_ASSIGNABLE_ROLES feature',
		),
	experiment_enabled: z
		.boolean()
		.default(false)
		.describe(
			'Whether self-assignable roles are on for the instance. While false, nobody can set them up, even in SELF_ASSIGNABLE_ROLES guilds',
		),
});

export type SelfAssignableRolesAssignmentResponse = z.infer<typeof SelfAssignableRolesAssignmentResponse>;

export function selfAssignableRolesAccountActive(
	config: SelfAssignableRolesConfig,
	account: {readonly id: string; readonly isBot: boolean},
	targeting: ExperimentTargeting,
): boolean {
	if (!config.enabled || config.excluded_user_ids.includes(account.id)) return false;
	if (config.included_user_ids.includes(account.id)) return true;
	if (experimentAudienceIncludes({...config, include_premium_users: false}, targeting)) return true;
	if (account.isBot) {
		return config.excluded_user_ids.length === 0 && config.user_basis_points >= EXPERIMENT_BUCKET_RESOLUTION;
	}
	return config.user_basis_points > 0 && experimentBucket(account.id, config.user_salt) < config.user_basis_points;
}
