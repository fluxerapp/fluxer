// SPDX-License-Identifier: AGPL-3.0-or-later

import {EXPERIMENT_BUCKET_RESOLUTION, experimentBucket} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {z} from 'zod';

const TOKEN_SEND_WARNING_MAX_TARGETED_IDS = 1000;
const DEFAULT_TOKEN_SEND_WARNING_USER_SALT = 'token-send-warning-user-v1';

const TokenSendWarningUserIdsSchema = z.array(z.string().regex(/^\d{1,20}$/u)).max(TOKEN_SEND_WARNING_MAX_TARGETED_IDS);

const tokenSendWarningConfigFields = {
	enabled: z
		.boolean()
		.describe('Whether people picked by the rollout get a warning before sending a message with a sign-in token'),
	user_basis_points: z
		.number()
		.int()
		.min(0)
		.max(EXPERIMENT_BUCKET_RESOLUTION)
		.describe('Share of people who get the token warning, in basis points where 10000 is everyone'),
	user_salt: z
		.string()
		.trim()
		.min(1)
		.max(64)
		.regex(/^[\x20-\x7e]+$/u)
		.describe('Text mixed into the rollout pick, where a new value picks a different set of people'),
	included_user_ids: TokenSendWarningUserIdsSchema.describe('People who always get the token warning'),
	excluded_user_ids: TokenSendWarningUserIdsSchema.describe(
		'People who never get the token warning, checked before the included list',
	),
};

export const TokenSendWarningConfigSchema = z.object({
	enabled: tokenSendWarningConfigFields.enabled.default(false),
	user_basis_points: tokenSendWarningConfigFields.user_basis_points.default(0),
	user_salt: tokenSendWarningConfigFields.user_salt.default(DEFAULT_TOKEN_SEND_WARNING_USER_SALT),
	included_user_ids: tokenSendWarningConfigFields.included_user_ids.default([]),
	excluded_user_ids: tokenSendWarningConfigFields.excluded_user_ids.default([]),
});

export type TokenSendWarningConfig = z.infer<typeof TokenSendWarningConfigSchema>;

export const TokenSendWarningConfigResponse = TokenSendWarningConfigSchema;

export const TokenSendWarningConfigUpdateRequest = z.object(tokenSendWarningConfigFields).partial();

export type TokenSendWarningConfigUpdateRequest = z.infer<typeof TokenSendWarningConfigUpdateRequest>;

export const TokenSendWarningAssignmentResponse = z.object({
	enabled: z.boolean().describe('Whether this person gets a warning before sending a message with a sign-in token'),
});

export type TokenSendWarningAssignmentResponse = z.infer<typeof TokenSendWarningAssignmentResponse>;

export function tokenSendWarningUserActive(config: TokenSendWarningConfig, userId: string): boolean {
	if (!config.enabled) return false;
	if (config.excluded_user_ids.includes(userId)) return false;
	if (config.included_user_ids.includes(userId)) return true;
	return config.user_basis_points > 0 && experimentBucket(userId, config.user_salt) < config.user_basis_points;
}
