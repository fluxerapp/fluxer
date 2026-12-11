// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	EXPERIMENT_BUCKET_RESOLUTION,
	ExperimentRolloutCountryCodesSchema,
	type ExperimentTargeting,
	experimentAudienceIncludes,
	experimentBucket,
	experimentRolloutCountryIncludes,
} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {z} from 'zod';

const DOMAIN_MIGRATION_ROLLOUT_BASIS_POINTS_MAX = EXPERIMENT_BUCKET_RESOLUTION;
const DOMAIN_MIGRATION_MAX_TARGETED_USERS = 1000;
const DEFAULT_DOMAIN_MIGRATION_SALT = 'domain-migration-v1';

const DOMAIN_MIGRATION_SALT_PATTERN = /^[\x20-\x7e]+$/u;

const DomainMigrationTargetIdSchema = z.string().regex(/^\d{1,20}$/u);
const DomainMigrationTargetedUserIdsSchema = z
	.array(DomainMigrationTargetIdSchema)
	.max(DOMAIN_MIGRATION_MAX_TARGETED_USERS);

const domainMigrationConfigFields = {
	enabled: z
		.boolean()
		.describe(
			'Whether people move from the old web app origins in FLUXER_LEGACY_WEB_ORIGINS to the new ones, which does nothing while that setting is empty',
		),
	config_version: z.number().int().min(0),
	rollout_basis_points: z
		.number()
		.int()
		.min(0)
		.max(DOMAIN_MIGRATION_ROLLOUT_BASIS_POINTS_MAX)
		.describe('Share of signed-in accounts that move to the new domain, in basis points where 10000 is everyone'),
	rollout_country_codes: ExperimentRolloutCountryCodesSchema.describe(
		'Two-letter country codes that limit the rollout share to people in those countries, or empty for every country',
	),
	rollout_salt: z
		.string()
		.trim()
		.min(1)
		.max(64)
		.regex(DOMAIN_MIGRATION_SALT_PATTERN)
		.describe('Text mixed into the rollout pick, where a new value picks a different set of accounts'),
	included_user_ids: DomainMigrationTargetedUserIdsSchema.describe('Accounts that always move to the new domain'),
	included_guild_ids: DomainMigrationTargetedUserIdsSchema.describe(
		'Communities whose members always move to the new domain',
	),
	include_premium_users: z.boolean().describe('Whether accounts with the paid tier always move to the new domain'),
	excluded_user_ids: DomainMigrationTargetedUserIdsSchema.describe(
		'Accounts that never move to the new domain, checked before every other rule',
	),
	anonymous_rollout_basis_points: z
		.number()
		.int()
		.min(0)
		.max(DOMAIN_MIGRATION_ROLLOUT_BASIS_POINTS_MAX)
		.describe('Share of signed-out devices that move to the new domain, in basis points where 10000 is everyone'),
	standalone_forwarding: z
		.boolean()
		.describe('Whether installed web apps forward to the new domain after moving their session'),
};

export const DomainMigrationConfigSchema = z.object({
	enabled: domainMigrationConfigFields.enabled.default(false),
	config_version: domainMigrationConfigFields.config_version.default(0),
	rollout_basis_points: domainMigrationConfigFields.rollout_basis_points.default(0),
	rollout_country_codes: domainMigrationConfigFields.rollout_country_codes.default([]),
	rollout_salt: domainMigrationConfigFields.rollout_salt.default(DEFAULT_DOMAIN_MIGRATION_SALT),
	included_user_ids: domainMigrationConfigFields.included_user_ids.default([]),
	included_guild_ids: domainMigrationConfigFields.included_guild_ids.default([]),
	include_premium_users: domainMigrationConfigFields.include_premium_users.default(false),
	excluded_user_ids: domainMigrationConfigFields.excluded_user_ids.default([]),
	anonymous_rollout_basis_points: domainMigrationConfigFields.anonymous_rollout_basis_points.default(0),
	standalone_forwarding: domainMigrationConfigFields.standalone_forwarding.default(false),
});

export type DomainMigrationConfig = z.infer<typeof DomainMigrationConfigSchema>;

export const DEFAULT_DOMAIN_MIGRATION_CONFIG: DomainMigrationConfig = DomainMigrationConfigSchema.parse({});

export const DomainMigrationConfigUpdateRequest = z
	.object(domainMigrationConfigFields)
	.omit({config_version: true})
	.partial();

export type DomainMigrationConfigUpdateRequest = z.infer<typeof DomainMigrationConfigUpdateRequest>;

export const DomainMigrationConfigResponse = DomainMigrationConfigSchema;

export type DomainMigrationConfigResponse = z.infer<typeof DomainMigrationConfigResponse>;

export const DomainMigrationAssignmentResponse = z.object({
	enabled: domainMigrationConfigFields.enabled.describe('Whether this account moves to the new domain'),
});

export type DomainMigrationAssignmentResponse = z.infer<typeof DomainMigrationAssignmentResponse>;

export const INERT_DOMAIN_MIGRATION_ASSIGNMENT: DomainMigrationAssignmentResponse = {
	enabled: false,
};

export function resolveDomainMigrationAssignment(
	config: DomainMigrationConfig,
	userId: string,
	targeting: ExperimentTargeting,
): DomainMigrationAssignmentResponse {
	if (!config.enabled) return {...INERT_DOMAIN_MIGRATION_ASSIGNMENT};
	if (config.excluded_user_ids.includes(userId)) return {...INERT_DOMAIN_MIGRATION_ASSIGNMENT};
	if (config.included_user_ids.includes(userId)) return {enabled: true};
	if (experimentAudienceIncludes(config, targeting)) return {enabled: true};
	if (!experimentRolloutCountryIncludes(config, targeting)) return {...INERT_DOMAIN_MIGRATION_ASSIGNMENT};
	return {enabled: experimentBucket(userId, config.rollout_salt) < config.rollout_basis_points};
}

const DomainMigrationMovedWebOrigin = z.object({
	source: z.string().describe('An old web app origin'),
	target: z.string().describe('The new web app origin that replaces it'),
});

export const DomainMigrationDiscoveryResponse = z.object({
	enabled: domainMigrationConfigFields.enabled.describe('Whether the domain migration is switched on'),
	anonymous_rollout_basis_points: domainMigrationConfigFields.anonymous_rollout_basis_points.describe(
		'Share of logged-out devices, in basis points, that move to the new domain',
	),
	rollout_salt: domainMigrationConfigFields.rollout_salt.describe('Salt used to bucket devices and users'),
	standalone_forwarding: domainMigrationConfigFields.standalone_forwarding.describe(
		'Whether installed desktop web apps forward to the new domain after moving their session',
	),
	moved_web_origins: z
		.array(DomainMigrationMovedWebOrigin)
		.describe('Old web app origins and the new origins they moved to, from FLUXER_LEGACY_WEB_ORIGINS'),
	passkey_migration_rp_id: z
		.string()
		.describe('The passkey relying party ID of the new origins, from FLUXER_PASSKEY_MIGRATION_RP_ID'),
	passkey_legacy_rp_id: z
		.string()
		.describe('The passkey relying party ID of the old origins, from FLUXER_PASSKEY_RP_ID'),
});

export type DomainMigrationDiscoveryResponse = z.infer<typeof DomainMigrationDiscoveryResponse>;

export function toDomainMigrationDiscovery(
	config: DomainMigrationConfig,
	movedWebOrigins: DomainMigrationDiscoveryResponse['moved_web_origins'],
	passkeyMigrationRpId: string,
	passkeyLegacyRpId: string,
): DomainMigrationDiscoveryResponse {
	return {
		enabled: config.enabled,
		anonymous_rollout_basis_points: config.anonymous_rollout_basis_points,
		rollout_salt: config.rollout_salt,
		standalone_forwarding: config.standalone_forwarding,
		moved_web_origins: movedWebOrigins,
		passkey_migration_rp_id: passkeyMigrationRpId,
		passkey_legacy_rp_id: passkeyLegacyRpId,
	};
}
