// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	EXPERIMENT_BUCKET_RESOLUTION,
	type ExperimentTargeting,
	experimentAudienceIncludes,
	experimentBucket,
} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {z} from 'zod';

const FAVORITES_MAX_TARGETED_IDS = 1000;
const DEFAULT_FAVORITES_USER_SALT = 'favorites-client-v1';
const FavoritesUserIdsSchema = z.array(z.string().regex(/^\d{1,20}$/u)).max(FAVORITES_MAX_TARGETED_IDS);

const FAVORITES_PHASES = ['legacy', 'shadow', 'primary', 'final'] as const;

const favoritesConfigFields = {
	phase: z
		.enum(FAVORITES_PHASES)
		.describe(
			'legacy: Saved Media and favourite GIFs as before. shadow: legacy is the truth and every change is copied into Favorites. primary: Favorites is the truth and backed up Saved Media is written back. final: Favorites only',
		),
	ram_limit: z.number().int().min(100).max(100_000).describe('Items a client keeps in memory before server mode'),
	ram_hysteresis: z
		.number()
		.int()
		.min(0)
		.max(10_000)
		.describe('How far below ram_limit a collection returns to local mode'),
	legacy_view_limit: z
		.number()
		.int()
		.min(50)
		.max(100_000)
		.describe('Newest Saved Media items shown to clients that only know Saved Media'),
	inline_backfill_limit: z
		.number()
		.int()
		.min(0)
		.max(5000)
		.describe('Users with at most this many saved items are brought into Favorites during the request'),
	backfill_users_per_second: z.number().int().min(1).max(1000).describe('Rate of the background backfill sweep'),
	search_scan_limit: z.number().int().min(100).max(200_000).describe('Items scanned when search is off or unavailable'),
	enabled: z
		.boolean()
		.describe(
			'Whether anyone can use Favorites. While false, every client shows Saved Media and favourite GIFs and the Favorites routes refuse',
		),
	user_basis_points: z
		.number()
		.int()
		.min(0)
		.max(EXPERIMENT_BUCKET_RESOLUTION)
		.describe('Share of people who can use Favorites in primary or final, in basis points where 10000 is everyone'),
	user_salt: z
		.string()
		.trim()
		.min(1)
		.max(64)
		.regex(/^[\x20-\x7e]+$/u)
		.describe('Text mixed into the rollout pick, where a new value picks a different set of people'),
	included_user_ids: FavoritesUserIdsSchema.describe('People who can always use Favorites in primary or final'),
	included_guild_ids: FavoritesUserIdsSchema.describe(
		'Communities whose members can always use Favorites in primary or final',
	),
	excluded_user_ids: FavoritesUserIdsSchema.describe(
		'People who can never use Favorites, checked before the included lists',
	),
};

export const FavoritesConfigSchema = z.object({
	phase: favoritesConfigFields.phase.default('legacy'),
	ram_limit: favoritesConfigFields.ram_limit.default(5000),
	ram_hysteresis: favoritesConfigFields.ram_hysteresis.default(250),
	legacy_view_limit: favoritesConfigFields.legacy_view_limit.default(1000),
	inline_backfill_limit: favoritesConfigFields.inline_backfill_limit.default(300),
	backfill_users_per_second: favoritesConfigFields.backfill_users_per_second.default(20),
	search_scan_limit: favoritesConfigFields.search_scan_limit.default(5000),
	enabled: favoritesConfigFields.enabled.default(false),
	user_basis_points: favoritesConfigFields.user_basis_points.default(0),
	user_salt: favoritesConfigFields.user_salt.default(DEFAULT_FAVORITES_USER_SALT),
	included_user_ids: favoritesConfigFields.included_user_ids.default([]),
	included_guild_ids: favoritesConfigFields.included_guild_ids.default([]),
	excluded_user_ids: favoritesConfigFields.excluded_user_ids.default([]),
	backfill_epoch: z
		.number()
		.int()
		.min(0)
		.default(0)
		.describe('Raised each time the phase leaves legacy. Every collection is then brought in again from Saved Media'),
	primary_reached: z
		.boolean()
		.default(false)
		.describe('Whether the phase has been primary or final. The phase can then no longer go back to legacy'),
});

export type FavoritesConfig = z.infer<typeof FavoritesConfigSchema>;

export const DEFAULT_FAVORITES_CONFIG: FavoritesConfig = FavoritesConfigSchema.parse({});

export const FavoritesConfigResponse = FavoritesConfigSchema;

export const FavoritesConfigUpdateRequest = z.object(favoritesConfigFields).partial();

export type FavoritesConfigUpdateRequest = z.infer<typeof FavoritesConfigUpdateRequest>;

export const FavoritesAssignmentResponse = z.object({
	enabled: z.boolean().describe('Whether the client shows Favorites in place of Saved Media and favourite GIFs'),
	experiment_enabled: z
		.boolean()
		.default(false)
		.describe('Whether Favorites is on for the instance. While false, every client shows Saved Media'),
});

export type FavoritesAssignmentResponse = z.infer<typeof FavoritesAssignmentResponse>;

export function favoritesUserActive(config: FavoritesConfig, userId: string, targeting: ExperimentTargeting): boolean {
	if (!config.enabled) return false;
	if (config.phase !== 'primary' && config.phase !== 'final') return false;
	if (config.excluded_user_ids.includes(userId)) return false;
	if (config.phase === 'final') return true;
	if (config.included_user_ids.includes(userId)) return true;
	if (experimentAudienceIncludes({...config, include_premium_users: false}, targeting)) return true;
	return config.user_basis_points > 0 && experimentBucket(userId, config.user_salt) < config.user_basis_points;
}
