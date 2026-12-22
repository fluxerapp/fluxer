// SPDX-License-Identifier: AGPL-3.0-or-later

import {z} from 'zod';

export const PUBLIC_STATS_GRANULARITIES = ['minute', 'hour', 'day', 'month'] as const;

export const PublicStatsGranularitySchema = z.enum(PUBLIC_STATS_GRANULARITIES);

export type PublicStatsGranularity = z.infer<typeof PublicStatsGranularitySchema>;

const publicStatsConfigFields = {
	enabled: z
		.boolean()
		.describe(
			'Whether the instance shares its user count and history at /.well-known/fluxer-stats. The current user count is always shared while this is on',
		),
	user_history: z
		.boolean()
		.describe('Whether series rows include the user count at the end of each bucket and its change'),
	signups: z
		.boolean()
		.describe('Whether series rows include how many accounts were created in each bucket and the running total'),
	granularities: z
		.array(PublicStatsGranularitySchema)
		.max(PUBLIC_STATS_GRANULARITIES.length)
		.describe('Which series are shared, from minute, hour, day and month'),
};

export const PublicStatsConfigSchema = z.object({
	enabled: publicStatsConfigFields.enabled.default(false),
	user_history: publicStatsConfigFields.user_history.default(true),
	signups: publicStatsConfigFields.signups.default(false),
	granularities: publicStatsConfigFields.granularities.default(['day', 'month']),
});

export type PublicStatsConfig = z.infer<typeof PublicStatsConfigSchema>;

export const PublicStatsConfigResponse = PublicStatsConfigSchema.extend({
	available: z
		.boolean()
		.describe(
			'Whether this instance can share statistics, which needs a self-hosted instance on the Postgres database',
		),
});

export const PublicStatsConfigUpdateRequest = z.object(publicStatsConfigFields).partial();

export type PublicStatsConfigUpdateRequest = z.infer<typeof PublicStatsConfigUpdateRequest>;
