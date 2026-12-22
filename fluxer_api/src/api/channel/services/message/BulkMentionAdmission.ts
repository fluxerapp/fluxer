// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import type {IRateLimitService, RateLimitResult} from '@pkgs/rate_limit/src/IRateLimitService';

const BULK_MENTION_MIN_MEMBERS = 1000;
const BULK_MENTION_ROWS_PER_DAY = 50_000_000;
const BULK_MENTION_MIN_PER_DAY = 5;
const BULK_MENTION_MAX_PER_DAY = 500;
const BULK_MENTION_WINDOW_MS = 86_400_000;

export async function takeBulkMentionSlot(
	rateLimitService: IRateLimitService,
	guildId: GuildID,
	memberCount: number,
): Promise<RateLimitResult | null> {
	if (memberCount <= BULK_MENTION_MIN_MEMBERS) return null;
	const result = await rateLimitService.checkLimit({
		identifier: `bulk_mention:${guildId}`,
		maxAttempts: Math.min(
			BULK_MENTION_MAX_PER_DAY,
			Math.max(BULK_MENTION_MIN_PER_DAY, Math.floor(BULK_MENTION_ROWS_PER_DAY / memberCount)),
		),
		windowMs: BULK_MENTION_WINDOW_MS,
	});
	return result.allowed ? null : result;
}
