// SPDX-License-Identifier: AGPL-3.0-or-later

export const MEDIA_RETRY_DELAYS_MS: ReadonlyArray<number> = [2_000, 6_000, 15_000, 30_000];
export const MEDIA_RETRY_JITTER = 0.25;
export const MEDIA_RETRY_FRESH_ROUND_FAILURES = 1;
export const FORCED_URL_REFRESH_INTERVAL_MS = 300_000;
export const MEDIA_RETRY_FRESH_ROUNDS_MAX = 3;
export const MEDIA_RETRY_FRESH_ROUND_SPACING_MS = 60_000;

export function freshRoundSpacingMs(rounds: number): number {
	return MEDIA_RETRY_FRESH_ROUND_SPACING_MS * 2 ** rounds;
}

export function mediaRetryDelayMs(failures: number): number | null {
	const base = MEDIA_RETRY_DELAYS_MS[failures - 1];
	if (base === undefined) return null;
	return Math.round(base * (1 - MEDIA_RETRY_JITTER + 2 * MEDIA_RETRY_JITTER * Math.random()));
}
