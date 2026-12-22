// SPDX-License-Identifier: AGPL-3.0-or-later

import {z} from 'zod';

export const FAVORITES_RAM_LIMIT = 5000;
export const FAVORITES_RAM_HYSTERESIS = 250;
export const FAVORITES_LEGACY_VIEW_LIMIT = 1000;
export const FAVORITES_INLINE_BACKFILL_LIMIT = 300;
export const FAVORITES_BACKFILL_USERS_PER_SECOND = 20;
export const FAVORITES_SEARCH_SCAN_LIMIT = 5000;

const FAVORITES_TRUTH_PHASES: ReadonlySet<string> = new Set(['primary', 'final']);

const StoredFavoritesRow = z.looseObject({
	phase: z.string().optional(),
	backfill_epoch: z.number().int().min(0).optional(),
});

function parseStoredRow(raw: string | null): Record<string, unknown> {
	if (raw === null) return {};
	let value: unknown;
	try {
		value = JSON.parse(raw);
	} catch {
		return {};
	}
	const parsed = StoredFavoritesRow.safeParse(value);
	return parsed.success ? parsed.data : {};
}

export interface StoredFavoritesState {
	final: boolean;
	legacyTruth: boolean;
	backfillEpoch: number;
	row: Record<string, unknown>;
}

export function readStoredFavoritesState(raw: string | null): StoredFavoritesState {
	const row = parseStoredRow(raw);
	const phase = typeof row.phase === 'string' ? row.phase : 'legacy';
	const epoch = typeof row.backfill_epoch === 'number' ? row.backfill_epoch : 0;
	const legacyTruth = !FAVORITES_TRUTH_PHASES.has(phase);
	return {final: phase === 'final', legacyTruth, backfillEpoch: legacyTruth ? epoch + 1 : epoch, row};
}

export function finalFavoritesRow(state: StoredFavoritesState): Record<string, unknown> {
	return {
		...state.row,
		phase: 'final',
		enabled: true,
		user_basis_points: 10_000,
		backfill_epoch: state.backfillEpoch,
		primary_reached: true,
	};
}

let backfillEpoch = readStoredFavoritesState(null).backfillEpoch;

export function setFavoritesBackfillEpoch(raw: string | null): void {
	backfillEpoch = readStoredFavoritesState(raw).backfillEpoch;
}

export function favoritesBackfillEpoch(): number {
	return backfillEpoch;
}
