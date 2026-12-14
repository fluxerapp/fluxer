// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import type {UserID} from '@app/api/BrandedTypes';
import {Db, type DbOp} from '@app/api/database/CassandraTypes';
import type {FavoritesStateRow} from '@app/api/database/types/FavoritesTypes';
import {getFavoritesConfig} from '@app/api/favorites/FavoritesConfig';
import type {FavoritesRepository} from '@app/api/favorites/FavoritesRepository';
import type {FavoritesMode, FavoritesStateResponse} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';

const FAVORITES_BACKFILL_VERSION = 1;
const LEASE_MS = 30_000;
const LEASE_RENEW_BELOW_MS = 20_000;
const CAS_ATTEMPTS = 12;

type StatePatch = Partial<{
	[K in Exclude<keyof FavoritesStateRow, 'user_id' | 'state_epoch'>]: DbOp<FavoritesStateRow[K]>;
}>;

class FavoritesLeaseLostError extends Error {
	constructor(userId: UserID) {
		super(`Lost the favorites lease for user ${userId}`);
		this.name = 'FavoritesLeaseLostError';
	}
}

export class FavoritesLeaseBusyError extends Error {
	constructor(userId: UserID) {
		super(`The favorites lease for user ${userId} is held by another worker`);
		this.name = 'FavoritesLeaseBusyError';
	}
}

export interface FavoritesLease {
	readonly owner: string;
	assertHeld(): Promise<void>;
	finish(build: (current: FavoritesStateRow) => StatePatch): Promise<FavoritesStateRow>;
}

function emptyState(userId: UserID): FavoritesStateRow {
	return {
		user_id: userId,
		state_epoch: 0n,
		lease_owner: null,
		lease_until: null,
		backfill_version: null,
		backfilled_at: null,
		item_count: 0n,
		mode: 'local',
		collection_version: 0n,
		search_dirty: false,
		gif_mirror_hash: null,
	};
}

function applyPatch(row: FavoritesStateRow, patch: StatePatch): FavoritesStateRow {
	const next = {...row} as Record<string, unknown>;
	for (const [column, op] of Object.entries(patch)) {
		if (!op) continue;
		next[column] = op.kind === 'clear' ? null : op.value;
	}
	return next as unknown as FavoritesStateRow;
}

export function nextMode(itemCount: bigint, current: string | null): FavoritesMode {
	const {ram_limit: limit, ram_hysteresis: hysteresis} = getFavoritesConfig();
	if (itemCount > BigInt(limit)) return 'server';
	if (itemCount < BigInt(Math.max(0, limit - hysteresis))) return 'local';
	return current === 'server' ? 'server' : 'local';
}

export class FavoritesStateStore {
	constructor(
		private readonly repository: FavoritesRepository,
		private readonly generateVersion: () => Promise<bigint>,
	) {}

	async read(userId: UserID): Promise<FavoritesStateRow> {
		const existing = await this.repository.getState(userId);
		if (existing) return existing;
		await this.repository.createState(emptyState(userId));
		return (await this.repository.getState(userId)) ?? emptyState(userId);
	}

	async update(userId: UserID, build: (current: FavoritesStateRow) => StatePatch | null): Promise<FavoritesStateRow> {
		for (let attempt = 0; attempt < CAS_ATTEMPTS; attempt++) {
			const current = await this.read(userId);
			const patch = build(current);
			if (patch === null || Object.keys(patch).length === 0) return current;
			const applied = await this.repository.compareAndSetState(userId, current.state_epoch, {
				...patch,
				state_epoch: Db.set(current.state_epoch + 1n),
			});
			if (applied) return {...applyPatch(current, patch), state_epoch: current.state_epoch + 1n};
			await new Promise((resolve) => setTimeout(resolve, Math.min(200, 5 * 2 ** attempt) * Math.random()));
		}
		throw new Error(`Could not update favorites state for user ${userId}`);
	}

	async touchCollection(
		userId: UserID,
		change: {itemDelta?: number; extra?: StatePatch} = {},
	): Promise<FavoritesStateRow> {
		const version = await this.generateVersion();
		return this.update(userId, (current) => {
			const count = (current.item_count ?? 0n) + BigInt(change.itemDelta ?? 0);
			const itemCount = count < 0n ? 0n : count;
			return {
				collection_version: Db.set(version),
				item_count: Db.set(itemCount),
				mode: Db.set(nextMode(itemCount, current.mode)),
				...change.extra,
			};
		});
	}

	async markSearchDirty(userId: UserID): Promise<void> {
		await this.update(userId, (current) => (current.search_dirty ? null : {search_dirty: Db.set(true)}));
	}

	async acquireLease(userId: UserID): Promise<FavoritesLease> {
		const owner = randomUUID();
		const now = Date.now();
		let held: FavoritesStateRow | null = null;
		for (let attempt = 0; attempt < CAS_ATTEMPTS && held === null; attempt++) {
			const current = await this.read(userId);
			const busy =
				current.lease_owner !== null &&
				current.lease_owner !== owner &&
				current.lease_until !== null &&
				current.lease_until.getTime() > now;
			if (busy) throw new FavoritesLeaseBusyError(userId);
			const until = new Date(Date.now() + LEASE_MS);
			const applied = await this.repository.compareAndSetState(userId, current.state_epoch, {
				lease_owner: Db.set(owner),
				lease_until: Db.set(until),
				state_epoch: Db.set(current.state_epoch + 1n),
			});
			if (applied) held = {...current, lease_owner: owner, lease_until: until};
		}
		if (held === null) throw new FavoritesLeaseBusyError(userId);
		let leaseUntil = held.lease_until!.getTime();
		const assertHeld = async () => {
			if (leaseUntil - Date.now() > LEASE_RENEW_BELOW_MS) return;
			const until = new Date(Date.now() + LEASE_MS);
			const renewed = await this.update(userId, (current) => {
				if (current.lease_owner !== owner) throw new FavoritesLeaseLostError(userId);
				return {lease_until: Db.set(until)};
			});
			if (renewed.lease_owner !== owner) throw new FavoritesLeaseLostError(userId);
			leaseUntil = until.getTime();
		};
		const finish = async (build: (current: FavoritesStateRow) => StatePatch) =>
			this.update(userId, (current) => {
				if (current.lease_owner !== owner) throw new FavoritesLeaseLostError(userId);
				return {...build(current), lease_owner: Db.clear(), lease_until: Db.clear()};
			});
		return {owner, assertHeld, finish};
	}

	async releaseQuietly(userId: UserID, lease: FavoritesLease): Promise<void> {
		await this.update(userId, (current) =>
			current.lease_owner === lease.owner ? {lease_owner: Db.clear(), lease_until: Db.clear()} : null,
		).catch(() => undefined);
	}

	async withLease<T>(userId: UserID, run: (lease: FavoritesLease) => Promise<T>): Promise<T> {
		const lease = await this.acquireLease(userId);
		try {
			return await run(lease);
		} finally {
			await this.releaseQuietly(userId, lease);
		}
	}

	async createBackfilled(userId: UserID): Promise<FavoritesStateRow | null> {
		const row: FavoritesStateRow = {
			...emptyState(userId),
			backfill_version: currentBackfillVersion(),
			backfilled_at: new Date(),
			collection_version: await this.generateVersion(),
		};
		return (await this.repository.createState(row)) ? row : null;
	}

	async deleteState(userId: UserID): Promise<void> {
		for (let attempt = 0; attempt < CAS_ATTEMPTS; attempt++) {
			const current = await this.repository.getState(userId);
			if (!current) return;
			if (await this.repository.deleteState(userId, current.state_epoch)) return;
		}
	}
}

export function currentBackfillVersion(): number {
	return FAVORITES_BACKFILL_VERSION + getFavoritesConfig().backfill_epoch;
}

export function isBackfilled(state: FavoritesStateRow): boolean {
	return (state.backfill_version ?? 0) >= currentBackfillVersion();
}

export function stateToResponse(state: FavoritesStateRow): FavoritesStateResponse {
	return {
		version: (state.collection_version ?? 0n).toString(),
		mode: (state.mode === 'server' ? 'server' : 'local') as FavoritesMode,
		total: Number(state.item_count ?? 0n),
		ram_limit: getFavoritesConfig().ram_limit,
		ready: isBackfilled(state),
	};
}
