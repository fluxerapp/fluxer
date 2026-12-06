// SPDX-License-Identifier: AGPL-3.0-or-later

import {MS_PER_DAY} from '@fluxer/date_utils/src/DateConstants';

export type UsageEntry = Readonly<{
	count: number;
	recentUses: ReadonlyArray<number>;
}>;

export type UsageMap = Readonly<Record<string, UsageEntry>>;

export type PendingUse = Readonly<{
	key: string;
	at: number;
}>;

export type UsageKeyNormalizer = (key: string) => Readonly<{key: string; identity: string}> | null;

type WireUsageStat = Readonly<{
	count: number;
	lastUsedMs: bigint;
	recentUsesMs: ReadonlyArray<bigint>;
}>;

type WireUsageStatInit = {
	count: number;
	lastUsedMs: bigint;
	score: number;
	recentUsesMs: Array<bigint>;
};

export type UsageRankFormula = 'general' | 'reaction';

export type UsageRanking = Readonly<{
	version: number;
	rankedKeys: ReadonlyArray<string>;
	scoreByIdentity: ReadonlyMap<string, number>;
	rankByIdentity: ReadonlyMap<string, number>;
}>;

const MAX_RECENT_USES = 10;
const MAX_SAVED_USAGE_KEYS = 100;
const MAX_USAGE_COUNT = 100_000;
const MAX_USAGE_KEY_LENGTH = 256;
const MAX_PENDING_USES = 1_000;
const USE_WEIGHT_BY_MAX_AGE_DAYS: ReadonlyArray<readonly [number, number]> = [
	[3, 100],
	[15, 70],
	[30, 50],
	[45, 30],
	[80, 10],
];
const OLDEST_USE_WEIGHT = 1;

export function isValidUsageKey(key: string): boolean {
	return key.length > 0 && key.length <= MAX_USAGE_KEY_LENGTH;
}

export function normalizePlainUsageKey(key: string): Readonly<{key: string; identity: string}> | null {
	return isValidUsageKey(key) ? {key, identity: key} : null;
}

function useWeight(usedAt: number, now: number): number {
	const ageDays = Math.floor(Math.max(0, now - usedAt) / MS_PER_DAY);
	for (const [maxAgeDays, weight] of USE_WEIGHT_BY_MAX_AGE_DAYS) {
		if (ageDays <= maxAgeDays) return weight;
	}
	return OLDEST_USE_WEIGHT;
}

export function usageScore(entry: UsageEntry, now: number): number {
	let score = 0;
	for (const usedAt of entry.recentUses) {
		score += useWeight(usedAt, now);
	}
	return score;
}

function generalRank(entry: UsageEntry, score: number): number {
	return Math.ceil((entry.count * score) / entry.recentUses.length);
}

function reactionRank(entry: UsageEntry, score: number, maxCount: number): number {
	return Math.trunc(1000 * (0.2 * (entry.count / maxCount) + 0.8 * (score / 1000)));
}

function newestUses(uses: ReadonlyArray<number>): Array<number> {
	const sorted = [...uses].sort((a, b) => a - b);
	return sorted.length > MAX_RECENT_USES ? sorted.slice(sorted.length - MAX_RECENT_USES) : sorted;
}

export function recordUse(existing: UsageEntry | undefined, usedAt: number): UsageEntry {
	return {
		count: Math.min((existing?.count ?? 0) + 1, MAX_USAGE_COUNT),
		recentUses: newestUses([...(existing?.recentUses ?? []), usedAt]),
	};
}

function mergeEntries(a: UsageEntry, b: UsageEntry): UsageEntry {
	return {
		count: Math.min(a.count + b.count, MAX_USAGE_COUNT),
		recentUses: newestUses([...a.recentUses, ...b.recentUses]),
	};
}

function lastUse(entry: UsageEntry): number {
	return entry.recentUses[entry.recentUses.length - 1] ?? 0;
}

function usageEntryFromWire(stat: WireUsageStat, now: number): UsageEntry | null {
	const rawCount = Math.floor(stat.count);
	if (!Number.isFinite(rawCount) || rawCount < 1) return null;
	const count = Math.min(rawCount, MAX_USAGE_COUNT);
	let uses = stat.recentUsesMs
		.map(Number)
		.filter((usedAt) => Number.isFinite(usedAt) && usedAt > 0)
		.map((usedAt) => Math.min(usedAt, now));
	if (uses.length === 0) {
		const lastUsed = Number(stat.lastUsedMs);
		if (!Number.isFinite(lastUsed) || lastUsed <= 0) return null;
		uses = new Array<number>(Math.min(count, MAX_RECENT_USES)).fill(Math.min(lastUsed, now));
	}
	const recentUses = newestUses(uses);
	return {count: Math.max(count, recentUses.length), recentUses};
}

function usageEntryToWire(entry: UsageEntry): WireUsageStatInit {
	const lastUsed = lastUse(entry);
	return {
		count: entry.count,
		lastUsedMs: BigInt(lastUsed),
		score: Math.round(usageScore(entry, lastUsed)),
		recentUsesMs: entry.recentUses.map((usedAt) => BigInt(usedAt)),
	};
}

class UsageIdentityIndex {
	private readonly keyByIdentity = new Map<string, string>();

	constructor(
		usage: UsageMap,
		private readonly normalize: UsageKeyNormalizer,
	) {
		for (const key of Object.keys(usage)) {
			const normalized = normalize(key);
			if (normalized) this.keyByIdentity.set(normalized.identity, key);
		}
	}

	resolve(key: string): string | null {
		const normalized = this.normalize(key);
		if (!normalized) return null;
		const existing = this.keyByIdentity.get(normalized.identity);
		if (existing !== undefined) return existing;
		this.keyByIdentity.set(normalized.identity, normalized.key);
		return normalized.key;
	}
}

export function findUsageKey(usage: UsageMap, key: string, normalize: UsageKeyNormalizer): string | null {
	return new UsageIdentityIndex(usage, normalize).resolve(key);
}

export function readUsageMap(
	input: Readonly<Record<string, WireUsageStat>>,
	now: number,
	normalize: UsageKeyNormalizer,
): Record<string, UsageEntry> {
	const byIdentity = new Map<string, {key: string; entry: UsageEntry}>();
	for (const [rawKey, stat] of Object.entries(input)) {
		if (!stat || !isValidUsageKey(rawKey)) continue;
		const normalized = normalize(rawKey);
		if (!normalized) continue;
		const entry = usageEntryFromWire(stat, now);
		if (!entry) continue;
		const existing = byIdentity.get(normalized.identity);
		byIdentity.set(
			normalized.identity,
			existing
				? {
						key: normalized.key.length > existing.key.length ? normalized.key : existing.key,
						entry: mergeEntries(existing.entry, entry),
					}
				: {key: normalized.key, entry},
		);
	}
	const entries: Record<string, UsageEntry> = {};
	for (const {key, entry} of byIdentity.values()) {
		entries[key] = entry;
	}
	return entries;
}

export function writeUsageMap(usage: UsageMap): Record<string, WireUsageStatInit> {
	const keys = Object.keys(usage).filter((key) => usage[key].recentUses.length > 0);
	const kept =
		keys.length > MAX_SAVED_USAGE_KEYS
			? new Set(
					keys
						.map((key, index) => ({key, index, lastUsed: lastUse(usage[key])}))
						.sort((a, b) => b.lastUsed - a.lastUsed || a.index - b.index)
						.slice(0, MAX_SAVED_USAGE_KEYS)
						.map(({key}) => key),
				)
			: null;
	const wire: Record<string, WireUsageStatInit> = {};
	for (const key of keys) {
		if (kept && !kept.has(key)) continue;
		wire[key] = usageEntryToWire(usage[key]);
	}
	return wire;
}

function uncoveredPendingUses(
	usage: UsageMap,
	pending: ReadonlyArray<PendingUse>,
	normalize: UsageKeyNormalizer,
): Array<PendingUse> {
	const index = new UsageIdentityIndex(usage, normalize);
	const remainingByKey = new Map<string, Map<number, number>>();
	const uncovered: Array<PendingUse> = [];
	for (const use of [...pending].sort((a, b) => a.at - b.at)) {
		const key = index.resolve(use.key);
		if (key === null) continue;
		const entry = usage[key];
		if (!entry) {
			uncovered.push({key, at: use.at});
			continue;
		}
		let remaining = remainingByKey.get(key);
		if (!remaining) {
			remaining = new Map();
			for (const usedAt of entry.recentUses) remaining.set(usedAt, (remaining.get(usedAt) ?? 0) + 1);
			remainingByKey.set(key, remaining);
		}
		const matches = remaining.get(use.at) ?? 0;
		if (matches > 0) {
			remaining.set(use.at, matches - 1);
			continue;
		}
		if (entry.recentUses.length >= MAX_RECENT_USES && use.at <= entry.recentUses[0]) continue;
		uncovered.push({key, at: use.at});
	}
	return uncovered;
}

export function replayPendingUses(
	usage: UsageMap,
	pending: ReadonlyArray<PendingUse>,
	normalize: UsageKeyNormalizer,
): Record<string, UsageEntry> {
	const replayed: Record<string, UsageEntry> = {...usage};
	for (const {key, at} of uncoveredPendingUses(usage, pending, normalize)) {
		replayed[key] = recordUse(replayed[key], at);
	}
	return replayed;
}

export function prunePendingUses(
	pending: ReadonlyArray<PendingUse>,
	saved: UsageMap,
	normalize: UsageKeyNormalizer,
): Array<PendingUse> {
	return uncoveredPendingUses(saved, pending, normalize);
}

export function addPendingUse(pending: ReadonlyArray<PendingUse>, use: PendingUse): Array<PendingUse> {
	const next = [...pending, use];
	return next.length > MAX_PENDING_USES ? next.slice(next.length - MAX_PENDING_USES) : next;
}

export function sanitizePendingUses(input: unknown): Array<PendingUse> {
	if (!Array.isArray(input)) return [];
	const pending: Array<PendingUse> = [];
	for (const item of input) {
		if (item == null || typeof item !== 'object') continue;
		const {key, at} = item as {key?: unknown; at?: unknown};
		if (typeof key !== 'string' || !isValidUsageKey(key)) continue;
		if (typeof at !== 'number' || !Number.isFinite(at) || at <= 0) continue;
		pending.push({key, at});
	}
	return pending.slice(-MAX_PENDING_USES);
}

export function rebaseWireUsage(
	incoming: Readonly<Record<string, WireUsageStat>>,
	pending: ReadonlyArray<PendingUse>,
	now: number,
	normalize: UsageKeyNormalizer,
): Record<string, WireUsageStatInit> {
	return writeUsageMap(replayPendingUses(readUsageMap(incoming, now, normalize), pending, normalize));
}

export function rankUsageMap(
	usage: UsageMap,
	now: number,
	version: number,
	formula: UsageRankFormula,
	normalize: UsageKeyNormalizer,
): UsageRanking {
	let maxCount = 0;
	for (const entry of Object.values(usage)) {
		if (entry.recentUses.length > 0) maxCount = Math.max(maxCount, entry.count);
	}
	const ranked: Array<{key: string; rank: number}> = [];
	const scoreByIdentity = new Map<string, number>();
	const rankByIdentity = new Map<string, number>();
	for (const [key, entry] of Object.entries(usage)) {
		const score = usageScore(entry, now);
		if (score <= 0) continue;
		const normalized = normalize(key);
		if (!normalized) continue;
		const rank = formula === 'reaction' ? reactionRank(entry, score, maxCount) : generalRank(entry, score);
		scoreByIdentity.set(normalized.identity, score);
		rankByIdentity.set(normalized.identity, rank);
		ranked.push({key, rank});
	}
	ranked.sort((a, b) => b.rank - a.rank);
	return Object.freeze({
		version,
		rankedKeys: Object.freeze(ranked.map(({key}) => key)),
		scoreByIdentity,
		rankByIdentity,
	});
}

export function dedupeBoundedIds(ids: ReadonlyArray<string>, maxIds: number): Array<string> {
	const deduped: Array<string> = [];
	const seen = new Set<string>();
	for (const id of ids) {
		if (id.length === 0 || id.length > MAX_USAGE_KEY_LENGTH || seen.has(id)) continue;
		seen.add(id);
		deduped.push(id);
		if (deduped.length >= maxIds) break;
	}
	return deduped;
}
