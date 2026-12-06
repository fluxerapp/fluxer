// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Message, MessageInitShape} from '@bufbuild/protobuf';
import type {GenMessage} from '@bufbuild/protobuf/codegenv2';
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

function recordUse(existing: UsageEntry | undefined, usedAt: number): UsageEntry {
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

export function recordUses(
	usage: UsageMap,
	pending: ReadonlyArray<PendingUse>,
	keys: ReadonlyArray<string>,
	usedAt: number,
	normalize: UsageKeyNormalizer,
): {usage: UsageMap; pending: ReadonlyArray<PendingUse>; invalidKeys: Array<string>} {
	const index = new UsageIdentityIndex(usage, normalize);
	const next: Record<string, UsageEntry> = {...usage};
	const invalidKeys: Array<string> = [];
	let nextPending = pending;
	for (const rawKey of keys) {
		const key = index.resolve(rawKey);
		if (key === null) {
			invalidKeys.push(rawKey);
			continue;
		}
		next[key] = recordUse(next[key], usedAt);
		nextPending = addPendingUse(nextPending, {key, at: usedAt});
	}
	return {usage: next, pending: nextPending, invalidKeys};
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
	const resolved: Array<PendingUse> = [];
	let lastSaved = -1;
	for (const use of pending) {
		const key = index.resolve(use.key);
		if (key === null) continue;
		const entry = usage[key];
		if (entry) {
			let remaining = remainingByKey.get(key);
			if (!remaining) {
				remaining = new Map();
				for (const usedAt of entry.recentUses) remaining.set(usedAt, (remaining.get(usedAt) ?? 0) + 1);
				remainingByKey.set(key, remaining);
			}
			const matches = remaining.get(use.at) ?? 0;
			if (matches > 0) {
				remaining.set(use.at, matches - 1);
				lastSaved = resolved.length;
			}
		}
		resolved.push({key, at: use.at});
	}
	while (lastSaved >= 0 && lastSaved + 1 < resolved.length && resolved[lastSaved + 1].at === resolved[lastSaved].at) {
		lastSaved += 1;
	}
	return resolved.slice(lastSaved + 1);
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

export function prunePushedUses(
	pending: ReadonlyArray<PendingUse>,
	pushed: Readonly<Record<string, WireUsageStat>>,
	normalize: UsageKeyNormalizer,
): Array<PendingUse> {
	return uncoveredPendingUses(readUsageMap(pushed, Date.now(), normalize), pending, normalize);
}

function addPendingUse(pending: ReadonlyArray<PendingUse>, use: PendingUse): Array<PendingUse> {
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
	normalize: UsageKeyNormalizer,
): Record<string, WireUsageStatInit> {
	return writeUsageMap(replayPendingUses(readUsageMap(incoming, Date.now(), normalize), pending, normalize));
}

function unionUseTimes(a: ReadonlyArray<number>, b: ReadonlyArray<number>): Array<number> {
	const counts = new Map<number, number>();
	for (const usedAt of a) counts.set(usedAt, (counts.get(usedAt) ?? 0) + 1);
	const union = [...a];
	for (const usedAt of b) {
		const left = counts.get(usedAt) ?? 0;
		if (left > 0) {
			counts.set(usedAt, left - 1);
			continue;
		}
		union.push(usedAt);
	}
	return newestUses(union);
}

function sameUseTimes(a: ReadonlyArray<number>, b: ReadonlyArray<number>): boolean {
	return a.length === b.length && a.every((usedAt, index) => usedAt === b[index]);
}

export function mergeSavedWireUsage(
	local: Readonly<Record<string, WireUsageStat>>,
	incoming: Readonly<Record<string, WireUsageStat>>,
	normalize: UsageKeyNormalizer,
): {usage: Record<string, WireUsageStatInit>; localAdded: boolean} {
	const now = Date.now();
	const incomingUsage = readUsageMap(incoming, now, normalize);
	const localIndex = new Map<string, UsageEntry>();
	for (const [key, entry] of Object.entries(readUsageMap(local, now, normalize))) {
		const normalized = normalize(key);
		if (normalized) localIndex.set(normalized.identity, entry);
	}
	const merged: Record<string, UsageEntry> = {};
	let localAdded = false;
	for (const [key, entry] of Object.entries(incomingUsage)) {
		const identity = normalize(key)?.identity;
		const localEntry = identity === undefined ? undefined : localIndex.get(identity);
		if (identity !== undefined) localIndex.delete(identity);
		if (!localEntry) {
			merged[key] = entry;
			continue;
		}
		const next = {
			count: Math.max(entry.count, localEntry.count),
			recentUses: unionUseTimes(entry.recentUses, localEntry.recentUses),
		};
		if (next.count !== entry.count || !sameUseTimes(next.recentUses, entry.recentUses)) localAdded = true;
		merged[key] = next;
	}
	for (const [key, entry] of Object.entries(readUsageMap(local, now, normalize))) {
		const identity = normalize(key)?.identity;
		if (identity === undefined || !localIndex.has(identity)) continue;
		merged[key] = entry;
		localAdded = true;
	}
	return {usage: writeUsageMap(merged), localAdded};
}

const RANKING_REFRESH_MS = 60 * 60 * 1000;

export class UsageRankingCache {
	private cached: Readonly<{usage: UsageMap; period: number; ranking: UsageRanking}> | null = null;
	private version = 0;

	constructor(
		private readonly formula: UsageRankFormula,
		private readonly normalize: UsageKeyNormalizer,
	) {}

	get(usage: UsageMap): UsageRanking {
		const now = Date.now();
		const period = Math.floor(now / RANKING_REFRESH_MS);
		if (this.cached?.usage === usage && this.cached.period === period) {
			return this.cached.ranking;
		}
		this.version += 1;
		const ranking = rankUsageMap(usage, now, this.version, this.formula, this.normalize);
		this.cached = {usage, period, ranking};
		return ranking;
	}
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

export type UsageSyncSource<M> = Readonly<{
	field: string;
	read(message: M): Readonly<Record<string, WireUsageStat>>;
	pending(): ReadonlyArray<PendingUse>;
	setPending(pending: ReadonlyArray<PendingUse>): void;
	normalize: UsageKeyNormalizer;
}>;

export function makeUsageSyncHooks<M extends Message>(
	sources: ReadonlyArray<UsageSyncSource<M>>,
	lists: (message: M) => Record<string, Array<string>>,
) {
	const rebase = (incoming: M) =>
		Object.fromEntries(
			sources.map((source) => [
				source.field,
				rebaseWireUsage(source.read(incoming), source.pending(), source.normalize),
			]),
		);
	return {
		mergeRemote: (_local: M, incoming: M) =>
			({...rebase(incoming), ...lists(incoming)}) as MessageInitShape<GenMessage<M>>,
		rebaseUnsaved: (local: M, incoming: M) =>
			({...rebase(incoming), ...lists(local)}) as MessageInitShape<GenMessage<M>>,
		mergeSettled: (local: M, incoming: M) => {
			const usage: Record<string, Record<string, WireUsageStatInit>> = {};
			let localAdded = false;
			for (const source of sources) {
				const merged = mergeSavedWireUsage(source.read(local), source.read(incoming), source.normalize);
				usage[source.field] = merged.usage;
				localAdded = localAdded || merged.localAdded;
			}
			return {...usage, ...lists(localAdded ? local : incoming)} as MessageInitShape<GenMessage<M>>;
		},
		onPushed: (_store: unknown, pushed: M) => {
			for (const source of sources) {
				source.setPending(prunePushedUses(source.pending(), source.read(pushed), source.normalize));
			}
		},
	};
}
