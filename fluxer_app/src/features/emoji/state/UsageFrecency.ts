// SPDX-License-Identifier: AGPL-3.0-or-later

import {compareStrings} from '@app/lib/list/CompareStrings';
import {MS_PER_DAY} from '@fluxer/date_utils/src/DateConstants';

export type UsageEntry = Readonly<{
	count: number;
	lastUsed: number;
	score: number;
}>;

type WireUsageStat = Readonly<{
	count: number;
	lastUsedMs: bigint;
	score: number;
}>;

export type UsageRanking = Readonly<{
	version: number;
	computedAt: number;
	rankedKeys: ReadonlyArray<string>;
	scoreByKey: ReadonlyMap<string, number>;
}>;

const USAGE_FRECENCY_HALF_LIFE_MS = 7 * MS_PER_DAY;
const MAX_SEEDED_USAGE_SCORE = 10;
export const MAX_TRACKED_USAGE_KEYS = 200;
const MAX_USAGE_COUNT = 100_000;
const MAX_USAGE_KEY_LENGTH = 256;

export const EMPTY_USAGE_RANKING: UsageRanking = Object.freeze({
	version: 0,
	computedAt: 0,
	rankedKeys: Object.freeze([]),
	scoreByKey: new Map<string, number>(),
});

export function isValidUsageKey(key: string): boolean {
	return key.length > 0 && key.length <= MAX_USAGE_KEY_LENGTH;
}

function decayUsageScore(score: number, fromMs: number, toMs: number): number {
	return score * 0.5 ** (Math.max(0, toMs - fromMs) / USAGE_FRECENCY_HALF_LIFE_MS);
}

export function usageFrecencyScore(entry: UsageEntry, now: number): number {
	return decayUsageScore(entry.score, entry.lastUsed, now);
}

function sanitizeUsageEntry(entry: {count: number; lastUsed: number; score: number}, now: number): UsageEntry | null {
	if (!Number.isFinite(entry.count) || !Number.isFinite(entry.lastUsed)) {
		return null;
	}
	const count = Math.min(Math.floor(entry.count), MAX_USAGE_COUNT);
	if (count < 1) {
		return null;
	}
	const lastUsed = Math.min(Math.max(Math.floor(entry.lastUsed), 0), now);
	const score =
		Number.isFinite(entry.score) && entry.score > 0
			? Math.min(entry.score, MAX_USAGE_COUNT)
			: Math.min(count, MAX_SEEDED_USAGE_SCORE);
	return {count, lastUsed, score};
}

export function bumpUsageEntry(existing: UsageEntry | undefined, now: number): UsageEntry {
	return {
		count: Math.min((existing?.count ?? 0) + 1, MAX_USAGE_COUNT),
		lastUsed: now,
		score: Math.min((existing ? usageFrecencyScore(existing, now) : 0) + 1, MAX_USAGE_COUNT),
	};
}

type RankedUsage = Readonly<{
	key: string;
	entry: UsageEntry;
	score: number;
}>;

function compareRankedUsage(a: RankedUsage, b: RankedUsage): number {
	if (a.score !== b.score) {
		return b.score - a.score;
	}
	if (a.entry.lastUsed !== b.entry.lastUsed) {
		return b.entry.lastUsed - a.entry.lastUsed;
	}
	if (a.entry.count !== b.entry.count) {
		return b.entry.count - a.entry.count;
	}
	return compareStrings(a.key, b.key);
}

function rankEntries(usage: Readonly<Record<string, UsageEntry>>, now: number): Array<RankedUsage> {
	const ranked: Array<RankedUsage> = [];
	for (const [key, entry] of Object.entries(usage)) {
		if (!entry) continue;
		ranked.push({key, entry, score: usageFrecencyScore(entry, now)});
	}
	ranked.sort(compareRankedUsage);
	return ranked;
}

export function sanitizeUsageMap(
	input: Readonly<Record<string, {count: number; lastUsed: number; score: number}>>,
	now: number,
	maxKeys: number = MAX_TRACKED_USAGE_KEYS,
): Record<string, UsageEntry> {
	const sanitized: Record<string, UsageEntry> = {};
	for (const [key, rawEntry] of Object.entries(input)) {
		if (!rawEntry || !isValidUsageKey(key)) continue;
		const entry = sanitizeUsageEntry(rawEntry, now);
		if (entry) {
			sanitized[key] = entry;
		}
	}
	if (Object.keys(sanitized).length <= maxKeys) {
		return sanitized;
	}
	const pruned: Record<string, UsageEntry> = {};
	for (const {key, entry} of rankEntries(sanitized, now).slice(0, maxKeys)) {
		pruned[key] = entry;
	}
	return pruned;
}

export function rankUsageMap(usage: Readonly<Record<string, UsageEntry>>, now: number, version: number): UsageRanking {
	const ranked = rankEntries(usage, now);
	const rankedKeys: Array<string> = [];
	const scoreByKey = new Map<string, number>();
	for (const {key, score} of ranked) {
		rankedKeys.push(key);
		scoreByKey.set(key, score);
	}
	return Object.freeze({
		version,
		computedAt: now,
		rankedKeys: Object.freeze(rankedKeys),
		scoreByKey,
	});
}

export function usageEntryToWire(entry: UsageEntry): {count: number; lastUsedMs: bigint; score: number} {
	return {count: entry.count, lastUsedMs: BigInt(entry.lastUsed), score: entry.score};
}

export function usageEntryFromWire(stat: WireUsageStat): {count: number; lastUsed: number; score: number} {
	return {count: stat.count, lastUsed: Number(stat.lastUsedMs), score: stat.score};
}

type MergedUsage = Readonly<{entry: UsageEntry; scored: boolean}>;

function mergeUsage(a: MergedUsage, b: MergedUsage): MergedUsage {
	const lastUsed = Math.max(a.entry.lastUsed, b.entry.lastUsed);
	const count = Math.max(a.entry.count, b.entry.count);
	if (a.scored === b.scored) {
		const score = Math.max(usageFrecencyScore(a.entry, lastUsed), usageFrecencyScore(b.entry, lastUsed));
		return {entry: {count, lastUsed, score}, scored: a.scored};
	}
	const [scored, unscored] = a.scored ? [a.entry, b.entry] : [b.entry, a.entry];
	const score = usageFrecencyScore(scored, lastUsed) + Math.max(0, unscored.count - scored.count);
	return {entry: {count, lastUsed, score}, scored: true};
}

export function mergeWireUsageMaps(
	local: Readonly<Record<string, WireUsageStat>>,
	incoming: Readonly<Record<string, WireUsageStat>>,
	now: number,
	maxKeys: number = MAX_TRACKED_USAGE_KEYS,
): Record<string, {count: number; lastUsedMs: bigint; score: number}> {
	const merged: Record<string, MergedUsage> = {};
	for (const source of [local, incoming]) {
		for (const [key, stat] of Object.entries(source)) {
			if (!stat) continue;
			const entry = sanitizeUsageEntry(usageEntryFromWire(stat), now);
			if (!entry) continue;
			const next = {entry, scored: Number.isFinite(stat.score) && stat.score > 0};
			const existing = merged[key];
			merged[key] = existing ? mergeUsage(existing, next) : next;
		}
	}
	const entries: Record<string, UsageEntry> = {};
	for (const [key, {entry}] of Object.entries(merged)) {
		entries[key] = entry;
	}
	const wire: Record<string, {count: number; lastUsedMs: bigint; score: number}> = {};
	for (const [key, entry] of Object.entries(sanitizeUsageMap(entries, now, maxKeys))) {
		wire[key] = usageEntryToWire(entry);
	}
	return wire;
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
