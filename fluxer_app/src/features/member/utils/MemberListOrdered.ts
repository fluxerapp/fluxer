// SPDX-License-Identifier: AGPL-3.0-or-later

import {MEMBER_LIST_RANGE_MAX_END, MEMBER_LIST_RANGE_MAX_SPAN} from '@fluxer/constants/src/GatewayConstants';

export const MEMBER_LIST_OPS_PROTOCOL = 1;

const MEMBER_LIST_FRAME_MAX_RANGES = 10;
const FNV_OFFSET_BASIS = 0x811c9dc5;
const FNV_PRIME = 0x01000193;
const MAX_DIGEST = 0xffffffff;
const HIDDEN_COUNT_NUDGES = [1, -1, 2, -2];

export type OrderedRange = [number, number];

export interface OrderedGroup {
	id: string;
	count: number;
}

interface OrderedItem {
	member?: {user?: {id?: string}};
	group?: OrderedGroup;
}

export interface OrderedEntry<Item extends OrderedItem> {
	index: number;
	item: Item | null;
}

export interface OrderedWindow<Item extends OrderedItem> {
	version: number;
	ranges: ReadonlyArray<OrderedRange>;
	entries: ReadonlyArray<OrderedEntry<Item>>;
	groups: ReadonlyArray<OrderedGroup>;
}

export interface OrderedFrameInput {
	ranges: unknown;
	version: unknown;
	base?: unknown;
	steps?: unknown;
	digest?: unknown;
	groups: unknown;
	ops: unknown;
}

type OrderedOp<Item extends OrderedItem> =
	| {op: 'SYNC'; range: OrderedRange; items: Array<Item | null>}
	| {op: 'INSERT' | 'UPDATE'; index: number; item: Item | null}
	| {op: 'DELETE'; index: number}
	| {op: 'INVALIDATE'; range: OrderedRange};

export type OrderedStep<Item extends OrderedItem> = ReadonlyArray<OrderedOp<Item>>;

interface OrderedSyncOp<Item extends OrderedItem> {
	op: 'SYNC';
	range: OrderedRange;
	items: Array<Item | Record<string, never>>;
}

type OrderedFrameFailure = 'malformed' | 'base' | 'rows' | 'digest';

type OrderedFrameResult<Item extends OrderedItem> =
	| {
			ok: true;
			diff: boolean;
			window: OrderedWindow<Item>;
			steps: Array<OrderedStep<Item>>;
			lastStepForUser: number;
	  }
	| {ok: false; reason: OrderedFrameFailure};

class MalformedFrame extends Error {}

function isRecord(value: unknown): value is Record<string, unknown> {
	return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function isIndex(value: unknown): value is number {
	return Number.isInteger(value) && (value as number) >= 0 && (value as number) <= MEMBER_LIST_RANGE_MAX_END;
}

function parseRange(value: unknown): OrderedRange {
	if (!Array.isArray(value) || value.length !== 2) {
		throw new MalformedFrame();
	}
	const [start, end] = value;
	if (!isIndex(start) || !isIndex(end) || end < start || end - start > MEMBER_LIST_RANGE_MAX_SPAN) {
		throw new MalformedFrame();
	}
	return [start, end];
}

function parseRanges(value: unknown): Array<OrderedRange> {
	if (!Array.isArray(value) || value.length > MEMBER_LIST_FRAME_MAX_RANGES) {
		throw new MalformedFrame();
	}
	const ranges: Array<OrderedRange> = [];
	for (const raw of value) {
		const range = parseRange(raw);
		const previous = ranges[ranges.length - 1];
		if (previous !== undefined && range[0] <= previous[1]) {
			throw new MalformedFrame();
		}
		ranges.push(range);
	}
	return ranges;
}

function parseCounter(value: unknown, max: number): number {
	if (!Number.isSafeInteger(value) || (value as number) < 0 || (value as number) > max) {
		throw new MalformedFrame();
	}
	return value as number;
}

function parseOptionalCounter(value: unknown, max: number): number | null {
	return value === undefined || value === null ? null : parseCounter(value, max);
}

function parseGroups(value: unknown): Array<OrderedGroup> {
	if (!Array.isArray(value)) {
		throw new MalformedFrame();
	}
	const groups: Array<OrderedGroup> = [];
	const seen = new Set<string>();
	for (const raw of value) {
		if (!isRecord(raw) || typeof raw.id !== 'string' || raw.id.length === 0 || seen.has(raw.id)) {
			throw new MalformedFrame();
		}
		seen.add(raw.id);
		groups.push({id: raw.id, count: parseCounter(raw.count, Number.MAX_SAFE_INTEGER)});
	}
	return groups;
}

function parseItem<Item extends OrderedItem>(value: unknown): Item | null {
	if (!isRecord(value)) {
		throw new MalformedFrame();
	}
	const hasGroup = value.group !== undefined && value.group !== null;
	const hasMember = value.member !== undefined && value.member !== null;
	if (hasGroup && hasMember) {
		throw new MalformedFrame();
	}
	if (hasGroup) {
		const group = value.group;
		if (
			!isRecord(group) ||
			typeof group.id !== 'string' ||
			group.id.length === 0 ||
			!Number.isSafeInteger(group.count) ||
			(group.count as number) < 1
		) {
			throw new MalformedFrame();
		}
		return value as Item;
	}
	if (hasMember) {
		const member = value.member;
		if (!isRecord(member) || !isRecord(member.user) || typeof member.user.id !== 'string' || member.user.id === '') {
			throw new MalformedFrame();
		}
		return value as Item;
	}
	if (Object.keys(value).length !== 0) {
		throw new MalformedFrame();
	}
	return null;
}

function parseOps<Item extends OrderedItem>(value: unknown): Array<OrderedOp<Item>> {
	if (!Array.isArray(value)) {
		throw new MalformedFrame();
	}
	const ops: Array<OrderedOp<Item>> = [];
	for (const raw of value) {
		if (!isRecord(raw)) {
			throw new MalformedFrame();
		}
		switch (raw.op) {
			case 'SYNC': {
				const range = parseRange(raw.range);
				if (!Array.isArray(raw.items) || raw.items.length > range[1] - range[0] + 1) {
					throw new MalformedFrame();
				}
				ops.push({op: 'SYNC', range, items: raw.items.map((item) => parseItem<Item>(item))});
				break;
			}
			case 'INSERT':
			case 'UPDATE': {
				if (!isIndex(raw.index)) {
					throw new MalformedFrame();
				}
				ops.push({op: raw.op, index: raw.index, item: parseItem<Item>(raw.item)});
				break;
			}
			case 'DELETE': {
				if (!isIndex(raw.index)) {
					throw new MalformedFrame();
				}
				ops.push({op: 'DELETE', index: raw.index});
				break;
			}
			case 'INVALIDATE': {
				ops.push({op: 'INVALIDATE', range: parseRange(raw.range)});
				break;
			}
			default:
				throw new MalformedFrame();
		}
	}
	return ops;
}

function splitSteps<Item extends OrderedItem>(
	ops: Array<OrderedOp<Item>>,
	value: unknown,
	diff: boolean,
): Array<OrderedStep<Item>> {
	if (!diff || value === undefined || value === null) {
		return ops.length === 0 ? [] : [ops];
	}
	if (!Array.isArray(value)) {
		throw new MalformedFrame();
	}
	const steps: Array<OrderedStep<Item>> = [];
	let cursor = 0;
	for (const raw of value) {
		if (!Number.isSafeInteger(raw) || (raw as number) < 1 || cursor + (raw as number) > ops.length) {
			throw new MalformedFrame();
		}
		steps.push(ops.slice(cursor, cursor + (raw as number)));
		cursor += raw as number;
	}
	if (cursor !== ops.length) {
		throw new MalformedFrame();
	}
	return steps;
}

function lowerBound<Item extends OrderedItem>(entries: ReadonlyArray<OrderedEntry<Item>>, index: number): number {
	let low = 0;
	let high = entries.length;
	while (low < high) {
		const middle = (low + high) >>> 1;
		if (entries[middle]!.index < index) {
			low = middle + 1;
		} else {
			high = middle;
		}
	}
	return low;
}

function applyOp<Item extends OrderedItem>(entries: Array<OrderedEntry<Item>>, op: OrderedOp<Item>): void {
	switch (op.op) {
		case 'SYNC': {
			const [start, end] = op.range;
			const low = lowerBound(entries, start);
			const high = lowerBound(entries, end + 1);
			const written = op.items.map((item, offset) => ({index: start + offset, item}));
			entries.splice(low, high - low, ...written);
			return;
		}
		case 'INVALIDATE': {
			const low = lowerBound(entries, op.range[0]);
			const high = lowerBound(entries, op.range[1] + 1);
			entries.splice(low, high - low);
			return;
		}
		case 'INSERT': {
			const position = lowerBound(entries, op.index);
			for (let cursor = position; cursor < entries.length; cursor += 1) {
				entries[cursor] = {index: entries[cursor]!.index + 1, item: entries[cursor]!.item};
			}
			entries.splice(position, 0, {index: op.index, item: op.item});
			return;
		}
		case 'DELETE': {
			const position = lowerBound(entries, op.index);
			if (entries[position]?.index === op.index) {
				entries.splice(position, 1);
			}
			for (let cursor = position; cursor < entries.length; cursor += 1) {
				entries[cursor] = {index: entries[cursor]!.index - 1, item: entries[cursor]!.item};
			}
			return;
		}
		case 'UPDATE': {
			const position = lowerBound(entries, op.index);
			if (entries[position]?.index === op.index) {
				entries[position] = {index: op.index, item: op.item};
			} else {
				entries.splice(position, 0, {index: op.index, item: op.item});
			}
			return;
		}
	}
}

function isInRanges(index: number, ranges: ReadonlyArray<OrderedRange>): boolean {
	for (const [start, end] of ranges) {
		if (index < start) {
			return false;
		}
		if (index <= end) {
			return true;
		}
	}
	return false;
}

function pruneEntries<Item extends OrderedItem>(
	entries: Array<OrderedEntry<Item>>,
	ranges: ReadonlyArray<OrderedRange>,
	rowCount: number,
): void {
	let write = 0;
	for (const entry of entries) {
		if (entry.index < rowCount && isInRanges(entry.index, ranges)) {
			entries[write] = entry;
			write += 1;
		}
	}
	entries.length = write;
}

export function applyOrderedStep<Item extends OrderedItem>(
	entries: Array<OrderedEntry<Item>>,
	step: OrderedStep<Item>,
	ranges: ReadonlyArray<OrderedRange>,
): void {
	for (const op of step) {
		applyOp(entries, op);
	}
	pruneEntries(entries, ranges, Number.POSITIVE_INFINITY);
}

function getMemberListRowCount(groups: ReadonlyArray<OrderedGroup>): number {
	let rows = 0;
	for (const group of groups) {
		if (group.count > 0) {
			rows += group.count + 1;
		}
	}
	return rows;
}

function entryUserId(item: OrderedItem | null): string | null {
	const userId = item?.group == null ? item?.member?.user?.id : undefined;
	return userId == null || userId === '' ? null : userId;
}

const digestEncoder = new TextEncoder();

function hashKey(hash: number, key: string): number {
	let next = hash;
	for (const byte of digestEncoder.encode(key)) {
		next = Math.imul(next ^ byte, FNV_PRIME) >>> 0;
	}
	return next;
}

function computeMemberListDigest(
	ranges: ReadonlyArray<OrderedRange>,
	entries: ReadonlyArray<OrderedEntry<OrderedItem>>,
	rowCount: number,
): number {
	let hash = FNV_OFFSET_BASIS;
	for (const entry of entries) {
		if (entry.index >= rowCount || !isInRanges(entry.index, ranges) || entry.item === null) {
			continue;
		}
		const {group} = entry.item;
		hash = hashKey(hash, group != null ? `g${group.id}:${group.count},` : `m${entry.item.member?.user?.id ?? ''},`);
	}
	return hash >>> 0;
}

function headerIndexes(groups: ReadonlyArray<OrderedGroup>): Map<number, OrderedGroup> {
	const headers = new Map<number, OrderedGroup>();
	let cursor = 0;
	for (const group of groups) {
		if (group.count > 0) {
			headers.set(cursor, group);
			cursor += group.count + 1;
		}
	}
	return headers;
}

function isWindowConsistent<Item extends OrderedItem>(
	ranges: ReadonlyArray<OrderedRange>,
	entries: ReadonlyArray<OrderedEntry<Item>>,
	groups: ReadonlyArray<OrderedGroup>,
): boolean {
	const rowCount = getMemberListRowCount(groups);
	const headers = headerIndexes(groups);
	let expected = 0;
	for (const [start, end] of ranges) {
		expected += Math.max(0, Math.min(end, rowCount - 1) - start + 1);
	}
	let counted = 0;
	const userIds = new Set<string>();
	for (const {index, item} of entries) {
		if (index >= rowCount || !isInRanges(index, ranges)) {
			continue;
		}
		counted += 1;
		const header = headers.get(index);
		if (header !== undefined) {
			if (item?.group == null || item.group.id !== header.id || item.group.count !== header.count) {
				return false;
			}
			continue;
		}
		if (item === null) {
			continue;
		}
		const userId = entryUserId(item);
		if (userId === null || userIds.has(userId)) {
			return false;
		}
		userIds.add(userId);
	}
	return counted === expected;
}

function opTouchesUser<Item extends OrderedItem>(
	entries: ReadonlyArray<OrderedEntry<Item>>,
	op: OrderedOp<Item>,
	userId: string,
): boolean {
	switch (op.op) {
		case 'INSERT':
		case 'UPDATE':
			return entryUserId(op.item) === userId;
		case 'SYNC':
			return op.items.some((item) => entryUserId(item) === userId);
		case 'DELETE': {
			const entry = entries[lowerBound(entries, op.index)];
			return entry?.index === op.index && entryUserId(entry.item) === userId;
		}
		case 'INVALIDATE':
			return false;
	}
}

export function applyOrderedFrame<Item extends OrderedItem>(
	previous: OrderedWindow<Item> | null,
	frame: OrderedFrameInput,
	userId: string | null = null,
): OrderedFrameResult<Item> {
	let ranges: Array<OrderedRange>;
	let version: number;
	let base: number | null;
	let digest: number | null;
	let groups: Array<OrderedGroup>;
	let steps: Array<OrderedStep<Item>>;
	try {
		ranges = parseRanges(frame.ranges);
		version = parseCounter(frame.version, Number.MAX_SAFE_INTEGER);
		base = parseOptionalCounter(frame.base, Number.MAX_SAFE_INTEGER);
		digest = parseOptionalCounter(frame.digest, MAX_DIGEST);
		groups = parseGroups(frame.groups);
		steps = splitSteps(parseOps<Item>(frame.ops), frame.steps, base !== null);
	} catch (error) {
		if (error instanceof MalformedFrame) {
			return {ok: false, reason: 'malformed'};
		}
		throw error;
	}
	const entries: Array<OrderedEntry<Item>> = [];
	if (base !== null) {
		if (previous === null || previous.version !== base) {
			return {ok: false, reason: 'base'};
		}
		entries.push(...previous.entries);
	}
	let lastStepForUser = -1;
	steps.forEach((step, stepIndex) => {
		for (const op of step) {
			if (userId !== null && opTouchesUser(entries, op, userId)) {
				lastStepForUser = stepIndex;
			}
			applyOp(entries, op);
		}
		pruneEntries(entries, ranges, Number.POSITIVE_INFINITY);
	});
	const rowCount = getMemberListRowCount(groups);
	pruneEntries(entries, ranges, rowCount);
	if (!isWindowConsistent(ranges, entries, groups)) {
		return {ok: false, reason: 'rows'};
	}
	if (
		digest !== null &&
		entries.every((entry) => entry.item !== null) &&
		computeMemberListDigest(ranges, entries, rowCount) !== digest
	) {
		return {ok: false, reason: 'digest'};
	}
	return {
		ok: true,
		diff: base !== null,
		window: {version, ranges, entries, groups},
		steps,
		lastStepForUser,
	};
}

function knownRowCount<Item extends OrderedItem>(
	entries: ReadonlyArray<OrderedEntry<Item>>,
	ranges: ReadonlyArray<OrderedRange>,
): number | null {
	const last = entries[entries.length - 1];
	if (last === undefined) {
		return null;
	}
	const range = ranges.find(([start, end]) => start <= last.index && last.index <= end);
	return range !== undefined && last.index < range[1] ? last.index + 1 : null;
}

function mergeGroupOrder(sequences: ReadonlyArray<ReadonlyArray<string>>): Array<string> | null {
	const order: Array<string> = [];
	for (const sequence of sequences) {
		let after = -1;
		for (const id of sequence) {
			const position = order.indexOf(id);
			if (position === -1) {
				order.splice(after + 1, 0, id);
				after += 1;
			} else if (position < after) {
				return null;
			} else {
				after = position;
			}
		}
	}
	return order;
}

function hiddenHeadersFit(
	hidden: ReadonlyArray<string>,
	counts: ReadonlyMap<string, number>,
	start: number,
	ranges: ReadonlyArray<OrderedRange>,
): number | null {
	let position = start;
	for (const id of hidden) {
		if (isInRanges(position, ranges)) {
			return null;
		}
		position += (counts.get(id) ?? 0) + 1;
	}
	return position;
}

function fitHiddenCounts(
	hidden: ReadonlyArray<string>,
	counts: Map<string, number>,
	start: number,
	end: number | null,
	ranges: ReadonlyArray<OrderedRange>,
): boolean {
	const position = hiddenHeadersFit(hidden, counts, start, ranges);
	if (position !== null && (end === null || position === end)) {
		return true;
	}
	let natural = start;
	for (const id of hidden) {
		natural += (counts.get(id) ?? 0) + 1;
	}
	const deltas = end === null ? HIDDEN_COUNT_NUDGES : [end - natural];
	for (const delta of deltas) {
		for (let index = hidden.length - 1; index >= 0 && delta !== 0; index -= 1) {
			const id = hidden[index]!;
			const original = counts.get(id) ?? 0;
			if (original + delta < 1) {
				continue;
			}
			counts.set(id, original + delta);
			const fitted = hiddenHeadersFit(hidden, counts, start, ranges);
			if (fitted !== null && (end === null || fitted === end)) {
				return true;
			}
			counts.set(id, original);
		}
	}
	return false;
}

function fitHiddenGroups(
	hidden: ReadonlyArray<string>,
	counts: Map<string, number>,
	finalCounts: ReadonlyMap<string, number>,
	start: number,
	end: number | null,
	ranges: ReadonlyArray<OrderedRange>,
): boolean {
	const original = new Map(hidden.map((id) => [id, counts.get(id) ?? 0]));
	const variants: Array<ReadonlyArray<string>> = [[]];
	const moved = hidden.filter((id) => (finalCounts.get(id) ?? 0) > 0 && finalCounts.get(id) !== original.get(id));
	if (moved.length > 0) {
		variants.push(moved);
		for (let index = moved.length - 1; index >= 0 && moved.length > 1; index -= 1) {
			variants.push([moved[index]!]);
		}
	}
	for (const variant of variants) {
		for (const id of hidden) {
			counts.set(id, variant.includes(id) ? finalCounts.get(id)! : original.get(id)!);
		}
		if (fitHiddenCounts(hidden, counts, start, end, ranges)) {
			return true;
		}
	}
	return false;
}

export function deriveStepGroups<Item extends OrderedItem>(
	previous: ReadonlyArray<OrderedGroup>,
	final: ReadonlyArray<OrderedGroup>,
	entries: ReadonlyArray<OrderedEntry<Item>>,
	ranges: ReadonlyArray<OrderedRange>,
): Array<OrderedGroup> | null {
	const visible = new Map<string, {index: number; count: number}>();
	for (const {index, item} of entries) {
		if (item?.group != null) {
			if (visible.has(item.group.id)) {
				return null;
			}
			visible.set(item.group.id, {index, count: item.group.count});
		}
	}
	const order = mergeGroupOrder([
		final.map((group) => group.id),
		previous.map((group) => group.id),
		Array.from(visible.keys()),
	]);
	if (order === null) {
		return null;
	}
	const counts = new Map<string, number>(previous.map((group) => [group.id, group.count]));
	const finalCounts = new Map<string, number>(final.map((group) => [group.id, group.count]));
	for (const [id, header] of visible) {
		counts.set(id, header.count);
	}
	let position = 0;
	let hidden: Array<string> = [];
	for (const id of order) {
		const header = visible.get(id);
		if (header === undefined) {
			if ((counts.get(id) ?? 0) > 0) {
				hidden.push(id);
			}
			continue;
		}
		if (!fitHiddenGroups(hidden, counts, finalCounts, position, header.index, ranges)) {
			return null;
		}
		hidden = [];
		position = header.index + header.count + 1;
	}
	if (!fitHiddenGroups(hidden, counts, finalCounts, position, knownRowCount(entries, ranges), ranges)) {
		return null;
	}
	const groups = order.map((id) => ({id, count: counts.get(id) ?? 0})).filter((group) => group.count > 0);
	return isWindowConsistent(ranges, entries, groups) ? groups : null;
}

interface PrefixWindow<Item extends OrderedItem> {
	end: number;
	members: Map<string, Array<string>>;
	groupOf: Map<string, string>;
	items: Map<string, Item>;
	hidden: Map<string, number>;
}

function readPrefixWindow<Item extends OrderedItem>(window: OrderedWindow<Item>): PrefixWindow<Item> | null {
	const range = window.ranges[0];
	if (window.ranges.length !== 1 || range === undefined || range[0] !== 0) {
		return null;
	}
	const last = Math.min(range[1], getMemberListRowCount(window.groups) - 1);
	if (window.entries.length !== last + 1) {
		return null;
	}
	const members = new Map<string, Array<string>>(window.groups.map((group) => [group.id, []]));
	const groupOf = new Map<string, string>();
	const items = new Map<string, Item>();
	let groupId: string | null = null;
	for (const [position, {index, item}] of window.entries.entries()) {
		if (index !== position || item === null) {
			return null;
		}
		if (item.group != null) {
			groupId = item.group.id;
			continue;
		}
		const userId = entryUserId(item);
		const list = groupId === null ? undefined : members.get(groupId);
		if (userId === null || groupId === null || list === undefined || groupOf.has(userId)) {
			return null;
		}
		list.push(userId);
		groupOf.set(userId, groupId);
		items.set(userId, item);
	}
	const hidden = new Map<string, number>();
	for (const group of window.groups) {
		const count = group.count - members.get(group.id)!.length;
		if (count < 0) {
			return null;
		}
		hidden.set(group.id, count);
	}
	return {end: range[1], members, groupOf, items, hidden};
}

function insertInFinalOrder(list: Array<string>, userId: string, finalOrder: ReadonlyArray<string>): void {
	for (let cursor = finalOrder.indexOf(userId) - 1; cursor >= 0; cursor -= 1) {
		const position = list.indexOf(finalOrder[cursor]!);
		if (position !== -1) {
			list.splice(position + 1, 0, userId);
			return;
		}
	}
	list.unshift(userId);
}

function longestIncreasingRun(values: ReadonlyArray<number>): Set<number> {
	const tails: Array<number> = [];
	const parents: Array<number> = [];
	for (let index = 0; index < values.length; index += 1) {
		let low = 0;
		let high = tails.length;
		while (low < high) {
			const middle = (low + high) >>> 1;
			if (values[tails[middle]!]! < values[index]!) {
				low = middle + 1;
			} else {
				high = middle;
			}
		}
		parents[index] = low > 0 ? tails[low - 1]! : -1;
		tails[low] = index;
	}
	const kept = new Set<number>();
	for (let index = tails[tails.length - 1] ?? -1; index !== -1; index = parents[index]!) {
		kept.add(values[index]!);
	}
	return kept;
}

export function buildRevalidationSteps<Item extends OrderedItem>(
	shown: OrderedWindow<Item>,
	final: OrderedWindow<Item>,
	maxChangedRows: number,
): Array<OrderedStep<Item>> | null {
	const before = readPrefixWindow(shown);
	const after = readPrefixWindow(final);
	if (before === null || after === null || before.end !== after.end) {
		return null;
	}
	const order = mergeGroupOrder([final.groups.map((group) => group.id), shown.groups.map((group) => group.id)]);
	if (order === null) {
		return null;
	}
	const extendsPastWindow = (groupId: string | undefined) =>
		groupId !== undefined && (before.hidden.get(groupId) ?? 0) > 0;
	const removed = Array.from(before.groupOf.keys()).filter(
		(userId) => !after.groupOf.has(userId) && !extendsPastWindow(before.groupOf.get(userId)),
	);
	const arrivals = Array.from(after.groupOf.keys()).filter((userId) => {
		const from = before.groupOf.get(userId);
		return from !== after.groupOf.get(userId) && (from !== undefined || !extendsPastWindow(after.groupOf.get(userId)));
	});
	let changedRows = removed.length + arrivals.length;
	if (changedRows > maxChangedRows) {
		return null;
	}
	const members = new Map<string, Array<string>>(order.map((id) => [id, [...(before.members.get(id) ?? [])]]));
	const hidden = new Map<string, number>(order.map((id) => [id, before.hidden.get(id) ?? 0]));
	const groupOf = new Map(before.groupOf);
	const steps: Array<OrderedStep<Item>> = [];
	const itemFor = (userId: string): Item => after.items.get(userId) ?? before.items.get(userId)!;
	const recordStep = () => {
		const placed = new Set(groupOf.keys());
		const items: Array<Item | null> = [];
		for (const id of order) {
			const known = members.get(id)!;
			const tail = hidden.get(id)!;
			if (known.length + tail === 0 || items.length > after.end) {
				continue;
			}
			items.push({group: {id, count: known.length + tail}} as Item);
			for (const userId of known) {
				items.push(itemFor(userId));
			}
			const fill = (after.members.get(id) ?? []).filter((userId) => !placed.has(userId));
			for (let offset = 0; offset < tail && items.length <= after.end; offset += 1) {
				const userId = fill[offset];
				items.push(userId === undefined ? null : itemFor(userId));
			}
		}
		steps.push([{op: 'SYNC', range: [0, after.end], items: items.slice(0, after.end + 1)}]);
	};
	const take = (userId: string) => {
		const from = groupOf.get(userId);
		if (from !== undefined) {
			const list = members.get(from)!;
			list.splice(list.indexOf(userId), 1);
			groupOf.delete(userId);
		}
	};
	const place = (userId: string, groupId: string) => {
		insertInFinalOrder(members.get(groupId)!, userId, after.members.get(groupId) ?? []);
		groupOf.set(userId, groupId);
	};
	const finalGroupIds = new Set(final.groups.map((group) => group.id));
	const leavesGroup = (userId: string) => !finalGroupIds.has(before.groupOf.get(userId) ?? '');
	const removeAll = (userIds: ReadonlyArray<string>) => {
		if (userIds.length > 0) {
			userIds.forEach(take);
			recordStep();
		}
	};
	const arriveEach = (userIds: ReadonlyArray<string>) => {
		for (const userId of userIds) {
			take(userId);
			place(userId, after.groupOf.get(userId)!);
			recordStep();
		}
	};
	removeAll(removed.filter((userId) => !leavesGroup(userId)));
	arriveEach(arrivals.filter((userId) => !leavesGroup(userId)));
	for (const id of order) {
		const finalOrder = after.members.get(id) ?? [];
		const finalPosition = new Map(finalOrder.map((userId, position) => [userId, position]));
		const positions = members
			.get(id)!
			.filter((userId) => finalPosition.has(userId))
			.map((userId) => finalPosition.get(userId)!);
		const kept = longestIncreasingRun(positions);
		for (const position of [...positions].sort((left, right) => left - right)) {
			if (kept.has(position)) {
				continue;
			}
			changedRows += 1;
			if (changedRows > maxChangedRows) {
				return null;
			}
			take(finalOrder[position]!);
			place(finalOrder[position]!, id);
			recordStep();
		}
	}
	arriveEach(arrivals.filter(leavesGroup));
	removeAll(removed.filter(leavesGroup));
	return steps;
}

export function buildOrderedSyncOps<Item extends OrderedItem>(
	ranges: ReadonlyArray<OrderedRange>,
	entries: ReadonlyArray<OrderedEntry<Item>>,
	groups: ReadonlyArray<OrderedGroup>,
): Array<OrderedSyncOp<Item>> {
	const rowCount = getMemberListRowCount(groups);
	const byIndex = new Map<number, Item | null>();
	for (const entry of entries) {
		byIndex.set(entry.index, entry.item);
	}
	return ranges.map(([start, end]) => {
		const items: Array<Item | Record<string, never>> = [];
		const last = Math.min(end, rowCount - 1);
		for (let index = start; index <= last; index += 1) {
			items.push(byIndex.get(index) ?? {});
		}
		return {op: 'SYNC', range: [start, end], items};
	});
}
