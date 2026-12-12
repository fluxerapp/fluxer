// SPDX-License-Identifier: AGPL-3.0-or-later

export interface CountedSetFamily<K> {
	keyOf(item: K): string;
	same(left: K, right: K): boolean;
}

export interface CountedRecord<K> {
	item: K;
	count: number;
	me: boolean;
	knownMembers: ReadonlySet<string>;
	removedMembers: ReadonlySet<string>;
}

export type CountedMap<K> = ReadonlyMap<string, CountedRecord<K>>;

export interface CountedEntry<K> {
	item: K;
	count: number;
	me?: boolean;
}

export type CountedSetEvent<K> =
	| {type: 'hydrate'; entries: ReadonlyArray<CountedEntry<K>> | null | undefined; currentUserId?: string | null}
	| {type: 'add'; item: K; userId: string | null; isCurrentUser: boolean}
	| {type: 'remove'; item: K; userId: string | null; isCurrentUser: boolean}
	| {type: 'removeAll'}
	| {type: 'removeItem'; item: K}
	| {type: 'trackMembers'; item: K; userIds: ReadonlyArray<string>}
	| {type: 'setMine'; items: ReadonlyArray<K>};

const EMPTY_SET: ReadonlySet<string> = new Set();

export function emptyCountedMap<K>(): CountedMap<K> {
	return new Map();
}

function withRecord<K>(map: CountedMap<K>, key: string, record: CountedRecord<K> | null): CountedMap<K> {
	const next = new Map(map);
	if (record === null) {
		next.delete(key);
	} else {
		next.set(key, record);
	}
	return next;
}

function clamp(n: number): number {
	return Math.max(n, 0);
}

function addAnonymous<K>(map: CountedMap<K>, key: string, item: K): CountedMap<K> {
	const existing = map.get(key);
	if (!existing) {
		return withRecord(map, key, {item, count: 1, me: false, knownMembers: EMPTY_SET, removedMembers: EMPTY_SET});
	}
	return withRecord(map, key, {...existing, count: existing.count + 1});
}

function removeAnonymous<K>(map: CountedMap<K>, key: string): CountedMap<K> {
	const existing = map.get(key);
	if (!existing) return map;
	const count = clamp(existing.count - 1);
	if (count <= 0 && !existing.me) return withRecord(map, key, null);
	const knownMembers = existing.knownMembers.size > count ? EMPTY_SET : existing.knownMembers;
	return withRecord(map, key, {...existing, count, knownMembers});
}

function addToMap<K>(
	map: CountedMap<K>,
	family: CountedSetFamily<K>,
	item: K,
	userId: string | null,
	isCurrentUser: boolean,
): CountedMap<K> {
	const key = family.keyOf(item);
	if (userId === null) return addAnonymous(map, key, item);
	const existing = map.get(key);
	if (!existing) {
		return withRecord(map, key, {
			item,
			count: 1,
			me: isCurrentUser,
			knownMembers: new Set<string>([userId]),
			removedMembers: EMPTY_SET,
		});
	}
	let removedMembers = existing.removedMembers;
	if (removedMembers.has(userId)) {
		const next = new Set(removedMembers);
		next.delete(userId);
		removedMembers = next;
	}
	if (existing.knownMembers.has(userId)) {
		if ((isCurrentUser && !existing.me) || removedMembers !== existing.removedMembers) {
			return withRecord(map, key, {...existing, me: existing.me || isCurrentUser, removedMembers});
		}
		return map;
	}
	const members = new Set(existing.knownMembers);
	members.add(userId);
	return withRecord(map, key, {
		item: existing.item,
		count: existing.count + 1,
		me: existing.me || isCurrentUser,
		knownMembers: members,
		removedMembers,
	});
}

function removeFromMap<K>(
	map: CountedMap<K>,
	family: CountedSetFamily<K>,
	item: K,
	userId: string | null,
	isCurrentUser: boolean,
): CountedMap<K> {
	const key = family.keyOf(item);
	if (userId === null) return removeAnonymous(map, key);
	const existing = map.get(key);
	if (!existing) return map;
	if (existing.removedMembers.has(userId)) {
		if (!existing.knownMembers.has(userId) && !(isCurrentUser && existing.me)) return map;
		const members = new Set(existing.knownMembers);
		members.delete(userId);
		return withRecord(map, key, {
			...existing,
			me: isCurrentUser ? false : existing.me,
			knownMembers: members,
		});
	}
	const wasKnown = existing.knownMembers.has(userId);
	let nextCount = existing.count;
	let nextMe = existing.me;
	let nextMembers = existing.knownMembers;
	if (wasKnown) {
		const members = new Set(existing.knownMembers);
		members.delete(userId);
		nextMembers = members;
		nextCount = clamp(existing.count - 1);
		if (isCurrentUser) nextMe = false;
	} else if (isCurrentUser && existing.me) {
		nextCount = clamp(existing.count - 1);
		nextMe = false;
	} else if (!isCurrentUser) {
		nextCount = clamp(existing.count - 1);
	} else {
		return map;
	}
	if (nextCount <= 0) {
		return withRecord(map, key, null);
	}
	const removed = new Set(existing.removedMembers);
	removed.add(userId);
	return withRecord(map, key, {
		item: existing.item,
		count: nextCount,
		me: nextMe,
		knownMembers: nextMembers,
		removedMembers: removed,
	});
}

function hydrateMap<K>(
	map: CountedMap<K>,
	family: CountedSetFamily<K>,
	wire: ReadonlyArray<CountedEntry<K>> | null | undefined,
	currentUserId?: string | null,
): CountedMap<K> {
	if (!wire || wire.length === 0) {
		return map.size === 0 ? map : emptyCountedMap();
	}
	const next = new Map<string, CountedRecord<K>>();
	for (const entry of wire) {
		const wireCount = Math.max(0, Math.floor(entry.count ?? 0));
		if (wireCount === 0 && entry.me !== true) continue;
		const key = family.keyOf(entry.item);
		const wireMe = entry.me === true;
		const prev = map.get(key);
		if (!prev) {
			next.set(key, {
				item: entry.item,
				count: wireCount,
				me: wireMe,
				knownMembers: EMPTY_SET,
				removedMembers: EMPTY_SET,
			});
			continue;
		}
		const members = new Set<string>();
		for (const userId of prev.knownMembers) {
			if (!prev.removedMembers.has(userId)) members.add(userId);
		}
		const currentUserWasRemoved = currentUserId != null && prev.removedMembers.has(currentUserId);
		const pendingCurrentUserRemoval = currentUserWasRemoved && wireMe ? 1 : 0;
		const count = Math.max(clamp(wireCount - pendingCurrentUserRemoval), members.size);
		next.set(key, {
			item: entry.item,
			count,
			me: currentUserWasRemoved ? false : (entry.me ?? prev.me),
			knownMembers: members,
			removedMembers: prev.removedMembers,
		});
	}
	if (mapsEqual(family, map, next)) return map;
	return next;
}

function trackMembersInMap<K>(
	map: CountedMap<K>,
	family: CountedSetFamily<K>,
	item: K,
	userIds: ReadonlyArray<string>,
): CountedMap<K> {
	const key = family.keyOf(item);
	const existing = map.get(key);
	if (userIds.length === 0 || !existing) return map;
	let members: Set<string> | null = null;
	for (const userId of userIds) {
		if (existing.knownMembers.has(userId) || members?.has(userId)) continue;
		members ??= new Set(existing.knownMembers);
		members.add(userId);
	}
	if (members === null) return map;
	return withRecord(map, key, {...existing, count: Math.max(existing.count, members.size), knownMembers: members});
}

function setMineInMap<K>(
	map: CountedMap<K>,
	family: CountedSetFamily<K>,
	items: ReadonlyArray<K>,
	currentUserId: string | null | undefined,
): CountedMap<K> {
	const mine = new Map(items.map((item) => [family.keyOf(item), item]));
	let next: Map<string, CountedRecord<K>> | null = null;
	for (const [key, record] of map) {
		const me = mine.has(key);
		if (record.me === me) continue;
		next ??= new Map(map);
		if (!me && record.count <= 0) {
			next.delete(key);
			continue;
		}
		let knownMembers = record.knownMembers;
		if (!me && currentUserId != null && knownMembers.has(currentUserId)) {
			const members = new Set(knownMembers);
			members.delete(currentUserId);
			knownMembers = members;
		}
		next.set(key, {...record, me, knownMembers});
	}
	for (const [key, item] of mine) {
		if (map.has(key)) continue;
		next ??= new Map(map);
		next.set(key, {item, count: 0, me: true, knownMembers: EMPTY_SET, removedMembers: EMPTY_SET});
	}
	return next ?? map;
}

export function transitionCountedMap<K>(
	map: CountedMap<K>,
	family: CountedSetFamily<K>,
	event: CountedSetEvent<K>,
	currentUserId?: string | null,
): CountedMap<K> {
	switch (event.type) {
		case 'hydrate':
			return hydrateMap(map, family, event.entries, event.currentUserId ?? currentUserId);
		case 'add':
			return addToMap(map, family, event.item, event.userId, event.isCurrentUser);
		case 'remove':
			return removeFromMap(map, family, event.item, event.userId, event.isCurrentUser);
		case 'removeAll':
			return map.size === 0 ? map : emptyCountedMap();
		case 'removeItem': {
			const key = family.keyOf(event.item);
			return map.has(key) ? withRecord(map, key, null) : map;
		}
		case 'trackMembers':
			return trackMembersInMap(map, family, event.item, event.userIds);
		case 'setMine':
			return setMineInMap(map, family, event.items, currentUserId);
	}
}

function setsEqual(left: ReadonlySet<string>, right: ReadonlySet<string>): boolean {
	if (left.size !== right.size) return false;
	for (const id of left) {
		if (!right.has(id)) return false;
	}
	return true;
}

function mapsEqual<K>(family: CountedSetFamily<K>, a: CountedMap<K>, b: CountedMap<K>): boolean {
	if (a === b) return true;
	if (a.size !== b.size) return false;
	for (const [key, left] of a) {
		const right = b.get(key);
		if (!right) return false;
		if (left.count !== right.count || left.me !== right.me) return false;
		if (!family.same(left.item, right.item)) return false;
		if (!setsEqual(left.knownMembers, right.knownMembers)) return false;
		if (!setsEqual(left.removedMembers, right.removedMembers)) return false;
	}
	return true;
}
