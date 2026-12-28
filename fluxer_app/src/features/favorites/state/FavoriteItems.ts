// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {FavoriteItem, type FavoriteItemWire} from '@app/features/favorites/models/FavoriteItem';
import AttachmentUrlRefresher from '@app/features/messaging/state/AttachmentUrlRefresher';
import type {FavoriteKind, FavoritesStateResponse} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import {computed, makeAutoObservable, observableRef} from 'mobx';

export type FavoriteKindFilter = 'all' | FavoriteKind;
export const FAVORITE_SORTS = ['added', 'used', 'name', 'size'] as const;
export type FavoriteSort = (typeof FAVORITE_SORTS)[number];
export const FAVORITE_KIND_ORDER: ReadonlyArray<FavoriteKind> = ['image', 'gif', 'video', 'sticker', 'link', 'audio'];

type FavoritesLoadStatus = 'idle' | 'loading' | 'loaded';

function byFavoritedDesc(a: FavoriteItem, b: FavoriteItem): number {
	return b.favoritedAt - a.favoritedAt || b.id.localeCompare(a.id, 'en', {numeric: true});
}

function matchesKind(item: FavoriteItem, kind: FavoriteKindFilter): boolean {
	return kind === 'all' || item.kind === kind;
}

function queryScore(item: FavoriteItem, needle: string): number {
	const name = item.name.toLocaleLowerCase();
	if (name === needle) return 4;
	if (name.startsWith(needle)) return 3;
	const index = item.haystack.indexOf(needle);
	if (index === -1) return 0;
	const before = index === 0 ? '\n' : item.haystack[index - 1];
	return before === ' ' || before === '\n' || before === '-' || before === '_' ? 2 : 1;
}

function wireUrls(wire: FavoriteItemWire): Array<string | null> {
	const urls = [wire.url, wire.proxy_url];
	for (const format of Object.values(wire.media ?? {})) urls.push(format.src, format.proxy_src);
	return urls;
}

function compareSnowflakes(a: string, b: string): number {
	if (a.length !== b.length) return a.length - b.length;
	if (a === b) return 0;
	return a < b ? -1 : 1;
}

const nameCollator = new Intl.Collator(undefined, {sensitivity: 'base', numeric: true});

export function sortFavoriteItems(items: ReadonlyArray<FavoriteItem>, sort: FavoriteSort): Array<FavoriteItem> {
	const sorted = [...items];
	switch (sort) {
		case 'added':
			return sorted.sort(byFavoritedDesc);
		case 'used':
			return sorted.sort((a, b) => (b.lastUsedAt ?? 0) - (a.lastUsedAt ?? 0) || byFavoritedDesc(a, b));
		case 'name':
			return sorted.sort((a, b) => nameCollator.compare(a.name, b.name) || byFavoritedDesc(a, b));
		case 'size':
			return sorted.sort((a, b) => (b.size ?? 0) - (a.size ?? 0) || byFavoritedDesc(a, b));
	}
}

export function filterFavoriteItems(
	items: ReadonlyArray<FavoriteItem>,
	{kind, query}: {kind: FavoriteKindFilter; query: string},
): Array<FavoriteItem> {
	const needle = query.trim().toLocaleLowerCase();
	const pool = items.filter((item) => matchesKind(item, kind));
	if (needle.length === 0) return pool;
	const scored: Array<{item: FavoriteItem; score: number}> = [];
	for (const item of pool) {
		const score = queryScore(item, needle);
		if (score > 0) scored.push({item, score});
	}
	scored.sort((a, b) => b.score - a.score || b.item.rankAt - a.item.rankAt);
	return scored.map((entry) => entry.item);
}

class FavoriteItems {
	state: FavoritesStateResponse | null = null;
	status: FavoritesLoadStatus = 'idle';
	loadFailed = false;
	heldVersion: string | null = null;
	removedIds: ReadonlySet<string> = new Set();
	private byId: Map<string, FavoriteItem> = new Map();
	private optimisticByNonce: Map<string, string> = new Map();
	private changesDuringLoad: Map<string, FavoriteItemWire | null> | null = null;

	constructor() {
		makeAutoObservable<this, 'byId' | 'optimisticByNonce' | 'changesDuringLoad'>(
			this,
			{
				state: observableRef,
				byId: observableRef,
				removedIds: observableRef,
				optimisticByNonce: false,
				changesDuringLoad: false,
				items: computed({keepAlive: true}),
				keyIndex: computed({keepAlive: true}),
				kindCounts: computed({keepAlive: true}),
				presentKinds: computed({keepAlive: true}),
				oldestHeldId: computed({keepAlive: true}),
			},
			{autoBind: true},
		);
	}

	get items(): ReadonlyArray<FavoriteItem> {
		return [...this.byId.values()].sort(byFavoritedDesc);
	}

	get keyIndex(): ReadonlyMap<string, FavoriteItem> {
		const index = new Map<string, FavoriteItem>();
		for (const item of this.byId.values()) {
			for (const key of item.keys) {
				if (!index.has(key)) index.set(key, item);
			}
		}
		return index;
	}

	get mode(): FavoritesStateResponse['mode'] {
		return this.state?.mode ?? 'local';
	}

	get isComplete(): boolean {
		return this.mode === 'local';
	}

	get kindCounts(): ReadonlyMap<FavoriteKind, number> {
		const counts = new Map<FavoriteKind, number>();
		for (const item of this.byId.values()) counts.set(item.kind, (counts.get(item.kind) ?? 0) + 1);
		return counts;
	}

	get presentKinds(): ReadonlyArray<FavoriteKind> {
		const counts = this.kindCounts;
		return FAVORITE_KIND_ORDER.filter((kind) => (counts.get(kind) ?? 0) > 0);
	}

	get oldestHeldId(): string | null {
		let oldest: string | null = null;
		for (const item of this.byId.values()) {
			if (item.optimistic) continue;
			if (oldest === null || compareSnowflakes(item.id, oldest) < 0) oldest = item.id;
		}
		return oldest;
	}

	get total(): number {
		return this.isComplete ? this.byId.size : Math.max(this.state?.total ?? 0, this.byId.size);
	}

	get(itemId: string): FavoriteItem | null {
		return this.byId.get(itemId) ?? null;
	}

	findByKeys(keys: ReadonlyArray<string>): FavoriteItem | null {
		const index = this.keyIndex;
		for (const key of keys) {
			const item = index.get(key);
			if (item) return item;
		}
		return null;
	}

	setState(state: FavoritesStateResponse): void {
		this.state = state;
	}

	setStatus(status: FavoritesLoadStatus): void {
		this.status = status;
	}

	setLoadFailed(failed: boolean): void {
		this.loadFailed = failed;
	}

	beginLoad(): void {
		this.changesDuringLoad = new Map();
	}

	abandonLoad(): void {
		this.changesDuringLoad = null;
	}

	private noteChange(itemId: string, wire: FavoriteItemWire | null): void {
		this.changesDuringLoad?.set(itemId, wire);
	}

	replaceItems(wires: ReadonlyArray<FavoriteItemWire>, version: string): void {
		const next = new Map<string, FavoriteItem>();
		for (const wire of wires) next.set(wire.id, new FavoriteItem(wire));
		for (const tempId of this.optimisticByNonce.values()) {
			const temp = this.byId.get(tempId);
			if (temp) next.set(tempId, temp);
		}
		const removed = new Set<string>();
		for (const [itemId, wire] of this.changesDuringLoad ?? []) {
			if (wire === null) {
				next.delete(itemId);
				removed.add(itemId);
			} else {
				next.set(itemId, new FavoriteItem(wire));
			}
		}
		this.changesDuringLoad = null;
		this.byId = next;
		this.removedIds = removed;
		this.heldVersion = version;
		this.status = 'loaded';
		AttachmentUrlRefresher.prime(wires.flatMap(wireUrls));
	}

	upsertItems(wires: ReadonlyArray<FavoriteItemWire>, version: string | null): void {
		const next = new Map(this.byId);
		for (const wire of wires) {
			next.set(wire.id, new FavoriteItem(wire));
			this.noteChange(wire.id, wire);
		}
		this.byId = next;
		if (wires.some((wire) => this.removedIds.has(wire.id))) {
			const removed = new Set(this.removedIds);
			for (const wire of wires) removed.delete(wire.id);
			this.removedIds = removed;
		}
		if (version !== null) this.heldVersion = version;
	}

	removeItems(itemIds: ReadonlyArray<string>, version: string | null): void {
		const next = new Map(this.byId);
		let changed = false;
		for (const itemId of itemIds) {
			this.noteChange(itemId, null);
			if (next.delete(itemId)) changed = true;
		}
		if (changed) this.byId = next;
		this.removedIds = new Set([...this.removedIds, ...itemIds]);
		if (version !== null) this.heldVersion = version;
	}

	insertOptimistic(nonce: string, wire: FavoriteItemWire): void {
		this.optimisticByNonce.set(nonce, wire.id);
		const next = new Map(this.byId);
		next.set(wire.id, new FavoriteItem(wire, true));
		this.byId = next;
	}

	settleNonce(nonce: string, wire: FavoriteItemWire | null, version: string | null): void {
		const tempId = this.optimisticByNonce.get(nonce);
		this.optimisticByNonce.delete(nonce);
		const next = new Map(this.byId);
		if (tempId !== undefined) next.delete(tempId);
		if (wire !== null) {
			next.set(wire.id, new FavoriteItem(wire, false, tempId ?? wire.id));
			this.noteChange(wire.id, wire);
		}
		this.byId = next;
		if (version !== null) this.heldVersion = version;
	}

	hasNonce(nonce: string): boolean {
		return this.optimisticByNonce.has(nonce);
	}

	confirmedWires(): Array<FavoriteItemWire> {
		return this.items.filter((item) => !item.optimistic).map((item) => item.wire);
	}

	reset(): void {
		this.state = null;
		this.status = 'idle';
		this.loadFailed = false;
		this.heldVersion = null;
		this.byId = new Map();
		this.removedIds = new Set();
		this.optimisticByNonce = new Map();
		this.changesDuringLoad = null;
	}
}

const favoriteItems = new FavoriteItems();

ResettableStates.register(favoriteItems, () => favoriteItems.reset());

export default favoriteItems;

export function mergeFavoritesResults(
	local: ReadonlyArray<FavoriteItem>,
	remote: ReadonlyArray<FavoriteItem>,
): Array<FavoriteItem> {
	if (remote.length === 0) return [...local];
	const seen = new Set([...local.map((item) => item.id), ...favoriteItems.removedIds]);
	const merged = [...local];
	for (const item of remote) {
		if (seen.has(item.id)) continue;
		seen.add(item.id);
		merged.push(item);
	}
	return merged;
}
