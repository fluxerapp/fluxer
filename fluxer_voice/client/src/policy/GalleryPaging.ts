// SPDX-License-Identifier: AGPL-3.0-or-later

export const GALLERY_SPEAKER_HOLD_MS = 5_000;

export interface GalleryTile {
	readonly key: string;
	readonly anchored: boolean;
	readonly speaking: boolean;
	readonly lastSpokeAtMs: number | null;
}

export interface GalleryPagingState {
	readonly slots: ReadonlyArray<string>;
	readonly heldUntilMs: ReadonlyMap<string, number>;
}

export interface GalleryPagingInput {
	readonly tiles: ReadonlyArray<GalleryTile>;
	readonly pageSize: number;
	readonly nowMs: number;
}

export interface GalleryPages {
	readonly pages: ReadonlyArray<ReadonlyArray<string>>;
	readonly state: GalleryPagingState;
	readonly wakeAtMs: number | null;
}

export const EMPTY_GALLERY_PAGING_STATE: GalleryPagingState = Object.freeze({
	slots: Object.freeze([]),
	heldUntilMs: new Map(),
});

function lastActivity(tile: GalleryTile, nowMs: number): number {
	if (tile.speaking) {
		return nowMs;
	}
	return tile.lastSpokeAtMs ?? Number.NEGATIVE_INFINITY;
}

function releaseAtMs(tile: GalleryTile, heldUntilMs: ReadonlyMap<string, number>): number {
	if (tile.speaking) {
		return Number.POSITIVE_INFINITY;
	}
	const spoke = tile.lastSpokeAtMs == null ? Number.NEGATIVE_INFINITY : tile.lastSpokeAtMs + GALLERY_SPEAKER_HOLD_MS;
	return Math.max(spoke, heldUntilMs.get(tile.key) ?? Number.NEGATIVE_INFINITY);
}

function evictionIndex(
	slots: ReadonlyArray<string>,
	byKey: ReadonlyMap<string, GalleryTile>,
	heldUntilMs: ReadonlyMap<string, number>,
	nowMs: number,
): number {
	let victim = -1;
	let victimActivity = Number.POSITIVE_INFINITY;
	for (let index = 0; index < slots.length; index += 1) {
		const tile = byKey.get(slots[index] as string);
		if (tile == null || releaseAtMs(tile, heldUntilMs) > nowMs) {
			continue;
		}
		const activity = lastActivity(tile, nowMs);
		if (activity <= victimActivity) {
			victim = index;
			victimActivity = activity;
		}
	}
	return victim;
}

function chunk(keys: ReadonlyArray<string>, size: number): Array<ReadonlyArray<string>> {
	const pages: Array<ReadonlyArray<string>> = [];
	for (let start = 0; start < keys.length; start += size) {
		pages.push(keys.slice(start, start + size));
	}
	return pages;
}

export function pageGallery(previous: GalleryPagingState, input: GalleryPagingInput): GalleryPages {
	const size = Math.max(1, Math.floor(Number.isFinite(input.pageSize) ? input.pageSize : 1));
	const {nowMs} = input;
	const byKey = new Map(input.tiles.map((tile) => [tile.key, tile] as const));
	const order = new Map(input.tiles.map((tile, index) => [tile.key, index] as const));
	const anchored = input.tiles
		.filter((tile) => tile.anchored)
		.map((tile) => tile.key)
		.slice(0, size);
	const anchoredSet = new Set(anchored);
	const heldUntilMs = new Map(
		[...previous.heldUntilMs].filter(([key, until]) => byKey.has(key) && !anchoredSet.has(key) && until > nowMs),
	);
	const capacity = size - anchored.length;
	const slots = previous.slots.filter((key) => byKey.has(key) && !anchoredSet.has(key));
	while (slots.length > capacity) {
		const victim = evictionIndex(slots, byKey, heldUntilMs, nowMs);
		slots.splice(victim === -1 ? slots.length - 1 : victim, 1);
	}
	const onFirstPage = new Set([...anchored, ...slots]);
	const candidates = input.tiles
		.filter((tile) => !onFirstPage.has(tile.key))
		.sort((left, right) => {
			if (left.speaking !== right.speaking) {
				return left.speaking ? -1 : 1;
			}
			if (left.speaking) {
				return (
					lastActivity(right, nowMs) - lastActivity(left, nowMs) ||
					(order.get(left.key) ?? 0) - (order.get(right.key) ?? 0)
				);
			}
			return (order.get(left.key) ?? 0) - (order.get(right.key) ?? 0);
		});
	let wakeAtMs: number | null = null;
	for (const candidate of candidates) {
		if (slots.length < capacity) {
			slots.push(candidate.key);
			onFirstPage.add(candidate.key);
			if (candidate.speaking) {
				heldUntilMs.set(candidate.key, nowMs + GALLERY_SPEAKER_HOLD_MS);
			}
			continue;
		}
		if (!candidate.speaking) {
			break;
		}
		const victim = evictionIndex(slots, byKey, heldUntilMs, nowMs);
		if (victim === -1) {
			for (const key of slots) {
				const tile = byKey.get(key);
				const release = tile == null ? nowMs : releaseAtMs(tile, heldUntilMs);
				if (Number.isFinite(release) && release > nowMs && (wakeAtMs == null || release < wakeAtMs)) {
					wakeAtMs = release;
				}
			}
			break;
		}
		const evicted = slots[victim] as string;
		onFirstPage.delete(evicted);
		heldUntilMs.delete(evicted);
		slots[victim] = candidate.key;
		onFirstPage.add(candidate.key);
		heldUntilMs.set(candidate.key, nowMs + GALLERY_SPEAKER_HOLD_MS);
	}
	const firstPage = [...anchored, ...slots];
	const rest = input.tiles.filter((tile) => !onFirstPage.has(tile.key)).map((tile) => tile.key);
	const pages = input.tiles.length === 0 ? [] : [firstPage, ...chunk(rest, size)];
	return {pages, state: {slots, heldUntilMs}, wakeAtMs};
}

export function clampGalleryPage(page: number, pageCount: number): number {
	if (pageCount <= 0 || !Number.isFinite(page)) {
		return 0;
	}
	return Math.max(0, Math.min(pageCount - 1, Math.floor(page)));
}
