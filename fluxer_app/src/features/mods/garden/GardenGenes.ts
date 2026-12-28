// SPDX-License-Identifier: AGPL-3.0-or-later

export const PLANT_KINDS = ['daisy', 'bell', 'spike', 'fern', 'cap', 'tree'] as const;
export type PlantKind = (typeof PLANT_KINDS)[number];

interface KindInfo {
	name: string;
	hint: string;
	growMs: number;
	/** Whether the moths visit it. */
	crosses: boolean;
}

export const KIND_INFO: Record<PlantKind, KindInfo> = {
	daisy: {name: 'Star daisy', hint: 'every one opens a little different', growMs: 30_000, crosses: true},
	bell: {name: 'Moonbell', hint: 'glows once it gets dark', growMs: 35_000, crosses: true},
	spike: {name: 'Skyspire', hint: 'tall, and hums when you brush it', growMs: 35_000, crosses: true},
	fern: {name: 'Curl fern', hint: 'unrolls as it grows', growMs: 25_000, crosses: false},
	cap: {name: 'Glowcap', hint: 'lights up at night', growMs: 22_000, crosses: false},
	tree: {name: 'Drift tree', hint: 'slow to grow, and drops petals for good', growMs: 900_000, crosses: false},
};

/** What makes one plant look different from the next of its kind. */
export interface Genes {
	kind: PlantKind;
	height: number;
	hue: number;
	hueShift: number;
	saturation: number;
	lightness: number;
	petals: number;
	petalShape: number;
	size: number;
	bow: number;
	seed: number;
}

/** The genes that a moth's crossing changes, sent along because the parents may be dug up later. */
export interface Cross {
	hue: number;
	hueShift: number;
	saturation: number;
	lightness: number;
	petals: number;
	size: number;
	/** An index rather than text, so that nobody in a call can put words of their own in someone's garden. */
	name: number;
	parents: readonly [Parent, Parent];
}

export interface Parent {
	kind: PlantKind;
	name: number | null;
}

export const MAX_SEED = 2 ** 32 - 1;
const HUES = [348, 14, 40, 268, 205, 312, 190, 55];
const HEIGHTS: Record<PlantKind, readonly [number, number]> = {
	daisy: [62, 120],
	bell: [80, 125],
	spike: [120, 175],
	fern: [58, 86],
	cap: [30, 58],
	tree: [215, 285],
};
const FIRST_NAMES = [
	'Ember',
	'Frost',
	'Dusk',
	'Honey',
	'Velvet',
	'Static',
	'Comet',
	'Hush',
	'Signal',
	'Copper',
	'Rime',
	'Lull',
];
const LAST_NAMES: Partial<Record<PlantKind, ReadonlyArray<string>>> = {
	daisy: ['star', 'daisy', 'eye'],
	bell: ['bell', 'chime', 'lantern'],
	spike: ['spire', 'plume', 'torch'],
};
const LAST_NAME_COUNT = 3;
export const CROSS_NAME_COUNT = FIRST_NAMES.length * LAST_NAME_COUNT;

export type Random = () => number;

/** The same seed always gives the same numbers, so a plant looks alike to everyone without being described. */
export function seededRandom(seed: number): Random {
	let state = seed | 0;
	return () => {
		state = (state + 0x6d2b79f5) | 0;
		let mixed = Math.imul(state ^ (state >>> 15), 1 | state);
		mixed = (mixed + Math.imul(mixed ^ (mixed >>> 7), 61 | mixed)) ^ mixed;
		return ((mixed ^ (mixed >>> 14)) >>> 0) / 2 ** 32;
	};
}

export function randomSeed(): number {
	return Math.floor(Math.random() * (MAX_SEED + 1));
}

export function clamp(value: number, min = 0, max = 1): number {
	return Math.max(min, Math.min(max, value));
}

export function mix(from: number, to: number, share: number): number {
	return from + (to - from) * share;
}

export function getGenes(kind: PlantKind, seed: number, cross: Cross | null): Genes {
	const random = seededRandom(seed);
	const between = (min: number, max: number): number => min + random() * (max - min);
	const genes: Genes = {
		kind,
		height: between(...HEIGHTS[kind]),
		hue: (HUES[Math.floor(random() * HUES.length)] ?? 348) + between(-8, 8),
		hueShift: between(-45, 45),
		saturation: between(55, 88),
		lightness: between(62, 80),
		petals: Math.round(between(6, 14)),
		petalShape: Math.floor(random() * 3),
		size: between(0.85, 1.25),
		bow: between(-0.28, 0.28),
		seed,
	};
	if (!cross) return genes;
	const {hue, hueShift, saturation, lightness, petals, size} = cross;
	return {...genes, hue, hueShift, saturation, lightness, petals, size};
}

function round(value: number, places = 2): number {
	return Number(value.toFixed(places));
}

/** The colour lands between the parents, going the short way around the wheel, with a little surprise. */
function crossHue(first: number, second: number): number {
	const difference = ((second - first + 540) % 360) - 180;
	return first + difference * mix(0.3, 0.7, Math.random()) + mix(-26, 26, Math.random());
}

export function crossGenes(first: Genes, second: Genes, parents: readonly [Parent, Parent]): Cross {
	const vary = (a: number, b: number, down: number, up: number): number => (a + b) / 2 + mix(down, up, Math.random());
	return {
		hue: round((crossHue(first.hue, second.hue) + 720) % 360),
		hueShift: round(clamp(vary(first.hueShift, second.hueShift, -40, 40), -90, 90)),
		saturation: round(clamp(vary(first.saturation, second.saturation, -6, 14), 50, 95)),
		lightness: round(clamp(vary(first.lightness, second.lightness, -8, 8), 55, 82)),
		petals: clamp(Math.round(vary(first.petals, second.petals, -3, 4)), 5, 18),
		size: round(clamp(vary(first.size, second.size, -0.05, 0.22), 0.8, 1.5)),
		name: Math.floor(Math.random() * CROSS_NAME_COUNT),
		parents,
	};
}

export function plantName(kind: PlantKind, crossName: number | null): string {
	const last = LAST_NAMES[kind];
	if (crossName === null || !last) return KIND_INFO[kind].name;
	return `${FIRST_NAMES[Math.floor(crossName / LAST_NAME_COUNT)] ?? ''}${last[crossName % LAST_NAME_COUNT] ?? ''}`;
}
