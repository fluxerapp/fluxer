// SPDX-License-Identifier: AGPL-3.0-or-later

import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

const MINUTE_MS = 60 * 1000;
export const PLOT_COUNT = 6;
/** Each plot is planted this long after the one before it, so a call always has something new coming up. */
export const PLOT_STAGGER_MS = 2 * MINUTE_MS;
export const WATER_BONUS_MS = MINUTE_MS;
export const WATER_COOLDOWN_MS = 45 * 1000;
export const BUG_BONUS_MS = 2 * MINUTE_MS;
const BUGS_PER_PLANT = 2;
const MAX_WATERINGS = 100;
const MAX_GENERATION = 10_000;
const MAX_SEED = 2 ** 32 - 1;
const MAX_AGE_MS = 30 * 24 * 60 * MINUTE_MS;
const MAX_MESSAGE_CHARS = 2048;
const RARE_CHANCE = 0.06;
/** Every fourth seed in a plot is a rare one, so a long call is sure to find some. */
const RARE_EVERY = 4;
/** Two gardens this close together are the same garden, seen through a little network delay. */
const SAME_TIME_TOLERANCE_MS = 15_000;

const GROW_MINUTES = {
	carrot: 6,
	daisy: 8,
	poppy: 11,
	tulip: 14,
	tomato: 17,
	lavender: 20,
	sunflower: 25,
	pumpkin: 32,
	cherry: 45,
	moonflower: 20,
	goldenrose: 20,
} as const;

export type Species = keyof typeof GROW_MINUTES;
export const ALL_SPECIES = Object.keys(GROW_MINUTES) as ReadonlyArray<Species>;
export const RARE_SPECIES: ReadonlyArray<Species> = ['moonflower', 'goldenrose'];
const COMMON_SPECIES = ALL_SPECIES.filter((species) => !RARE_SPECIES.includes(species));
/** The first plant of a call is always one of these, so that short calls get to see something finish. */
const QUICK_SPECIES: ReadonlyArray<Species> = ['carrot', 'daisy'];
const NOT_FLOWERS: ReadonlyArray<Species> = ['carrot', 'tomato', 'pumpkin', 'cherry'];

export type GrowthStage = 'waiting' | 'seed' | 'sprout' | 'leafy' | 'budding' | 'ready';

export interface GardenPlot {
	/** Goes up by one every time the plot is picked and replanted. */
	generation: number;
	plantedAt: number;
	waterings: number;
	bugsShooed: number;
	/** Local only. Peers learn that a plot was watered from the count. */
	wateredAt: number;
}

export interface Garden {
	channelId: string;
	/** Decides what grows and when it rains. Everyone in a call settles on the same one. */
	seed: number;
	startedAt: number;
	plots: ReadonlyArray<GardenPlot>;
}

export interface PlotView {
	species: Species;
	stage: GrowthStage;
	growth: number;
	remainingMs: number;
	hasBug: boolean;
	canWater: boolean;
	/** Whether the plant has grown enough to tell what it is. */
	revealed: boolean;
}

export function createGarden(channelId: string, now: number, seed: number): Garden {
	return {
		channelId,
		seed,
		startedAt: now,
		plots: Array.from({length: PLOT_COUNT}, (_, index) => ({
			generation: 0,
			plantedAt: now + index * PLOT_STAGGER_MS,
			waterings: 0,
			bugsShooed: 0,
			wateredAt: 0,
		})),
	};
}

export function createSeed(): number {
	return Math.floor(Math.random() * (MAX_SEED + 1));
}

function hashUnit(text: string): number {
	let hash = 0x811c9dc5;
	for (let index = 0; index < text.length; index += 1) {
		hash = Math.imul(hash ^ text.charCodeAt(index), 0x01000193);
	}
	hash = Math.imul(hash ^ (hash >>> 16), 0x85ebca6b);
	hash = Math.imul(hash ^ (hash >>> 13), 0xc2b2ae35);
	return ((hash ^ (hash >>> 16)) >>> 0) / 2 ** 32;
}

function chooseFrom(choices: ReadonlyArray<Species>, key: string): Species {
	return choices[Math.floor(hashUnit(key) * choices.length)] ?? 'daisy';
}

/** Worked out from the seed, so everyone in the call sees the same plant without sending it. */
export function getSpecies(seed: number, plotIndex: number, generation: number): Species {
	const key = `${seed}:${plotIndex}:${generation}`;
	if (plotIndex === 0 && generation === 0) return chooseFrom(QUICK_SPECIES, key);
	const rare = generation % RARE_EVERY === RARE_EVERY - 1 || hashUnit(`rare:${key}`) < RARE_CHANCE;
	return chooseFrom(rare ? RARE_SPECIES : COMMON_SPECIES, key);
}

function getStage(growth: number): GrowthStage {
	if (growth >= 1) return 'ready';
	if (growth >= 0.7) return 'budding';
	if (growth >= 0.35) return 'leafy';
	return growth >= 0.08 ? 'sprout' : 'seed';
}

export function viewPlot(garden: Garden, index: number, now: number): PlotView | null {
	const plot = garden.plots[index];
	if (!plot) return null;
	const species = getSpecies(garden.seed, index, plot.generation);
	const age = now - plot.plantedAt;
	if (age < 0) {
		return {
			species,
			stage: 'waiting',
			growth: 0,
			remainingMs: -age,
			hasBug: false,
			canWater: false,
			revealed: false,
		};
	}
	const growMs = GROW_MINUTES[species] * MINUTE_MS;
	const grownMs = age + plot.waterings * WATER_BONUS_MS + plot.bugsShooed * BUG_BONUS_MS;
	const growth = Math.min(1, grownMs / growMs);
	const stage = getStage(growth);
	const growing = stage !== 'ready';
	// The first bug lands somewhere in the second quarter of the plant's life, the next one a third of it later.
	const bugShare =
		0.25 + plot.bugsShooed / 3 + 0.2 * hashUnit(`bug:${garden.seed}:${index}:${plot.generation}:${plot.bugsShooed}`);
	return {
		species,
		stage,
		growth,
		remainingMs: Math.max(0, growMs - grownMs),
		hasBug: growing && plot.bugsShooed < BUGS_PER_PLANT && age >= growMs * bugShare,
		canWater: growing && plot.waterings < MAX_WATERINGS && now - plot.wateredAt >= WATER_COOLDOWN_MS,
		revealed: !growing || stage === 'budding' || (stage === 'leafy' && NOT_FLOWERS.includes(species)),
	};
}

function changePlot(garden: Garden, index: number, changes: Partial<GardenPlot>): Garden {
	return {...garden, plots: garden.plots.map((plot, position) => (position === index ? {...plot, ...changes} : plot))};
}

export function waterPlot(garden: Garden, index: number, now: number): Garden {
	const plot = garden.plots[index];
	if (!plot || !viewPlot(garden, index, now)?.canWater) return garden;
	return changePlot(garden, index, {waterings: plot.waterings + 1, wateredAt: now});
}

export function shooBug(garden: Garden, index: number, now: number): Garden {
	const plot = garden.plots[index];
	if (!plot || !viewPlot(garden, index, now)?.hasBug) return garden;
	return changePlot(garden, index, {bugsShooed: plot.bugsShooed + 1});
}

export function pickPlot(garden: Garden, index: number, now: number): Garden {
	const plot = garden.plots[index];
	if (!plot || viewPlot(garden, index, now)?.stage !== 'ready') return garden;
	return changePlot(garden, index, {
		generation: plot.generation + 1,
		plantedAt: now,
		waterings: 0,
		bugsShooed: 0,
		wateredAt: 0,
	});
}

export type Reward = 'butterflies' | 'rainbow' | 'gnome';

/** Unlocked by everything the call has picked together, and shown to everyone in it. */
export const REWARDS: ReadonlyArray<{reward: Reward; picks: number}> = [
	{reward: 'butterflies', picks: 3},
	{reward: 'rainbow', picks: 8},
	{reward: 'gnome', picks: 15},
];

export function countPicks(garden: Garden): number {
	return garden.plots.reduce((total, plot) => total + plot.generation, 0);
}

export type SkyPhase = 'day' | 'sunset' | 'night' | 'dawn';

const DAY_LENGTH_MS = 24 * MINUTE_MS;
const WEATHER_SPELL_MS = 4 * MINUTE_MS;
const RAIN_CHANCE = 0.25;

/** A day in the garden lasts 24 minutes. It follows the garden's age, so the whole call shares one sky. */
export function getSky(garden: Garden, now: number): {phase: SkyPhase; raining: boolean} {
	const age = Math.max(0, now - garden.startedAt);
	const hour = (age % DAY_LENGTH_MS) / MINUTE_MS;
	const spell = Math.floor(age / WEATHER_SPELL_MS);
	let phase: SkyPhase = 'day';
	if (hour >= 22) phase = 'dawn';
	else if (hour >= 14) phase = 'night';
	else if (hour >= 12) phase = 'sunset';
	return {phase, raining: spell > 0 && hashUnit(`rain:${garden.seed}:${spell}`) < RAIN_CHANCE};
}

function mergePlot(mine: GardenPlot, theirs: GardenPlot, now: number): GardenPlot {
	if (theirs.generation > mine.generation) return theirs;
	if (theirs.generation < mine.generation) return mine;
	return {
		generation: mine.generation,
		plantedAt: Math.min(mine.plantedAt, theirs.plantedAt),
		waterings: Math.max(mine.waterings, theirs.waterings),
		bugsShooed: Math.max(mine.bugsShooed, theirs.bugsShooed),
		wateredAt: theirs.waterings > mine.waterings ? now : mine.wateredAt,
	};
}

/** The older garden keeps its seed. Two that began together cannot tell which is older, so the lower seed wins. */
function mergeSeed(mine: Garden, theirs: Garden): number {
	const difference = theirs.startedAt - mine.startedAt;
	if (Math.abs(difference) <= SAME_TIME_TOLERANCE_MS) return Math.min(mine.seed, theirs.seed);
	return difference < 0 ? theirs.seed : mine.seed;
}

/** Keeps the furthest progress from both sides, so the order that messages arrive in does not matter. */
export function mergeGardens(mine: Garden, theirs: Garden, now: number): Garden {
	return {
		channelId: mine.channelId,
		seed: mergeSeed(mine, theirs),
		startedAt: Math.min(mine.startedAt, theirs.startedAt),
		plots: mine.plots.map((plot, index) => {
			const other = theirs.plots[index];
			return other ? mergePlot(plot, other, now) : plot;
		}),
	};
}

/** Whether `theirs` already holds everything in `mine`, in which case there is nothing worth sending back. */
export function coversGarden(theirs: Garden, mine: Garden): boolean {
	if (theirs.startedAt - mine.startedAt > SAME_TIME_TOLERANCE_MS) return false;
	if (mergeSeed(mine, theirs) !== theirs.seed) return false;
	return mine.plots.every((plot, index) => {
		const other = theirs.plots[index];
		if (!other || other.generation < plot.generation) return false;
		if (other.generation > plot.generation) return true;
		return (
			other.waterings >= plot.waterings &&
			other.bugsShooed >= plot.bugsShooed &&
			other.plantedAt - plot.plantedAt <= SAME_TIME_TOLERANCE_MS
		);
	});
}

/** Sends ages rather than clock times, because the clocks of two computers rarely agree. */
export function encodeGarden(garden: Garden, now: number): string {
	return JSON.stringify({
		v: 1,
		c: garden.channelId,
		s: garden.seed,
		a: Math.max(0, Math.floor(now - garden.startedAt)),
		p: garden.plots.map((plot) => [plot.generation, Math.floor(now - plot.plantedAt), plot.waterings, plot.bugsShooed]),
	});
}

function isIntegerWithin(value: unknown, min: number, max: number): value is number {
	return Number.isInteger(value) && (value as number) >= min && (value as number) <= max;
}

export function decodeGarden(text: string, channelId: string, now: number): Garden | null {
	if (text.length > MAX_MESSAGE_CHARS) return null;
	let message: unknown;
	try {
		message = JSON.parse(text);
	} catch {
		return null;
	}
	if (!isRecord(message) || message.v !== 1 || message.c !== channelId) return null;
	if (!isIntegerWithin(message.s, 0, MAX_SEED) || !isIntegerWithin(message.a, 0, MAX_AGE_MS)) return null;
	if (!Array.isArray(message.p) || message.p.length !== PLOT_COUNT) return null;
	const plots: Array<GardenPlot> = [];
	for (const entry of message.p as Array<unknown>) {
		if (!Array.isArray(entry)) return null;
		const [generation, age, waterings, bugsShooed] = entry as Array<unknown>;
		if (!isIntegerWithin(generation, 0, MAX_GENERATION)) return null;
		if (!isIntegerWithin(age, -PLOT_COUNT * PLOT_STAGGER_MS, MAX_AGE_MS)) return null;
		if (!isIntegerWithin(waterings, 0, MAX_WATERINGS)) return null;
		if (!isIntegerWithin(bugsShooed, 0, BUGS_PER_PLANT)) return null;
		plots.push({generation, plantedAt: now - age, waterings, bugsShooed, wateredAt: 0});
	}
	return {channelId, seed: message.s, startedAt: now - message.a, plots};
}
