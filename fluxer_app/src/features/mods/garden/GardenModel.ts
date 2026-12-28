// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	CROSS_NAME_COUNT,
	type Cross,
	clamp,
	KIND_INFO,
	MAX_SEED,
	type Parent,
	PLANT_KINDS,
	type PlantKind,
	seededRandom,
} from '@app/features/mods/garden/GardenGenes';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

export const WORLD_WIDTH = 2500;
export const POND = {x: 1500, z: 0.52, radiusX: 125, radiusZ: 0.25};
export const DECOR_KINDS = ['lamp', 'bench'] as const;
export type DecorKind = (typeof DECOR_KINDS)[number];

/** Planting stops here. The hard limits are higher, because two gardens that meet can add up to more. */
export const PLANT_LIMIT = 190;
export const CROSSING_LIMIT = 130;
export const DECOR_LIMIT = 40;
const HARD_PLANT_LIMIT = 400;
const HARD_DECOR_LIMIT = 80;
const REMOVED_LIMIT = 1000;

export const MAX_WET_MS = 26_000;
/** A wet plant grows this many times faster. */
export const WET_SPEED = 2.8;

const MAX_AGE_MS = 10 * 365 * 24 * 60 * 60 * 1000;
const MAX_REVISION = 1_000_000;
const MAX_EPOCH = 1_000_000;
const MAX_MESSAGE_CHARS = 14_000;
const PLANTS_PER_MESSAGE = 60;
const REMOVED_PER_MESSAGE = 500;
const ID_PATTERN = /^[a-z0-9]{1,12}$/;
const USER_ID_PATTERN = /^\d{0,20}$/;

interface Placed {
	id: string;
	x: number;
	/** How far down the hillside it stands, from 0 at the back to 1 at the front. */
	z: number;
	/** Goes up by one with every move, so that everyone agrees on which move came last. */
	revision: number;
	/** The user who put it there, or nothing for whatever was growing wild. */
	by: string;
}

export interface Plant extends Placed {
	kind: PlantKind;
	seed: number;
	plantedAt: number;
	/** Growth earned on top of time passing. Water counts in full at once, and `wetUntil` holds back the unused part. */
	bonusMs: number;
	wetUntil: number;
	cross: Cross | null;
}

export interface Decor extends Placed {
	kind: DecorKind;
}

export interface Garden {
	channelId: string;
	/** Goes up when someone starts the garden over. The highest one wins. */
	epoch: number;
	plants: Map<string, Plant>;
	decor: Map<string, Decor>;
	removed: Set<string>;
}

/** Any part of a garden. Merging parts in any order, any number of times, gives the same garden. */
export interface GardenPart {
	epoch: number;
	plants: ReadonlyArray<Plant>;
	decor: ReadonlyArray<Decor>;
	removed: ReadonlyArray<string>;
	/** The sender's whole garden in one number, on the last part of a full copy. */
	digest: number | null;
}

export function isDecorKind(value: unknown): value is DecorKind {
	return DECOR_KINDS.some((kind) => kind === value);
}

export function inPond(x: number, z: number, margin = 1): boolean {
	return ((x - POND.x) / POND.radiusX) ** 2 + ((z - POND.z) / POND.radiusZ) ** 2 < margin;
}

export function isFreeGround(x: number, z: number): boolean {
	return x > 40 && x < WORLD_WIDTH - 40 && z > -0.12 && z < 1.1 && !inPond(x, z, 1.1);
}

/** Rounded before it is stored, so that every copy of the garden holds exactly the same number. */
export function toPosition(x: number, z: number): {x: number; z: number} {
	return {
		x: Math.round(clamp(x, 30, WORLD_WIDTH - 30) * 10) / 10,
		z: Math.round(clamp(z, 0.03, 0.97) * 1000) / 1000,
	};
}

function hashText(text: string): number {
	let hash = 0x811c9dc5;
	for (let index = 0; index < text.length; index += 1) {
		hash = Math.imul(hash ^ text.charCodeAt(index), 0x01000193);
	}
	return hash >>> 0;
}

/** What was already growing there. It follows from the channel, so everyone in it starts with the same hillside. */
export function createGarden(channelId: string, epoch: number, now: number): Garden {
	const seed = hashText(`${channelId}:${epoch}`);
	const random = seededRandom(seed);
	const between = (min: number, max: number): number => min + random() * (max - min);
	const plants = new Map<string, Plant>();
	const decor = new Map<string, Decor>();
	const wildId = (): string => `w${epoch.toString(36)}x${(plants.size + decor.size).toString(36)}`;
	const addWild = (kind: PlantKind, x: number, z: number): void => {
		const id = wildId();
		plants.set(id, {
			id,
			kind,
			seed: Math.floor(random() * MAX_SEED),
			...toPosition(x, z),
			revision: 0,
			by: '',
			plantedAt: now,
			bonusMs: KIND_INFO[kind].growMs,
			wetUntil: 0,
			cross: null,
		});
	};
	const addDecor = (kind: DecorKind, x: number, z: number): void => {
		const id = wildId();
		decor.set(id, {id, kind, ...toPosition(x, z), revision: 0, by: ''});
	};
	const kinds: ReadonlyArray<PlantKind> = ['daisy', 'bell', 'spike', 'fern', 'daisy', 'cap', 'fern'];
	for (let attempt = 0; attempt < 30; attempt += 1) {
		const x = between(110, WORLD_WIDTH - 110);
		const z = between(0.04, 0.96);
		const kind = kinds[Math.floor(random() * kinds.length)] ?? 'daisy';
		const besideBench = Math.abs(x - 1010) < 75 && z > 0.1 && z < 0.55;
		const crowded = [...plants.values()].some((plant) => Math.hypot(plant.x - x, (plant.z - z) * 110) < 27);
		if (!inPond(x, z, 1.3) && !besideBench && !crowded) addWild(kind, x, z);
	}
	for (const x of [640, 1235, 2290]) addWild('tree', x, between(0.05, 0.2));
	addDecor('bench', 1010, 0.24);
	addDecor('lamp', 760, 0.3);
	addDecor('lamp', 1330, 0.72);
	return {channelId, epoch, plants, decor, removed: new Set()};
}

export function getWetness(plant: Plant, now: number): number {
	return Math.max(0, plant.wetUntil - now);
}

function getGrownMs(plant: Plant, now: number): number {
	return now - plant.plantedAt + plant.bonusMs - getWetness(plant, now) * (WET_SPEED - 1);
}

export function getGrowth(plant: Plant, now: number): number {
	return clamp(getGrownMs(plant, now) / KIND_INFO[plant.kind].growMs);
}

/** How long until it is fully grown, if it is left alone. */
export function getTimeLeft(plant: Plant, now: number): number {
	const needed = Math.max(0, KIND_INFO[plant.kind].growMs - getGrownMs(plant, now));
	const wet = getWetness(plant, now);
	return wet * WET_SPEED >= needed ? needed / WET_SPEED : needed - wet * (WET_SPEED - 1);
}

export function waterPlant(plant: Plant, addedMs: number, now: number): Plant {
	const wet = getWetness(plant, now);
	const wetter = Math.min(MAX_WET_MS, wet + addedMs);
	return {
		...plant,
		wetUntil: Math.round(now + wetter),
		bonusMs: Math.round(plant.bonusMs + Math.max(0, wetter - wet) * (WET_SPEED - 1)),
	};
}

export function feedPlant(plant: Plant, addedMs: number): Plant {
	return {...plant, bonusMs: Math.round(plant.bonusMs + addedMs)};
}

function movedLater(first: Placed, second: Placed): boolean {
	if (first.revision !== second.revision) return first.revision > second.revision;
	return first.x === second.x ? first.z > second.z : first.x > second.x;
}

function mergePlaced<T extends Placed>(mine: T, theirs: T): T {
	if (!movedLater(theirs, mine)) return mine;
	return {...mine, x: theirs.x, z: theirs.z, revision: theirs.revision};
}

function mergePlant(mine: Plant, theirs: Plant): Plant {
	const placed = mergePlaced(mine, theirs);
	const watered =
		theirs.bonusMs > mine.bonusMs || (theirs.bonusMs === mine.bonusMs && theirs.wetUntil > mine.wetUntil)
			? theirs
			: mine;
	const plantedAt = Math.min(mine.plantedAt, theirs.plantedAt);
	if (placed === mine && watered === mine && plantedAt === mine.plantedAt) return mine;
	return {...placed, plantedAt, bonusMs: watered.bonusMs, wetUntil: watered.wetUntil};
}

/** Which ones go is decided by their ids alone, so that everyone drops the same ones. */
function trimMap<T>(items: Map<string, T>, limit: number): Map<string, T> {
	if (items.size <= limit) return items;
	return new Map([...items].sort(([a], [b]) => (a < b ? -1 : 1)).slice(0, limit));
}

export function mergeGarden(garden: Garden, part: GardenPart, now: number): Garden {
	if (part.epoch < garden.epoch) return garden;
	const base = part.epoch > garden.epoch ? createGarden(garden.channelId, part.epoch, now) : garden;
	const plants = new Map(base.plants);
	const decor = new Map(base.decor);
	let removed = new Set([...base.removed, ...part.removed]);
	if (removed.size > REMOVED_LIMIT) removed = new Set([...removed].sort().slice(0, REMOVED_LIMIT));
	for (const plant of part.plants) {
		const mine = plants.get(plant.id);
		plants.set(plant.id, mine ? mergePlant(mine, plant) : plant);
	}
	for (const item of part.decor) {
		const mine = decor.get(item.id);
		decor.set(item.id, mine ? mergePlaced(mine, item) : item);
	}
	for (const id of removed) {
		plants.delete(id);
		decor.delete(id);
	}
	return {
		channelId: base.channelId,
		epoch: base.epoch,
		plants: trimMap(plants, HARD_PLANT_LIMIT),
		decor: trimMap(decor, HARD_DECOR_LIMIT),
		removed,
	};
}

/** Two gardens with the same digest hold the same things. Clock times are left out, because they never match exactly. */
export function digestGarden(garden: Garden): number {
	const lines = [
		...[...garden.plants.values()].map(
			(plant) => `${plant.id}:${plant.x}:${plant.z}:${plant.revision}:${plant.bonusMs}`,
		),
		...[...garden.decor.values()].map((item) => `${item.id}:${item.x}:${item.z}:${item.revision}`),
		...[...garden.removed].map((id) => `-${id}`),
	].sort();
	return hashText(`${garden.epoch}|${lines.join('|')}`);
}

function encodeCross({hue, hueShift, saturation, lightness, petals, size, name, parents}: Cross): Array<unknown> {
	const [first, second] = parents.map((parent) => [PLANT_KINDS.indexOf(parent.kind), parent.name]);
	return [hue, hueShift, saturation, lightness, petals, size, name, first, second];
}

/** Sends ages rather than clock times, because the clocks of two computers rarely agree. */
function encodePlant(plant: Plant, now: number): Array<unknown> {
	const {id, kind, seed, x, z, revision, by, plantedAt, bonusMs, cross} = plant;
	const fields = [
		id,
		PLANT_KINDS.indexOf(kind),
		seed,
		x,
		z,
		revision,
		by,
		Math.max(0, Math.round(now - plantedAt)),
		bonusMs,
		Math.round(getWetness(plant, now)),
	];
	return cross ? [...fields, encodeCross(cross)] : fields;
}

function encodeDecor({id, kind, x, z, revision, by}: Decor): Array<unknown> {
	return [id, DECOR_KINDS.indexOf(kind), x, z, revision, by];
}

export function encodePart(part: GardenPart, now: number): Record<string, unknown> {
	return {
		e: part.epoch,
		p: part.plants.map((plant) => encodePlant(plant, now)),
		d: part.decor.map(encodeDecor),
		x: part.removed,
		...(part.digest === null ? {} : {h: part.digest}),
	};
}

/** Splits a garden into parts that each fit in one message. */
export function splitGarden(garden: Garden): Array<GardenPart> {
	const {epoch} = garden;
	const plants = [...garden.plants.values()];
	const removed = [...garden.removed];
	const parts: Array<GardenPart> = [];
	// What was dug up goes first, so that nothing pops up only to vanish again.
	for (let start = 0; start < removed.length; start += REMOVED_PER_MESSAGE) {
		const slice = removed.slice(start, start + REMOVED_PER_MESSAGE);
		parts.push({epoch, plants: [], decor: [], removed: slice, digest: null});
	}
	for (let start = 0; start < plants.length; start += PLANTS_PER_MESSAGE) {
		const slice = plants.slice(start, start + PLANTS_PER_MESSAGE);
		parts.push({epoch, plants: slice, decor: [], removed: [], digest: null});
	}
	parts.push({epoch, plants: [], decor: [...garden.decor.values()], removed: [], digest: digestGarden(garden)});
	return parts;
}

function isWithin(value: unknown, min: number, max: number): value is number {
	return typeof value === 'number' && value >= min && value <= max;
}

function isIntegerWithin(value: unknown, min: number, max: number): value is number {
	return Number.isInteger(value) && isWithin(value, min, max);
}

function isId(value: unknown): value is string {
	return typeof value === 'string' && ID_PATTERN.test(value);
}

function decodePlaced(
	id: unknown,
	x: unknown,
	z: unknown,
	revision: unknown,
	by: unknown,
): Pick<Placed, 'id' | 'x' | 'z' | 'revision' | 'by'> | null {
	if (!isId(id) || !isWithin(x, 0, WORLD_WIDTH) || !isWithin(z, 0, 1)) return null;
	if (!isIntegerWithin(revision, 0, MAX_REVISION)) return null;
	if (typeof by !== 'string' || !USER_ID_PATTERN.test(by)) return null;
	return {id, ...toPosition(x, z), revision, by};
}

function decodeParent(value: unknown): Parent | null {
	if (!Array.isArray(value)) return null;
	const [kindIndex, name] = value as Array<unknown>;
	const kind = isIntegerWithin(kindIndex, 0, PLANT_KINDS.length - 1) ? PLANT_KINDS[kindIndex] : undefined;
	if (!kind || (name !== null && !isIntegerWithin(name, 0, CROSS_NAME_COUNT - 1))) return null;
	return {kind, name};
}

function decodeCross(value: unknown): Cross | null {
	if (!Array.isArray(value)) return null;
	const [hue, hueShift, saturation, lightness, petals, size, name, first, second] = value as Array<unknown>;
	const mother = decodeParent(first);
	const father = decodeParent(second);
	if (!isWithin(hue, 0, 360) || !isWithin(hueShift, -90, 90) || !isWithin(saturation, 0, 100)) return null;
	if (!isWithin(lightness, 0, 100) || !isIntegerWithin(petals, 5, 18) || !isWithin(size, 0.5, 1.6)) return null;
	if (!isIntegerWithin(name, 0, CROSS_NAME_COUNT - 1) || !mother || !father) return null;
	return {hue, hueShift, saturation, lightness, petals, size, name, parents: [mother, father]};
}

function decodePlant(value: unknown, now: number): Plant | null {
	if (!Array.isArray(value)) return null;
	const [id, kindIndex, seed, x, z, revision, by, age, bonusMs, wetMs, crossFields] = value as Array<unknown>;
	const placed = decodePlaced(id, x, z, revision, by);
	const kind = isIntegerWithin(kindIndex, 0, PLANT_KINDS.length - 1) ? PLANT_KINDS[kindIndex] : undefined;
	if (!placed || !kind || !isIntegerWithin(seed, 0, MAX_SEED)) return null;
	if (!isIntegerWithin(age, 0, MAX_AGE_MS) || !isIntegerWithin(bonusMs, 0, MAX_AGE_MS)) return null;
	if (!isIntegerWithin(wetMs, 0, MAX_WET_MS)) return null;
	const cross = crossFields === undefined ? null : decodeCross(crossFields);
	if (crossFields !== undefined && !cross) return null;
	return {...placed, kind, seed, plantedAt: now - age, bonusMs, wetUntil: wetMs > 0 ? now + wetMs : 0, cross};
}

function decodeDecor(value: unknown): Decor | null {
	if (!Array.isArray(value)) return null;
	const [id, kindIndex, x, z, revision, by] = value as Array<unknown>;
	const placed = decodePlaced(id, x, z, revision, by);
	const kind = isIntegerWithin(kindIndex, 0, DECOR_KINDS.length - 1) ? DECOR_KINDS[kindIndex] : undefined;
	return placed && kind ? {...placed, kind} : null;
}

function decodeList<T>(value: unknown, limit: number, decode: (item: unknown) => T | null): Array<T> | null {
	if (!Array.isArray(value) || value.length > limit) return null;
	const items: Array<T> = [];
	for (const entry of value as Array<unknown>) {
		const item = decode(entry);
		if (item === null) return null;
		items.push(item);
	}
	return items;
}

/** One bad entry spoils the whole part, because a client that follows the rules never sends one. */
export function decodePart(message: unknown, now: number): GardenPart | null {
	if (!isRecord(message) || !isIntegerWithin(message.e, 0, MAX_EPOCH)) return null;
	const plants = decodeList(message.p, HARD_PLANT_LIMIT, (item) => decodePlant(item, now));
	const decor = decodeList(message.d, HARD_DECOR_LIMIT, decodeDecor);
	const removed = decodeList(message.x, REMOVED_LIMIT, (item) => (isId(item) ? item : null));
	const digest = message.h === undefined ? null : message.h;
	if (!plants || !decor || !removed || (digest !== null && !isIntegerWithin(digest, 0, MAX_SEED))) return null;
	return {epoch: message.e, plants, decor, removed, digest};
}

export function parseMessage(text: string): Record<string, unknown> | null {
	if (text.length > MAX_MESSAGE_CHARS) return null;
	try {
		const message: unknown = JSON.parse(text);
		return isRecord(message) ? message : null;
	} catch {
		return null;
	}
}
