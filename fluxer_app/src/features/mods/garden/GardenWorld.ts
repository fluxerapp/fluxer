// SPDX-License-Identifier: AGPL-3.0-or-later

import CallGarden, {type MothFlight} from '@app/features/mods/garden/CallGarden';
import {hsl} from '@app/features/mods/garden/GardenArt';
import {GardenAudio} from '@app/features/mods/garden/GardenAudio';
import {createSpeech, type Speech, speechTimeLeft} from '@app/features/mods/garden/GardenBubbles';
import {
	clamp,
	crossGenes,
	type Genes,
	getGenes,
	KIND_INFO,
	mix,
	PLANT_KINDS,
	type PlantKind,
	plantName,
	seededRandom,
} from '@app/features/mods/garden/GardenGenes';
import {
	CROSSING_LIMIT,
	DECOR_LIMIT,
	type Decor,
	type DecorKind,
	type Garden,
	getGrowth,
	getWetness,
	inPond,
	isDecorKind,
	isFreeGround,
	PLANT_LIMIT,
	type Plant,
	POND,
	WORLD_WIDTH,
} from '@app/features/mods/garden/GardenModel';
import Progress from '@app/features/mods/quest/Progress';

/** World units from the back of the hillside to the front, and of bare earth below it. */
export const BAND = 125;
export const EARTH = 88;
export const GRASS_ROWS = 6;
export const GRASS_TONES = 3;
const BLADES = 1500;
const HOUR_SECONDS = 150;
const HOURS = 4;
const GRAVITY = 900;
const WALK_SPEED = 185;
const STROLL_SPEED = 110;
const JUMP_SPEED = 330;
const POSE_INTERVAL = 0.1;
const POSE_HEARTBEAT = 3;
const MEMBERS_INTERVAL = 0.25;
const WATER_INTERVAL = 0.25;
const MOTH_INTERVAL = 9;
const WATER_PER_DROP_MS = 900;
/** Growth that a plant gets from each word that drifts over to it while someone talks. */
const TALK_MS = 1000;
const RAIN_WET_MS = 8000;
const MAX_DROPS = 420;
const MAX_SPECKS = 500;
const DECOR_GAP: Record<DecorKind, number> = {lamp: 150, bench: 110};
const MINT = '#58d1b0';

export type Tool = 'hand' | 'water' | 'dig' | PlantKind | DecorKind;

export interface Member {
	id: string;
	name: string;
	color: string;
	talking: boolean;
	isMe: boolean;
}

export interface WorldHost {
	getMembers: () => ReadonlyArray<Member>;
	showHint: (text: string) => void;
	showNews: (text: string) => void;
	calm: boolean;
}

export interface Flora {
	plant: Plant;
	genes: Genes;
	growth: number;
	bend: number;
	velocity: number;
	phase: number;
	singAt: number;
	ripe: boolean;
}

interface Errand {
	kind: 'stroll' | 'sit' | 'hop';
	x: number;
	z: number;
	arrived: boolean;
	timer: number;
}

export interface Gardener {
	id: string;
	name: string;
	color: string;
	isMe: boolean;
	x: number;
	z: number;
	y: number;
	velocityX: number;
	velocityZ: number;
	velocityY: number;
	facing: 1 | -1;
	step: number;
	talking: boolean;
	/** How brightly the ring around someone who is talking glows. */
	level: number;
	sitting: boolean;
	watering: boolean;
	wave: number;
	jumps: number;
	stuckFor: number;
	errand: Errand | null;
	speech: Speech | null;
}

export interface Blade {
	x: number;
	z: number;
	height: number;
	phase: number;
	lean: number;
	bend: number;
	push: number;
}

export interface Drop {
	x: number;
	z: number;
	y: number;
	velocityX: number;
	velocityY: number;
	waters: boolean;
}

export interface Speck {
	x: number;
	z: number;
	y: number;
	velocityX: number;
	velocityY: number;
	age: number;
	life: number;
	color: string;
	radius: number;
	gravity: number;
	kind: 'dust' | 'petal' | 'word';
	target: string | null;
	mine: boolean;
}

export interface Toss {
	kind: PlantKind;
	x: number;
	z: number;
	fromX: number;
	fromZ: number;
	fromY: number;
	progress: number;
	seconds: number;
}

export interface Moth {
	x: number;
	z: number;
	y: number;
	hue: number;
	phase: number;
	first: string;
	second: string;
	target: string | null;
	restedFor: number;
	leavingFor: number;
	/** Only one garden in the call plants what the moths bring. The rest just watch. */
	mine: boolean;
}

export interface Ripple {
	x: number;
	z: number;
	age: number;
}

export interface Held {
	id: string;
	x: number;
	z: number;
	lift: number;
}

export type Thing = Flora | Decor;

export function isFlora(thing: Thing): thing is Flora {
	return 'genes' in thing;
}

export function thingId(thing: Thing): string {
	return isFlora(thing) ? thing.plant.id : thing.id;
}

function isPlantKind(value: Tool): value is PlantKind {
	return PLANT_KINDS.some((kind) => kind === value);
}

function between(min: number, max: number): number {
	return min + Math.random() * (max - min);
}

function pickOne<T>(items: ReadonlyArray<T>): T | undefined {
	return items[Math.floor(Math.random() * items.length)];
}

function growBlades(): Array<Blade> {
	const random = seededRandom(7);
	const blades: Array<Blade> = [];
	for (let index = 0; index < BLADES; index += 1) {
		const x = random() * WORLD_WIDTH * 1.2 - WORLD_WIDTH * 0.1;
		const z = random();
		const height = 9 + random() * 15;
		const phase = random() * Math.PI * 2;
		const lean = (random() - 0.5) * 8;
		if (!inPond(x, z, 1.12)) blades.push({x, z, height, phase, lean, bend: 0, push: 0});
	}
	return blades;
}

const KEY_MOVES: Record<string, 'left' | 'right' | 'up' | 'down' | 'jump'> = {
	arrowleft: 'left',
	a: 'left',
	arrowright: 'right',
	d: 'right',
	arrowup: 'up',
	w: 'up',
	arrowdown: 'down',
	s: 'down',
	' ': 'jump',
};

/** Everything that moves. What is planted lives in `CallGarden`, and this only ever reads it or asks it for changes. */
export class GardenWorld {
	readonly audio = new GardenAudio();
	width = 0;
	height = 0;
	scale = 1;
	camera = 950;
	time = 0;
	now = Date.now();
	hour = 0;
	/** The time of day someone picked for themselves, or nothing to let the days go by. */
	fixedHour: number | null = null;
	alwaysShowTimes = false;
	tool: Tool = 'hand';
	flora = new Map<string, Flora>();
	decor: ReadonlyArray<Decor> = [];
	gardeners: Array<Gardener> = [];
	drops: Array<Drop> = [];
	specks: Array<Speck> = [];
	tosses: Array<Toss> = [];
	moths: Array<Moth> = [];
	ripples: Array<Ripple> = [];
	held: Held | null = null;
	hovered: string | null = null;
	pointer = {x: -99, y: -99, velocityX: 0, down: false, startX: 0, startY: 0, movedAt: 0};
	readonly blades = growBlades();
	readonly bladeRows: ReadonlyArray<ReadonlyArray<ReadonlyArray<Blade>>>;
	private readonly host: WorldHost;
	private readonly unlistenMoths: () => void;
	private garden: Garden | null = null;
	private look = 0;
	private goal: {x: number; z: number} | null = null;
	private readonly keys = new Set<string>();
	private altHeld = false;
	private pressed: string | null = null;
	private lastPlantedX = 0;
	private grazeAt = 0;
	private readonly pendingWater = new Map<string, number>();
	private sincePose = 0;
	private sinceMembers = MEMBERS_INTERVAL;
	private sinceWater = 0;
	private sinceMoths = 0;
	private lastPose = '';

	constructor(host: WorldHost) {
		this.host = host;
		this.hour = this.sharedHour();
		this.bladeRows = Array.from({length: GRASS_ROWS}, (_, row) =>
			Array.from({length: GRASS_TONES}, (_unused, tone) =>
				this.blades.filter((blade, index) => Math.floor(blade.z * GRASS_ROWS) === row && index % GRASS_TONES === tone),
			),
		);
		this.unlistenMoths = CallGarden.onMoths((flight) => this.sendOffMoth(flight, false));
	}

	dispose(): void {
		this.unlistenMoths();
		this.flushWater();
		this.audio.close();
	}

	resize(width: number, height: number): void {
		this.width = width;
		this.height = height;
		this.scale = Math.max(clamp(height / 690, 0.62, 1.2), width / WORLD_WIDTH);
	}

	/* Where things are on screen */

	baseY(x: number): number {
		const hill = 34 + 26 * Math.sin(x * 0.0031) + 13 * Math.sin(x * 0.0083 + 1);
		return this.height - (BAND + EARTH + hill) * this.scale;
	}

	screenX(x: number): number {
		return (x - this.camera) * this.scale + this.width / 2;
	}

	screenY(x: number, z: number, y = 0): number {
		return this.baseY(x) + (z * BAND - y) * this.scale;
	}

	/** Things at the front of the hillside are drawn a little larger. */
	sizeAt(z: number): number {
		return this.scale * (0.8 + 0.34 * z);
	}

	groundAt(screenX: number, screenY: number): {x: number; z: number} {
		const x = (screenX - this.width / 2) / this.scale + this.camera;
		return {x, z: (screenY - this.baseY(x)) / (BAND * this.scale)};
	}

	wind(x: number): number {
		const strength = (this.host.calm ? 0.35 : 1) * (this.raining ? 1.9 : 1);
		return strength * (Math.sin(this.time * 0.9 + x * 0.006) + 0.6 * Math.sin(this.time * 1.7 + x * 0.013));
	}

	get raining(): boolean {
		return this.now < CallGarden.rainUntil;
	}

	get showTimes(): boolean {
		return this.altHeld || this.alwaysShowTimes;
	}

	get me(): Gardener | null {
		return this.gardeners.find((gardener) => gardener.isMe) ?? null;
	}

	get hoveredThing(): Thing | null {
		return this.getThing(this.held?.id ?? this.hovered);
	}

	nameOf(userId: string): string | null {
		return this.gardeners.find((gardener) => gardener.id === userId)?.name ?? null;
	}

	getThing(id: string | null): Thing | null {
		if (id === null) return null;
		return this.flora.get(id) ?? this.decor.find((item) => item.id === id) ?? null;
	}

	placeOf(thing: Thing): {x: number; z: number; lift: number} {
		const {id, x, z} = isFlora(thing) ? thing.plant : thing;
		return this.held?.id === id ? this.held : {x, z, lift: 0};
	}

	/** Whatever stands in the way of a new lantern or bench. */
	findCrowding(kind: DecorKind, x: number, z: number, exceptId: string | null): Decor | null {
		const isClose = (item: Decor): boolean =>
			item.id !== exceptId &&
			Math.hypot(item.x - x, (item.z - clamp(z, 0.03, 0.97)) * 90) < (item.kind === kind ? DECOR_GAP[kind] : 40);
		return this.decor.find(isClose) ?? null;
	}

	/* What people do */

	chooseTool(tool: Tool): void {
		this.audio.wake();
		this.tool = tool;
		this.audio.chime(520, 0.03, 0.3);
	}

	say(userId: string, text: string): void {
		const gardener = this.gardeners.find((other) => other.id === userId);
		if (gardener) gardener.speech = createSpeech(text, this.time);
	}

	pointerDown(x: number, y: number): void {
		this.audio.wake();
		this.pointer = {x, y, velocityX: 0, down: true, startX: x, startY: y, movedAt: performance.now()};
		if (this.tool !== 'hand') {
			this.useTool(x, y, true);
			return;
		}
		const ground = this.groundAt(x, y);
		const thing = this.findThing(x, y);
		const friend = this.gardeners.find(
			(other) =>
				!other.isMe &&
				Math.abs(this.screenX(other.x) - x) < 20 * this.scale &&
				Math.abs(this.screenY(other.x, other.z, 26) - y) < 34 * this.scale,
		);
		if (friend) {
			friend.wave = 1.4;
			this.audio.chime(523, 0.05, 0.5);
			this.audio.chime(784, 0.04, 0.7);
			this.pointer.down = false;
		} else if (thing) {
			this.pressed = thingId(thing);
		} else if (inPond(ground.x, ground.z)) {
			this.ripples.push({x: ground.x, z: ground.z, age: 0});
			this.audio.splash();
			this.pointer.down = false;
		} else if (ground.z > -0.4) {
			this.goal = {x: clamp(ground.x, 30, WORLD_WIDTH - 30), z: clamp(ground.z, 0.03, 0.97)};
			this.look = 0;
		}
	}

	pointerMove(x: number, y: number): void {
		const {pointer} = this;
		const at = performance.now();
		const speed = (((x - pointer.x) / Math.max(8, at - pointer.movedAt)) * 1000) / this.scale;
		pointer.velocityX = mix(pointer.velocityX, clamp(speed, -900, 900), 0.5);
		pointer.x = x;
		pointer.y = y;
		pointer.movedAt = at;
		const ground = this.groundAt(x, y);
		if (this.pressed && !this.held && Math.hypot(x - pointer.startX, y - pointer.startY) > 7) this.pickUp(this.pressed);
		if (this.held) {
			this.held.x = clamp(ground.x, 30, WORLD_WIDTH - 30);
			this.held.z = clamp(ground.z, 0.03, 0.97);
			this.held.lift = Math.max(0, (this.baseY(ground.x) - y) / this.scale) + 16;
			const flora = this.flora.get(this.held.id);
			if (flora) flora.velocity -= pointer.velocityX * 0.12;
			return;
		}
		if (pointer.down && isPlantKind(this.tool)) this.useTool(x, y, false);
		if (!pointer.down || this.tool !== 'water') this.brushWithPointer(ground.x);
		this.hovered = null;
		if (!pointer.down) {
			const thing = this.findThing(x, y);
			this.hovered = thing ? thingId(thing) : null;
		}
	}

	pointerUp(): void {
		if (this.held) {
			this.putDown(this.held);
		} else if (this.pressed) {
			const flora = this.flora.get(this.pressed);
			if (flora) {
				flora.velocity += 130;
				this.sing(flora, 0.08);
			}
		}
		this.pressed = null;
		this.pointer.down = false;
	}

	pointerLeave(): void {
		this.hovered = null;
		this.pointer.x = -99;
	}

	scroll(distance: number): void {
		this.look = clamp(this.look + distance / this.scale, -WORLD_WIDTH, WORLD_WIDTH);
	}

	/** Tells whether the key meant something here, so that everything else keeps its usual use. */
	keyDown(key: string): boolean {
		if (key === 'Alt') {
			this.altHeld = true;
			return true;
		}
		const move = KEY_MOVES[key.toLowerCase()];
		if (!move) return false;
		this.keys.add(move);
		this.goal = null;
		this.look = 0;
		return true;
	}

	keyUp(key: string): void {
		if (key === 'Alt') this.altHeld = false;
		const move = KEY_MOVES[key.toLowerCase()];
		if (move) this.keys.delete(move);
	}

	releaseKeys(): void {
		this.keys.clear();
		this.altHeld = false;
		if (this.pointer.down) this.pointerUp();
	}

	private useTool(screenX: number, screenY: number, first: boolean): void {
		const {me, tool} = this;
		const {x, z} = this.groundAt(screenX, screenY);
		if (!me) return;
		if (isPlantKind(tool)) {
			const spacing = tool === 'tree' ? 130 : 30;
			if (!first && Math.abs(x - this.lastPlantedX) < spacing) return;
			if (this.tossSeed(tool, x, z, me)) {
				this.lastPlantedX = x;
				me.facing = x > me.x ? 1 : -1;
				this.audio.chime(between(330, 390), 0.03, 0.2);
			}
			return;
		}
		if (!first) return;
		if (tool === 'dig') this.digUp(screenX, screenY);
		else if (isDecorKind(tool) && isFreeGround(x, z)) this.placeDecor(tool, x, z, me);
	}

	private tossSeed(kind: PlantKind, x: number, z: number, from: Gardener): boolean {
		if (!isFreeGround(x, z)) return false;
		if (this.flora.size + this.tosses.length >= PLANT_LIMIT) {
			this.host.showHint('The garden is full. Dig something up to make room.');
			return false;
		}
		const room = kind === 'tree' ? 46 : 13;
		const crowded = [...this.flora.values()].some(
			({plant}) => Math.hypot(plant.x - x, (plant.z - z) * 90) < (plant.kind === 'tree' ? 13 : room),
		);
		if (crowded) return false;
		this.tosses.push({
			kind,
			x,
			z: clamp(z, 0.03, 0.97),
			fromX: from.x,
			fromZ: from.z,
			fromY: from.y + 26,
			progress: 0,
			seconds: 0.45 + Math.min(0.4, Math.abs(x - from.x) / 900),
		});
		return true;
	}

	private placeDecor(kind: DecorKind, x: number, z: number, me: Gardener): void {
		if (this.decor.length >= DECOR_LIMIT) {
			this.host.showHint('There is no room for more lanterns and benches. Dig one up first.');
			return;
		}
		if (this.findCrowding(kind, x, z, null)) {
			this.refuseDecor(kind);
			return;
		}
		if (!CallGarden.addDecor(kind, x, z, me.id)) return;
		this.puff(x, z, 2, 8, '#8fb59a');
		this.audio.chime(196, 0.07, 0.5);
		this.audio.chime(294, 0.04, 0.6);
	}

	private refuseDecor(kind: DecorKind): void {
		const name = kind === 'lamp' ? 'lantern' : 'bench';
		this.host.showHint(`Too close to something else. Give the ${name} a little more room.`);
		this.audio.thud(147, 0.05);
	}

	private digUp(screenX: number, screenY: number): void {
		const thing = this.findThing(screenX, screenY);
		if (!thing) return;
		const {x, z} = this.placeOf(thing);
		CallGarden.remove(thingId(thing));
		this.puff(x, z, 4, 14, '#7a5b45', 60);
		this.audio.thud(130, 0.09);
		this.hovered = null;
	}

	private pickUp(id: string): void {
		const thing = this.getThing(id);
		if (!thing) return;
		const {x, z} = this.placeOf(thing);
		this.held = {id, x, z, lift: 0};
		this.puff(x, z, 2, 8, '#7a5b45');
		this.audio.thud(220, 0.05);
	}

	private putDown(held: Held): void {
		const item = this.decor.find((other) => other.id === held.id);
		let {x} = held;
		if (inPond(x, held.z, 1.1)) x = POND.x + (x < POND.x ? -1 : 1) * POND.radiusX * 1.12;
		this.held = null;
		if (item && this.findCrowding(item.kind, x, held.z, item.id)) {
			this.refuseDecor(item.kind);
			return;
		}
		CallGarden.move(held.id, x, held.z);
		this.puff(x, held.z, 2, 10, '#7a5b45');
		this.audio.thud(165);
	}

	private findThing(screenX: number, screenY: number): Thing | null {
		let best: Thing | null = null;
		let nearest = 1;
		for (const flora of this.flora.values()) {
			const {plant, genes, growth} = flora;
			const size = this.sizeAt(plant.z);
			const tall = Math.max(22, genes.height * (0.1 + 0.9 * clamp(growth / 0.65))) * size;
			const reach = (genes.kind === 'tree' && 55) || (genes.kind === 'fern' && 36) || 22;
			const distance = Math.abs(screenX - this.screenX(plant.x) - genes.bow * tall * 0.5) / (reach * size);
			const foot = this.screenY(plant.x, plant.z);
			if (distance < nearest && screenY < foot + 10 && screenY > foot - tall - 24 * size) {
				nearest = distance;
				best = flora;
			}
		}
		if (best) return best;
		const isUnder = ({x, z}: Decor): boolean => {
			const size = this.sizeAt(z);
			const foot = this.screenY(x, z);
			return Math.abs(screenX - this.screenX(x)) < 34 * size && screenY < foot + 8 && screenY > foot - 62 * size;
		};
		return this.decor.find(isUnder) ?? null;
	}

	/* Touching plants and grass */

	private sing({plant, genes}: Flora, volume: number): void {
		this.audio.sing(plant.kind, genes.seed, volume, (this.screenX(plant.x) - this.width / 2) / (this.width * 0.6));
	}

	/** One soft note at a time, and each plant rests before it sings again. */
	private graze(flora: Flora): void {
		if (flora.plant.kind === 'tree' || this.time < this.grazeAt || this.time < flora.singAt) return;
		this.grazeAt = this.time + 0.7;
		flora.singAt = this.time + 4;
		this.sing(flora, 0.018);
	}

	private brushWithPointer(groundX: number): void {
		const {x, y, velocityX} = this.pointer;
		for (const flora of this.flora.values()) {
			const {plant, genes, growth} = flora;
			const size = this.sizeAt(plant.z);
			const foot = this.screenY(plant.x, plant.z);
			const beside = Math.abs(this.screenX(plant.x) - x) < 26 * size;
			if (growth <= 0.2 || !beside || y > foot + 6 || y < foot - genes.height * size - 26) continue;
			flora.velocity += clamp(velocityX * 0.25, -120, 120) * (plant.kind === 'tree' ? 0.12 : 1);
			if (Math.abs(velocityX) > 70) this.graze(flora);
		}
		for (const blade of this.blades) {
			if (Math.abs(blade.x - groundX) >= 26) continue;
			if (Math.abs(this.screenY(blade.x, blade.z) - 10 - y) >= 26 * this.scale) continue;
			blade.push = clamp(blade.push + velocityX * 0.03, -16, 16);
		}
	}

	private brushPast(gardener: Gardener, velocityX: number, reach: number): void {
		const {x, z, isMe} = gardener;
		for (const blade of this.blades) {
			if (Math.abs(blade.x - x) < reach && Math.abs(blade.z - z) < 0.22) {
				blade.push = clamp(blade.push + velocityX * 0.05, -16, 16);
			}
		}
		for (const flora of this.flora.values()) {
			const {plant, growth} = flora;
			const tree = plant.kind === 'tree';
			if (growth <= 0.2 || this.held?.id === plant.id) continue;
			if (Math.abs(plant.x - x) >= reach - (tree ? 20 : 0) || Math.abs(plant.z - z) >= 0.2) continue;
			flora.velocity += clamp(velocityX * 0.9, -160, 160) * (tree ? 0.1 : 1) * 0.35;
			if (isMe && Math.abs(velocityX) > 40) this.graze(flora);
		}
	}

	private addSpeck(speck: Partial<Speck> & Pick<Speck, 'x' | 'z' | 'y' | 'color' | 'life'>): void {
		this.specks.push({
			velocityX: 0,
			velocityY: 0,
			age: 0,
			radius: 2,
			gravity: 90,
			kind: 'dust',
			target: null,
			mine: false,
			...speck,
		});
	}

	private puff(x: number, z: number, y: number, count: number, color: string, speed = 40): void {
		for (let index = 0; index < count; index += 1) {
			this.addSpeck({
				x,
				z,
				y,
				color,
				velocityX: between(-speed, speed),
				velocityY: between(speed * 0.3, speed * 1.6),
				life: between(0.4, 0.9),
				radius: between(1.2, 3),
			});
		}
	}

	/* Each moment */

	update(seconds: number): void {
		this.time += seconds;
		this.now = Date.now();
		this.readGarden();
		this.passTime(seconds);
		this.sinceMembers += seconds;
		if (this.sinceMembers >= MEMBERS_INTERVAL) {
			this.sinceMembers = 0;
			this.readMembers();
		}
		for (const gardener of this.gardeners) this.updateGardener(gardener, seconds);
		this.pourWater(seconds);
		this.fallDrops(seconds);
		this.landSeeds(seconds);
		this.growPlants(seconds);
		for (const blade of this.blades) {
			blade.bend += (blade.push - blade.bend) * 0.25;
			blade.push *= 0.93;
		}
		this.driftSpecks(seconds);
		for (const ripple of this.ripples) ripple.age += seconds * 0.55;
		this.ripples = this.ripples.filter((ripple) => ripple.age < 1);
		this.callMoths(seconds);
		for (const moth of this.moths) this.flyMoth(moth, seconds);
		this.moths = this.moths.filter((moth) => moth.target !== null || moth.leavingFor > 0);
		this.audio.setWater(this.pointer.down && this.tool === 'water', this.raining);
		this.sharePose(seconds);
		this.followMe(seconds);
	}

	private readGarden(): void {
		const {garden} = CallGarden;
		if (garden === this.garden) return;
		const known = this.garden !== null;
		this.garden = garden;
		const flora = new Map<string, Flora>();
		for (const plant of garden?.plants.values() ?? []) {
			const existing = this.flora.get(plant.id);
			if (existing) {
				existing.plant = plant;
				flora.set(plant.id, existing);
				continue;
			}
			const growth = getGrowth(plant, this.now);
			const genes = getGenes(plant.kind, plant.seed, plant.cross);
			const phase = Math.random() * Math.PI * 2;
			flora.set(plant.id, {plant, genes, growth, bend: 0, velocity: 0, phase, singAt: 0, ripe: growth >= 1});
			if (known && growth < 0.2) this.puff(plant.x, plant.z, 2, 6, '#7a5b45', 30);
		}
		this.flora = flora;
		this.decor = [...(garden?.decor.values() ?? [])];
		if (this.held && !this.getThing(this.held.id)) this.held = null;
	}

	/** Worked out from the clock, so that everyone in the call sees the same sky. */
	private sharedHour(): number {
		return (Date.now() / 1000 / HOUR_SECONDS) % HOURS;
	}

	private passTime(seconds: number): void {
		const target = this.fixedHour ?? this.sharedHour();
		const ahead = (((target - this.hour) % HOURS) + HOURS) % HOURS;
		this.hour = ahead > HOURS - 0.02 ? target : (this.hour + Math.min(ahead, seconds * 1.1)) % HOURS;
		if (!this.raining) return;
		const half = this.width / this.scale / 2;
		for (let index = 0; index < 4; index += 1) {
			this.drops.push({
				x: this.camera + between(-half - 40, half + 80),
				z: Math.random(),
				y: between(380, 520),
				velocityX: -60,
				velocityY: -420,
				waters: false,
			});
		}
	}

	private readMembers(): void {
		const members = this.host.getMembers();
		const known = new Map(this.gardeners.map((gardener) => [gardener.id, gardener]));
		const myX = this.me?.x ?? this.camera;
		this.gardeners = members.map((member) => {
			const gardener = known.get(member.id) ?? this.createGardener(member, myX);
			gardener.name = member.name;
			gardener.color = member.color;
			gardener.talking = member.talking;
			return gardener;
		});
	}

	private createGardener({id, name, color, talking, isMe}: Member, nearX: number): Gardener {
		return {
			id,
			name,
			color,
			talking,
			isMe,
			x: isMe ? this.camera : clamp(nearX + between(-330, 330), 90, WORLD_WIDTH - 90),
			z: isMe ? 0.7 : between(0.3, 0.85),
			y: 0,
			velocityX: 0,
			velocityZ: 0,
			velocityY: 0,
			facing: 1,
			step: between(0, 9),
			level: 0,
			sitting: false,
			watering: false,
			wave: 0,
			jumps: 0,
			stuckFor: 0,
			errand: null,
			speech: null,
		};
	}

	private updateGardener(gardener: Gardener, seconds: number): void {
		const flicker = 0.55 + 0.45 * Math.sin(this.time * 16 + gardener.x) * Math.sin(this.time * 6.1);
		gardener.level = mix(gardener.level, gardener.talking ? flicker : 0, 0.2);
		gardener.wave = Math.max(0, gardener.wave - seconds);
		if (gardener.speech && speechTimeLeft(gardener.speech, this.time) <= 0) gardener.speech = null;
		if (gardener.talking && Math.random() < seconds * 7) this.breatheWord(gardener);
		const peer = gardener.isMe ? undefined : CallGarden.getPeers().get(gardener.id);
		if (gardener.isMe) {
			this.steerMe(gardener, seconds);
		} else if (peer) {
			gardener.errand = null;
			const share = 1 - Math.exp(-seconds * 8);
			const nextX = mix(gardener.x, peer.x, share);
			const nextZ = mix(gardener.z, peer.z, share);
			gardener.velocityX = mix(gardener.velocityX, (nextX - gardener.x) / seconds, 0.3);
			gardener.velocityZ = mix(gardener.velocityZ, (nextZ - gardener.z) / seconds, 0.3);
			gardener.x = nextX;
			gardener.z = nextZ;
			gardener.facing = peer.facing;
			gardener.watering = peer.watering;
			if (peer.jumps !== gardener.jumps) {
				gardener.jumps = peer.jumps;
				if (gardener.y === 0) gardener.velocityY = JUMP_SPEED;
			}
		} else {
			gardener.watering = false;
			this.wander(gardener, seconds);
		}
		this.settle(gardener, seconds);
	}

	/** Words drift from someone who is talking to the plants around them. */
	private breatheWord({x, z, y, color, isMe}: Gardener): void {
		const target = pickOne([...this.flora.values()].filter(({plant}) => Math.abs(plant.x - x) < 260));
		if (!target) return;
		this.addSpeck({
			x,
			z,
			y: y + 60,
			color,
			life: 2.6,
			velocityX: between(-30, 30),
			velocityY: 50,
			kind: 'word',
			target: target.plant.id,
			mine: isMe,
		});
	}

	private steerMe(me: Gardener, seconds: number): void {
		let aimX = Number(this.keys.has('right')) - Number(this.keys.has('left'));
		let aimZ = Number(this.keys.has('down')) - Number(this.keys.has('up'));
		if (this.goal) {
			const distanceX = this.goal.x - me.x;
			const distanceZ = this.goal.z - me.z;
			const arrived = Math.abs(distanceX) < 6 && Math.abs(distanceZ) < 0.03;
			if (arrived || this.isStuck(me, seconds, 1)) {
				this.goal = null;
			} else {
				aimX = clamp(distanceX / 30, -1, 1);
				aimZ = clamp(distanceZ / Math.max(0.1, (Math.abs(distanceX) / WALK_SPEED) * 1.25), -1, 1);
			}
		}
		if (this.keys.has('jump') && me.y === 0) {
			me.velocityY = JUMP_SPEED;
			me.jumps += 1;
			this.audio.chime(262, 0.035, 0.25);
		}
		me.watering = this.pointer.down && this.tool === 'water';
		this.walk(me, aimX * WALK_SPEED, aimZ * 1.25, seconds);
	}

	private isStuck(gardener: Gardener, seconds: number, limit: number): boolean {
		const moving = Math.abs(gardener.velocityX) + Math.abs(gardener.velocityZ * 90) >= 8;
		gardener.stuckFor = moving ? 0 : gardener.stuckFor + seconds;
		if (gardener.stuckFor <= limit) return false;
		gardener.stuckFor = 0;
		return true;
	}

	/** People in the call who don't have the garden open still take a stroll in it. */
	private wander(gardener: Gardener, seconds: number): void {
		const errand = gardener.errand ?? this.planErrand(gardener);
		gardener.errand = errand;
		if (errand.arrived) {
			errand.timer -= seconds;
			if (errand.kind === 'hop' && gardener.y === 0 && Math.random() < seconds * 2) gardener.velocityY = 260;
			if (errand.timer <= 0) gardener.errand = null;
			this.walk(gardener, 0, 0, seconds);
			return;
		}
		const distanceX = errand.x - gardener.x;
		const distanceZ = errand.z - gardener.z;
		const close = Math.abs(distanceX) < 9 && Math.abs(distanceZ) < 0.05;
		if (close || this.isStuck(gardener, seconds, 2.5)) {
			errand.arrived = true;
			return;
		}
		const aimZ = Math.abs(distanceZ) > 0.02 ? clamp(distanceZ / Math.max(0.12, Math.abs(distanceX) / 260), -1, 1) : 0;
		this.walk(gardener, clamp(distanceX / 40, -1, 1) * STROLL_SPEED, aimZ, seconds);
	}

	private planErrand({x}: Gardener): Errand {
		const bench = pickOne(this.decor.filter((item) => item.kind === 'bench'));
		const choice = Math.random();
		if (bench && choice < 0.3) {
			return {kind: 'sit', x: bench.x + between(-18, 18), z: bench.z + 0.02, arrived: false, timer: between(12, 30)};
		}
		const near = clamp(x + between(-300, 300), 90, WORLD_WIDTH - 90);
		const hop = choice > 0.85;
		return {
			kind: hop ? 'hop' : 'stroll',
			x: near,
			z: between(0.1, 0.92),
			arrived: false,
			timer: hop ? 2.4 : between(3, 12),
		};
	}

	private walk(gardener: Gardener, speedX: number, speedZ: number, seconds: number): void {
		const share = 1 - Math.exp(-seconds * 9);
		gardener.velocityX = mix(gardener.velocityX, speedX, share);
		gardener.velocityZ = mix(gardener.velocityZ, speedZ, share);
		let x = clamp(gardener.x + gardener.velocityX * seconds, 30, WORLD_WIDTH - 30);
		let z = clamp(gardener.z + gardener.velocityZ * seconds, 0.03, 0.97);
		if (inPond(x, z, 1.05) && gardener.y < 4) {
			// Slides around the pond instead of stopping at it. Only a jump gets anyone into the water.
			const away = gardener.z < POND.z ? -1 : 1;
			if (!inPond(x, gardener.z, 1.05)) z = gardener.z;
			else if (!inPond(gardener.x, z, 1.05)) x = gardener.x;
			else if (inPond(gardener.x, gardener.z, 1.05)) z = gardener.z + away * seconds;
			else {
				x = gardener.x;
				z = clamp(gardener.z + away * seconds * 0.8, 0.03, 0.97);
			}
		}
		gardener.x = x;
		gardener.z = z;
		if (Math.abs(gardener.velocityX) > 8) gardener.facing = gardener.velocityX > 0 ? 1 : -1;
	}

	private settle(gardener: Gardener, seconds: number): void {
		const speed = Math.hypot(gardener.velocityX, gardener.velocityZ * 90);
		gardener.step += speed * seconds * 0.075;
		if (gardener.y > 0 || gardener.velocityY > 0) {
			gardener.y += gardener.velocityY * seconds;
			gardener.velocityY -= GRAVITY * seconds;
			if (gardener.y <= 0) {
				gardener.y = 0;
				gardener.velocityY = 0;
				this.brushPast(gardener, between(-90, 90), 44);
			}
		}
		if (Math.abs(gardener.velocityX) > 25 && gardener.y < 18) this.brushPast(gardener, gardener.velocityX, 20);
		gardener.sitting =
			speed < 6 &&
			gardener.y === 0 &&
			this.decor.some(
				({kind, x, z}) => kind === 'bench' && Math.abs(x - gardener.x) < 30 && Math.abs(z - gardener.z) < 0.07,
			);
	}

	private pourWater(seconds: number): void {
		for (const {x, z, facing, watering, isMe} of this.gardeners) {
			if (!watering || isMe || Math.random() >= seconds * 30) continue;
			this.drops.push({
				x: x + facing * 30 + between(-5, 5),
				z,
				y: 18,
				velocityX: facing * 20,
				velocityY: 0,
				waters: false,
			});
		}
		if (!this.pointer.down || this.tool !== 'water') return;
		for (let index = 0; index < 2; index += 1) {
			if (Math.random() < seconds * 70) this.pourFromCan();
		}
	}

	/** The can floats in front of the hillside, so its water falls onto whichever plant is seen below it. */
	private pourFromCan(): void {
		const {x: pointerX, y: pointerY} = this.pointer;
		const x = this.groundAt(pointerX + 24 * this.scale, pointerY).x + between(-8, 8);
		let below: Plant | null = null;
		for (const {plant, genes} of this.flora.values()) {
			if (Math.abs(plant.x - x) >= 34) continue;
			const foot = this.screenY(plant.x, plant.z);
			const underCan = foot > pointerY - 8 && foot - pointerY < (genes.height + 70) * this.scale;
			if (underCan && (!below || Math.random() < 0.5)) below = plant;
		}
		const z = below?.z ?? clamp(this.groundAt(pointerX, pointerY).z + 0.22, 0.06, 0.95);
		const y = Math.max(12, (this.screenY(x, z) - pointerY) / this.scale);
		this.drops.push({x, z, y, velocityX: 14, velocityY: 0, waters: true});
	}

	private fallDrops(seconds: number): void {
		for (const drop of this.drops) {
			drop.velocityY -= GRAVITY * seconds;
			drop.x += drop.velocityX * seconds;
			drop.y += drop.velocityY * seconds;
			if (drop.y <= 0) this.landDrop(drop);
		}
		this.drops = this.drops.filter((drop) => drop.y > 0).slice(-MAX_DROPS);
		this.sinceWater += seconds;
		if (this.sinceWater < WATER_INTERVAL) return;
		this.sinceWater = 0;
		if (this.raining && this.leadsGarden()) {
			for (const {plant, growth} of this.flora.values()) {
				const missing = RAIN_WET_MS - getWetness(plant, this.now);
				if (growth < 1 && missing > RAIN_WET_MS / 4) this.addWater(plant.id, missing);
			}
		}
		this.flushWater();
	}

	private landDrop({x, z, waters}: Drop): void {
		if (inPond(x, z)) {
			if (Math.random() < 0.4) this.ripples.push({x, z, age: 0.5});
		} else if (Math.random() < 0.35) {
			this.addSpeck({
				x,
				z,
				y: 1,
				color: '#bfe8ee',
				life: 0.3,
				velocityX: between(-24, 24),
				velocityY: between(20, 60),
				radius: 1.2,
				gravity: 300,
			});
		}
		if (!waters) return;
		for (const flora of this.flora.values()) {
			if (Math.abs(flora.plant.x - x) >= 30 || Math.abs(flora.plant.z - z) >= 0.24) continue;
			flora.velocity += between(-16, 16);
			this.addWater(flora.plant.id, WATER_PER_DROP_MS);
		}
	}

	private addWater(id: string, ms: number): void {
		this.pendingWater.set(id, (this.pendingWater.get(id) ?? 0) + ms);
	}

	private flushWater(): void {
		for (const [id, ms] of this.pendingWater) CallGarden.water(id, ms);
		this.pendingWater.clear();
	}

	private landSeeds(seconds: number): void {
		for (const toss of this.tosses) {
			toss.progress += seconds / toss.seconds;
			if (toss.progress < 1) continue;
			const plant = CallGarden.addPlant(toss.kind, toss.x, toss.z, this.me?.id ?? '');
			if (!plant) continue;
			this.audio.sing(plant.kind, plant.seed, 0.06, 0);
			Progress.noteDeed('plants');
		}
		this.tosses = this.tosses.filter((toss) => toss.progress < 1);
	}

	private growPlants(seconds: number): void {
		for (const flora of this.flora.values()) {
			const {plant, genes} = flora;
			const tree = plant.kind === 'tree';
			flora.growth = getGrowth(plant, this.now);
			if (flora.growth >= 1 && !flora.ripe) {
				flora.ripe = true;
				if (!tree) this.celebrate(flora);
			}
			const push = (this.wind(plant.x + flora.phase * 20) * (tree ? 5 : 3.4) - flora.bend) * 34;
			flora.velocity += (push - flora.velocity * 3.1) * seconds;
			flora.bend = clamp(flora.bend + flora.velocity * seconds, -46, 46);
			if (!tree || flora.growth <= 0.8 || Math.random() >= seconds * 0.55) continue;
			this.addSpeck({
				x: plant.x + between(-80, 80),
				z: plant.z,
				y: between(genes.height * 0.5, genes.height * 0.85),
				color: hsl(genes.hue, genes.saturation, genes.lightness + 8),
				life: 9,
				velocityY: -16,
				radius: 2.6,
				kind: 'petal',
			});
		}
	}

	private celebrate(flora: Flora): void {
		const {plant, genes} = flora;
		this.puff(plant.x, plant.z, genes.height * 0.9, 9, hsl(genes.hue, genes.saturation, genes.lightness), 46);
		this.sing(flora, 0.05);
		if (!plant.cross) return;
		const [first, second] = plant.cross.parents.map((parent) => plantName(parent.kind, parent.name));
		this.host.showNews(`New flower: ${plantName(plant.kind, plant.cross.name)}, crossed from ${first} and ${second}.`);
	}

	private driftSpecks(seconds: number): void {
		for (const speck of this.specks) {
			speck.age += seconds;
			if (speck.kind === 'word') this.driftWord(speck, seconds);
			else if (speck.kind === 'petal') speck.velocityX = 14 + Math.sin(this.time * 2 + speck.x * 0.05) * 18;
			else speck.velocityY -= speck.gravity * seconds;
			if (speck.kind === 'petal' && speck.y <= 1) continue;
			speck.x += speck.velocityX * seconds;
			speck.y += speck.velocityY * seconds;
			if (speck.y < 0 && speck.kind !== 'petal') speck.age = speck.life;
		}
		this.specks = this.specks.filter((speck) => speck.age < speck.life).slice(-MAX_SPECKS);
	}

	private driftWord(speck: Speck, seconds: number): void {
		const flora = speck.target === null ? undefined : this.flora.get(speck.target);
		if (!flora) {
			speck.age = speck.life;
			return;
		}
		const share = 1 - Math.exp(-seconds * 1.7);
		const distanceX = flora.plant.x - speck.x;
		const distanceY = flora.genes.height * flora.growth + 8 - speck.y;
		speck.velocityX += (distanceX * 1.6 - speck.velocityX) * share;
		speck.velocityY += (distanceY * 1.6 - speck.velocityY) * share;
		if (speck.age <= 0.9 || Math.hypot(distanceX, distanceY) >= 16) return;
		speck.age = speck.life;
		flora.velocity += between(-24, 24);
		if (speck.mine) CallGarden.feed(flora.plant.id, TALK_MS);
	}

	/** One of the open gardens looks after the rain and the moths, so that nothing happens twice. */
	private leadsGarden(): boolean {
		const {me} = this;
		if (!me) return false;
		return [...CallGarden.getPeers().keys()].every((id) => !this.gardeners.some((g) => g.id === id) || me.id < id);
	}

	private callMoths(seconds: number): void {
		this.sinceMoths += seconds;
		if (this.sinceMoths < MOTH_INTERVAL) return;
		this.sinceMoths = 0;
		if (this.moths.length > 2 || !this.leadsGarden()) return;
		const ripe = [...this.flora.values()].filter(({plant, growth}) => KIND_INFO[plant.kind].crosses && growth >= 1);
		const first = pickOne(ripe);
		if (!first) return;
		const second = pickOne(ripe.filter((other) => other !== first && Math.abs(other.plant.x - first.plant.x) < 230));
		if (!second) return;
		const flight = {first: first.plant.id, second: second.plant.id};
		this.sendOffMoth(flight, true);
		CallGarden.sendMoths(flight);
	}

	private sendOffMoth({first, second}: MothFlight, mine: boolean): void {
		const from = this.flora.get(first);
		if (!from || !this.flora.has(second) || this.moths.length > 5) return;
		this.moths.push({
			x: from.plant.x + between(-300, 300),
			z: from.plant.z,
			y: 200,
			hue: from.genes.hue,
			phase: between(0, 9),
			first,
			second,
			target: first,
			restedFor: 0,
			leavingFor: 6,
			mine,
		});
	}

	private flyMoth(moth: Moth, seconds: number): void {
		const target = moth.target === null ? undefined : this.flora.get(moth.target);
		// Its flower was dug up on the way.
		if (!target) moth.target = null;
		const aimX = target ? target.plant.x + target.bend : moth.x + 200;
		const aimY = target ? target.genes.height + 10 : 320;
		moth.phase += seconds;
		moth.x += (aimX - moth.x) * seconds * 1.5 + Math.sin(moth.phase * 5) * 22 * seconds;
		moth.y += (aimY - moth.y) * seconds * 1.6 + Math.cos(moth.phase * 7) * 30 * seconds;
		if (!target) {
			moth.leavingFor -= seconds;
			return;
		}
		moth.z = mix(moth.z, target.plant.z + 0.02, seconds * 2);
		if (Math.hypot(aimX - moth.x, aimY - moth.y) >= 15) return;
		moth.restedFor += seconds;
		if (moth.restedFor <= 1.1) return;
		moth.restedFor = 0;
		target.velocity += 50;
		if (moth.target === moth.first) {
			moth.target = moth.second;
			return;
		}
		moth.target = null;
		if (moth.mine) this.plantCrossing(moth);
	}

	private plantCrossing(moth: Moth): void {
		const first = this.flora.get(moth.first);
		const second = this.flora.get(moth.second);
		if (!first || !second || this.flora.size >= CROSSING_LIMIT) return;
		const x = (first.plant.x + second.plant.x) / 2 + between(-60, 60);
		const z = between(0.06, 0.92);
		if (!isFreeGround(x, z)) return;
		const [mother, father] = [first.plant, second.plant].map(({kind, cross}) => ({kind, name: cross?.name ?? null}));
		if (!mother || !father) return;
		const kind = Math.random() < 0.5 ? first.plant.kind : second.plant.kind;
		CallGarden.addPlant(kind, x, z, '', crossGenes(first.genes, second.genes, [mother, father]));
	}

	private sharePose(seconds: number): void {
		const {me} = this;
		this.sincePose += seconds;
		if (!me || !CallGarden.shared || this.sincePose < POSE_INTERVAL) return;
		const {x, z, facing, watering, jumps} = me;
		const pose = `${Math.round(x)}:${z.toFixed(2)}:${facing}:${watering}:${jumps}`;
		if (pose === this.lastPose && this.sincePose < POSE_HEARTBEAT) return;
		this.lastPose = pose;
		this.sincePose = 0;
		CallGarden.sendPose({x, z, facing, watering, jumps});
	}

	private followMe(seconds: number): void {
		const {me} = this;
		if (!me) return;
		const half = this.width / this.scale / 2;
		const target = clamp(me.x + this.look + (this.look ? 0 : me.velocityX * 0.35), half, WORLD_WIDTH - half);
		this.camera = mix(this.camera, target, 1 - Math.exp(-seconds * 3.2));
		if (this.look) this.look = target - me.x;
	}
}

export {MINT};
