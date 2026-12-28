// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	blend,
	type Color,
	drawDecor,
	drawGardener,
	drawPlant,
	drawWateringCan,
	getLight,
	hsl,
	type Light,
	oval,
	rgba,
	TAU,
} from '@app/features/mods/garden/GardenArt';
import {drawBubbles, GARDEN_FONT, type Speaker} from '@app/features/mods/garden/GardenBubbles';
import {clamp, mix, plantName} from '@app/features/mods/garden/GardenGenes';
import {
	DECOR_LIMIT,
	type Decor,
	getTimeLeft,
	getWetness,
	isDecorKind,
	isFreeGround,
	POND,
	WORLD_WIDTH,
} from '@app/features/mods/garden/GardenModel';
import {
	BAND,
	EARTH,
	type Flora,
	type Gardener,
	type GardenWorld,
	GRASS_ROWS,
	isFlora,
	MINT,
	type Thing,
} from '@app/features/mods/garden/GardenWorld';

type Context = CanvasRenderingContext2D;

const GRASS_COLORS = ['#3c7f58', '#4f9a67', '#2f6b50'];
const RIDGE_COLOR: Color = [20, 56, 54, 1];
/** From the farthest ridge to the nearest: how far it scrolls, how high it stands, how hazy it is, how it rolls. */
const RIDGES = [
	{drift: 0.1, height: 150, haze: 0.62, roll: 0.0042},
	{drift: 0.22, height: 96, haze: 0.4, roll: 0.0061},
	{drift: 0.4, height: 44, haze: 0.18, roll: 0.0094},
];
const LILY_PADS = [
	{x: -62, z: 0.44, radius: 15},
	{x: -38, z: 0.58, radius: 11},
	{x: 70, z: 0.6, radius: 14},
];
const MOON_MARKS = [
	[-7, -5, 5],
	[6, 3, 7],
	[-3, 9, 3],
] as const;
const MAX_NAME_CHARS = 18;

function halo(
	c: Context,
	x: number,
	y: number,
	radius: number,
	color: (opacity: number) => string,
	glow: number,
): void {
	const gradient = c.createRadialGradient(x, y, 0, x, y, radius);
	gradient.addColorStop(0, color(clamp(glow)));
	gradient.addColorStop(1, color(0));
	c.fillStyle = gradient;
	c.fillRect(x - radius, y - radius, radius * 2, radius * 2);
}

const lampGlow = (opacity: number): string => `rgba(255,190,106,${opacity})`;
const lampCore = (opacity: number): string => `rgba(255,240,200,${opacity})`;
const fireflyGlow = (opacity: number): string => `rgba(216,255,154,${opacity})`;
const mintGlow = (opacity: number): string => `rgba(88,209,176,${opacity})`;

function shortName(name: string): string {
	const letters = Array.from(name);
	return letters.length > MAX_NAME_CHARS ? `${letters.slice(0, MAX_NAME_CHARS).join('')}…` : name;
}

export function formatTimeLeft(ms: number): string {
	const seconds = Math.max(1, Math.ceil(ms / 1000));
	if (seconds < 60) return `${seconds}s`;
	return `${Math.floor(seconds / 60)}m ${String(seconds % 60).padStart(2, '0')}s`;
}

function describeGrowth({plant, growth}: Flora, showTimes: boolean, now: number): string {
	if (growth >= 1) return ['daisy', 'bell', 'spike'].includes(plant.kind) ? 'in bloom' : 'fully grown';
	if (showTimes) return `${formatTimeLeft(getTimeLeft(plant, now))} left`;
	return growth < 0.25 ? 'just sprouting' : 'still growing';
}

export class GardenPainter {
	private readonly stars = Array.from({length: 150}, () => ({
		x: Math.random(),
		y: Math.random() ** 1.4 * 0.8,
		size: 0.6 + Math.random() * 1.1,
		glow: 0.25 + Math.random() * 0.55,
		phase: Math.random() * TAU,
	}));
	private readonly fireflies = Array.from({length: 34}, (_, index) => ({
		x: Math.random() * WORLD_WIDTH,
		z: Math.random(),
		y: 14 + Math.random() * 96,
		phase: index * 1.7,
	}));
	private readonly world: GardenWorld;
	private readonly back: Context;
	private readonly front: Context;
	private readonly calm: boolean;
	private light: Light = getLight(0);

	constructor(world: GardenWorld, back: Context, front: Context, calm: boolean) {
		this.world = world;
		this.back = back;
		this.front = front;
		this.calm = calm;
	}

	paint(pixelRatio: number): void {
		const {world, back, front} = this;
		this.light = getLight(world.hour);
		back.setTransform(pixelRatio, 0, 0, pixelRatio, 0, 0);
		front.setTransform(pixelRatio, 0, 0, pixelRatio, 0, 0);
		this.paintSky();
		front.clearRect(0, 0, world.width, world.height);
		this.paintGround();
		this.paintPond();
		this.paintStanding();
		this.paintEarth();
		this.paintSeeds();
		if (this.light.tint[3] > 0.004) {
			front.globalCompositeOperation = 'source-atop';
			front.fillStyle = rgba(this.light.tint);
			front.fillRect(0, 0, world.width, world.height);
			front.globalCompositeOperation = 'source-over';
		}
		this.paintDrops();
		this.paintSpecks();
		this.paintMoths();
		this.paintGlows();
		this.paintNames();
		this.paintTool();
		if (world.showTimes) this.paintTimes();
		this.paintSpeech();
		this.paintLabel();
	}

	private paintSky(): void {
		const {world, back: c, light} = this;
		const {width, height, scale, time} = world;
		const {night} = light;
		const horizon = world.baseY(world.camera) + 20;
		const air = c.createLinearGradient(0, 0, 0, horizon);
		air.addColorStop(0, rgba(light.top));
		air.addColorStop(0.55, rgba(light.middle));
		air.addColorStop(1, rgba(light.low));
		c.fillStyle = air;
		c.fillRect(0, 0, width, height);
		if (night > 0.05) {
			for (const {x, y, size, glow, phase} of this.stars) {
				c.fillStyle = `rgba(225,244,238,${glow * night * (0.75 + 0.25 * Math.sin(time * 1.3 + phase))})`;
				c.fillRect(x * width, y * horizon, size, size);
			}
			c.lineWidth = 1;
			for (const [radius, opacity] of [
				[0.62, 0.16],
				[0.86, 0.1],
			] as const) {
				c.strokeStyle = `rgba(190,230,220,${opacity * night})`;
				c.beginPath();
				c.arc(width * 0.8, horizon * 0.34, width * radius, 0, TAU);
				c.stroke();
			}
		}
		const x = width * 0.8 - (world.camera - WORLD_WIDTH / 2) * 0.02;
		const y = mix(horizon * 0.3, horizon * 0.34, night);
		const moon = night > 0.5;
		halo(c, x, y, 150, (opacity) => `rgba(${moon ? '220,240,232' : '255,238,200'},${opacity})`, 0.34);
		c.fillStyle = moon ? '#e9f5ef' : '#fff4d6';
		oval(c, x, y, mix(30, 24, night));
		if (night > 0.4) {
			c.fillStyle = 'rgba(150,190,182,.35)';
			for (const [offsetX, offsetY, radius] of MOON_MARKS) oval(c, x + offsetX, y + offsetY, radius);
		}
		RIDGES.forEach((ridge, index) => {
			c.fillStyle = rgba(blend(RIDGE_COLOR, light.low, ridge.haze), 1);
			c.beginPath();
			c.moveTo(0, height);
			for (let screenX = 0; screenX <= width + 12; screenX += 12) {
				const at = (screenX - width / 2) / scale + world.camera * ridge.drift + index * 700;
				const roll = Math.sin(at * ridge.roll) * 26 + Math.sin(at * ridge.roll * 2.7 + index) * 11;
				c.lineTo(screenX, horizon - (ridge.height + roll + this.pineHeight(at, index)) * scale);
			}
			c.lineTo(width, height);
			c.fill();
		});
		const mist = c.createLinearGradient(0, horizon - 90 * scale, 0, horizon + 30);
		mist.addColorStop(0, rgba(light.low, 0));
		mist.addColorStop(1, rgba(light.low, 0.28));
		c.fillStyle = mist;
		c.fillRect(0, horizon - 90 * scale, width, 130);
	}

	private pineHeight(x: number, ridge: number): number {
		if (ridge === 0) return 0;
		const at = x * 0.021 * (ridge + 1);
		const slope = Math.max(0, 1 - Math.abs((((at % 1) + 1) % 1) - 0.5) * 3);
		return slope * (22 - ridge * 4) * (0.4 + 0.6 * Math.abs(Math.sin(Math.floor(at) * 7.7)));
	}

	private paintGround(): void {
		const {world, front: c} = this;
		const {width, height, scale} = world;
		c.beginPath();
		c.moveTo(0, height);
		for (let x = 0; x <= width + 10; x += 10) c.lineTo(x, world.baseY((x - width / 2) / scale + world.camera));
		c.lineTo(width + 10, height);
		const grass = c.createLinearGradient(0, height - (BAND + EARTH + 60) * scale, 0, height - EARTH * scale);
		grass.addColorStop(0, '#4a9164');
		grass.addColorStop(1, '#2a634a');
		c.fillStyle = grass;
		c.fill();
		for (const {plant} of world.flora.values()) {
			const wet = getWetness(plant, world.now);
			if (wet <= 1000 || world.held?.id === plant.id) continue;
			c.fillStyle = `rgba(16,44,36,${clamp(wet / 9000) * 0.42})`;
			const {x, z} = plant;
			oval(c, world.screenX(x), world.screenY(x, z), 30 * world.sizeAt(z), 8 * scale);
		}
	}

	private paintPond(): void {
		const {world, front: c, light} = this;
		const {scale, time} = world;
		const x = world.screenX(POND.x);
		const y = world.screenY(POND.x, POND.z);
		const radiusX = POND.radiusX * scale;
		const radiusY = POND.radiusZ * BAND * scale;
		if (x < -radiusX - 20 || x > world.width + radiusX + 20) return;
		c.fillStyle = '#1d4637';
		oval(c, x, y + 2 * scale, radiusX * 1.07, radiusY * 1.16);
		c.save();
		c.beginPath();
		c.ellipse(x, y + 2 * scale, radiusX, radiusY, 0, 0, TAU);
		c.clip();
		const water = c.createLinearGradient(0, y - radiusY, 0, y + radiusY);
		water.addColorStop(0, rgba(blend(light.low, [30, 90, 96, 1], 0.35)));
		water.addColorStop(1, rgba(blend(light.middle, [14, 60, 70, 1], 0.4)));
		c.fillStyle = water;
		c.fillRect(x - radiusX, y - radiusY, radiusX * 2, radiusY * 2 + 6);
		c.strokeStyle = 'rgba(235,250,245,.3)';
		c.lineWidth = 1.2;
		for (let index = 0; index < 5; index += 1) {
			const lineY = y - radiusY * 0.6 + index * radiusY * 0.32;
			const drift = Math.sin(time * 0.6 + index * 2) * 22 * scale + index * 9;
			c.beginPath();
			c.moveTo(x - 40 * scale + drift, lineY);
			c.lineTo(x + 8 * scale + drift, lineY);
			c.stroke();
		}
		for (const ripple of world.ripples) {
			c.strokeStyle = `rgba(240,255,250,${(1 - ripple.age) * 0.7})`;
			c.beginPath();
			const rippleY = world.screenY(ripple.x, ripple.z);
			c.ellipse(world.screenX(ripple.x), rippleY, ripple.age * 52 * scale, ripple.age * 15 * scale, 0, 0, TAU);
			c.stroke();
		}
		c.fillStyle = '#3f8a5a';
		for (const pad of LILY_PADS) {
			const padX = world.screenX(POND.x + pad.x);
			const padY = world.screenY(POND.x, pad.z) + Math.sin(time + pad.x) * 0.8;
			c.beginPath();
			c.moveTo(padX, padY);
			c.ellipse(padX, padY, pad.radius * scale, pad.radius * 0.36 * scale, 0, 0.35, TAU - 0.1);
			c.fill();
		}
		c.restore();
	}

	/** From back to front, with the rows of grass in between, so that everyone wades through it. */
	private paintStanding(): void {
		const {world} = this;
		const standing: Array<{z: number; draw: () => void}> = [
			...world.gardeners.map((gardener) => ({z: gardener.z, draw: () => this.paintGardener(gardener)})),
			...[...world.flora.values(), ...world.decor].map((thing) => ({
				z: world.placeOf(thing).z,
				draw: () => this.paintThing(thing),
			})),
		].sort((a, b) => a.z - b.z);
		let row = 0;
		for (const {z, draw} of standing) {
			while (row < GRASS_ROWS && z >= (row + 0.5) / GRASS_ROWS) {
				this.paintGrass(row);
				row += 1;
			}
			draw();
		}
		for (; row < GRASS_ROWS; row += 1) this.paintGrass(row);
	}

	private paintGrass(row: number): void {
		const {world, front: c} = this;
		(world.bladeRows[row] ?? []).forEach((blades, tone) => {
			c.strokeStyle = GRASS_COLORS[tone] ?? '';
			c.lineWidth = 1.9 * world.scale;
			c.beginPath();
			for (const blade of blades) {
				const x = world.screenX(blade.x);
				if (x < -20 || x > world.width + 20) continue;
				const y = world.screenY(blade.x, blade.z);
				const size = world.sizeAt(blade.z);
				const tip = (blade.lean + world.wind(blade.x + blade.phase * 9) * 2.4 + blade.bend) * size;
				c.moveTo(x, y);
				c.quadraticCurveTo(x + tip * 0.2, y - blade.height * size * 0.6, x + tip, y - blade.height * size);
			}
			c.stroke();
		});
	}

	private paintShadow(x: number, z: number, radius: number): void {
		const {world, front: c} = this;
		const size = world.sizeAt(z);
		c.fillStyle = 'rgba(8,34,28,.22)';
		oval(c, world.screenX(x), world.screenY(x, z) + 1, radius * size, 4.2 * size);
	}

	private paintThing(thing: Thing): void {
		const {world, front: c} = this;
		const {x, z, lift} = world.placeOf(thing);
		const screenX = world.screenX(x);
		const size = world.sizeAt(z);
		if (screenX < -190 * world.scale || screenX > world.width + 190 * world.scale) return;
		if (!lift) this.paintShadow(x, z, this.shadowRadius(thing));
		c.save();
		c.translate(screenX, world.screenY(x, z, lift));
		c.scale(size, size);
		if (isFlora(thing)) {
			if (lift) this.paintRoots(thing.bend);
			drawPlant(c, thing.genes, thing.growth, thing.bend, world.time);
		} else {
			drawDecor(c, thing.kind);
		}
		c.restore();
	}

	private shadowRadius(thing: Thing): number {
		if (!isFlora(thing)) return thing.kind === 'bench' ? 42 : 18;
		return thing.plant.kind === 'tree' ? 46 * thing.growth : 9 + 9 * thing.growth;
	}

	private paintRoots(bend: number): void {
		const {front: c} = this;
		c.strokeStyle = '#8c6a50';
		c.lineWidth = 1.6;
		c.beginPath();
		for (const spread of [-6, -2, 3, 7]) {
			c.moveTo(0, 0);
			c.quadraticCurveTo(spread * 0.4, 7, spread - bend * 0.1, 13);
		}
		c.stroke();
	}

	private paintGardener(gardener: Gardener): void {
		const {world, front: c} = this;
		const {x, z, y} = gardener;
		const size = world.sizeAt(z);
		this.paintShadow(x, z, 15);
		c.save();
		c.translate(world.screenX(x), world.screenY(x, z, y));
		c.scale(size, size);
		const speed = Math.hypot(gardener.velocityX, gardener.velocityZ * 90);
		const {color, facing, step, velocityY, sitting, watering, wave, isMe} = gardener;
		// My own can follows the pointer, so I don't hold a second one.
		const holdsCan = watering && !isMe;
		const look = {color, facing, speed, step, rising: velocityY, sitting, watering: holdsCan, waving: wave > 0};
		drawGardener(c, look, world.time);
		c.restore();
	}

	private paintEarth(): void {
		const {world, front: c} = this;
		const {width, height, scale} = world;
		c.beginPath();
		c.moveTo(0, height);
		for (let screenX = 0; screenX <= width + 10; screenX += 10) {
			const x = (screenX - width / 2) / scale + world.camera;
			c.lineTo(screenX, world.screenY(x, 1) + (4 + 3 * Math.sin(x * 0.11) + 2 * Math.sin(x * 0.27)) * scale);
		}
		c.lineTo(width + 10, height);
		c.fillStyle = '#22352f';
		c.fill();
		c.fillStyle = 'rgba(150,190,170,.13)';
		for (let index = 0; index < 70; index += 1) {
			const x = ((index * 41.7) % WORLD_WIDTH) + ((index * 97) % 60);
			const y = world.screenY(x, 1) + (20 + ((index * 37) % 60)) * scale;
			oval(c, world.screenX(x), y, (3 + (index % 4)) * scale, (2 + (index % 3)) * scale);
		}
	}

	private paintSeeds(): void {
		const {world, front: c} = this;
		c.fillStyle = '#e8d3a0';
		for (const {x, z, fromX, fromZ, fromY, progress} of world.tosses) {
			const atX = mix(fromX, x, progress);
			const y = mix(fromY, 0, progress) + Math.sin(progress * Math.PI) * 70;
			const screenY = world.screenY(atX, mix(fromZ, z, progress), y);
			oval(c, world.screenX(atX), screenY, 3.6 * world.scale, 2.6 * world.scale, progress * 9);
		}
	}

	private paintDrops(): void {
		const {world, front: c} = this;
		c.strokeStyle = 'rgba(200,236,240,.75)';
		c.lineWidth = 1.5;
		c.beginPath();
		for (const {x, z, y, velocityX, velocityY} of world.drops) {
			const screenX = world.screenX(x);
			const screenY = world.screenY(x, z, y);
			const length = Math.min(16, Math.abs(velocityY) * 0.02 + 3) * world.scale;
			c.moveTo(screenX, screenY);
			c.lineTo(screenX - velocityX * 0.012 * world.scale, screenY - length);
		}
		c.stroke();
	}

	private paintSpecks(): void {
		const {world, front: c} = this;
		for (const speck of world.specks) {
			if (speck.kind === 'word') continue;
			c.globalAlpha = clamp((speck.life - speck.age) * 2);
			c.fillStyle = speck.color;
			const x = world.screenX(speck.x);
			const y = world.screenY(speck.x, speck.z, speck.y);
			const radius = speck.radius * world.scale;
			if (speck.kind === 'petal') oval(c, x, y, radius * 1.3, radius * 0.7, world.time * 1.5 + speck.x);
			else oval(c, x, y, radius);
		}
		c.globalAlpha = 1;
	}

	private paintMoths(): void {
		const {world, front: c} = this;
		const {scale} = world;
		for (const {x, z, y, hue, phase} of world.moths) {
			const screenX = world.screenX(x);
			const screenY = world.screenY(x, z, y);
			const flap = Math.abs(Math.sin(world.time * 17 + phase));
			c.fillStyle = hsl(hue, 70, 86);
			for (const side of [-1, 1]) {
				const wingX = screenX + side * 4.5 * flap * scale;
				oval(c, wingX, screenY - 1, 5.5 * flap * scale + 0.6, 4.6 * scale, side * 0.5);
			}
			c.fillStyle = '#41352f';
			c.fillRect(screenX - 1, screenY - 3 * scale, 2, 7 * scale);
		}
	}

	private paintGlows(): void {
		const {world, front: c} = this;
		const {night} = this.light;
		const {scale, time} = world;
		c.globalCompositeOperation = 'lighter';
		for (const lamp of world.decor) if (lamp.kind === 'lamp') this.glowLamp(lamp, night);
		if (night > 0.05) for (const flora of world.flora.values()) this.glowPlant(flora, night);
		if (night > 0.2) {
			const pointerX = (world.pointer.x - world.width / 2) / scale + world.camera;
			for (const {x, z, y, phase} of this.fireflies) {
				const curious = Math.abs(world.screenX(x) - world.pointer.x) < 160 ? (pointerX - x) * 0.5 : 0;
				const atX = x + Math.sin(time * 0.4 + phase) * 60 + curious;
				const glow = Math.max(0, Math.sin(time * 1.6 + phase * 3)) * night;
				const screenY = world.screenY(atX, z, y + Math.sin(time * 0.9 + phase) * 18);
				if (glow > 0.05) halo(c, world.screenX(atX), screenY, 9 * scale, fireflyGlow, glow * 0.95);
			}
		}
		for (const {x, z, y, level} of world.gardeners) {
			if (level <= 0.03) continue;
			halo(c, world.screenX(x), world.screenY(x, z, y + 30), (30 + level * 18) * scale, mintGlow, level * 0.42);
		}
		for (const speck of world.specks) {
			if (speck.kind !== 'word') continue;
			const y = world.screenY(speck.x, speck.z, speck.y);
			c.globalAlpha = 0.9 * clamp((speck.life - speck.age) * 2);
			c.fillStyle = speck.color;
			oval(c, world.screenX(speck.x), y, 1.6 * scale);
			c.globalAlpha *= 0.3;
			oval(c, world.screenX(speck.x), y, 4.5 * scale);
		}
		c.globalAlpha = 1;
		c.globalCompositeOperation = 'source-over';
	}

	private glowLamp(lamp: Decor, night: number): void {
		const {world, front: c} = this;
		const {x, z, lift} = world.placeOf(lamp);
		const size = world.sizeAt(z);
		const screenX = world.screenX(x) + 15 * size;
		const screenY = world.screenY(x, z, lift) - 46 * size;
		const flicker = 0.94 + 0.06 * Math.sin(world.time * 7 + x);
		halo(c, screenX, screenY, mix(32, 96, night) * size, lampGlow, (0.14 + 0.5 * night) * flicker);
		halo(c, screenX, screenY, 24 * size, lampCore, 0.25 + 0.5 * night);
	}

	private glowPlant(flora: Flora, night: number): void {
		const {world, front: c} = this;
		const {plant, genes, growth, bend, phase} = flora;
		const bell = plant.kind === 'bell';
		if (growth <= 0.6 || (!bell && plant.kind !== 'cap')) return;
		const {x, z, lift} = world.placeOf(flora);
		const size = world.sizeAt(z);
		const side = genes.bow < 0 ? -1 : 1;
		const headX = bell ? genes.bow * genes.height + side * 20 + bend : 0;
		const headY = bell ? genes.height + 2 : genes.height * 0.8;
		const screenX = world.screenX(x) + headX * size;
		if (screenX < -80 || screenX > world.width + 80) return;
		const color = (opacity: number): string => hsl(genes.hue, genes.saturation, 62, opacity);
		const glow = night * (growth - 0.6) * 1.15 * (0.85 + 0.15 * Math.sin(world.time * 1.4 + phase));
		halo(c, screenX, world.screenY(x, z, lift) - headY * size, (bell ? 38 : 30) * size, color, glow);
	}

	private headY({x, z, y, sitting}: Gardener): number {
		return this.world.screenY(x, z, y + (sitting ? 84 : 70) * (0.8 + 0.34 * z));
	}

	private paintNames(): void {
		const {world, front: c} = this;
		c.save();
		c.font = `600 13px ${GARDEN_FONT}`;
		c.textAlign = 'center';
		c.shadowColor = '#04100f';
		c.shadowBlur = 5;
		const placed: Array<{x: number; y: number; width: number}> = [];
		for (const gardener of world.gardeners) {
			const name = shortName(gardener.name);
			const width = c.measureText(name).width;
			const x = world.screenX(gardener.x);
			let y = this.headY(gardener);
			for (const other of placed) {
				const overlaps = Math.abs(other.x - x) < (other.width + width) / 2 + 4 && Math.abs(other.y - y) < 14;
				if (overlaps) y = other.y - 15;
			}
			placed.push({x, y, width});
			c.globalAlpha = gardener.talking ? 1 : 0.72;
			c.fillStyle = gardener.talking ? MINT : gardener.color;
			c.fillText(name, x, y);
		}
		c.restore();
	}

	private paintTool(): void {
		const {world, front: c} = this;
		const {pointer, tool, scale, held} = world;
		if (tool === 'water' && pointer.down) {
			c.save();
			c.translate(pointer.x, pointer.y);
			c.scale(1.7 * scale, 1.7 * scale);
			drawWateringCan(c, 0, 0, 0.55);
			c.restore();
		}
		const heldItem = held ? world.decor.find((item) => item.id === held.id) : undefined;
		if (held && heldItem) {
			this.outlineCrowding(world.findCrowding(heldItem.kind, held.x, held.z, held.id));
			return;
		}
		if (held || !isDecorKind(tool) || pointer.x < 0 || world.decor.length >= DECOR_LIMIT) return;
		const {x, z} = world.groundAt(pointer.x, pointer.y);
		if (!isFreeGround(x, z)) return;
		const crowding = world.findCrowding(tool, x, z, null);
		if (crowding) {
			this.outlineCrowding(crowding);
			return;
		}
		const atZ = clamp(z, 0.05, 0.95);
		c.save();
		c.globalAlpha = 0.55;
		c.translate(world.screenX(x), world.screenY(x, atZ));
		c.scale(world.sizeAt(atZ), world.sizeAt(atZ));
		drawDecor(c, tool);
		c.restore();
	}

	private outlineCrowding(item: Decor | null): void {
		if (!item) return;
		const {world, front: c} = this;
		const size = world.sizeAt(item.z);
		const half = (item.kind === 'bench' ? 46 : 30) * size;
		c.save();
		c.strokeStyle = 'rgba(255,255,255,.8)';
		c.lineWidth = 1;
		c.setLineDash([4, 4]);
		const top = Math.round(world.screenY(item.x, item.z) - 59 * size) + 0.5;
		c.strokeRect(Math.round(world.screenX(item.x) - half) + 0.5, top, Math.round(half * 2), Math.round(64 * size));
		c.restore();
	}

	private paintTimes(): void {
		const {world, front: c} = this;
		const placed: Array<{x: number; y: number; width: number}> = [];
		const hoveredId = world.held?.id ?? world.hovered;
		c.save();
		c.font = `700 13px ${GARDEN_FONT}`;
		c.textAlign = 'center';
		c.textBaseline = 'middle';
		c.lineWidth = 1;
		for (const {plant, genes, growth} of [...world.flora.values()].sort((a, b) => b.plant.z - a.plant.z)) {
			const plantX = world.screenX(plant.x);
			if (growth >= 1 || plantX < 0 || plantX > world.width || plant.id === hoveredId) continue;
			const size = world.sizeAt(plant.z);
			const text = formatTimeLeft(getTimeLeft(plant, world.now));
			const width = c.measureText(text).width + 14;
			const rise = clamp(growth / 0.65);
			const lean = plant.kind === 'tree' || plant.kind === 'fern' ? 0 : genes.bow * genes.height * rise * size;
			const x = clamp(plantX + lean, width / 2 + 4, world.width - width / 2 - 4);
			let y = world.screenY(plant.x, plant.z) - Math.max(24, genes.height * (0.12 + 0.95 * rise) + 18) * size - 10;
			for (let attempt = 0; attempt < 12; attempt += 1) {
				const atY = y;
				const clash = placed.find(
					(other) => Math.abs(other.x - x) < (other.width + width) / 2 + 3 && Math.abs(other.y - atY) < 23,
				);
				if (!clash) break;
				y = clash.y - 23.5;
			}
			y = Math.max(14, y);
			placed.push({x, y, width});
			c.fillStyle = 'rgba(9,24,25,.9)';
			c.fillRect(x - width / 2, y - 10, width, 20);
			c.strokeStyle = 'rgba(200,232,225,.36)';
			c.strokeRect(x - width / 2, y - 10, width, 20);
			c.fillStyle = '#f4f8f7';
			c.fillText(text, x, y + 1);
		}
		c.restore();
		if (placed.length > 0 || hoveredId !== null) return;
		this.paintText('Everything in view is fully grown', '', world.width / 2, Math.max(90, world.height * 0.16));
	}

	private paintSpeech(): void {
		const {world, front} = this;
		const speakers: Array<Speaker> = [];
		for (const gardener of world.gardeners) {
			const {name, color, speech, x} = gardener;
			if (speech) speakers.push({name: shortName(name), color, speech, x: world.screenX(x), y: this.headY(gardener)});
		}
		drawBubbles(front, speakers, world, world.time, this.calm);
	}

	private paintText(title: string, detail: string, x: number, y: number): void {
		const {front: c} = this;
		c.save();
		c.textAlign = 'center';
		c.shadowColor = '#04100f';
		c.shadowBlur = 6;
		c.fillStyle = '#f4f8f7';
		c.font = `700 15px ${GARDEN_FONT}`;
		c.fillText(title, x, y);
		c.font = `500 13px ${GARDEN_FONT}`;
		c.fillText(detail, x, y + 17);
		c.restore();
	}

	private paintLabel(): void {
		const {world, front: c} = this;
		const thing = world.hoveredThing;
		if (!thing || (world.pointer.down && !world.held)) return;
		const {x, z, lift} = world.placeOf(thing);
		const size = world.sizeAt(z);
		let half = 46;
		let tall = 64;
		let lean = 0;
		if (isFlora(thing)) {
			const {kind, height, bow} = thing.genes;
			const extra = {daisy: 20, bell: 16, tree: 18, spike: 6, fern: 6, cap: 6}[kind];
			half = {tree: 84, fern: 52, bell: 40, daisy: 30, spike: 30, cap: 30}[kind];
			tall = Math.max(24, height * (0.12 + 0.95 * clamp(thing.growth / 0.65)) + extra);
			if (kind !== 'tree' && kind !== 'fern') lean = bow * tall * 0.5;
		} else if (thing.kind === 'lamp') {
			half = 30;
		}
		const screenX = world.screenX(x) + lean * size;
		const foot = world.screenY(x, z, lift) + 5 * size;
		c.strokeStyle = '#fff';
		c.lineWidth = 1;
		const left = Math.round(screenX - half * size) + 0.5;
		const top = Math.round(foot - tall * size) + 0.5;
		c.strokeRect(left, top, Math.round(half * 2 * size), Math.round(tall * size));
		const labelX = clamp(screenX, 95, Math.max(95, world.width - 95));
		const [title, detail] = this.describe(thing);
		this.paintText(title, detail, labelX, Math.max(20, foot - tall * size - 26));
	}

	private describe(thing: Thing): [string, string] {
		const {world} = this;
		const by = isFlora(thing) ? thing.plant.by : thing.by;
		const planter = by === world.me?.id ? 'you' : (world.nameOf(by) ?? 'someone');
		if (!isFlora(thing)) {
			return [thing.kind === 'lamp' ? 'Lantern' : 'Bench', by ? `put here by ${planter}` : 'always been here'];
		}
		const {plant} = thing;
		let origin = by ? `planted by ${planter}` : 'growing wild';
		if (plant.cross) origin = 'crossed by the moths';
		const growth = describeGrowth(thing, world.showTimes, world.now);
		return [plantName(plant.kind, plant.cross?.name ?? null), `${origin}, ${growth}`];
	}
}
