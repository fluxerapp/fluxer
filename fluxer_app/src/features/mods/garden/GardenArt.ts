// SPDX-License-Identifier: AGPL-3.0-or-later

import {clamp, type Genes, mix, seededRandom} from '@app/features/mods/garden/GardenGenes';
import type {DecorKind} from '@app/features/mods/garden/GardenModel';

type Context = CanvasRenderingContext2D;
type Curve = (share: number) => [number, number];

export const TAU = Math.PI * 2;
const LEAF = '#3f8a5a';
const LEAF_LIGHT = '#57a86c';
/** One tree, one canvas for each step of its growth. The oldest drawings are dropped first. */
const TREE_CACHE_LIMIT = 90;
const TREE_STEPS = 26;

export function smooth(share: number): number {
	return share * share * (3 - 2 * share);
}

export function hsl(hue: number, saturation: number, lightness: number, alpha = 1): string {
	return `hsla(${((hue % 360) + 360) % 360},${saturation}%,${lightness}%,${alpha})`;
}

export function oval(c: Context, x: number, y: number, radiusX: number, radiusY = radiusX, turn = 0): void {
	c.beginPath();
	c.ellipse(x, y, radiusX, radiusY, turn, 0, TAU);
	c.fill();
}

/** Opens a little too far and settles back, like a flower does in a time lapse. */
function pop(share: number): number {
	if (share <= 0) return 0;
	return share >= 1 ? 1 : 1 + 2.2 * (share - 1) ** 3 + 1.2 * (share - 1) ** 2;
}

function stemCurve(height: number, bow: number, bend: number): Curve {
	const tip = bow * height + bend;
	const middle = bend * 0.15;
	return (t) => [2 * (1 - t) * t * middle + t * t * tip, -height * (2 * (1 - t) * t * 0.55 + t * t)];
}

function strokeCurve(c: Context, curve: Curve, steps = 8): void {
	c.beginPath();
	c.moveTo(0, 0);
	for (let step = 1; step <= steps; step += 1) c.lineTo(...curve(step / steps));
	c.stroke();
}

function drawLeaf(c: Context, x: number, y: number, angle: number, length: number, width: number): void {
	c.save();
	c.translate(x, y);
	c.rotate(angle);
	c.beginPath();
	c.moveTo(0, 0);
	c.quadraticCurveTo(length * 0.45, -width, length, 0);
	c.quadraticCurveTo(length * 0.45, width, 0, 0);
	c.fill();
	c.restore();
}

function drawPetal(c: Context, shape: number, l: number, w: number): void {
	c.beginPath();
	c.moveTo(0, 0);
	if (shape === 0) {
		c.bezierCurveTo(l * 0.35, -w * 1.1, l * 1.05, -w * 0.8, l, 0);
		c.bezierCurveTo(l * 1.05, w * 0.8, l * 0.35, w * 1.1, 0, 0);
	} else if (shape === 1) {
		c.quadraticCurveTo(l * 0.5, -w * 1.25, l * 1.1, 0);
		c.quadraticCurveTo(l * 0.5, w * 1.25, 0, 0);
	} else {
		c.bezierCurveTo(l * 0.3, -w * 1.2, l * 1.15, -w * 1.2, l * 0.86, 0);
		c.bezierCurveTo(l * 1.15, w * 1.2, l * 0.3, w * 1.2, 0, 0);
	}
	c.fill();
}

const treeDrawings = new Map<string, HTMLCanvasElement>();

function getTreeDrawing(genes: Genes, growth: number): HTMLCanvasElement {
	const step = Math.round(growth * TREE_STEPS);
	const key = `${genes.seed}:${step}`;
	const known = treeDrawings.get(key);
	if (known) return known;
	const canvas = document.createElement('canvas');
	canvas.width = 880;
	canvas.height = 720;
	const c = canvas.getContext('2d');
	if (!c) return canvas;
	c.scale(2, 2);
	c.translate(220, 352);
	c.lineCap = 'round';
	const grown = step / TREE_STEPS;
	const random = seededRandom(genes.seed);
	const leaves: Array<{x: number; y: number; radius: number; shade: number}> = [];
	const grow = (x: number, y: number, angle: number, length: number, width: number, depth: number): void => {
		const share = clamp(grown * 6.2 - depth * 0.85);
		if (share <= 0) return;
		const reach = length * smooth(share);
		const endX = x + Math.cos(angle) * reach;
		const endY = y + Math.sin(angle) * reach;
		const sag = (random() - 0.5) * reach * 0.3;
		c.strokeStyle = depth < 2 ? '#54463f' : '#6a574c';
		c.lineWidth = Math.max(1, width * (0.35 + 0.65 * grown));
		c.beginPath();
		c.moveTo(x, y);
		c.quadraticCurveTo((x + endX) / 2 + sag, (y + endY) / 2, endX, endY);
		c.stroke();
		if (depth >= 2) {
			for (let index = 0; index < 5; index += 1) {
				const leafX = endX + (random() - 0.5) * 34;
				const leafY = endY + (random() - 0.5) * 28;
				leaves.push({x: leafX, y: leafY, radius: 7 + random() * 9, shade: random()});
			}
		}
		if (depth >= 5) return;
		const branches = depth >= 1 && random() < 0.35 ? 3 : 2;
		for (let index = 0; index < branches; index += 1) {
			const spread = (index - (branches - 1) / 2) * (0.62 + random() * 0.3) + (random() - 0.5) * 0.3;
			grow(endX, endY, angle + spread, length * (0.68 + random() * 0.14), width * 0.62, depth + 1);
		}
	};
	grow(0, 0, -Math.PI / 2 + genes.bow * 0.2, genes.height * 0.28, 15, 0);
	const {hue, hueShift, saturation, lightness} = genes;
	const leafSize = clamp(grown * 1.7 - 0.35);
	leaves.sort((a, b) => b.y - a.y);
	for (const {x, y, radius, shade} of leaves) {
		c.fillStyle = hsl(hue + hueShift * shade * 0.4, saturation * 0.75, lightness - 22 + shade * 10);
		oval(c, x, y + 4, radius * leafSize);
	}
	for (const {x, y, radius, shade} of leaves) {
		c.fillStyle = hsl(hue + hueShift * shade * 0.5, saturation * 0.85, lightness - 6 + shade * 14);
		oval(c, x - 1, y - 2, radius * leafSize * 0.72);
	}
	c.fillStyle = hsl(hue + hueShift * 0.6, saturation, lightness + 16, 0.8);
	for (const {x, y, radius, shade} of leaves) {
		if (shade > 0.5) oval(c, x - radius * 0.25, y - radius * 0.35, radius * leafSize * 0.26);
	}
	if (treeDrawings.size >= TREE_CACHE_LIMIT) {
		for (const oldest of treeDrawings.keys()) {
			treeDrawings.delete(oldest);
			break;
		}
	}
	treeDrawings.set(key, canvas);
	return canvas;
}

function drawFern(c: Context, genes: Genes, rise: number, bend: number): void {
	const random = seededRandom(genes.seed);
	const fronds = 7;
	for (let index = 0; index < fronds; index += 1) {
		const angle = (index / (fronds - 1) - 0.5) * 2.1 + (random() - 0.5) * 0.2;
		const open = clamp(rise * 1.5 - Math.abs(index - 3) * 0.12);
		const length = genes.height * genes.size * open;
		const curve: Curve = (t) => {
			const turn = angle * (0.35 + t * 0.75) + (1 - open) * t * 3 + bend * 0.012 * t;
			return [Math.sin(turn) * length * t, -Math.cos(turn) * length * t * (1 - 0.22 * Math.abs(angle) * t)];
		};
		c.strokeStyle = index % 2 ? LEAF : LEAF_LIGHT;
		c.lineWidth = 2;
		strokeCurve(c, curve, 9);
		c.lineWidth = 2.3;
		c.beginPath();
		for (let t = 0.18; t < 1; t += 0.075) {
			const [x, y] = curve(t);
			const [nextX, nextY] = curve(Math.min(1, t + 0.05));
			const direction = Math.atan2(nextY - y, nextX - x);
			const leaflet = (1 - t) * 15 * open * genes.size + 2;
			for (const side of [-1.05, 1.05]) {
				c.moveTo(x, y);
				c.lineTo(x + Math.cos(direction + side) * leaflet, y + Math.sin(direction + side) * leaflet);
			}
		}
		c.stroke();
	}
}

function drawCaps(c: Context, genes: Genes, growth: number, bend: number): void {
	const {hue, hueShift, saturation, lightness} = genes;
	const random = seededRandom(genes.seed);
	for (const [offset, share] of [
		[-15, 0.62],
		[14, 0.75],
		[0, 1],
	] as const) {
		const size = clamp(growth * 1.5 - (1 - share) * 0.5);
		const top = genes.height * share * smooth(size);
		const w = (13 + random() * 5) * share * genes.size * size;
		const x = offset * size + bend * 0.35 * share;
		c.strokeStyle = '#e6dfcf';
		c.lineWidth = 5 * share * size + 1;
		c.beginPath();
		c.moveTo(offset, 0);
		c.quadraticCurveTo(offset, -top * 0.6, x, -top);
		c.stroke();
		c.fillStyle = hsl(hue, saturation * 0.6, 38);
		oval(c, x, -top, w, w * 0.28);
		c.fillStyle = hsl(hue, saturation, lightness - 12);
		c.beginPath();
		c.moveTo(x - w, -top);
		c.bezierCurveTo(x - w * 0.95, -top - w * 1.25, x + w * 0.95, -top - w * 1.25, x + w, -top);
		c.quadraticCurveTo(x, -top + w * 0.2, x - w, -top);
		c.fill();
		c.fillStyle = hsl(hue + hueShift, 60, 88, 0.85);
		for (const [spotX, spotY, spot] of [
			[-0.4, 0.45, 0.14],
			[0.15, 0.68, 0.17],
			[0.5, 0.36, 0.11],
		] as const) {
			oval(c, x + spotX * w, -top - spotY * w, spot * w);
		}
	}
}

interface FlowerColors {
	light: string;
	dark: string;
	heart: string;
}

function drawDaisyHead(
	c: Context,
	genes: Genes,
	colors: FlowerColors,
	rise: number,
	bloom: number,
	bend: number,
): void {
	c.rotate(genes.bow * 0.9 + bend * 0.012);
	if (bloom <= 0) {
		c.fillStyle = rise > 0.7 ? colors.dark : LEAF_LIGHT;
		oval(c, 0, -3, 3 + rise * 3, 4 + rise * 5);
		return;
	}
	c.scale(bloom * genes.size, bloom * genes.size * 0.86);
	const width = Math.min(8.5, 40 / genes.petals);
	for (const [color, turn, length, breadth] of [
		[colors.dark, 0.5, 21.84, width],
		[colors.light, 0, 19.32, width * 0.86],
	] as const) {
		c.fillStyle = color;
		for (let index = 0; index < genes.petals; index += 1) {
			c.save();
			c.rotate(((index + turn) / genes.petals) * TAU);
			drawPetal(c, genes.petalShape, length, breadth);
			c.restore();
		}
	}
	c.fillStyle = hsl(genes.hue + genes.hueShift + 20, 70, 38);
	oval(c, 0, 0, 7);
	c.fillStyle = colors.heart;
	for (let index = 0; index < 9; index += 1) {
		const angle = index * 2.4;
		const radius = 1.75 * Math.sqrt(index);
		oval(c, Math.cos(angle) * radius, Math.sin(angle) * radius, 1.35);
	}
}

function drawBells(
	c: Context,
	genes: Genes,
	colors: FlowerColors,
	rise: number,
	bloom: number,
	bend: number,
	time: number,
): void {
	const side = genes.bow < 0 ? -1 : 1;
	const bells = 3 + (genes.petals % 2);
	const reach = 46 * genes.size * clamp(rise * 1.4 - 0.4);
	c.strokeStyle = LEAF;
	c.lineWidth = 2.4;
	c.beginPath();
	c.moveTo(0, 0);
	c.quadraticCurveTo(side * reach * 0.5, -reach * 0.62, side * reach * 1.35, reach * 0.12);
	c.stroke();
	for (let index = 0; index < bells; index += 1) {
		const t = (index + 0.6) / bells;
		const size = (bloom || rise * 0.25) * genes.size * (0.86 - index * 0.1);
		c.save();
		c.translate(side * reach * (t * (1 - t) + t * t * 1.35), reach * (-1.24 * t * (1 - t) + 0.12 * t * t));
		c.rotate(Math.sin(time * 1.6 + (genes.seed % 7) + index) * 0.09 - bend * 0.02);
		c.strokeStyle = LEAF_LIGHT;
		c.lineWidth = 1.4;
		c.beginPath();
		c.moveTo(0, 0);
		c.lineTo(0, 5);
		c.stroke();
		c.translate(0, 4);
		c.scale(size, size);
		c.fillStyle = colors.dark;
		oval(c, 0, 17, 9.5, 2.8);
		c.fillStyle = colors.light;
		c.beginPath();
		c.moveTo(-2, 0);
		c.bezierCurveTo(-9, 3, -6, 12, -10.5, 17);
		c.quadraticCurveTo(-5, 14.5, -3.4, 18.6);
		c.quadraticCurveTo(0, 14.5, 3.4, 18.6);
		c.quadraticCurveTo(5, 14.5, 10.5, 17);
		c.bezierCurveTo(6, 12, 9, 3, 2, 0);
		c.fill();
		c.fillStyle = colors.heart;
		oval(c, 0, 19.5, 1.9);
		c.restore();
	}
}

function drawSpire(c: Context, genes: Genes, colors: FlowerColors, stem: Curve, growth: number, rise: number): void {
	const blossoms = 26;
	for (let index = 0; index < blossoms; index += 1) {
		const t = 0.42 + (0.58 * index) / blossoms;
		const open = clamp((growth - 0.4 - (t - 0.42) * 0.62) * 5);
		if (open <= 0 || rise < t * 0.9) continue;
		const [stemX, y] = stem(t);
		const angle = index * 2.4;
		const x = stemX + Math.cos(angle) * (1.25 - t) * 14.25 * genes.size * open;
		const radius = (1.32 - t) * 8.6 * genes.size * open;
		c.fillStyle = Math.sin(angle) > 0 ? colors.dark : colors.light;
		for (let petal = 0; petal < 4; petal += 1) {
			const turn = (petal * TAU) / 4 + angle;
			oval(c, x + Math.cos(turn) * radius * 0.5, y + Math.sin(turn) * radius * 0.45, radius * 0.55);
		}
		c.fillStyle = colors.heart;
		oval(c, x, y, radius * 0.24);
	}
}

/** Draws a plant standing at the origin. `bend` is how far its tip leans, in world units. */
export function drawPlant(c: Context, genes: Genes, growth: number, bend: number, time: number): void {
	const {kind, hue, hueShift, saturation, lightness, size} = genes;
	c.lineCap = 'round';
	c.lineJoin = 'round';
	if (kind === 'tree') {
		c.save();
		c.transform(1, 0, -bend / 260, 1, 0, 0);
		c.drawImage(getTreeDrawing(genes, growth), -220, -352, 440, 360);
		c.restore();
		return;
	}
	const rise = smooth(clamp(growth / 0.65));
	if (kind === 'fern') {
		drawFern(c, genes, rise, bend);
		return;
	}
	if (kind === 'cap') {
		drawCaps(c, genes, growth, bend);
		return;
	}
	const spire = kind === 'spike';
	const stem = stemCurve(Math.max(5, genes.height * (0.08 + 0.92 * rise)), genes.bow, bend);
	c.strokeStyle = LEAF;
	c.lineWidth = spire ? 3.6 : 3;
	strokeCurve(c, stem);
	const leaves = spire ? 5 : 3;
	for (let index = 0; index < leaves; index += 1) {
		const t = 0.1 + (0.42 * index) / leaves;
		const open = clamp((rise - t) * 2.6);
		if (open <= 0) continue;
		const [x, y] = stem(t);
		c.fillStyle = index % 2 ? LEAF_LIGHT : LEAF;
		const angle = (index % 2 ? -0.55 : Math.PI + 0.55) - bend * 0.004;
		drawLeaf(c, x, y, angle, (spire ? 30 : 24) * open * size, 6 * open);
	}
	const colors = {
		light: hsl(hue, saturation, lightness),
		dark: hsl(hue + hueShift * 0.35, saturation, lightness - 16),
		heart: hsl(hue + hueShift, 75, 72),
	};
	if (spire) {
		drawSpire(c, genes, colors, stem, growth, rise);
		return;
	}
	const bloom = pop(clamp((growth - 0.6) / 0.4));
	c.save();
	c.translate(...stem(1));
	if (kind === 'daisy') drawDaisyHead(c, genes, colors, rise, bloom, bend);
	else drawBells(c, genes, colors, rise, bloom, bend, time);
	c.restore();
}

export function drawDecor(c: Context, kind: DecorKind): void {
	const block = (color: string, ...boxes: Array<readonly [number, number, number, number]>): void => {
		c.fillStyle = color;
		for (const box of boxes) c.fillRect(...box);
	};
	if (kind === 'lamp') {
		block('#2b3f40', [-2, -58, 4, 58], [-9, -3, 18, 4], [-2, -60, 17, 3]);
		block('#1c2c2d', [8, -57, 14, 3], [8, -39, 14, 3]);
		block('#ffd58a', [10, -54, 10, 15]);
		c.strokeStyle = '#1c2c2d';
		c.lineWidth = 1.4;
		c.strokeRect(10, -54, 10, 15);
		return;
	}
	block('#4b3a30', [-30, -17, 6, 18], [24, -17, 6, 18]);
	block('#8c6a50', [-38, -21, 76, 6]);
	block('#a57f61', [-38, -21, 76, 2.5]);
	block('#7a5b45', [-36, -38, 72, 5], [-36, -30, 72, 5]);
	block('#4b3a30', [-31, -40, 4, 24], [27, -40, 4, 24]);
}

export function drawWateringCan(c: Context, x: number, y: number, angle: number): void {
	c.save();
	c.translate(x, y);
	c.rotate(angle);
	c.fillStyle = '#7fb7ac';
	c.fillRect(-9, -7, 16, 14);
	c.strokeStyle = '#7fb7ac';
	c.lineWidth = 3;
	c.beginPath();
	c.moveTo(6, 3);
	c.lineTo(17, -6);
	c.stroke();
	c.lineWidth = 2.2;
	c.beginPath();
	c.arc(-9, 0, 6, 1.6, 4.7);
	c.stroke();
	c.fillStyle = '#5c968b';
	c.fillRect(-9, 4, 16, 3);
	c.restore();
}

export function drawTrowel(c: Context): void {
	c.fillStyle = '#a57f61';
	c.fillRect(-2.5, -15, 5, 14);
	c.fillStyle = '#b9ccc7';
	c.beginPath();
	c.moveTo(-6, -1);
	c.lineTo(6, -1);
	c.quadraticCurveTo(6, 10, 0, 15);
	c.quadraticCurveTo(-6, 10, -6, -1);
	c.fill();
}

export interface GardenerLook {
	color: string;
	facing: 1 | -1;
	speed: number;
	step: number;
	rising: number;
	sitting: boolean;
	watering: boolean;
	waving: boolean;
}

/** A hooded gardener with their feet at the origin. */
export function drawGardener(c: Context, look: GardenerLook, time: number): void {
	const {color, step, sitting, rising} = look;
	const pace = clamp(look.speed / 90);
	const stride = Math.sin(step);
	c.save();
	c.scale(look.facing, 1);
	c.fillStyle = '#16282a';
	if (sitting) {
		oval(c, 9, -20, 5, 3);
	} else {
		oval(c, -4 + stride * 7 * pace, -2 - Math.max(0, stride) * 4 * pace, 4.6, 3.2);
		oval(c, 5 - stride * 7 * pace, -2 - Math.max(0, -stride) * 4 * pace, 4.6, 3.2);
	}
	const bob = Math.abs(stride) * 3 * pace + Math.sin(time * 2 + step) * 0.6;
	c.translate(0, -(sitting ? 20 : 4) - bob);
	c.rotate(pace * 0.09 + (rising ? -0.06 : 0));
	c.strokeStyle = color;
	c.lineWidth = 5;
	c.lineCap = 'round';
	c.beginPath();
	c.moveTo(-4, -23);
	const flutter = Math.sin(time * 6 + step) * 3 * (pace + 0.25);
	c.quadraticCurveTo(-14 - pace * 8, -24 + stride * 2, -20 - pace * 13, -17 + flutter - rising * 0.012);
	c.stroke();
	c.fillStyle = '#24413f';
	c.beginPath();
	c.moveTo(-8, -24);
	c.quadraticCurveTo(-15, -6, -13, 0);
	c.quadraticCurveTo(0, 4, 13, 0);
	c.quadraticCurveTo(14, -8, 8, -24);
	c.fill();
	c.fillStyle = '#31564f';
	c.beginPath();
	c.moveTo(2, -24);
	c.quadraticCurveTo(6, -8, 4, 1.6);
	c.quadraticCurveTo(9, 1.4, 13, 0);
	c.quadraticCurveTo(14, -8, 8, -24);
	c.fill();
	c.fillStyle = color;
	c.beginPath();
	c.moveTo(-13, -27);
	c.bezierCurveTo(-15, -47, 2, -52, -4, -54);
	c.bezierCurveTo(14, -50, 15, -36, 12, -26);
	c.quadraticCurveTo(0, -20, -13, -27);
	c.fill();
	c.fillStyle = 'rgba(8,24,26,.16)';
	c.beginPath();
	c.moveTo(-13, -27);
	c.bezierCurveTo(-14, -38, -9, -44, -7, -46);
	c.bezierCurveTo(-9, -36, -6, -28, -2, -23.6);
	c.quadraticCurveTo(-8, -24, -13, -27);
	c.fill();
	c.fillStyle = '#0b1a1c';
	oval(c, 4, -34, 8, 8.4);
	c.fillStyle = '#d8fff2';
	const blink = (time + step * 3) % 4.3 < 0.12 ? 0.15 : 1;
	for (const x of [1.4, 7.4]) oval(c, x, -34.5, 1.5, 2.5 * blink);
	if (look.waving) {
		c.strokeStyle = '#31564f';
		c.lineWidth = 5;
		c.beginPath();
		c.moveTo(9, -20);
		c.lineTo(17, -34 + Math.sin(time * 14) * 5);
		c.stroke();
	}
	if (look.watering) drawWateringCan(c, 15, -16, 0.5);
	c.restore();
}

export type Color = readonly [number, number, number, number];

export interface Light {
	top: Color;
	middle: Color;
	low: Color;
	/** Laid over the garden, so that it matches the sky. */
	tint: Color;
	/** From 0 by day to 1 at night. */
	night: number;
}

export const SKY_NAMES = ['Night', 'Dawn', 'Day', 'Dusk'] as const;
const SKIES: ReadonlyArray<Light> = [
	{top: [5, 14, 18, 1], middle: [13, 38, 42, 1], low: [34, 86, 84, 1], tint: [4, 20, 32, 0.5], night: 1},
	{top: [34, 52, 78, 1], middle: [142, 102, 122, 1], low: [246, 190, 146, 1], tint: [60, 34, 60, 0.16], night: 0.25},
	{top: [58, 140, 154, 1], middle: [128, 192, 188, 1], low: [218, 236, 208, 1], tint: [0, 0, 0, 0], night: 0},
	{top: [16, 38, 50, 1], middle: [52, 92, 102, 1], low: [232, 146, 98, 1], tint: [42, 24, 44, 0.3], night: 0.55},
];

export function blend(from: Color, to: Color, share: number): Color {
	return [
		mix(from[0], to[0], share),
		mix(from[1], to[1], share),
		mix(from[2], to[2], share),
		mix(from[3], to[3], share),
	];
}

export function rgba([red, green, blue, alpha]: Color, opacity = alpha): string {
	return `rgba(${Math.round(red)},${Math.round(green)},${Math.round(blue)},${opacity})`;
}

/** Each time of day holds for a while, then turns into the next. `hour` runs from 0 to 4. */
export function getLight(hour: number): Light {
	const from = SKIES[Math.floor(hour) % 4] as Light;
	const to = SKIES[(Math.floor(hour) + 1) % 4] as Light;
	const share = smooth(clamp(((hour % 1) - 0.45) / 0.55));
	return {
		top: blend(from.top, to.top, share),
		middle: blend(from.middle, to.middle, share),
		low: blend(from.low, to.low, share),
		tint: blend(from.tint, to.tint, share),
		night: mix(from.night, to.night, share),
	};
}
