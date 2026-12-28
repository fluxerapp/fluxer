// SPDX-License-Identifier: AGPL-3.0-or-later

import {clamp, mix} from '@app/features/mods/garden/GardenGenes';

type Context = CanvasRenderingContext2D;
type Point = readonly [number, number];
type Feeling = 'scared' | 'angry' | 'sad' | 'happy' | null;
type Tone = 'plain' | 'loud' | 'swaying';

export const GARDEN_FONT = '"Inter Tight", Inter, Arial, sans-serif';
const TEXT_FONT = `500 14px ${GARDEN_FONT}`;
const NAME_FONT = `700 13px ${GARDEN_FONT}`;
const LINE_HEIGHT = 18;
const LETTERS_PER_SECOND = 38;
const BOTTOM_MARGIN = 96;
const QUARTER = Math.PI / 2;

const FEELINGS: Record<Exclude<Feeling, null>, RegExp> = {
	scared:
		/\b(?:scared|scary|afraid|terrified|terrifying|creepy|spooky|spooked|nervous|frightened|horrifying|panic|panicking|freaking out|what was that|behind you|help me|eek+|yikes|a{3,}h*)\b|[😱😨😰]/giu,
	angry:
		/\b(?:angry|mad|furious|hate|pissed|annoyed|annoying|livid|raging|stop it|shut up|sick of|knock it off|leave me alone|how dare|wtf|ugh+|gr{2,})\b|[😡😠🤬]/giu,
	sad: /\b(?:sad|sorry|crying|lonely|heartbroken|bummed|sigh|miss (?:you|him|her|them|it))\b|[😢😭😞]/giu,
	happy: /\b(?:ha(?:ha)+|lo+l|love|yay+|woo+|awesome|amazing|so happy|so excited)\b|[😂🎉🥳]/giu,
};
const NEGATED = /\b(?:not|never|dont|isnt|\w+n't)\s+(?:(?:that|so|too|really|even|be|get)\s+)*\w+/gi;

/** The whole bubble takes on the feeling of its words. */
export function readFeeling(text: string): Feeling {
	const plain = text.replace(/’/g, "'").replace(NEGATED, ' ');
	let strongest: Feeling = null;
	let most = 0;
	for (const feeling of ['scared', 'angry', 'sad', 'happy'] as const) {
		const count = plain.match(FEELINGS[feeling])?.length ?? 0;
		if (count > most) {
			most = count;
			strongest = feeling;
		}
	}
	return strongest;
}

function readTone(word: string): Tone {
	if (word.endsWith('!')) return 'loud';
	if (word.length > 2 && /[A-Z]/.test(word) && word === word.toUpperCase()) return 'loud';
	return /^(?:ha(?:ha)+|lo+l|love|woo+|yay+)\b/i.test(word) ? 'swaying' : 'plain';
}

interface Letter {
	text: string;
	x: number;
	line: number;
	tone: Tone;
}

export interface Speech {
	text: string;
	feeling: Feeling;
	bornAt: number;
	letters: ReadonlyArray<Letter> | null;
	lines: number;
	width: number;
	/** How far the bubble has been stretched in from the side, for a speaker who is out of view. */
	edge: number | null;
	lift: number | null;
}

export interface Speaker {
	name: string;
	color: string;
	x: number;
	y: number;
	speech: Speech;
}

export function createSpeech(text: string, time: number): Speech {
	return {
		text,
		feeling: readFeeling(text),
		bornAt: time,
		letters: null,
		lines: 0,
		width: 0,
		edge: null,
		lift: null,
	};
}

export function speechTimeLeft(speech: Speech, time: number): number {
	return 4.5 + speech.text.length * 0.06 - (time - speech.bornAt);
}

function layOut(c: Context, speech: Speech, maxWidth: number): ReadonlyArray<Letter> {
	const lines = [''];
	for (const word of speech.text.split(' ').flatMap((part) => part.match(/.{1,18}/gu) ?? [])) {
		const current = lines[lines.length - 1] ?? '';
		const longer = current ? `${current} ${word}` : word;
		if (!current || c.measureText(longer).width <= maxWidth) lines[lines.length - 1] = longer;
		else lines.push(word);
	}
	const letters: Array<Letter> = [];
	lines.forEach((line, index) => {
		let before = '';
		for (const word of line.split(/( )/)) {
			const tone = readTone(word);
			for (const text of Array.from(word)) {
				letters.push({text, x: c.measureText(before).width, line: index, tone});
				before += text;
			}
		}
	});
	speech.lines = lines.length;
	speech.width = Math.max(...lines.map((line) => c.measureText(line).width));
	return letters;
}

interface BubbleShape {
	x: number;
	y: number;
	width: number;
	height: number;
	feeling: Feeling;
	wobble: number;
	phase: number;
	flatLeft: boolean;
	flatRight: boolean;
	tail: Point | null;
}

function traceSpikes(c: Context, shape: BubbleShape, time: number): void {
	const {x, y, width, height, phase, flatLeft, flatRight, tail} = shape;
	const points: Array<Point> = [];
	const jitter = Math.floor(time * 7);
	const insetX = Math.min(10, width / 4);
	const insetY = Math.min(9, height / 4);
	const right = x + width;
	const bottom = y + height;
	const outerLeft = flatLeft ? x : x - 7;
	const outerRight = flatRight ? right : right + 7;
	let count = 0;
	const addSide = (startX: number, startY: number, endX: number, endY: number, outX: number, outY: number): void => {
		const spikes = Math.max(1, Math.round(Math.hypot(endX - startX, endY - startY) / 20));
		points.push([startX, startY]);
		for (let index = 0; index < spikes; index += 1) {
			count += 1;
			const out = 5 + 3 * Math.sin(count * 2.4 + phase + jitter * 1.7);
			const middle = (index + 0.5) / spikes;
			const end = (index + 1) / spikes;
			points.push([mix(startX, endX, middle) + outX * out, mix(startY, endY, middle) + outY * out]);
			points.push([mix(startX, endX, end), mix(startY, endY, end)]);
		}
	};
	points.push([outerLeft, y - 6]);
	addSide(x + insetX, y, right - insetX, y, 0, -1);
	points.push([outerRight, y - 6]);
	if (!flatRight) addSide(right, y + insetY, right, bottom - insetY, 1, 0);
	points.push([outerRight, bottom + 6]);
	if (tail) {
		const at = clamp(tail[0], x + insetX + 10, right - insetX - 10);
		addSide(right - insetX, bottom, at + 9, bottom, 0, 1);
		points.push([tail[0], tail[1] + 3]);
		addSide(at - 9, bottom, x + insetX, bottom, 0, 1);
	} else {
		addSide(right - insetX, bottom, x + insetX, bottom, 0, 1);
	}
	points.push([outerLeft, bottom + 6]);
	if (!flatLeft) addSide(x, bottom - insetY, x, y + insetY, -1, 0);
	c.lineJoin = 'miter';
	c.beginPath();
	for (const point of points) c.lineTo(...point);
	c.closePath();
}

const WOBBLE_SPEED: Partial<Record<Exclude<Feeling, null>, number>> = {scared: 6, sad: 0.4};

function traceBlob(c: Context, shape: BubbleShape, time: number): void {
	const {x, y, width, height, feeling, phase, flatLeft, flatRight, tail} = shape;
	const points: Array<Point> = [];
	const clock = time * ((feeling && WOBBLE_SPEED[feeling]) ?? 1);
	const wobble = shape.wobble + (feeling === 'scared' ? 0.6 : 0);
	const radius = Math.min(16, height / 2, width / 2);
	const left = flatLeft ? 0 : radius;
	const right = flatRight ? 0 : radius;
	const add = (pointX: number, pointY: number, outX: number, outY: number): void => {
		const index = points.length;
		const pinned = (flatLeft && pointX < x + 1) || (flatRight && pointX > x + width - 1);
		const wave = Math.sin(clock * 3.3 + index * 1.9 + phase) + 0.6 * Math.sin(clock * 5.1 + index * 2.7 + phase);
		const out = pinned ? 0 : wobble * wave;
		const droop = feeling === 'sad' ? 6 * ((2 * (pointX - x)) / Math.max(1, width) - 1) ** 2 : 0;
		points.push([pointX + outX * out, pointY + outY * out + droop]);
	};
	const addCorner = (centerX: number, centerY: number, size: number, start: number): void => {
		for (let step = 0; step < 4; step += 1) {
			const angle = start + (step / 3) * QUARTER;
			add(centerX + Math.cos(angle) * size, centerY + Math.sin(angle) * size, Math.cos(angle), Math.sin(angle));
		}
	};
	const addSide = (startX: number, startY: number, endX: number, endY: number, outX: number, outY: number): void => {
		const steps = Math.floor(Math.hypot(endX - startX, endY - startY) / 30);
		for (let step = 1; step <= steps; step += 1) {
			const share = step / (steps + 1);
			add(mix(startX, endX, share), mix(startY, endY, share), outX, outY);
		}
	};
	const farX = x + width;
	const farY = y + height;
	addCorner(x + left, y + left, left, QUARTER * 2);
	addSide(x + left, y, farX - right, y, 0, -1);
	addCorner(farX - right, y + right, right, QUARTER * 3);
	addSide(farX, y + right, farX, farY - right, 1, 0);
	addCorner(farX - right, farY - right, right, 0);
	if (tail) {
		const at = clamp(tail[0], x + left + 8, farX - right - 8);
		const tip: Point = [tail[0] + Math.sin(clock * 2.4 + phase) * 2, tail[1]];
		addSide(farX - right, farY, at + 8, farY, 0, 1);
		// Each point twice, which keeps the tail sharp where the rest of the outline is round.
		points.push([at + 8, farY], [at + 8, farY], tip, tip, [at - 8, farY], [at - 8, farY]);
		addSide(at - 8, farY, x + left, farY, 0, 1);
	} else {
		addSide(farX - right, farY, x + left, farY, 0, 1);
	}
	addCorner(x + left, farY - left, left, QUARTER);
	addSide(x, farY - left, x, y + left, -1, 0);
	const between = (a: Point, b: Point): Point => [(a[0] + b[0]) / 2, (a[1] + b[1]) / 2];
	const last = points[points.length - 1] as Point;
	c.lineJoin = 'round';
	c.beginPath();
	c.moveTo(...between(last, points[0] as Point));
	points.forEach((point, index) => {
		c.quadraticCurveTo(...point, ...between(point, points[(index + 1) % points.length] as Point));
	});
	c.closePath();
}

function getTremor(feeling: Feeling, time: number): Point {
	switch (feeling) {
		case 'scared':
			return [Math.sin(time * 53) * 1.7 + Math.sin(time * 31) * 0.8, Math.sin(time * 47 + 1) * 1.3];
		case 'happy':
			return [0, -Math.abs(Math.sin(time * 5)) * 4];
		case 'sad':
			return [Math.sin(time * 1.1) * 1.5, 0];
		default:
			return [0, 0];
	}
}

function drawLetters(c: Context, speech: Speech, x: number, y: number, time: number, calm: boolean): void {
	const typed = (time - speech.bornAt) * LETTERS_PER_SECOND;
	const opacity = c.globalAlpha;
	c.font = TEXT_FONT;
	c.fillStyle = '#f4f8f7';
	(speech.letters ?? []).forEach((letter, index) => {
		const shown = calm ? 1 : clamp((typed - index) / 5);
		if (shown <= 0) return;
		let moveX = 0;
		let moveY = -Math.sin(shown * Math.PI) * 4;
		if (!calm && (letter.tone === 'loud' || speech.feeling === 'scared')) {
			moveX = Math.sin(time * 31 + index * 7) * 1.1;
			moveY += Math.sin(time * 37 + index * 5) * 1.1;
		} else if (!calm && letter.tone === 'swaying') {
			moveY += Math.sin(time * 6 - index * 0.6) * 2;
		}
		c.globalAlpha = opacity * shown;
		c.fillText(letter.text, x + letter.x + moveX, y + letter.line * LINE_HEIGHT + moveY);
	});
	c.globalAlpha = opacity;
}

/** Over the speaker's head, or stretched in from the side when they are out of view. */
export function drawBubbles(
	c: Context,
	speakers: ReadonlyArray<Speaker>,
	view: {width: number; height: number},
	time: number,
	calm: boolean,
): void {
	const placed: Array<{x: number; y: number; width: number; height: number}> = [];
	for (const {name, color, x: headX, y: headY, speech} of speakers) {
		c.save();
		c.textAlign = 'left';
		c.textBaseline = 'middle';
		c.lineWidth = 1;
		c.font = TEXT_FONT;
		speech.letters ??= layOut(c, speech, Math.min(speech.text.length > 90 ? 300 : 220, view.width * 0.55));
		const outside = headX < 6 || headX > view.width - 6;
		const onRight = headX > view.width / 2;
		speech.edge = speech.edge === null || calm ? Number(outside) : mix(speech.edge, Number(outside), 0.18);
		const {edge} = speech;
		const open = calm ? 1 : 1 - (1 - clamp((time - speech.bornAt) / 0.35)) ** 3;
		const tag = onRight ? `${name} →` : `← ${name}`;
		c.font = NAME_FONT;
		const width = Math.max(speech.width, edge > 0.02 ? c.measureText(tag).width * edge : 0) + 24;
		const height = speech.lines * LINE_HEIGHT + 14 + LINE_HEIGHT * edge;
		const margin = 8 * (1 - edge);
		const x = clamp(headX - width / 2, margin, Math.max(margin, view.width - width - margin));
		const tip = headY - 15;
		const top = clamp(tip - 9 - height, 8, Math.max(8, view.height - BOTTOM_MARGIN - height));
		let y = top;
		for (const other of placed) {
			const overlapsX = x < other.x + other.width + 4 && x + width + 4 > other.x;
			const overlapsY = y < other.y + other.height + 6 && y + height + 6 > other.y;
			if (overlapsX && overlapsY) y = other.y - height - 8;
		}
		if (y < 8) y = Math.min(8, top);
		speech.lift = speech.lift === null ? y - top : mix(speech.lift, y - top, 0.2);
		y = top + speech.lift;
		placed.push({x, y, width, height});
		const shownWidth = outside ? width * open : width;
		const shownX = outside && onRight ? view.width - shownWidth : x;
		const shownY = y + (outside ? 0 : (1 - open) * 8);
		c.globalAlpha = clamp(speechTimeLeft(speech, time) / 0.4) * (outside ? 1 : open);
		if (!calm) {
			const [shakeX, shakeY] = getTremor(speech.feeling, time);
			c.translate(outside ? 0 : shakeX, shakeY);
		}
		const typing = (time - speech.bornAt) * LETTERS_PER_SECOND < speech.letters.length;
		const loud = speech.letters.some((letter) => letter.tone === 'loud');
		const hasTail = !outside && tip > shownY + height && shownWidth > 48;
		const shape: BubbleShape = {
			x: shownX,
			y: shownY,
			width: shownWidth,
			height,
			feeling: speech.feeling,
			wobble: 1 + (typing ? 0.8 : 0) + (loud ? 0.8 : 0),
			phase: name.length * 2,
			flatLeft: outside && !onRight,
			flatRight: outside && onRight,
			tail: hasTail ? [headX, tip] : null,
		};
		if (speech.feeling === 'angry') traceSpikes(c, shape, calm ? 0 : time);
		else traceBlob(c, shape, calm ? 0 : time);
		c.fillStyle = 'rgba(9,24,25,.94)';
		c.strokeStyle = 'rgba(200,232,225,.5)';
		c.fill();
		c.stroke();
		c.beginPath();
		c.rect(shownX, shownY, shownWidth, height + 4);
		c.clip();
		const textX = (outside && onRight ? shownX : shownX + shownWidth - width) + 12;
		if (edge > 0.02) {
			const opacity = c.globalAlpha;
			c.globalAlpha = opacity * edge;
			c.fillStyle = color;
			c.font = NAME_FONT;
			c.fillText(tag, textX, shownY + 16);
			c.globalAlpha = opacity;
		}
		drawLetters(c, speech, textX, shownY + 17 + LINE_HEIGHT * edge, time, calm);
		c.restore();
	}
}
