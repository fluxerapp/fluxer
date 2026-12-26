// SPDX-License-Identifier: AGPL-3.0-or-later

export const INTERFACE_SOUND_PRESETS = ['mechanical', 'soft', 'typewriter', 'terminal', 'glass', 'bubbles'] as const;
export type InterfaceSoundPreset = (typeof INTERFACE_SOUND_PRESETS)[number];
export type KeyKind = 'key' | 'space' | 'enter' | 'backspace';
export type ClickKind = 'select' | 'on' | 'off' | 'hover';
export type InterfaceSoundKind = KeyKind | ClickKind;

export function isInterfaceSoundPreset(value: unknown): value is InterfaceSoundPreset {
	return INTERFACE_SOUND_PRESETS.some((preset) => preset === value);
}

type Voice = (time: number) => number;

interface Recipe {
	seconds: number;
	peak: number;
	voice: Voice;
}

/** Small differences in how a key is built, so no two presses in a row are the same recording. */
interface Tone {
	body: number;
	shine: number;
	length: number;
}

const TAU = Math.PI * 2;
const PLAIN_TONE: Tone = {body: 1, shine: 1, length: 1};
const ATTACK_SECONDS = 0.0008;
const RELEASE_SECONDS = 0.004;

function around(spread: number): number {
	return 1 + (Math.random() * 2 - 1) * spread;
}

function randomTone(): Tone {
	return {body: around(0.45), shine: around(0.6), length: around(0.25)};
}

function noise(lowpass: number, highpass: number): () => number {
	let low = 0;
	let slow = 0;
	return () => {
		low += (Math.random() * 2 - 1 - low) * lowpass;
		slow += (low - slow) * highpass;
		return low - slow;
	};
}

const ring = (frequency: number, decay: number): Voice => {
	return (time) => (time < 0 ? 0 : Math.sin(TAU * frequency * time) * Math.exp(-time * decay));
};

const sweep = (from: number, to: number, seconds: number, decay: number): Voice => {
	let phase = 0;
	let last = 0;
	return (time) => {
		if (time < 0) return 0;
		const progress = Math.min(1, time / seconds);
		phase += TAU * from * (to / from) ** progress * (time - last);
		last = time;
		return Math.sin(phase) * Math.exp(-time * decay);
	};
};

const pulse = (frequency: number, start: number, seconds: number, tone: Tone): Voice => {
	const edge = 3 * tone.shine;
	return (time) => {
		const local = time - start;
		if (local < 0 || local > seconds) return 0;
		return Math.tanh(Math.sin(TAU * frequency * local) * edge) * (1 - local / seconds);
	};
};

const mechanicalKey = (pitch: number, body: number, tone: Tone): Voice => {
	const snap = noise(0.8, 0.25);
	const thock = ring(190 * pitch, 55 / tone.length);
	const shell = ring(620 * pitch * around((tone.shine - 1) * 0.3), 95 / tone.length);
	return (time) => {
		const down = snap() * (Math.exp(-time * 420) + (time > 0.062 ? 0.35 * Math.exp(-(time - 0.062) * 520) : 0));
		return down * 0.9 + thock(time) * body * tone.body + shell(time) * 0.35 * tone.shine;
	};
};

const softKey = (pitch: number, tone: Tone): Voice => {
	const cloth = noise(0.16 * tone.shine, 0.02);
	const thump = ring(130 * pitch, 60 / tone.length);
	return (time) => cloth() * Math.exp(-time * 90) * 1.5 + thump(time) * 0.55 * tone.body;
};

const typewriterKey = (pitch: number, tone: Tone): Voice => {
	const strike = noise(0.95, 0.4);
	const metal = ring(2300 * pitch * around((tone.shine - 1) * 0.25), 130 / tone.length);
	const frame = ring(410 * pitch, 60 / tone.length);
	return (time) => strike() * Math.exp(-time * 260) + metal(time) * 0.3 * tone.shine + frame(time) * 0.6 * tone.body;
};

const glassTap = (note: number, decay: number, tone: Tone): Voice => {
	const first = ring(note, decay / tone.length);
	const second = ring(note * 2.76, decay * 1.8);
	const third = ring(note * 5.4, decay * 3);
	return (time) => first(time) + second(time) * 0.4 * tone.body + third(time) * 0.18 * tone.shine;
};

const both = (first: Voice, second: Voice, delay: number): Voice => {
	return (time) => first(time) + second(time - delay);
};

const KEY_RECIPES: Record<InterfaceSoundPreset, Record<KeyKind, (tone: Tone) => Recipe>> = {
	mechanical: {
		key: (tone) => ({seconds: 0.11, peak: 0.42, voice: mechanicalKey(1, 0.7, tone)}),
		space: (tone) => ({seconds: 0.14, peak: 0.5, voice: mechanicalKey(0.68, 1.1, tone)}),
		enter: (tone) => ({seconds: 0.14, peak: 0.52, voice: mechanicalKey(0.8, 1, tone)}),
		backspace: (tone) => ({seconds: 0.11, peak: 0.42, voice: mechanicalKey(1.15, 0.6, tone)}),
	},
	soft: {
		key: (tone) => ({seconds: 0.08, peak: 0.34, voice: softKey(1, tone)}),
		space: (tone) => ({seconds: 0.1, peak: 0.4, voice: softKey(0.75, tone)}),
		enter: (tone) => ({seconds: 0.1, peak: 0.42, voice: softKey(0.85, tone)}),
		backspace: (tone) => ({seconds: 0.08, peak: 0.34, voice: softKey(1.15, tone)}),
	},
	typewriter: {
		key: (tone) => ({seconds: 0.09, peak: 0.4, voice: typewriterKey(1, tone)}),
		space: (tone) => ({seconds: 0.1, peak: 0.36, voice: typewriterKey(0.6, tone)}),
		enter: (tone) => ({seconds: 0.9, peak: 0.4, voice: both(typewriterKey(0.8, tone), glassTap(2093, 6, tone), 0.03)}),
		backspace: (tone) => ({seconds: 0.09, peak: 0.36, voice: typewriterKey(1.25, tone)}),
	},
	terminal: {
		key: (tone) => ({seconds: 0.04, peak: 0.2, voice: pulse(1480, 0, 0.022, tone)}),
		space: (tone) => ({seconds: 0.05, peak: 0.2, voice: pulse(740, 0, 0.03, tone)}),
		enter: (tone) => ({
			seconds: 0.12,
			peak: 0.24,
			voice: both(pulse(988, 0, 0.04, tone), pulse(1976, 0, 0.06, tone), 0.045),
		}),
		backspace: (tone) => ({seconds: 0.05, peak: 0.2, voice: pulse(554, 0, 0.03, tone)}),
	},
	glass: {
		key: (tone) => ({seconds: 0.2, peak: 0.22, voice: glassTap(1568, 32, tone)}),
		space: (tone) => ({seconds: 0.26, peak: 0.24, voice: glassTap(784, 24, tone)}),
		enter: (tone) => ({
			seconds: 0.5,
			peak: 0.26,
			voice: both(glassTap(1175, 14, tone), glassTap(1760, 12, tone), 0.06),
		}),
		backspace: (tone) => ({seconds: 0.2, peak: 0.22, voice: glassTap(1047, 32, tone)}),
	},
	bubbles: {
		key: (tone) => ({
			seconds: 0.07,
			peak: 0.3,
			voice: sweep(420 * tone.body ** 0.3, 980 * tone.shine ** 0.5, 0.05 * tone.length, 45),
		}),
		space: (tone) => ({
			seconds: 0.1,
			peak: 0.34,
			voice: sweep(260 * tone.body ** 0.3, 620 * tone.shine ** 0.5, 0.07 * tone.length, 34),
		}),
		enter: (tone) => ({
			seconds: 0.18,
			peak: 0.34,
			voice: both(
				sweep(380 * tone.body ** 0.3, 900 * tone.shine ** 0.5, 0.05 * tone.length, 40),
				sweep(560 * tone.body ** 0.3, 1400 * tone.shine ** 0.5, 0.06 * tone.length, 34),
				0.07,
			),
		}),
		backspace: (tone) => ({
			seconds: 0.08,
			peak: 0.3,
			voice: sweep(900 * tone.body ** 0.3, 380 * tone.shine ** 0.5, 0.06 * tone.length, 42),
		}),
	},
};

const PITCHES: Record<InterfaceSoundPreset, {select: number; on: number; off: number}> = {
	mechanical: {select: 1.3, on: 1.5, off: 1},
	soft: {select: 1.4, on: 1.6, off: 1.1},
	typewriter: {select: 0.9, on: 1.1, off: 0.7},
	terminal: {select: 1175, on: 1568, off: 784},
	glass: {select: 1319, on: 1760, off: 880},
	bubbles: {select: 700, on: 900, off: 500},
};

function clickVoice(preset: InterfaceSoundPreset, pitch: number, kind: ClickKind, tone: Tone): Recipe {
	if (preset === 'terminal') {
		if (kind === 'select') return {seconds: 0.06, peak: 0.22, voice: pulse(pitch, 0, 0.035, tone)};
		const from = kind === 'on' ? pitch * 0.75 : pitch * 1.33;
		return {seconds: 0.12, peak: 0.22, voice: both(pulse(from, 0, 0.035, tone), pulse(pitch, 0, 0.05, tone), 0.045)};
	}
	if (preset === 'glass') return {seconds: 0.3, peak: 0.24, voice: glassTap(pitch, 20, tone)};
	if (preset === 'bubbles') {
		return {seconds: 0.09, peak: 0.3, voice: sweep(pitch * 0.6, pitch * (kind === 'off' ? 0.4 : 1.6), 0.06, 38)};
	}
	const seconds = 0.1;
	if (preset === 'soft') return {seconds, peak: 0.34, voice: softKey(pitch, tone)};
	if (preset === 'typewriter') return {seconds, peak: 0.34, voice: typewriterKey(pitch, tone)};
	return {seconds, peak: 0.38, voice: mechanicalKey(pitch, 0.5, tone)};
}

function recipeFor(preset: InterfaceSoundPreset, kind: InterfaceSoundKind, tone: Tone): Recipe {
	switch (kind) {
		case 'key':
		case 'space':
		case 'enter':
		case 'backspace':
			return KEY_RECIPES[preset][kind](tone);
		case 'hover': {
			const select = clickVoice(preset, PITCHES[preset].select, 'select', tone);
			return {...select, seconds: Math.min(select.seconds, 0.05), peak: select.peak * 0.3};
		}
		default:
			return clickVoice(preset, PITCHES[preset][kind], kind, tone);
	}
}

export function renderInterfaceSound(
	context: BaseAudioContext,
	preset: InterfaceSoundPreset,
	kind: InterfaceSoundKind,
	varied: boolean,
): AudioBuffer {
	const {seconds, peak, voice} = recipeFor(preset, kind, varied ? randomTone() : PLAIN_TONE);
	const length = Math.ceil(seconds * context.sampleRate);
	const buffer = context.createBuffer(1, length, context.sampleRate);
	const samples = buffer.getChannelData(0);
	let loudest = 0;
	for (let i = 0; i < length; i++) {
		const time = i / context.sampleRate;
		const edge = Math.min(1, time / ATTACK_SECONDS, (seconds - time) / RELEASE_SECONDS);
		const value = voice(time) * edge;
		samples[i] = value;
		loudest = Math.max(loudest, Math.abs(value));
	}
	const scale = loudest > 0 ? peak / loudest : 0;
	for (let i = 0; i < length; i++) samples[i] = (samples[i] ?? 0) * scale;
	return buffer;
}
