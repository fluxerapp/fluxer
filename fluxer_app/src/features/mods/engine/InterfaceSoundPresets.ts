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

const TAU = Math.PI * 2;
const ATTACK_SECONDS = 0.0008;
const RELEASE_SECONDS = 0.004;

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

const pulse = (frequency: number, start: number, seconds: number): Voice => {
	return (time) => {
		const local = time - start;
		if (local < 0 || local > seconds) return 0;
		return Math.tanh(Math.sin(TAU * frequency * local) * 3) * (1 - local / seconds);
	};
};

const mechanicalKey = (pitch: number, body: number): Voice => {
	const snap = noise(0.8, 0.25);
	const thock = ring(190 * pitch, 55);
	const shell = ring(620 * pitch, 95);
	return (time) => {
		const down = snap() * (Math.exp(-time * 420) + (time > 0.062 ? 0.35 * Math.exp(-(time - 0.062) * 520) : 0));
		return down * 0.9 + thock(time) * body + shell(time) * 0.35;
	};
};

const softKey = (pitch: number): Voice => {
	const cloth = noise(0.16, 0.02);
	const thump = ring(130 * pitch, 60);
	return (time) => cloth() * Math.exp(-time * 90) * 1.5 + thump(time) * 0.55;
};

const typewriterKey = (pitch: number): Voice => {
	const strike = noise(0.95, 0.4);
	const metal = ring(2300 * pitch, 130);
	const frame = ring(410 * pitch, 60);
	return (time) => strike() * Math.exp(-time * 260) + metal(time) * 0.3 + frame(time) * 0.6;
};

const glassTap = (note: number, decay: number): Voice => {
	const first = ring(note, decay);
	const second = ring(note * 2.76, decay * 1.8);
	const third = ring(note * 5.4, decay * 3);
	return (time) => first(time) + second(time) * 0.4 + third(time) * 0.18;
};

const both = (first: Voice, second: Voice, delay: number): Voice => {
	return (time) => first(time) + second(time - delay);
};

const KEY_RECIPES: Record<InterfaceSoundPreset, Record<KeyKind, () => Recipe>> = {
	mechanical: {
		key: () => ({seconds: 0.11, peak: 0.42, voice: mechanicalKey(1, 0.7)}),
		space: () => ({seconds: 0.14, peak: 0.5, voice: mechanicalKey(0.68, 1.1)}),
		enter: () => ({seconds: 0.14, peak: 0.52, voice: mechanicalKey(0.8, 1)}),
		backspace: () => ({seconds: 0.11, peak: 0.42, voice: mechanicalKey(1.15, 0.6)}),
	},
	soft: {
		key: () => ({seconds: 0.08, peak: 0.34, voice: softKey(1)}),
		space: () => ({seconds: 0.1, peak: 0.4, voice: softKey(0.75)}),
		enter: () => ({seconds: 0.1, peak: 0.42, voice: softKey(0.85)}),
		backspace: () => ({seconds: 0.08, peak: 0.34, voice: softKey(1.15)}),
	},
	typewriter: {
		key: () => ({seconds: 0.09, peak: 0.4, voice: typewriterKey(1)}),
		space: () => ({seconds: 0.1, peak: 0.36, voice: typewriterKey(0.6)}),
		enter: () => ({seconds: 0.9, peak: 0.4, voice: both(typewriterKey(0.8), glassTap(2093, 6), 0.03)}),
		backspace: () => ({seconds: 0.09, peak: 0.36, voice: typewriterKey(1.25)}),
	},
	terminal: {
		key: () => ({seconds: 0.04, peak: 0.2, voice: pulse(1480, 0, 0.022)}),
		space: () => ({seconds: 0.05, peak: 0.2, voice: pulse(740, 0, 0.03)}),
		enter: () => ({seconds: 0.12, peak: 0.24, voice: both(pulse(988, 0, 0.04), pulse(1976, 0, 0.06), 0.045)}),
		backspace: () => ({seconds: 0.05, peak: 0.2, voice: pulse(554, 0, 0.03)}),
	},
	glass: {
		key: () => ({seconds: 0.2, peak: 0.22, voice: glassTap(1568, 32)}),
		space: () => ({seconds: 0.26, peak: 0.24, voice: glassTap(784, 24)}),
		enter: () => ({seconds: 0.5, peak: 0.26, voice: both(glassTap(1175, 14), glassTap(1760, 12), 0.06)}),
		backspace: () => ({seconds: 0.2, peak: 0.22, voice: glassTap(1047, 32)}),
	},
	bubbles: {
		key: () => ({seconds: 0.07, peak: 0.3, voice: sweep(420, 980, 0.05, 45)}),
		space: () => ({seconds: 0.1, peak: 0.34, voice: sweep(260, 620, 0.07, 34)}),
		enter: () => ({
			seconds: 0.18,
			peak: 0.34,
			voice: both(sweep(380, 900, 0.05, 40), sweep(560, 1400, 0.06, 34), 0.07),
		}),
		backspace: () => ({seconds: 0.08, peak: 0.3, voice: sweep(900, 380, 0.06, 42)}),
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

function clickVoice(preset: InterfaceSoundPreset, pitch: number, kind: ClickKind): Recipe {
	if (preset === 'terminal') {
		if (kind === 'select') return {seconds: 0.06, peak: 0.22, voice: pulse(pitch, 0, 0.035)};
		const from = kind === 'on' ? pitch * 0.75 : pitch * 1.33;
		return {seconds: 0.12, peak: 0.22, voice: both(pulse(from, 0, 0.035), pulse(pitch, 0, 0.05), 0.045)};
	}
	if (preset === 'glass') return {seconds: 0.3, peak: 0.24, voice: glassTap(pitch, 20)};
	if (preset === 'bubbles') {
		return {seconds: 0.09, peak: 0.3, voice: sweep(pitch * 0.6, pitch * (kind === 'off' ? 0.4 : 1.6), 0.06, 38)};
	}
	const seconds = 0.1;
	if (preset === 'soft') return {seconds, peak: 0.34, voice: softKey(pitch)};
	if (preset === 'typewriter') return {seconds, peak: 0.34, voice: typewriterKey(pitch)};
	return {seconds, peak: 0.38, voice: mechanicalKey(pitch, 0.5)};
}

function recipeFor(preset: InterfaceSoundPreset, kind: InterfaceSoundKind): Recipe {
	switch (kind) {
		case 'key':
		case 'space':
		case 'enter':
		case 'backspace':
			return KEY_RECIPES[preset][kind]();
		case 'hover': {
			const select = clickVoice(preset, PITCHES[preset].select, 'select');
			return {...select, seconds: Math.min(select.seconds, 0.05), peak: select.peak * 0.3};
		}
		default:
			return clickVoice(preset, PITCHES[preset][kind], kind);
	}
}

export function renderInterfaceSound(
	context: BaseAudioContext,
	preset: InterfaceSoundPreset,
	kind: InterfaceSoundKind,
): AudioBuffer {
	const {seconds, peak, voice} = recipeFor(preset, kind);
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
