// SPDX-License-Identifier: AGPL-3.0-or-later

interface Chord {
	bass: number;
	pad: ReadonlyArray<number>;
	lead: ReadonlyArray<number>;
}

interface AmbientPreset {
	chords: ReadonlyArray<Chord>;
	brightness: number;
	bellChance: number;
	pulse: boolean;
	data: boolean;
}

export type AmbientPresetName = 'uplink' | 'orbit';

export interface AmbientEngine {
	out: GainNode;
	scheduleBar(index: number, at: number): void;
}

export const BAR = 12;

const PRESETS: Record<AmbientPresetName, AmbientPreset> = {
	uplink: {
		chords: [
			{bass: 26, pad: [50, 57, 60, 65], lead: [74, 77, 81, 84]},
			{bass: 22, pad: [50, 53, 58, 65], lead: [70, 77, 82, 84]},
			{bass: 31, pad: [50, 55, 58, 62], lead: [74, 79, 82, 86]},
			{bass: 33, pad: [52, 57, 60, 64], lead: [76, 79, 81, 88]},
		],
		brightness: 1400,
		bellChance: 0.3,
		pulse: true,
		data: true,
	},
	orbit: {
		chords: [
			{bass: 33, pad: [45, 52, 59, 64], lead: [69, 76, 81, 83]},
			{bass: 29, pad: [48, 53, 60, 64], lead: [72, 76, 77, 84]},
			{bass: 24, pad: [48, 55, 59, 64], lead: [71, 76, 79, 83]},
			{bass: 31, pad: [47, 50, 57, 62], lead: [69, 74, 78, 81]},
		],
		brightness: 900,
		bellChance: 0.2,
		pulse: false,
		data: false,
	},
};

const hz = (note: number): number => 440 * 2 ** ((note - 69) / 12);
const pick = (values: ReadonlyArray<number>): number => values[Math.floor(Math.random() * values.length)] ?? 0;

export function createAmbientEngine(
	ctx: AudioContext,
	destination: AudioNode,
	presetName: AmbientPresetName,
): AmbientEngine {
	const preset = PRESETS[presetName];
	const out = ctx.createGain();
	const limiter = ctx.createDynamicsCompressor();
	limiter.threshold.value = -12;
	limiter.ratio.value = 6;
	const dry = ctx.createGain();
	const wet = ctx.createGain();
	wet.gain.value = 0.55;

	const length = Math.floor(ctx.sampleRate * 5);
	const impulse = ctx.createBuffer(2, length, ctx.sampleRate);
	const noise = ctx.createBuffer(1, ctx.sampleRate * 4, ctx.sampleRate);
	for (let ch = 0; ch < 2; ch++) {
		const data = impulse.getChannelData(ch);
		let low = 0;
		for (let i = 0; i < length; i++) {
			low += (Math.random() * 2 - 1 - low) * 0.35;
			data[i] = low * Math.exp((-4.5 * i) / length);
		}
	}
	const noiseData = noise.getChannelData(0);
	for (let i = 0; i < noiseData.length; i++) noiseData[i] = Math.random() * 2 - 1;

	const reverb = ctx.createConvolver();
	reverb.buffer = impulse;
	const echo = ctx.createDelay(2);
	echo.delayTime.value = 0.75;
	const feedback = ctx.createGain();
	feedback.gain.value = 0.45;
	const echoTone = ctx.createBiquadFilter();
	echoTone.type = 'lowpass';
	echoTone.frequency.value = 2200;

	dry.connect(limiter);
	wet.connect(reverb).connect(limiter);
	echo.connect(echoTone).connect(feedback).connect(echo);
	echoTone.connect(wet);
	echoTone.connect(dry);
	limiter.connect(out);
	out.connect(destination);

	const swell = (at: number, attack: number, hold: number, release: number, peak: number): GainNode => {
		const gain = ctx.createGain();
		gain.gain.setValueAtTime(0.0001, at);
		gain.gain.linearRampToValueAtTime(peak, at + attack);
		gain.gain.setValueAtTime(peak, at + attack + hold);
		gain.gain.linearRampToValueAtTime(0.0001, at + attack + hold + release);
		return gain;
	};
	const pan = (value: number): StereoPannerNode => {
		const node = ctx.createStereoPanner();
		node.pan.value = value;
		return node;
	};
	const tone = (type: OscillatorType, frequency: number, at: number, end: number, detune = 0): OscillatorNode => {
		const osc = ctx.createOscillator();
		osc.type = type;
		osc.frequency.value = frequency;
		osc.detune.value = detune;
		osc.start(at);
		osc.stop(end);
		return osc;
	};

	function pad(note: number, at: number, side: number): void {
		const end = at + BAR + 5;
		const env = swell(at, 4, BAR - 4, 4.9, 0.055);
		const filter = ctx.createBiquadFilter();
		filter.type = 'lowpass';
		filter.Q.value = 2;
		filter.frequency.setValueAtTime(450, at);
		filter.frequency.linearRampToValueAtTime(preset.brightness + Math.random() * 1200, at + BAR * 0.6);
		filter.frequency.linearRampToValueAtTime(450, end);
		for (const detune of [-9, 7]) tone('sawtooth', hz(note), at, end, detune).connect(filter);
		const place = pan(side);
		filter.connect(env).connect(place);
		place.connect(dry);
		place.connect(wet);
	}

	function bass(note: number, at: number): void {
		const end = at + BAR + 3;
		const env = swell(at, 1.5, BAR - 1.5, 2.9, 0.075);
		const filter = ctx.createBiquadFilter();
		filter.type = 'lowpass';
		filter.frequency.value = 190;
		tone('sine', hz(note + 12), at, end).connect(env);
		tone('sawtooth', hz(note + 12), at, end, 5)
			.connect(filter)
			.connect(env);
		env.connect(dry);
		if (!preset.pulse) return;
		for (let beat = 0; beat < BAR; beat += 3) {
			const start = at + beat;
			const thump = ctx.createGain();
			thump.gain.setValueAtTime(0.0001, start);
			thump.gain.linearRampToValueAtTime(0.16, start + 0.01);
			thump.gain.exponentialRampToValueAtTime(0.0001, start + 0.6);
			const kick = tone('sine', 95, start, start + 0.65);
			kick.frequency.setValueAtTime(95, start);
			kick.frequency.exponentialRampToValueAtTime(42, start + 0.12);
			kick.connect(thump).connect(dry);
		}
	}

	function bell(note: number, at: number): void {
		const end = at + 3;
		const carrier = tone('sine', hz(note), at, end);
		const mod = tone('sine', hz(note) * 2.01, at, end);
		const depth = ctx.createGain();
		depth.gain.setValueAtTime(hz(note) * 1.4, at);
		depth.gain.exponentialRampToValueAtTime(1, at + 1.2);
		mod.connect(depth).connect(carrier.frequency);
		const env = ctx.createGain();
		env.gain.setValueAtTime(0.0001, at);
		env.gain.linearRampToValueAtTime(0.1, at + 0.01);
		env.gain.exponentialRampToValueAtTime(0.0001, at + 2.9);
		const place = pan(Math.random() * 1.4 - 0.7);
		carrier.connect(env).connect(place);
		place.connect(echo);
		place.connect(wet);
	}

	function data(at: number): void {
		const base = 1200 + Math.random() * 1800;
		const place = pan(Math.random() * 1.6 - 0.8);
		place.connect(echo);
		const count = 3 + Math.floor(Math.random() * 6);
		for (let i = 0; i < count; i++) {
			const start = at + i * 0.0625;
			const env = ctx.createGain();
			env.gain.setValueAtTime(0.022, start);
			env.gain.exponentialRampToValueAtTime(0.0001, start + 0.045);
			tone('square', base * pick([1, 1.5, 2, 0.75]), start, start + 0.05)
				.connect(env)
				.connect(place);
		}
	}

	function wind(at: number): void {
		const source = ctx.createBufferSource();
		source.buffer = noise;
		source.loop = true;
		const filter = ctx.createBiquadFilter();
		filter.type = 'bandpass';
		filter.Q.value = 1.2;
		filter.frequency.setValueAtTime(300, at);
		filter.frequency.linearRampToValueAtTime(700 + Math.random() * 900, at + BAR / 2);
		filter.frequency.linearRampToValueAtTime(300, at + BAR);
		source
			.connect(filter)
			.connect(swell(at, BAR / 2, 0, BAR / 2, 0.06))
			.connect(wet);
		source.start(at);
		source.stop(at + BAR);
	}

	return {
		out,
		scheduleBar(index: number, at: number): void {
			const chord = preset.chords[index % preset.chords.length];
			if (!chord) return;
			bass(chord.bass, at);
			chord.pad.forEach((note, i) => pad(note, at, (i / 3) * 1.2 - 0.6));
			wind(at);
			for (let step = 2; step < 16; step++) {
				if (Math.random() < preset.bellChance) bell(pick(chord.lead), at + step * 0.75);
			}
			if (preset.data && index % 2 === 1) data(at + 3 + Math.floor(Math.random() * 8) * 0.75);
		},
	};
}
