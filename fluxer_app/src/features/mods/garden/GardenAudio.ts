// SPDX-License-Identifier: AGPL-3.0-or-later

import {clamp, type PlantKind} from '@app/features/mods/garden/GardenGenes';

const SCALE = [0, 2, 4, 7, 9, 12, 14, 16, 19, 21];
const ROOT_HZ = 196;
const OCTAVES: Partial<Record<PlantKind, number>> = {fern: 0.5, cap: 0.5, bell: 2};
const WATER_VOLUME = 0.05;
const RAIN_VOLUME = 0.035;

interface Mixer {
	context: AudioContext;
	bus: GainNode;
	water: GainNode;
}

function createMixer(): Mixer {
	const context = new AudioContext();
	const bus = context.createGain();
	const delay = context.createDelay(1);
	const feedback = context.createGain();
	const soften = context.createBiquadFilter();
	delay.delayTime.value = 0.27;
	feedback.gain.value = 0.36;
	soften.type = 'lowpass';
	soften.frequency.value = 2400;
	bus.connect(context.destination);
	bus.connect(delay);
	delay.connect(soften).connect(feedback).connect(delay);
	feedback.connect(context.destination);
	const buffer = context.createBuffer(1, context.sampleRate * 2, context.sampleRate);
	const samples = buffer.getChannelData(0);
	for (let index = 0; index < samples.length; index += 1) samples[index] = Math.random() * 2 - 1;
	const noise = context.createBufferSource();
	const band = context.createBiquadFilter();
	const water = context.createGain();
	water.gain.value = 0;
	noise.buffer = buffer;
	noise.loop = true;
	band.type = 'bandpass';
	band.frequency.value = 2600;
	band.Q.value = 0.6;
	noise.connect(band).connect(water).connect(context.destination);
	noise.start();
	return {context, bus, water};
}

/** Every sound is made on the spot. Nothing plays until the first click, because browsers don't allow it. */
export class GardenAudio {
	muted = false;
	private mixer: Mixer | null = null;

	wake(): void {
		try {
			this.mixer ??= createMixer();
			void this.mixer.context.resume();
		} catch {
			// The garden works just as well without sound.
		}
	}

	close(): void {
		void this.mixer?.context.close();
		this.mixer = null;
	}

	chime(hz: number, volume: number, seconds = 1.4, pan = 0, shape: OscillatorType = 'sine'): void {
		if (!this.mixer || this.muted) return;
		const {context, bus} = this.mixer;
		const start = context.currentTime;
		const tone = context.createOscillator();
		const fade = context.createGain();
		const side = context.createStereoPanner();
		tone.type = shape;
		tone.frequency.value = hz;
		fade.gain.setValueAtTime(0, start);
		fade.gain.linearRampToValueAtTime(volume, start + 0.006);
		fade.gain.exponentialRampToValueAtTime(0.0001, start + seconds);
		side.pan.value = clamp(pan, -0.8, 0.8);
		tone.connect(fade).connect(side).connect(bus);
		tone.start();
		tone.stop(start + seconds);
	}

	/** Each plant has a note of its own. They all share one scale, so any of them sound good together. */
	sing(kind: PlantKind, seed: number, volume: number, pan: number): void {
		if (Math.abs(pan) > 1.3) return;
		const hz = ROOT_HZ * 2 ** ((SCALE[seed % SCALE.length] ?? 0) / 12) * (OCTAVES[kind] ?? 1);
		this.chime(hz, volume, 1.5, pan);
		this.chime(hz * (kind === 'bell' ? 2.76 : 2), volume * 0.3, 0.8, pan);
	}

	splash(): void {
		const hz = ROOT_HZ * 2 * 2 ** ((SCALE[Math.floor(Math.random() * SCALE.length)] ?? 0) / 12);
		this.chime(hz, 0.07, 1.2);
		this.chime(hz / 2, 0.05, 0.4);
	}

	thud(hz: number, volume = 0.07): void {
		this.chime(hz, volume, 0.3, 0, 'triangle');
	}

	setWater(pouring: boolean, raining: boolean): void {
		if (!this.mixer) return;
		const volume = this.muted ? 0 : (pouring ? WATER_VOLUME : 0) + (raining ? RAIN_VOLUME : 0);
		this.mixer.water.gain.setTargetAtTime(volume, this.mixer.context.currentTime, 0.08);
	}
}
