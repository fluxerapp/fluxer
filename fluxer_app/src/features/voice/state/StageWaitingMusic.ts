// SPDX-License-Identifier: AGPL-3.0-or-later

import {acquireOutputAudioContext, routeOutputAudioContext} from '@app/features/notification/utils/SoundUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {VoiceOutputContextLease} from '@app/features/voice/engine/VoiceSharedAudioContext';
import stageWaitingTrack from '@app/media/sounds/stage-waiting.ogg';
import {makeAutoObservable, observable} from 'mobx';

const logger = new Logger('StageWaitingMusic');
const MUSIC_GAIN = 0.5;
const FADE_IN_SECONDS = 1.2;
const FADE_OUT_SECONDS = 0.6;
const SILENT_GAIN = 0.0001;
const VOLUME_GLIDE_SECONDS = 0.4;

export type StageMusicSilence = 'deafened' | 'streamer' | 'mic';
export type StageMusicBlock = 'live' | StageMusicSilence;

export interface StageMusicInputs {
	connection: string | null;
	present: boolean;
	live: boolean;
	silencedBy: StageMusicSilence | null;
	outputVolumePercent: number;
	outputDevice: string;
}

interface Playback {
	lease: VoiceOutputContextLease;
	source: AudioBufferSourceNode;
	gain: GainNode;
}

class StageWaitingMusic {
	private choice: boolean | null = null;
	private connection: string | null = null;
	private present = false;
	private live = false;
	private silencedBy: StageMusicSilence | null = null;
	private running = false;
	private volume = 0;
	private appliedGain = SILENT_GAIN;
	private outputDevice = '';
	private generation = 0;
	private playback: Playback | null = null;
	private buffer: Promise<AudioBuffer | null> | null = null;

	constructor() {
		makeAutoObservable<
			StageWaitingMusic,
			| 'choice'
			| 'connection'
			| 'present'
			| 'live'
			| 'silencedBy'
			| 'running'
			| 'volume'
			| 'appliedGain'
			| 'outputDevice'
			| 'generation'
			| 'playback'
			| 'buffer'
		>(
			this,
			{
				choice: observable,
				connection: false,
				present: false,
				live: observable,
				silencedBy: observable,
				running: false,
				volume: false,
				appliedGain: false,
				outputDevice: false,
				generation: false,
				playback: false,
				buffer: false,
			},
			{autoBind: true},
		);
	}

	get on(): boolean {
		return this.choice ?? true;
	}

	get blocked(): StageMusicBlock | null {
		return this.live ? 'live' : this.silencedBy;
	}

	toggle(): void {
		if (this.blocked !== null) return;
		this.choice = !this.on;
		this.applyGain();
	}

	update(inputs: StageMusicInputs): void {
		if (inputs.connection !== this.connection) {
			this.connection = inputs.connection;
			this.choice = null;
		}
		this.present = inputs.present;
		this.live = inputs.live;
		this.silencedBy = inputs.silencedBy;
		this.volume = Math.max(0, Math.min(2, inputs.outputVolumePercent / 100)) * MUSIC_GAIN;
		if (inputs.outputDevice !== this.outputDevice) {
			this.outputDevice = inputs.outputDevice;
			if (this.playback) routeOutputAudioContext(this.playback.lease.context);
		}
		const running = this.connection !== null && this.present && !this.live;
		if (running !== this.running) {
			this.running = running;
			this.generation += 1;
			if (running) void this.start(this.generation);
			else this.stop();
		}
		this.applyGain();
	}

	private targetGain(): number {
		return this.blocked === null && this.on ? Math.max(SILENT_GAIN, this.volume) : SILENT_GAIN;
	}

	private loadBuffer(ctx: AudioContext): Promise<AudioBuffer | null> {
		this.buffer ??= fetch(stageWaitingTrack)
			.then((response) => response.arrayBuffer())
			.then((bytes) => ctx.decodeAudioData(bytes))
			.catch((error) => {
				logger.debug('Stage waiting music could not be decoded', {error});
				this.buffer = null;
				return null;
			});
		return this.buffer;
	}

	private async start(generation: number): Promise<void> {
		let lease: VoiceOutputContextLease | null = null;
		try {
			lease = await acquireOutputAudioContext();
			const ctx = lease.context;
			const buffer = await this.loadBuffer(ctx);
			if (!buffer || generation !== this.generation || this.playback) {
				lease.release();
				return;
			}
			const source = ctx.createBufferSource();
			source.buffer = buffer;
			source.loop = true;
			const gain = ctx.createGain();
			const now = ctx.currentTime;
			gain.gain.setValueAtTime(SILENT_GAIN, now);
			this.appliedGain = this.targetGain();
			gain.gain.linearRampToValueAtTime(this.appliedGain, now + FADE_IN_SECONDS);
			source.connect(gain).connect(ctx.destination);
			source.start();
			this.playback = {lease, source, gain};
		} catch (error) {
			lease?.release();
			logger.debug('Stage waiting music failed to start', {error});
		}
	}

	private stop(): void {
		const playback = this.playback;
		this.playback = null;
		if (!playback) return;
		const {lease, source, gain} = playback;
		const now = gain.context.currentTime;
		gain.gain.cancelScheduledValues(now);
		gain.gain.setValueAtTime(Math.max(SILENT_GAIN, gain.gain.value), now);
		gain.gain.linearRampToValueAtTime(SILENT_GAIN, now + FADE_OUT_SECONDS);
		source.onended = () => {
			source.disconnect();
			gain.disconnect();
			lease.release();
			if (!this.playback) this.buffer = null;
		};
		source.stop(now + FADE_OUT_SECONDS);
	}

	private applyGain(): void {
		const playback = this.playback;
		const target = this.targetGain();
		if (!playback || target === this.appliedGain) return;
		this.appliedGain = target;
		const now = playback.gain.context.currentTime;
		playback.gain.gain.cancelScheduledValues(now);
		playback.gain.gain.setValueAtTime(playback.gain.gain.value, now);
		if (target === SILENT_GAIN) playback.gain.gain.linearRampToValueAtTime(target, now + FADE_OUT_SECONDS);
		else playback.gain.gain.setTargetAtTime(target, now, VOLUME_GLIDE_SECONDS);
	}
}

export default new StageWaitingMusic();
