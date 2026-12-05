// SPDX-License-Identifier: AGPL-3.0-or-later

import {acquireOutputAudioContext} from '@app/features/notification/utils/SoundUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import stageWaitingTrack from '@app/media/sounds/stage-waiting.ogg';
import {makeAutoObservable, observable} from 'mobx';

const logger = new Logger('StageWaitingMusic');
const MUSIC_GAIN = 0.5;
const FADE_IN_SECONDS = 1.2;
const FADE_OUT_SECONDS = 0.6;
const SILENT_GAIN = 0.0001;
const VOLUME_GLIDE_SECONDS = 0.4;

export type StageMusicBlock = 'deafened' | 'streamer' | 'mic';

interface Playback {
	source: AudioBufferSourceNode;
	gain: GainNode;
}

class StageWaitingMusic {
	private autoOn = false;
	private choice: boolean | null = null;
	private connection: string | null = null;
	blocked: StageMusicBlock | null = null;
	private wanted = false;
	private volume = 0;
	private generation = 0;
	private playback: Playback | null = null;
	private buffer: Promise<AudioBuffer | null> | null = null;

	constructor() {
		makeAutoObservable<
			StageWaitingMusic,
			'autoOn' | 'choice' | 'connection' | 'wanted' | 'volume' | 'generation' | 'playback' | 'buffer'
		>(
			this,
			{
				autoOn: observable,
				choice: observable,
				connection: observable,
				wanted: false,
				volume: false,
				generation: false,
				playback: false,
				buffer: false,
			},
			{autoBind: true},
		);
	}

	get on(): boolean {
		return this.choice ?? this.autoOn;
	}

	get audible(): boolean {
		return this.connection !== null && this.on && this.blocked === null;
	}

	toggle(): void {
		if (this.blocked !== null) return;
		this.choice = !this.on;
	}

	setConnection(connection: string | null, autoOn: boolean, blocked: StageMusicBlock | null): void {
		if (connection !== this.connection) {
			this.connection = connection;
			this.choice = null;
		}
		this.autoOn = autoOn;
		this.blocked = blocked;
	}

	sync(wanted: boolean, outputVolumePercent: number): void {
		const volume = Math.max(0, Math.min(2, outputVolumePercent / 100)) * MUSIC_GAIN;
		if (volume !== this.volume) {
			this.volume = volume;
			this.applyVolume();
		}
		if (wanted === this.wanted) return;
		this.wanted = wanted;
		this.generation += 1;
		if (wanted) void this.start(this.generation);
		else this.stop();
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
		try {
			const ctx = await acquireOutputAudioContext();
			const buffer = await this.loadBuffer(ctx);
			if (!buffer || generation !== this.generation || this.playback) return;
			const source = ctx.createBufferSource();
			source.buffer = buffer;
			source.loop = true;
			const gain = ctx.createGain();
			const now = ctx.currentTime;
			gain.gain.setValueAtTime(SILENT_GAIN, now);
			gain.gain.linearRampToValueAtTime(Math.max(SILENT_GAIN, this.volume), now + FADE_IN_SECONDS);
			source.connect(gain).connect(ctx.destination);
			source.start();
			this.playback = {source, gain};
		} catch (error) {
			logger.debug('Stage waiting music failed to start', {error});
		}
	}

	private stop(): void {
		const playback = this.playback;
		this.playback = null;
		if (!playback) return;
		const {source, gain} = playback;
		const now = gain.context.currentTime;
		gain.gain.cancelScheduledValues(now);
		gain.gain.setValueAtTime(Math.max(SILENT_GAIN, gain.gain.value), now);
		gain.gain.linearRampToValueAtTime(SILENT_GAIN, now + FADE_OUT_SECONDS);
		source.onended = () => {
			source.disconnect();
			gain.disconnect();
			if (!this.playback) this.buffer = null;
		};
		source.stop(now + FADE_OUT_SECONDS);
	}

	private applyVolume(): void {
		const playback = this.playback;
		if (!playback) return;
		const now = playback.gain.context.currentTime;
		playback.gain.gain.cancelScheduledValues(now);
		playback.gain.gain.setTargetAtTime(Math.max(SILENT_GAIN, this.volume), now, VOLUME_GLIDE_SECONDS);
	}
}

export default new StageWaitingMusic();
