// SPDX-License-Identifier: AGPL-3.0-or-later

import type {PumpPlayoutCounters, PumpVideoRenderCounters, PumpVideoSendCounters} from './MediaPumpProtocol';

export const FREEZE_WINDOW_FRAMES = 30;
export const FREEZE_MIN_FRAMES = 5;
export const FREEZE_MIN_INCREASE_MICROS = 150_000;
export const PAUSE_MIN_MICROS = 5_000_000;
export const CLIENT_PIPELINE_MICROS = 47_500;
export const AV_OFFSET_AUDIO_LEAD_MAX_MS = 45;
export const AV_OFFSET_AUDIO_LAG_MAX_MS = 125;

const LOG_BUCKETS = 192;
const LOG_BASE_MICROS = 10;
const LOG_STEPS_PER_OCTAVE = 8;
const SIGNED_STEP_MS = 5;
const SIGNED_RANGE_MS = 500;
const SIGNED_BUCKETS = (2 * SIGNED_RANGE_MS) / SIGNED_STEP_MS + 1;
const MICROS_PER_MINUTE = 60e6;

export const PLAYOUT_COUNTER_KEYS: ReadonlyArray<keyof PumpPlayoutCounters> = Object.freeze([
	'emittedSamples',
	'concealedSamples',
	'silentConcealedSamples',
	'concealmentEvents',
	'insertedSamplesForDeceleration',
	'removedSamplesForAcceleration',
	'interruptions',
	'interruptionMicros',
	'jitterBufferEmittedSamples',
	'jitterBufferDelayMicros',
	'jitterBufferTargetMicros',
	'jitterBufferMinimumMicros',
]);

export const VIDEO_RENDER_COUNTER_KEYS: ReadonlyArray<keyof PumpVideoRenderCounters> = Object.freeze([
	'framesRendered',
	'freezeCount',
	'freezeMicros',
	'pauseCount',
	'pauseMicros',
	'interFrameDelayMicros',
	'squaredInterFrameDelayMicros',
	'framesDecoded',
	'decodeMicros',
]);

export function counterDeltas<Counters extends object>(
	keys: ReadonlyArray<keyof Counters>,
	current: Counters,
	previous: Counters | undefined,
): Counters {
	const delta: Record<string, number> = {};
	const reset =
		previous !== undefined &&
		keys.some((key) => (current[key] as unknown as number) < (previous[key] as unknown as number));
	for (const key of keys) {
		const now = current[key] as unknown as number;
		delta[key as string] = previous === undefined || reset ? now : now - (previous[key] as unknown as number);
	}
	return delta as unknown as Counters;
}

export function emptyVideoRenderCounters(): PumpVideoRenderCounters {
	return {
		framesRendered: 0,
		freezeCount: 0,
		freezeMicros: 0,
		pauseCount: 0,
		pauseMicros: 0,
		interFrameDelayMicros: 0,
		squaredInterFrameDelayMicros: 0,
		framesDecoded: 0,
		decodeMicros: 0,
	};
}

export function harmonicFps(
	counters: Pick<PumpVideoRenderCounters, 'interFrameDelayMicros' | 'squaredInterFrameDelayMicros'>,
): number | null {
	if (counters.squaredInterFrameDelayMicros <= 0) {
		return null;
	}
	return (counters.interFrameDelayMicros * 1e6) / counters.squaredInterFrameDelayMicros;
}

export class VideoRenderMeter {
	private counters: {-readonly [Key in keyof PumpVideoRenderCounters]: number} = emptyVideoRenderCounters();
	private lastRenderMicros: number | null = null;
	private lastActivityMicros: number | null = null;
	private lastReceiveMicros: number | null = null;
	private inactive = false;
	private openFreezeMicros: number | null = null;
	private readonly window = new Float64Array(FREEZE_WINDOW_FRAMES);
	private windowLength = 0;
	private windowNext = 0;
	private windowSum = 0;

	stats(): PumpVideoRenderCounters {
		return {...this.counters};
	}

	received(nowMicros: number): void {
		this.noteInactivity(nowMicros);
		this.lastActivityMicros = Math.max(this.lastActivityMicros ?? nowMicros, nowMicros);
		this.lastReceiveMicros = Math.max(this.lastReceiveMicros ?? nowMicros, nowMicros);
	}

	observe(nowMicros: number): void {
		const last = this.lastRenderMicros;
		if (last === null) {
			return;
		}
		this.noteInactivity(nowMicros);
		const receive = this.lastReceiveMicros;
		if (this.inactive || receive === null || receive <= last) {
			return;
		}
		const elapsed = Math.max(0, nowMicros - last);
		const committed = this.openFreezeMicros;
		if (committed === null) {
			if (!this.isFreeze(elapsed)) {
				return;
			}
			this.counters.freezeCount += 1;
			this.counters.freezeMicros += elapsed;
			this.openFreezeMicros = elapsed;
			return;
		}
		if (elapsed > committed) {
			this.counters.freezeMicros += elapsed - committed;
			this.openFreezeMicros = elapsed;
		}
	}

	rendered(nowMicros: number): void {
		const counters = this.counters;
		counters.framesRendered += 1;
		this.noteInactivity(nowMicros);
		const last = this.lastRenderMicros;
		const open = this.openFreezeMicros;
		const paused = this.inactive;
		this.lastRenderMicros = nowMicros;
		this.lastActivityMicros = nowMicros;
		this.openFreezeMicros = null;
		this.inactive = false;
		if (last === null) {
			return;
		}
		const delay = Math.max(0, nowMicros - last);
		counters.interFrameDelayMicros += delay;
		counters.squaredInterFrameDelayMicros += delay * delay;
		if (paused) {
			counters.pauseCount += 1;
			counters.pauseMicros += Math.max(0, delay - (open ?? 0));
			return;
		}
		const freeze = this.isFreeze(delay);
		this.push(delay);
		if (open !== null) {
			counters.freezeMicros += Math.max(0, delay - open);
		} else if (freeze) {
			counters.freezeCount += 1;
			counters.freezeMicros += delay;
		}
	}

	decoded(micros: number): void {
		this.counters.framesDecoded += 1;
		this.counters.decodeMicros += Math.max(0, micros);
	}

	freezeGapMicros(): number {
		if (this.windowLength < FREEZE_MIN_FRAMES) {
			return 0;
		}
		const average = Math.floor(this.windowSum / this.windowLength);
		return Math.max(3 * average, average + FREEZE_MIN_INCREASE_MICROS);
	}

	stopped(): void {
		this.lastRenderMicros = null;
		this.lastActivityMicros = null;
		this.lastReceiveMicros = null;
		this.inactive = false;
		this.openFreezeMicros = null;
		this.windowLength = 0;
		this.windowNext = 0;
		this.windowSum = 0;
	}

	private noteInactivity(nowMicros: number): void {
		const activity = this.lastActivityMicros;
		if (this.lastRenderMicros !== null && activity !== null && nowMicros - activity >= PAUSE_MIN_MICROS) {
			this.inactive = true;
		}
	}

	private isFreeze(delay: number): boolean {
		const full = this.windowLength === FREEZE_WINDOW_FRAMES;
		const length = full ? FREEZE_WINDOW_FRAMES : this.windowLength + 1;
		if (length < FREEZE_MIN_FRAMES) {
			return false;
		}
		const sum = this.windowSum + delay - (full ? this.window[this.windowNext] : 0);
		const average = Math.floor(sum / length);
		return delay >= Math.max(3 * average, average + FREEZE_MIN_INCREASE_MICROS);
	}

	private push(delay: number): void {
		if (this.windowLength === FREEZE_WINDOW_FRAMES) {
			this.windowSum -= this.window[this.windowNext];
		} else {
			this.windowLength += 1;
		}
		this.window[this.windowNext] = delay;
		this.windowSum += delay;
		this.windowNext = (this.windowNext + 1) % FREEZE_WINDOW_FRAMES;
	}
}

export class VideoSendCounter {
	private counters: {-readonly [Key in keyof PumpVideoSendCounters]: number} = {
		framesEncoded: 0,
		framesDroppedBySender: 0,
		encodeMicros: 0,
	};

	stats(): PumpVideoSendCounters {
		return {...this.counters};
	}

	encoded(micros: number): void {
		this.counters.framesEncoded += 1;
		this.counters.encodeMicros += Math.max(0, micros);
	}

	dropped(): void {
		this.counters.framesDroppedBySender += 1;
	}
}

export class LogHistogram {
	private readonly counts = new Float64Array(LOG_BUCKETS);
	private readonly sums = new Float64Array(LOG_BUCKETS);
	private total = 0;

	get count(): number {
		return this.total;
	}

	record(micros: number): void {
		let bucket = 0;
		if (micros > LOG_BASE_MICROS) {
			bucket = Math.min(LOG_BUCKETS - 1, Math.ceil(Math.log2(micros / LOG_BASE_MICROS) * LOG_STEPS_PER_OCTAVE));
		}
		this.counts[bucket] += 1;
		this.sums[bucket] += micros;
		this.total += 1;
	}

	quantile(q: number): number | null {
		if (this.total === 0) {
			return null;
		}
		const rank = Math.max(1, Math.ceil(Math.min(1, Math.max(0, q)) * this.total));
		let seen = 0;
		for (let bucket = 0; bucket < LOG_BUCKETS; bucket += 1) {
			const count = this.counts[bucket];
			seen += count;
			if (seen >= rank) {
				return Math.round(this.sums[bucket] / count);
			}
		}
		throw new Error('the buckets cover every recorded sample');
	}
}

export class SignedHistogram {
	private readonly counts = new Float64Array(SIGNED_BUCKETS);
	private total = 0;

	get count(): number {
		return this.total;
	}

	record(ms: number): void {
		const clamped = Math.min(SIGNED_RANGE_MS, Math.max(-SIGNED_RANGE_MS, Math.trunc(ms)));
		const index = Math.trunc((clamped + SIGNED_RANGE_MS + Math.trunc(SIGNED_STEP_MS / 2)) / SIGNED_STEP_MS);
		this.counts[index] += 1;
		this.total += 1;
	}

	quantile(q: number): number | null {
		if (this.total === 0) {
			return null;
		}
		const rank = Math.max(1, Math.ceil(Math.min(1, Math.max(0, q)) * this.total));
		let seen = 0;
		for (let bucket = 0; bucket < SIGNED_BUCKETS; bucket += 1) {
			seen += this.counts[bucket];
			if (seen >= rank) {
				return bucket * SIGNED_STEP_MS - SIGNED_RANGE_MS;
			}
		}
		return SIGNED_RANGE_MS;
	}
}

export function estimateMouthToEarMicros(
	pathRttMicros: number,
	jitterBufferMicros: number,
	outputLatencyMicros: number,
): number {
	return CLIENT_PIPELINE_MICROS + pathRttMicros + jitterBufferMicros + outputLatencyMicros;
}

export interface CallQoeSample {
	readonly mouthToEarMicros: number | null;
	readonly avOffsetMs: number | null;
}

export interface CallQoeSummary {
	readonly mouthToEarP50Ms: number | null;
	readonly mouthToEarP95Ms: number | null;
	readonly concealmentRatio: number | null;
	readonly interruptionsPerMinute: number | null;
	readonly freezesPerMinute: number | null;
	readonly harmonicFps: number | null;
	readonly avOffsetP50Ms: number | null;
	readonly avOutOfSyncRatio: number | null;
}

type CallAudio = Pick<
	PumpPlayoutCounters,
	| 'emittedSamples'
	| 'concealedSamples'
	| 'silentConcealedSamples'
	| 'concealmentEvents'
	| 'interruptions'
	| 'interruptionMicros'
>;

type CallVideo = Pick<
	PumpVideoRenderCounters,
	| 'framesRendered'
	| 'freezeCount'
	| 'freezeMicros'
	| 'pauseCount'
	| 'pauseMicros'
	| 'interFrameDelayMicros'
	| 'squaredInterFrameDelayMicros'
>;

export class CallQoe {
	private readonly audio = {
		emittedSamples: 0,
		concealedSamples: 0,
		silentConcealedSamples: 0,
		concealmentEvents: 0,
		interruptions: 0,
		interruptionMicros: 0,
	};
	private readonly video = {
		framesRendered: 0,
		freezeCount: 0,
		freezeMicros: 0,
		pauseCount: 0,
		pauseMicros: 0,
		interFrameDelayMicros: 0,
		squaredInterFrameDelayMicros: 0,
	};
	private readonly mouthToEar = new LogHistogram();
	private readonly avOffset = new SignedHistogram();
	private avOutOfSync = 0;

	constructor(private readonly audioSampleRateHz: number) {}

	addAudio(delta: CallAudio): void {
		for (const key of Object.keys(this.audio) as Array<keyof CallAudio>) {
			this.audio[key] += delta[key];
		}
	}

	addVideo(delta: CallVideo): void {
		for (const key of Object.keys(this.video) as Array<keyof CallVideo>) {
			this.video[key] += delta[key];
		}
	}

	sample(sample: CallQoeSample): void {
		if (sample.mouthToEarMicros !== null) {
			this.mouthToEar.record(sample.mouthToEarMicros);
		}
		if (sample.avOffsetMs !== null) {
			this.avOffset.record(sample.avOffsetMs);
			if (sample.avOffsetMs > AV_OFFSET_AUDIO_LEAD_MAX_MS || sample.avOffsetMs < -AV_OFFSET_AUDIO_LAG_MAX_MS) {
				this.avOutOfSync += 1;
			}
		}
	}

	summary(): CallQoeSummary {
		const audio = this.audio;
		const voicedEmitted = Math.max(0, audio.emittedSamples - audio.silentConcealedSamples);
		const voicedConcealed = Math.max(0, audio.concealedSamples - audio.silentConcealedSamples);
		const audioMinutes = (audio.emittedSamples * 1e6) / Math.max(1, this.audioSampleRateHz) / MICROS_PER_MINUTE;
		const video = this.video;
		const videoMinutes = Math.max(0, video.interFrameDelayMicros - video.pauseMicros) / MICROS_PER_MINUTE;
		const millis = (micros: number | null) => (micros === null ? null : Math.floor(micros / 1000));
		return {
			mouthToEarP50Ms: millis(this.mouthToEar.quantile(0.5)),
			mouthToEarP95Ms: millis(this.mouthToEar.quantile(0.95)),
			concealmentRatio: voicedEmitted > 0 ? voicedConcealed / voicedEmitted : null,
			interruptionsPerMinute: audioMinutes > 0 ? audio.interruptions / audioMinutes : null,
			freezesPerMinute: videoMinutes > 0 ? video.freezeCount / videoMinutes : null,
			harmonicFps: harmonicFps(video),
			avOffsetP50Ms: this.avOffset.quantile(0.5),
			avOutOfSyncRatio: this.avOffset.count > 0 ? this.avOutOfSync / this.avOffset.count : null,
		};
	}
}
