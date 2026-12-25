// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import {AudioSource, type Micros} from './core/ClientCoreBinding';
import type {PumpPlayoutStats, PumpRemoteAudioMix} from './MediaPumpProtocol';
import {VOICE_PLAYOUT_STREAMS_MAX, VoicePlayoutMessageKind} from './VoicePlayoutProtocol';

const OPUS_STEREO_FLAG = 0x04;
const STATS_FIELDS = 13;
const CUMULATIVE_STATS_FIELDS = 12;
const SLOT_IDLE_MICROS = 1_000_000;
const STATS_REQUESTS_PENDING_MAX = 1;

export interface RemotePlayoutFrame {
	readonly key: ParticipantKey;
	readonly source: AudioSource;
	readonly timestamp: number;
	readonly marker: boolean;
	readonly voiceActivity: boolean | null;
	readonly arrival: Micros;
	readonly opus: Uint8Array;
}

interface PlayoutStream {
	readonly id: number;
	readonly key: ParticipantKey;
	readonly source: AudioSource;
	channels: number;
	mix: PumpRemoteAudioMix;
	stats: PumpPlayoutStats | null;
	statsBase: ReadonlyArray<number> | null;
	targetMicros: number | null;
	lastFrameAt: number | null;
}

interface QueuedFrame {
	readonly id: number;
	readonly timestamp: number;
	readonly marker: boolean;
	readonly voiceActivity: boolean | null;
	readonly arrival: number;
	readonly opus: Uint8Array;
}

type RemotePlayoutStatsDone = (rows: Array<PumpPlayoutStats>) => void;

export interface RemotePlayoutOptions {
	readonly onReferenceFrame: (samples: Float32Array) => void;
}

function streamKey(key: ParticipantKey, source: AudioSource): string {
	return `${key.userId}:${key.sessionId}:${source}`;
}

function finite(value: unknown): number | null {
	return typeof value === 'number' && Number.isFinite(value) ? value : null;
}

function cumulativeCounters(stats: PumpPlayoutStats): ReadonlyArray<number> {
	return [
		stats.emittedSamples,
		stats.concealedSamples,
		stats.silentConcealedSamples,
		stats.concealmentEvents,
		stats.insertedSamplesForDeceleration,
		stats.removedSamplesForAcceleration,
		stats.interruptions,
		stats.interruptionMicros,
		stats.jitterBufferEmittedSamples,
		stats.jitterBufferDelayMicros,
		stats.jitterBufferTargetMicros,
		stats.jitterBufferMinimumMicros,
	];
}

function opusChannels(opus: Uint8Array): number {
	return ((opus[0] ?? 0) & OPUS_STEREO_FLAG) === 0 ? 1 : 2;
}

export class RemotePlayout {
	private port: MessagePort | null = null;
	private readonly streams = new Map<string, PlayoutStream>();
	private readonly byId = new Map<number, PlayoutStream>();
	private readonly lipSyncMs = new Map<string, number>();
	private queued: Array<QueuedFrame> = [];
	private slotsInUse = 0;
	private deaf = false;
	private jitterFloorMs = 0;
	private referenceWanted = false;
	private quantumP99Ms: number | null = null;
	private pendingStats: Array<RemotePlayoutStatsDone> = [];

	constructor(private readonly options: RemotePlayoutOptions) {}

	get attached(): boolean {
		return this.port !== null;
	}

	attachPort(port: MessagePort): void {
		this.detachPort();
		this.port = port;
		port.onmessage = (event: MessageEvent<unknown>) => this.handleMessage(port, event.data);
		port.start();
		for (const stream of this.streams.values()) {
			if (stream.channels > 0) {
				this.retireCounters(stream);
				this.releaseSlot(stream);
			}
		}
		this.post({type: VoicePlayoutMessageKind.REFERENCE, on: this.referenceWanted});
	}

	detachPort(): void {
		const port = this.port;
		if (port === null) {
			return;
		}
		this.port = null;
		this.queued = [];
		port.onmessage = null;
		port.close();
		const pending = this.pendingStats;
		this.pendingStats = [];
		for (const done of pending) {
			done(this.stats());
		}
	}

	attachStream(key: ParticipantKey, source: AudioSource, id: number): void {
		if (!Number.isSafeInteger(id) || id < 0 || id > 0xffff_ffff) {
			throw new RangeError('Remote audio playout stream id is outside its supported bounds');
		}
		this.detachStream(key, source);
		const stream: PlayoutStream = {
			id,
			key: {userId: key.userId, sessionId: key.sessionId},
			source,
			channels: 0,
			mix: {volume: 1, muted: false, pan: 0},
			stats: null,
			statsBase: null,
			targetMicros: null,
			lastFrameAt: null,
		};
		this.streams.set(streamKey(key, source), stream);
		this.byId.set(id, stream);
	}

	detachStream(key: ParticipantKey, source: AudioSource): void {
		const id = streamKey(key, source);
		const stream = this.streams.get(id);
		if (stream === undefined) {
			return;
		}
		this.streams.delete(id);
		this.byId.delete(stream.id);
		this.flush();
		if (stream.channels > 0) {
			this.post({type: VoicePlayoutMessageKind.REMOVE, id: stream.id});
		}
		this.releaseSlot(stream);
	}

	forgetParticipant(key: ParticipantKey): void {
		for (const source of Object.values(AudioSource)) {
			this.lipSyncMs.delete(streamKey(key, source));
		}
	}

	setMix(key: ParticipantKey, source: AudioSource, mix: PumpRemoteAudioMix): void {
		const stream = this.streams.get(streamKey(key, source));
		if (stream === undefined) {
			return;
		}
		stream.mix = mix;
		this.applyGain(stream);
	}

	setLipSyncDelay(key: ParticipantKey, source: AudioSource, ms: number): void {
		const id = streamKey(key, source);
		if (ms > 0) {
			this.lipSyncMs.set(id, ms);
		} else {
			this.lipSyncMs.delete(id);
		}
		const stream = this.streams.get(id);
		if (stream !== undefined) {
			this.applyMinimumDelay(stream);
		}
	}

	setJitterFloor(ms: number): void {
		this.jitterFloorMs = Math.max(0, ms);
		for (const stream of this.streams.values()) {
			this.applyMinimumDelay(stream);
		}
	}

	setDeaf(deaf: boolean): void {
		if (this.deaf === deaf) {
			return;
		}
		this.deaf = deaf;
		for (const stream of this.streams.values()) {
			this.applyCut(stream);
		}
	}

	setReferenceWanted(wanted: boolean): void {
		if (this.referenceWanted === wanted) {
			return;
		}
		this.referenceWanted = wanted;
		this.post({type: VoicePlayoutMessageKind.REFERENCE, on: wanted});
	}

	push(frame: RemotePlayoutFrame): boolean {
		const stream = this.streams.get(streamKey(frame.key, frame.source));
		if (stream === undefined || this.port === null || frame.opus.length === 0) {
			return false;
		}
		const channels = opusChannels(frame.opus);
		if (channels > stream.channels) {
			if (stream.channels === 0 && !this.claimSlot(frame.arrival)) {
				return false;
			}
			this.flush();
			if (stream.channels > 0) {
				this.post({type: VoicePlayoutMessageKind.REMOVE, id: stream.id});
			}
			stream.channels = channels;
			this.post({
				type: VoicePlayoutMessageKind.ADD,
				id: stream.id,
				channels,
				music: stream.source === AudioSource.SCREEN_AUDIO,
			});
			this.applyGain(stream);
			if (this.deaf) {
				this.applyCut(stream);
			}
			this.applyMinimumDelay(stream);
		}
		stream.lastFrameAt = frame.arrival;
		this.queued.push({
			id: stream.id,
			timestamp: frame.timestamp,
			marker: frame.marker,
			voiceActivity: frame.voiceActivity,
			arrival: frame.arrival,
			opus: frame.opus,
		});
		return true;
	}

	flush(): void {
		if (this.queued.length === 0) {
			return;
		}
		const frames = this.queued;
		this.queued = [];
		this.post({type: VoicePlayoutMessageKind.FRAMES, frames});
	}

	requestStats(done: RemotePlayoutStatsDone): void {
		if (this.port === null) {
			done(this.stats());
			return;
		}
		while (this.pendingStats.length >= STATS_REQUESTS_PENDING_MAX) {
			this.pendingStats.shift()?.(this.stats());
		}
		this.pendingStats.push(done);
		this.post({type: VoicePlayoutMessageKind.STATS_REQUEST});
	}

	stats(): Array<PumpPlayoutStats> {
		const rows: Array<PumpPlayoutStats> = [];
		for (const stream of this.streams.values()) {
			if (stream.stats !== null) {
				rows.push({...stream.stats, quantumP99Ms: this.quantumP99Ms});
			}
		}
		return rows;
	}

	playoutDelays(): Array<{readonly key: ParticipantKey; readonly source: AudioSource; readonly micros: Micros}> {
		const delays = [];
		for (const stream of this.streams.values()) {
			if (stream.targetMicros !== null) {
				delays.push({key: stream.key, source: stream.source, micros: stream.targetMicros});
			}
		}
		return delays;
	}

	clear(): void {
		this.queued = [];
		for (const stream of this.streams.values()) {
			if (stream.channels > 0) {
				this.post({type: VoicePlayoutMessageKind.REMOVE, id: stream.id});
			}
			this.releaseSlot(stream);
			stream.stats = null;
			stream.statsBase = null;
			stream.targetMicros = null;
		}
		this.jitterFloorMs = 0;
		this.lipSyncMs.clear();
	}

	private claimSlot(now: number): boolean {
		if (this.slotsInUse < VOICE_PLAYOUT_STREAMS_MAX) {
			this.slotsInUse += 1;
			return true;
		}
		let idlest: PlayoutStream | null = null;
		for (const candidate of this.streams.values()) {
			if (
				candidate.channels === 0 ||
				candidate.lastFrameAt === null ||
				now - candidate.lastFrameAt < SLOT_IDLE_MICROS
			) {
				continue;
			}
			if (idlest === null || candidate.lastFrameAt < (idlest.lastFrameAt ?? 0)) {
				idlest = candidate;
			}
		}
		if (idlest === null) {
			return false;
		}
		this.flush();
		this.post({type: VoicePlayoutMessageKind.REMOVE, id: idlest.id});
		this.retireCounters(idlest);
		idlest.channels = 0;
		return true;
	}

	private retireCounters(stream: PlayoutStream): void {
		stream.statsBase = stream.stats === null ? stream.statsBase : cumulativeCounters(stream.stats);
		stream.targetMicros = null;
	}

	private releaseSlot(stream: PlayoutStream): void {
		if (stream.channels > 0) {
			stream.channels = 0;
			this.slotsInUse -= 1;
		}
	}

	private applyGain(stream: PlayoutStream): void {
		if (stream.channels === 0) {
			return;
		}
		this.post({
			type: VoicePlayoutMessageKind.GAIN,
			id: stream.id,
			gain: stream.mix.muted ? 0 : stream.mix.volume,
			pan: stream.mix.pan,
		});
	}

	private applyCut(stream: PlayoutStream): void {
		if (stream.channels === 0 || stream.source === AudioSource.SCREEN_AUDIO) {
			return;
		}
		this.post({type: VoicePlayoutMessageKind.CUT, id: stream.id, on: this.deaf});
	}

	private applyMinimumDelay(stream: PlayoutStream): void {
		if (stream.channels === 0) {
			return;
		}
		this.post({
			type: VoicePlayoutMessageKind.MINIMUM_DELAY,
			id: stream.id,
			ms: (this.lipSyncMs.get(streamKey(stream.key, stream.source)) ?? 0) + this.jitterFloorMs,
		});
	}

	private post(message: object): void {
		this.port?.postMessage(message);
	}

	private handleMessage(port: MessagePort, message: unknown): void {
		if (port !== this.port || message == null || typeof message !== 'object') {
			return;
		}
		const data = message as {
			readonly type?: unknown;
			readonly rows?: unknown;
			readonly sampleRateHz?: unknown;
			readonly quantumP99Ms?: unknown;
			readonly samples?: unknown;
		};
		if (data.type === VoicePlayoutMessageKind.REFERENCE_FRAME && data.samples instanceof Float32Array) {
			this.options.onReferenceFrame(data.samples);
			port.postMessage({type: VoicePlayoutMessageKind.REFERENCE_RECYCLE, samples: data.samples}, [data.samples.buffer]);
			return;
		}
		if (data.type === VoicePlayoutMessageKind.STATS && Array.isArray(data.rows)) {
			this.quantumP99Ms = finite(data.quantumP99Ms);
			const sampleRateHz = finite(data.sampleRateHz);
			if (sampleRateHz !== null && sampleRateHz > 0) {
				for (const row of data.rows as ReadonlyArray<unknown>) {
					this.readStatsRow(row, sampleRateHz);
				}
			}
			this.pendingStats.shift()?.(this.stats());
		}
	}

	private readStatsRow(row: unknown, sampleRateHz: number): void {
		if (row == null || typeof row !== 'object') {
			return;
		}
		const {id, counters} = row as {readonly id?: unknown; readonly counters?: unknown};
		if (typeof id !== 'number' || !Array.isArray(counters) || counters.length !== STATS_FIELDS) {
			return;
		}
		const stream = this.byId.get(id);
		const values = counters.map(finite);
		if (stream === undefined || stream.channels === 0 || values.some((value) => value === null)) {
			return;
		}
		const base = stream.statsBase;
		if (base !== null) {
			for (let index = 0; index < CUMULATIVE_STATS_FIELDS; index += 1) {
				values[index] = (values[index] ?? 0) + (base[index] ?? 0);
			}
		}
		const [
			emittedSamples,
			concealedSamples,
			silentConcealedSamples,
			concealmentEvents,
			insertedSamplesForDeceleration,
			removedSamplesForAcceleration,
			interruptions,
			interruptionMicros,
			jitterBufferEmittedSamples,
			jitterBufferDelayMicros,
			jitterBufferTargetMicros,
			jitterBufferMinimumMicros,
			targetMicros,
		] = values as Array<number>;
		stream.targetMicros = targetMicros ?? null;
		stream.stats = {
			key: stream.key,
			source: stream.source,
			sampleRateHz,
			emittedSamples: emittedSamples ?? 0,
			concealedSamples: concealedSamples ?? 0,
			silentConcealedSamples: silentConcealedSamples ?? 0,
			concealmentEvents: concealmentEvents ?? 0,
			insertedSamplesForDeceleration: insertedSamplesForDeceleration ?? 0,
			removedSamplesForAcceleration: removedSamplesForAcceleration ?? 0,
			interruptions: interruptions ?? 0,
			interruptionMicros: interruptionMicros ?? 0,
			jitterBufferEmittedSamples: jitterBufferEmittedSamples ?? 0,
			jitterBufferDelayMicros: jitterBufferDelayMicros ?? 0,
			jitterBufferTargetMicros: jitterBufferTargetMicros ?? 0,
			jitterBufferMinimumMicros: jitterBufferMinimumMicros ?? 0,
		};
	}
}
