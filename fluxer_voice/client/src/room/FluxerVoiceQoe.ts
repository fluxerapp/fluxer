// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	PumpEngineStats,
	PumpPlayoutCounters,
	PumpPlayoutStats,
	PumpVideoRenderCounters,
	PumpVideoRenderStats,
	PumpVideoSendCounters,
	PumpVideoSendStats,
} from '../media/MediaPumpProtocol';
import {
	counterDeltas,
	estimateMouthToEarMicros,
	harmonicFps,
	PLAYOUT_COUNTER_KEYS,
	VIDEO_RENDER_COUNTER_KEYS,
} from '../media/QoeCounters';
import {VOICE_AUDIO_SAMPLE_RATE_HZ} from '../media/VoiceAudioContract';

export interface FluxerVoiceOutputSample {
	readonly latencyMs: number | null;
	readonly underrunMs: number | null;
	readonly underrunEvents: number | null;
}

export interface FluxerVoiceQoeSample {
	readonly atMs: number;
	readonly engine: PumpEngineStats;
	readonly rttMs: number | null;
	readonly output?: FluxerVoiceOutputSample | null;
}

export interface FluxerVoiceAudioQoe {
	readonly streams: number;
	readonly jitterBufferDelayMs: number | null;
	readonly targetDelayMs: number | null;
	readonly minimumDelayMs: number | null;
	readonly concealmentPercent: number | null;
	readonly emittedSamples: number;
	readonly concealedSamples: number;
	readonly silentConcealedSamples: number;
	readonly concealmentEvents: number;
	readonly decelerationSamples: number;
	readonly accelerationSamples: number;
	readonly interruptions: number;
	readonly interruptionMs: number;
	readonly outputLatencyMs: number | null;
	readonly underrunMs: number | null;
	readonly underrunEvents: number | null;
	readonly workletQuantumP99Ms: number | null;
}

export interface FluxerVoiceVideoReceiveQoe {
	readonly streams: number;
	readonly framesRendered: number;
	readonly freezeCount: number;
	readonly freezeMs: number;
	readonly pauseCount: number;
	readonly pauseMs: number;
	readonly harmonicFps: number | null;
	readonly interFrameDelayMs: number | null;
	readonly decodeMs: number | null;
}

export interface FluxerVoiceVideoSendQoe {
	readonly framesEncoded: number;
	readonly framesDroppedBySender: number;
	readonly encodeMs: number | null;
}

export interface FluxerVoiceQoeBlock {
	readonly audio: FluxerVoiceAudioQoe;
	readonly videoReceive: FluxerVoiceVideoReceiveQoe;
	readonly videoSend: FluxerVoiceVideoSendQoe;
	readonly avOffsetMs: number | null;
	readonly mouthToEarMs: number | null;
}

export interface FluxerVoiceQoeWindow {
	readonly block: FluxerVoiceQoeBlock;
	readonly audio: PumpPlayoutCounters;
	readonly video: PumpVideoRenderCounters;
	readonly avOffsets: ReadonlyArray<number>;
	readonly mouthToEarMicros: number | null;
	readonly mouthToEarMicrosBySender: ReadonlyArray<number>;
}

type Totals<Counters> = {-readonly [Key in keyof Counters]: number};

function zero<Counters extends object>(keys: ReadonlyArray<keyof Counters>): Totals<Counters> {
	return Object.fromEntries(keys.map((key) => [key, 0])) as Totals<Counters>;
}

function add<Counters extends object>(
	keys: ReadonlyArray<keyof Counters>,
	into: Totals<Counters>,
	counters: Counters,
): void {
	for (const key of keys) {
		into[key] += counters[key] as unknown as number;
	}
}

function streamId(key: {readonly userId: string; readonly sessionId: string}, source: string): string {
	return `${key.userId}:${key.sessionId}:${source}`;
}

function ratio(numerator: number, denominator: number): number | null {
	return denominator > 0 && Number.isFinite(numerator) ? numerator / denominator : null;
}

function round(value: number | null, digits: number): number | null {
	if (value === null || !Number.isFinite(value)) return null;
	const scale = 10 ** digits;
	return Math.round(value * scale) / scale;
}

function finite(value: number | null | undefined): number | null {
	return value != null && Number.isFinite(value) && value >= 0 ? value : null;
}

function windowed<Counters extends object, Row extends Counters>(
	keys: ReadonlyArray<keyof Counters>,
	id: (row: Row) => string,
	current: ReadonlyArray<Row>,
	previous: ReadonlyArray<Row> | undefined,
): {readonly totals: Totals<Counters>; readonly delta: Totals<Counters>} {
	const before = new Map((previous ?? []).map((row) => [id(row), row]));
	const totals = zero<Counters>(keys);
	const delta = zero<Counters>(keys);
	for (const row of current) {
		add(keys, totals, row);
		add(keys, delta, counterDeltas<Counters>(keys, row, before.get(id(row))));
	}
	return {totals, delta};
}

function rowId(row: {
	readonly key: {readonly userId: string; readonly sessionId: string};
	readonly source: string;
}): string {
	return streamId(row.key, row.source);
}

const RATE_SCALED_KEYS: ReadonlyArray<keyof PumpPlayoutCounters> = Object.freeze([
	'emittedSamples',
	'concealedSamples',
	'silentConcealedSamples',
	'insertedSamplesForDeceleration',
	'removedSamplesForAcceleration',
	'jitterBufferEmittedSamples',
	'jitterBufferDelayMicros',
	'jitterBufferTargetMicros',
	'jitterBufferMinimumMicros',
]);

function atVoiceRate(row: PumpPlayoutStats): PumpPlayoutStats {
	if (row.sampleRateHz === VOICE_AUDIO_SAMPLE_RATE_HZ || row.sampleRateHz <= 0) {
		return row;
	}
	const scale = VOICE_AUDIO_SAMPLE_RATE_HZ / row.sampleRateHz;
	const scaled: Record<string, number> = {};
	for (const key of RATE_SCALED_KEYS) {
		scaled[key] = row[key] * scale;
	}
	return {...row, ...scaled, sampleRateHz: VOICE_AUDIO_SAMPLE_RATE_HZ};
}

const SEND_KEYS: ReadonlyArray<keyof PumpVideoSendCounters> = Object.freeze([
	'framesEncoded',
	'framesDroppedBySender',
	'encodeMicros',
]);

function largestOffset(offsets: ReadonlyArray<number>): number | null {
	let largest: number | null = null;
	for (const offset of offsets) {
		if (largest === null || Math.abs(offset) > Math.abs(largest)) largest = offset;
	}
	return largest;
}

function median(values: ReadonlyArray<number>): number | null {
	if (values.length === 0) return null;
	const sorted = [...values].sort((left, right) => left - right);
	return sorted[Math.floor((sorted.length - 1) / 2)];
}

function mouthToEarBySender(
	current: ReadonlyArray<PumpPlayoutStats>,
	previous: ReadonlyArray<PumpPlayoutStats> | undefined,
	transits: ReadonlyMap<string, number>,
	pathRttMs: number | null,
	outputLatencyMs: number | null,
): Array<number> {
	const before = new Map((previous ?? []).map((row) => [rowId(row), row]));
	const estimates: Array<number> = [];
	for (const row of current) {
		const id = rowId(row);
		const delta = counterDeltas<PumpPlayoutCounters>(PLAYOUT_COUNTER_KEYS, row, before.get(id));
		const delayMs = ratio(delta.jitterBufferDelayMicros / 1000, delta.jitterBufferEmittedSamples);
		const transitMs = transits.get(id) ?? pathRttMs;
		if (delayMs === null || transitMs === null || delta.emittedSamples - delta.silentConcealedSamples <= 0) {
			continue;
		}
		estimates.push(estimateMouthToEarMicros(transitMs * 1000, delayMs * 1000, (outputLatencyMs ?? 0) * 1000));
	}
	return estimates;
}

function outputOf(sample: FluxerVoiceQoeSample): FluxerVoiceOutputSample {
	const host = sample.engine.output ?? null;
	const page = sample.output ?? null;
	return {
		latencyMs: finite(page?.latencyMs ?? host?.latencyMs),
		underrunMs: finite(page?.underrunMs ?? host?.underrunMs),
		underrunEvents: finite(page?.underrunEvents),
	};
}

export function fluxerVoiceQoeWindow(
	current: FluxerVoiceQoeSample,
	previous: FluxerVoiceQoeSample | null,
): FluxerVoiceQoeWindow {
	const engine = current.engine;
	const prior = previous?.engine;
	const playout = windowed<PumpPlayoutCounters, PumpPlayoutStats>(
		PLAYOUT_COUNTER_KEYS,
		rowId,
		(engine.playout ?? []).map(atVoiceRate),
		prior?.playout?.map(atVoiceRate),
	);
	const render = windowed<PumpVideoRenderCounters, PumpVideoRenderStats>(
		VIDEO_RENDER_COUNTER_KEYS,
		rowId,
		engine.videoRender ?? [],
		prior?.videoRender,
	);
	const send = windowed<PumpVideoSendCounters, PumpVideoSendStats>(
		SEND_KEYS,
		(row) => row.source,
		engine.videoSend ?? [],
		prior?.videoSend,
	);
	const delta = playout.delta;
	const hostDelayMs = ratio(delta.jitterBufferDelayMicros / 1000, delta.jitterBufferEmittedSamples);
	const hostTargetMs = ratio(delta.jitterBufferTargetMicros / 1000, delta.jitterBufferEmittedSamples);
	const hostMinimumMs = ratio(delta.jitterBufferMinimumMicros / 1000, delta.jitterBufferEmittedSamples);
	const jitterBufferDelayMs = hostDelayMs;
	const output = outputOf(current);
	const pathRttMs = finite(engine.session.pathRttMs) ?? finite(current.rttMs);
	const transits = new Map<string, number>();
	for (const stream of engine.streams) {
		const transitMs = finite(stream.transitMs);
		if (transitMs !== null) {
			transits.set(streamId(stream.key, stream.source), transitMs);
		}
	}
	const mouthToEarMicrosBySender = mouthToEarBySender(
		(engine.playout ?? []).map(atVoiceRate),
		prior?.playout?.map(atVoiceRate),
		transits,
		pathRttMs,
		output.latencyMs,
	);
	const mouthToEarMicros = median(mouthToEarMicrosBySender);
	const avOffsets = engine.streams.flatMap((stream) =>
		stream.avOffsetMs == null || !Number.isFinite(stream.avOffsetMs) ? [] : [stream.avOffsetMs],
	);
	const quantum = (engine.playout ?? []).reduce<number | null>(
		(worst, row) => (row.quantumP99Ms == null ? worst : Math.max(worst ?? 0, row.quantumP99Ms)),
		null,
	);
	const totals = playout.totals;
	const videoTotals = render.totals;
	const block: FluxerVoiceQoeBlock = {
		audio: {
			streams: (engine.playout ?? []).length,
			jitterBufferDelayMs: round(jitterBufferDelayMs, 1),
			targetDelayMs: round(hostTargetMs, 1),
			minimumDelayMs: round(hostMinimumMs, 1),
			concealmentPercent: round(
				ratio(
					(delta.concealedSamples - delta.silentConcealedSamples) * 100,
					delta.emittedSamples - delta.silentConcealedSamples,
				),
				2,
			),
			emittedSamples: totals.emittedSamples,
			concealedSamples: totals.concealedSamples,
			silentConcealedSamples: totals.silentConcealedSamples,
			concealmentEvents: totals.concealmentEvents,
			decelerationSamples: totals.insertedSamplesForDeceleration,
			accelerationSamples: totals.removedSamplesForAcceleration,
			interruptions: totals.interruptions,
			interruptionMs: Math.round(totals.interruptionMicros / 1000),
			outputLatencyMs: round(output.latencyMs, 1),
			underrunMs: round(output.underrunMs, 1),
			underrunEvents: output.underrunEvents,
			workletQuantumP99Ms: round(quantum, 3),
		},
		videoReceive: {
			streams: (engine.videoRender ?? []).length,
			framesRendered: videoTotals.framesRendered,
			freezeCount: videoTotals.freezeCount,
			freezeMs: Math.round(videoTotals.freezeMicros / 1000),
			pauseCount: videoTotals.pauseCount,
			pauseMs: Math.round(videoTotals.pauseMicros / 1000),
			harmonicFps: round(harmonicFps(render.delta), 1),
			interFrameDelayMs: round(
				ratio(render.delta.interFrameDelayMicros / 1000, Math.max(0, render.delta.framesRendered)),
				1,
			),
			decodeMs: round(ratio(render.delta.decodeMicros / 1000, render.delta.framesDecoded), 2),
		},
		videoSend: {
			framesEncoded: send.totals.framesEncoded,
			framesDroppedBySender: send.totals.framesDroppedBySender,
			encodeMs: round(ratio(send.delta.encodeMicros / 1000, send.delta.framesEncoded), 2),
		},
		avOffsetMs: largestOffset(avOffsets),
		mouthToEarMs: mouthToEarMicros === null ? null : Math.round(mouthToEarMicros / 1000),
	};
	return {
		block,
		audio: playout.delta,
		video: render.delta,
		avOffsets,
		mouthToEarMicros,
		mouthToEarMicrosBySender,
	};
}
