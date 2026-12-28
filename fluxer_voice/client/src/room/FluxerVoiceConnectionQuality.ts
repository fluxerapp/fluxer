// SPDX-License-Identifier: AGPL-3.0-or-later

import {AudioSource} from '../media/core/ClientCoreBinding';
import type {PumpEngineStats, PumpStreamSource} from '../media/MediaPumpProtocol';
import {participantKeyId} from '../session/FluxerVoiceRoster';

export const CONNECTION_QUALITY_INTERVAL_MS = 5_000;

const MAX_SCORE = 100;
const MIN_SCORE = 30;
const INCREASE_FACTOR = 0.4;
const DECREASE_FACTOR = 0.8;
const GOOD_SCORE = 80;
const POOR_SCORE = 40;
const LOST_SCORE = 20;
const AUDIO_LOSS_WEIGHT = 4 / 1.5;
const VIDEO_LOSS_WEIGHT = 10;
const PPS_QUANTIZATION = 2;
const PPS_BINS = 250;
const PPS_MIN_READINGS = 10;
const PPS_MODE_INTERVAL_MS = 120_000;

export const ConnectionQuality = Object.freeze({
	Excellent: 'excellent',
	Good: 'good',
	Poor: 'poor',
	Lost: 'lost',
} as const);

export type MeasuredConnectionQuality = (typeof ConnectionQuality)[keyof typeof ConnectionQuality];

export interface ConnectionQualitySample {
	readonly atMs: number;
	readonly engine: PumpEngineStats;
	readonly signallingRttMs: number | null;
}

export interface ParticipantConnectionQuality {
	readonly id: string;
	readonly quality: MeasuredConnectionQuality;
	readonly mos: number;
}

interface QualityWindow {
	readonly durationMs: number;
	readonly expected: number;
	readonly lost: number;
	readonly jitterMs: number;
	readonly rttMs: number | null;
}

interface StreamCounters {
	readonly received: number;
	readonly lost: number;
	readonly jitterMs: number;
	readonly audio: boolean;
}

interface Snapshot {
	readonly atMs: number;
	readonly streams: ReadonlyMap<string, StreamCounters>;
	readonly uplink: PumpEngineStats['session']['uplink'];
}

export function qualityForScore(score: number): MeasuredConnectionQuality {
	if (score > GOOD_SCORE) return ConnectionQuality.Excellent;
	if (score > POOR_SCORE) return ConnectionQuality.Good;
	if (score > LOST_SCORE) return ConnectionQuality.Poor;
	return ConnectionQuality.Lost;
}

export function mosForScore(score: number): number {
	if (score <= 0) return 1;
	if (score >= MAX_SCORE) return 4.5;
	return 1 + 0.035 * score + 0.000007 * score * (score - 60) * (100 - score);
}

export function packetScore(window: QualityWindow, lossWeight: number): number {
	const delayMs = (window.rttMs == null ? 0 : window.rttMs / 2) + window.jitterMs * 2;
	const delayEffect = delayMs > 160 ? (delayMs - 120) / 10 : delayMs / 40;
	const lossEffect = window.expected > 0 ? ((window.lost * 100) / window.expected) * lossWeight : 0;
	return Math.max(0, MAX_SCORE - delayEffect - lossEffect);
}

const QUALITY_RANK: Readonly<Record<MeasuredConnectionQuality, number>> = Object.freeze({
	[ConnectionQuality.Excellent]: 3,
	[ConnectionQuality.Good]: 2,
	[ConnectionQuality.Poor]: 1,
	[ConnectionQuality.Lost]: 0,
});

class TrackScorer {
	score = MAX_SCORE;
	active = false;
	private recovering = false;
	private readonly histogram = new Uint32Array(PPS_BINS);
	private readings = 0;
	private ppsMode = 0;
	private modeAtMs = Number.NEGATIVE_INFINITY;

	constructor(private readonly lossWeight: number) {}

	update(window: QualityWindow | null, nowMs: number): void {
		if (window == null || window.expected === 0) {
			if (this.recovering) {
				this.smooth(MAX_SCORE);
				return;
			}
			this.active = false;
			this.score = MAX_SCORE;
			return;
		}
		this.active = true;
		this.smooth(Math.max(MIN_SCORE, packetScore(window, this.adjustedLossWeight(window, nowMs))));
	}

	lose(): void {
		this.active = true;
		this.recovering = true;
		this.score = LOST_SCORE;
	}

	private smooth(measured: number): void {
		const factor = measured < this.score ? DECREASE_FACTOR : INCREASE_FACTOR;
		this.score = Math.max(MIN_SCORE, factor * measured + (1 - factor) * this.score);
		if (this.score > GOOD_SCORE) {
			this.recovering = false;
		}
	}

	private adjustedLossWeight(window: QualityWindow, nowMs: number): number {
		if (window.durationMs <= 0) return this.lossWeight;
		const pps = (window.expected * 1_000) / window.durationMs;
		const bin = Math.min(PPS_BINS - 1, Math.floor(pps / PPS_QUANTIZATION + 0.5));
		this.histogram[bin] = (this.histogram[bin] ?? 0) + 1;
		this.readings += 1;
		if (this.readings > PPS_MIN_READINGS && nowMs - this.modeAtMs > PPS_MODE_INTERVAL_MS) {
			let best = 0;
			for (let index = 0; index < PPS_BINS; index += 1) {
				if ((this.histogram[index] ?? 0) > (this.histogram[best] ?? 0)) best = index;
			}
			this.ppsMode = best;
			this.modeAtMs = nowMs;
		}
		if (this.ppsMode === 0 || this.ppsMode === PPS_BINS - 1) return this.lossWeight;
		return Math.sqrt(Math.min(1, pps / (this.ppsMode * PPS_QUANTIZATION))) * this.lossWeight;
	}
}

function counterDelta(current: number, previous: number): number | null {
	if (!Number.isFinite(current) || !Number.isFinite(previous) || current < previous) return null;
	return current - previous;
}

function streamCounters(engine: PumpEngineStats): Map<string, StreamCounters> {
	const streams = new Map<string, StreamCounters>();
	for (const stream of engine.streams) {
		const id = `${participantKeyId(stream.key)}\u0000${stream.source}`;
		const row = streams.get(id);
		streams.set(id, {
			received: (row?.received ?? 0) + stream.packetsReceived,
			lost: (row?.lost ?? 0) + Math.max(0, stream.packetsLost),
			jitterMs: Math.max(row?.jitterMs ?? 0, stream.jitterMs),
			audio: isAudioSource(stream.source),
		});
	}
	return streams;
}

function isAudioSource(source: PumpStreamSource): boolean {
	return source === AudioSource.MICROPHONE || source === AudioSource.SCREEN_AUDIO;
}

function streamWindow(
	current: StreamCounters,
	previous: StreamCounters | undefined,
	durationMs: number,
): QualityWindow | null {
	if (previous === undefined) return null;
	const received = counterDelta(current.received, previous.received);
	if (received == null || !Number.isFinite(current.lost) || !Number.isFinite(previous.lost)) return null;
	const lost = Math.max(0, current.lost - previous.lost);
	return {durationMs, expected: received + lost, lost, jitterMs: current.jitterMs, rttMs: null};
}

function lossRatio(window: QualityWindow): number {
	return window.expected > 0 ? window.lost / window.expected : 0;
}

function commonMode(windows: ReadonlyArray<QualityWindow>, rttMs: number | null): QualityWindow | null {
	let best: QualityWindow | null = null;
	for (const window of windows) {
		if (window.expected === 0) continue;
		if (best === null || lossRatio(window) < lossRatio(best)) best = window;
	}
	if (best === null) return null;
	const jitterMs = Math.min(...windows.filter((window) => window.expected > 0).map((window) => window.jitterMs));
	return {...best, jitterMs, rttMs};
}

function excessWindow(window: QualityWindow, common: QualityWindow | null): QualityWindow {
	if (common === null) return window;
	const lost = Math.max(0, window.lost - Math.round(window.expected * lossRatio(common)));
	return {...window, lost};
}

function uplinkWindow(
	expected: number | null,
	lost: number | null,
	jitterMs: number,
	durationMs: number,
	rttMs: number | null,
): QualityWindow | null {
	if (expected == null || lost == null) return null;
	return {durationMs, expected, lost: Math.min(lost, expected), jitterMs, rttMs};
}

export class FluxerVoiceConnectionQuality {
	private snapshot: Snapshot | null = null;
	private readonly scorers = new Map<string, Map<string, TrackScorer>>();
	private readonly reported = new Map<string, MeasuredConnectionQuality>();
	private offline = false;

	constructor(private readonly localId: string) {}

	reset(): void {
		this.snapshot = null;
	}

	forget(id: string): void {
		this.scorers.delete(id);
		this.reported.delete(id);
	}

	markOffline(): ReadonlyArray<ParticipantConnectionQuality> {
		this.offline = true;
		this.snapshot = null;
		const local = this.participantScorers(this.localId);
		this.track(local, 'transport', AUDIO_LOSS_WEIGHT);
		for (const scorer of local.values()) {
			scorer.lose();
		}
		return this.changes([this.localId]);
	}

	markOnline(): void {
		this.offline = false;
		this.snapshot = null;
	}

	observe(
		sample: ConnectionQualitySample,
		remoteIds: ReadonlyArray<string>,
	): ReadonlyArray<ParticipantConnectionQuality> | null {
		if (this.offline) return null;
		const current: Snapshot = {
			atMs: sample.atMs,
			streams: streamCounters(sample.engine),
			uplink: sample.engine.session.uplink,
		};
		const previous = this.snapshot;
		if (previous === null) {
			this.snapshot = current;
			return null;
		}
		const durationMs = current.atMs - previous.atMs;
		if (durationMs < CONNECTION_QUALITY_INTERVAL_MS) return null;
		this.snapshot = current;
		const rttMs = sample.engine.session.pathRttMs ?? sample.signallingRttMs;
		this.scoreLocal(current, previous, durationMs, rttMs, sample.atMs);
		const remotes = new Set(remoteIds);
		for (const id of this.scorers.keys()) {
			if (id !== this.localId && !remotes.has(id)) this.forget(id);
		}
		return this.changes([this.localId, ...remoteIds]);
	}

	private scoreLocal(
		current: Snapshot,
		previous: Snapshot,
		durationMs: number,
		rttMs: number | null,
		nowMs: number,
	): void {
		const windows = new Map<string, QualityWindow>();
		for (const [id, counters] of current.streams) {
			const window = streamWindow(counters, previous.streams.get(id), durationMs);
			if (window !== null) windows.set(id, window);
		}
		const audio = [...windows].filter(([id]) => current.streams.get(id)?.audio === true).map(([, w]) => w);
		const video = [...windows].filter(([id]) => current.streams.get(id)?.audio === false).map(([, w]) => w);
		const downlinkAudio = commonMode(audio, rttMs);
		const downlinkVideo = commonMode(video, rttMs);
		const up = current.uplink;
		const before = previous.uplink;
		const local = this.participantScorers(this.localId);
		const transport = local.get('transport');
		transport?.update(null, nowMs);
		if (transport?.active === false) {
			local.delete('transport');
		}
		this.track(local, 'uplinkAudio', AUDIO_LOSS_WEIGHT).update(
			uplinkWindow(
				counterDelta(up.audioPacketsExpected, before.audioPacketsExpected),
				counterDelta(up.audioPacketsLost, before.audioPacketsLost),
				up.audioJitterMs,
				durationMs,
				rttMs,
			),
			nowMs,
		);
		this.track(local, 'uplinkVideo', VIDEO_LOSS_WEIGHT).update(
			uplinkWindow(
				counterDelta(up.videoPacketsExpected, before.videoPacketsExpected),
				counterDelta(up.videoPacketsLost, before.videoPacketsLost),
				up.videoJitterMs,
				durationMs,
				rttMs,
			),
			nowMs,
		);
		this.track(local, 'downlinkAudio', AUDIO_LOSS_WEIGHT).update(downlinkAudio, nowMs);
		this.track(local, 'downlinkVideo', VIDEO_LOSS_WEIGHT).update(downlinkVideo, nowMs);
		const seen = new Map<string, Set<string>>();
		for (const [id, counters] of current.streams) {
			const [participant = '', source = ''] = id.split('\u0000');
			if (participant === this.localId) continue;
			const scorers = this.participantScorers(participant);
			const window = windows.get(id) ?? null;
			const common = counters.audio ? downlinkAudio : downlinkVideo;
			this.track(scorers, source, counters.audio ? AUDIO_LOSS_WEIGHT : VIDEO_LOSS_WEIGHT).update(
				window === null ? null : excessWindow(window, common),
				nowMs,
			);
			const sources = seen.get(participant) ?? new Set<string>();
			sources.add(source);
			seen.set(participant, sources);
		}
		for (const [participant, scorers] of this.scorers) {
			if (participant === this.localId) continue;
			const sources = seen.get(participant);
			for (const source of [...scorers.keys()]) {
				if (sources === undefined || !sources.has(source)) scorers.delete(source);
			}
		}
	}

	private participantScorers(id: string): Map<string, TrackScorer> {
		let scorers = this.scorers.get(id);
		if (scorers === undefined) {
			scorers = new Map();
			this.scorers.set(id, scorers);
		}
		return scorers;
	}

	private track(scorers: Map<string, TrackScorer>, name: string, lossWeight: number): TrackScorer {
		let scorer = scorers.get(name);
		if (scorer === undefined) {
			scorer = new TrackScorer(lossWeight);
			scorers.set(name, scorer);
		}
		return scorer;
	}

	private quality(id: string): {quality: MeasuredConnectionQuality; score: number} {
		let quality: MeasuredConnectionQuality = ConnectionQuality.Excellent;
		let score = MAX_SCORE;
		for (const scorer of this.scorers.get(id)?.values() ?? []) {
			if (!scorer.active) continue;
			const trackQuality = qualityForScore(scorer.score);
			if (QUALITY_RANK[trackQuality] < QUALITY_RANK[quality]) {
				quality = trackQuality;
				score = scorer.score;
			} else if (trackQuality === quality && scorer.score < score) {
				score = scorer.score;
			}
		}
		return {quality, score};
	}

	private changes(ids: ReadonlyArray<string>): ReadonlyArray<ParticipantConnectionQuality> {
		const updates = ids.map((id) => {
			const {quality, score} = this.quality(id);
			return {id, quality, mos: Math.round(mosForScore(score) * 100) / 100};
		});
		if (updates.every((update) => this.reported.get(update.id) === update.quality)) {
			return [];
		}
		for (const update of updates) {
			this.reported.set(update.id, update.quality);
		}
		return updates;
	}
}
