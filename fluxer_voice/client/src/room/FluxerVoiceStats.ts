// SPDX-License-Identifier: AGPL-3.0-or-later

import {AudioSource} from '../media/core/ClientCoreBinding';
import type {
	PumpCaptureProcessingStats,
	PumpEngineStats,
	PumpScreenStats,
	PumpStreamDecodeDrops,
	PumpStreamSource,
	PumpStreamStats,
} from '../media/MediaPumpProtocol';
import {voiceVideoCodecFromInternalName} from '../protocol/VoiceCodecConfig';
import {type FluxerVoiceOutputSample, type FluxerVoiceQoeBlock, fluxerVoiceQoeWindow} from './FluxerVoiceQoe';

export interface FluxerVoiceStatsSample {
	readonly atMs: number;
	readonly engine: PumpEngineStats;
	readonly rttMs: number | null;
	readonly videoCodec: string | null;
	readonly output?: FluxerVoiceOutputSample | null;
}

export interface FluxerVoiceInboundStream {
	readonly userId: string;
	readonly connectionId: string;
	readonly source: PumpStreamSource;
	readonly ssrcs: ReadonlyArray<number>;
	readonly packetsReceived: number;
	readonly packetsLost: number;
	readonly jitterMs: number;
	readonly framesReceived: number;
	readonly framesConcealed: number;
	readonly framesDropped: number;
	readonly decryptFailures: number;
	readonly decodeDrops: number;
}

export interface FluxerVoiceE2eeStats {
	readonly epoch: number | null;
	readonly protocolVersion: number | null;
	readonly transitions: number;
	readonly groupResets: number;
	readonly groupFailures: number;
	readonly messagesRejected: number;
	readonly encryptFailures: number;
	readonly decryptFailures: {
		readonly unkeyed: number;
		readonly unmapped: number;
		readonly undecryptable: number;
	};
}

export type FluxerVoiceCaptureProcessing = PumpCaptureProcessingStats;

export function sameFluxerVoiceCaptureProcessing(
	a: FluxerVoiceCaptureProcessing | null,
	b: FluxerVoiceCaptureProcessing | null,
): boolean {
	if (a === null || b === null) {
		return a === b;
	}
	return (
		a.inputChannels === b.inputChannels &&
		a.deviceChannels === b.deviceChannels &&
		a.mode === b.mode &&
		a.osEffectsRequested === b.osEffectsRequested &&
		a.rawProcessingSupported === b.rawProcessingSupported &&
		a.effectsProbe === b.effectsProbe &&
		a.osEchoCancellation === b.osEchoCancellation &&
		a.osNoiseSuppression === b.osNoiseSuppression &&
		a.osAutomaticGainControl === b.osAutomaticGainControl &&
		a.osDeepNoiseSuppression === b.osDeepNoiseSuppression &&
		a.duckingOtherStreams === b.duckingOtherStreams &&
		a.duckingSession === b.duckingSession &&
		a.duckingErrorCode === b.duckingErrorCode
	);
}

export interface FluxerVoiceStatsBlock {
	readonly rttMs: number | null;
	readonly pathRttMs: number | null;
	readonly lossPercent: number | null;
	readonly uplinkLossPercent: number | null;
	readonly bitrateKbps: number | null;
	readonly codec: string | null;
	readonly erlDb: number | null;
	readonly erleDb: number | null;
	readonly echoDelayMs: number | null;
	readonly noise: string | null;
	readonly echoCanceller: string | null;
	readonly captureProcessing: FluxerVoiceCaptureProcessing | null;
	readonly screenEncoder: string | null;
	readonly screenCodec: string | null;
	readonly screenResolution: string | null;
	readonly screenFpsRequested: number | null;
	readonly screenFpsEncoding: number | null;
	readonly screenFpsAchieved: number | null;
	readonly screenEncoderDrops: number | null;
	readonly keyframeRequestsSent: number | null;
	readonly e2ee: FluxerVoiceE2eeStats;
	readonly inboundStreams: ReadonlyArray<FluxerVoiceInboundStream>;
	readonly qoe: FluxerVoiceQoeBlock;
}

export function fluxerVoiceInboundAudioPackets(streams: ReadonlyArray<FluxerVoiceInboundStream>): number {
	let packets = 0;
	for (const stream of streams) {
		if (stream.source === AudioSource.MICROPHONE || stream.source === AudioSource.SCREEN_AUDIO) {
			packets += stream.packetsReceived;
		}
	}
	return packets;
}

function finiteOrNull(value: number | null | undefined): number | null {
	return value != null && Number.isFinite(value) ? value : null;
}

function roundTo(value: number | null, digits: number): number | null {
	if (value == null) return null;
	const scale = 10 ** digits;
	return Math.round(value * scale) / scale;
}

function counterDelta(current: number, previous: number | undefined): number | null {
	if (!Number.isFinite(current) || current < 0) return null;
	if (previous === undefined) return current;
	return current >= previous ? current - previous : null;
}

function lossPercent(current: FluxerVoiceStatsSample, previous: FluxerVoiceStatsSample | null): number | null {
	const frames = counterDelta(current.engine.host.remoteAudioFrames, previous?.engine.host.remoteAudioFrames);
	const lost = counterDelta(current.engine.host.remoteAudioFramesLost, previous?.engine.host.remoteAudioFramesLost);
	if (frames == null || lost == null || frames === 0 || lost > frames) return null;
	return roundTo((lost / frames) * 100, 1);
}

function uplinkLossPercent(current: FluxerVoiceStatsSample, previous: FluxerVoiceStatsSample | null): number | null {
	const now = current.engine.session.uplink;
	const before = previous?.engine.session.uplink;
	const expected = counterDelta(
		now.audioPacketsExpected + now.videoPacketsExpected,
		before === undefined ? undefined : before.audioPacketsExpected + before.videoPacketsExpected,
	);
	const lost = counterDelta(
		now.audioPacketsLost + now.videoPacketsLost,
		before === undefined ? undefined : before.audioPacketsLost + before.videoPacketsLost,
	);
	if (expected == null || lost == null || expected === 0 || lost > expected) return null;
	return roundTo((lost / expected) * 100, 1);
}

function bitrateKbps(current: FluxerVoiceStatsSample, previous: FluxerVoiceStatsSample | null): number | null {
	if (previous == null) return null;
	const elapsedMs = current.atMs - previous.atMs;
	if (!Number.isFinite(elapsedMs) || elapsedMs <= 0) return null;
	const sent = counterDelta(current.engine.host.datagramBytesSent, previous.engine.host.datagramBytesSent);
	const received = counterDelta(current.engine.host.datagramBytesReceived, previous.engine.host.datagramBytesReceived);
	if (sent == null || received == null) return null;
	return Math.round(((sent + received) * 8) / elapsedMs);
}

const SCREEN_ENCODER_NAME = /^[a-z][a-z0-9_-]{0,31}$/;

type ScreenStatsFields = Pick<
	FluxerVoiceStatsBlock,
	| 'screenEncoder'
	| 'screenCodec'
	| 'screenResolution'
	| 'screenFpsRequested'
	| 'screenFpsEncoding'
	| 'screenFpsAchieved'
	| 'screenEncoderDrops'
>;

const NO_SCREEN_STATS: ScreenStatsFields = Object.freeze({
	screenEncoder: null,
	screenCodec: null,
	screenResolution: null,
	screenFpsRequested: null,
	screenFpsEncoding: null,
	screenFpsAchieved: null,
	screenEncoderDrops: null,
});

function positiveCount(value: number): number | null {
	return Number.isFinite(value) && value > 0 ? Math.round(value) : null;
}

function counterOrNull(value: number): number | null {
	return Number.isFinite(value) && value >= 0 ? Math.round(value) : null;
}

function screenStats(screen: PumpScreenStats | null): ScreenStatsFields {
	if (screen == null) return NO_SCREEN_STATS;
	const encoder = SCREEN_ENCODER_NAME.test(screen.encoder) ? screen.encoder : null;
	const width = positiveCount(screen.width);
	const height = positiveCount(screen.height);
	const achieved = finiteOrNull(screen.fpsAchieved);
	return {
		screenEncoder: encoder === null ? null : `${encoder} (${screen.hardware ? 'hardware' : 'software'})`,
		screenCodec: voiceVideoCodecFromInternalName(screen.codec),
		screenResolution: width === null || height === null ? null : `${width}x${height}`,
		screenFpsRequested: positiveCount(screen.fpsRequested),
		screenFpsEncoding: positiveCount(screen.fpsEncoding),
		screenFpsAchieved: achieved === null || achieved < 0 ? null : roundTo(achieved, 1),
		screenEncoderDrops: counterOrNull(screen.encoderDrops),
	};
}

function e2eeStats(engine: PumpEngineStats): FluxerVoiceE2eeStats {
	const dave = engine.session.dave;
	return {
		epoch: dave.epoch > 0 ? dave.epoch : null,
		protocolVersion: dave.protocolVersion > 0 ? dave.protocolVersion : null,
		transitions: dave.transitions,
		groupResets: dave.groupResets,
		groupFailures: dave.groupFailures,
		messagesRejected: dave.messagesRejected,
		encryptFailures: dave.encryptFailures,
		decryptFailures: {
			unkeyed: dave.decryptFailuresUnkeyed,
			unmapped: dave.decryptFailuresUnmapped,
			undecryptable: dave.decryptFailuresUndecryptable,
		},
	};
}

function inboundStreamId(userId: string, connectionId: string, source: PumpStreamSource): string {
	return `${userId}:${connectionId}:${source}`;
}

function inboundStream(stream: PumpStreamStats): FluxerVoiceInboundStream {
	return {
		userId: stream.key.userId,
		connectionId: stream.key.sessionId,
		source: stream.source,
		ssrcs: [stream.ssrc],
		packetsReceived: stream.packetsReceived,
		packetsLost: stream.packetsLost,
		jitterMs: Math.round(stream.jitterMs * 10) / 10,
		framesReceived: stream.framesReceived,
		framesConcealed: stream.framesConcealed,
		framesDropped: stream.framesDropped,
		decryptFailures: stream.decryptFailures,
		decodeDrops: 0,
	};
}

function mergeLayer(row: FluxerVoiceInboundStream, layer: FluxerVoiceInboundStream): FluxerVoiceInboundStream {
	return {
		...row,
		ssrcs: [...row.ssrcs, ...layer.ssrcs],
		packetsReceived: row.packetsReceived + layer.packetsReceived,
		packetsLost: row.packetsLost + layer.packetsLost,
		jitterMs: Math.max(row.jitterMs, layer.jitterMs),
		framesReceived: row.framesReceived + layer.framesReceived,
		framesConcealed: row.framesConcealed + layer.framesConcealed,
		framesDropped: row.framesDropped + layer.framesDropped,
		decryptFailures: row.decryptFailures + layer.decryptFailures,
	};
}

function inboundStreams(
	streams: ReadonlyArray<PumpStreamStats>,
	decodeDrops: ReadonlyArray<PumpStreamDecodeDrops>,
): Array<FluxerVoiceInboundStream> {
	const rows = new Map<string, FluxerVoiceInboundStream>();
	for (const stream of streams) {
		const id = inboundStreamId(stream.key.userId, stream.key.sessionId, stream.source);
		const layer = inboundStream(stream);
		const row = rows.get(id);
		rows.set(id, row === undefined ? layer : mergeLayer(row, layer));
	}
	for (const drops of decodeDrops) {
		const id = inboundStreamId(drops.key.userId, drops.key.sessionId, drops.source);
		const row = rows.get(id);
		if (row !== undefined) {
			rows.set(id, {...row, decodeDrops: row.decodeDrops + drops.drops});
		}
	}
	return [...rows.values()].sort(
		(left, right) =>
			left.userId.localeCompare(right.userId) ||
			left.connectionId.localeCompare(right.connectionId) ||
			left.source.localeCompare(right.source),
	);
}

export function formatFluxerVoiceStats(
	current: FluxerVoiceStatsSample,
	previous: FluxerVoiceStatsSample | null,
): FluxerVoiceStatsBlock {
	const rttMs = finiteOrNull(current.rttMs);
	const pathRttMs = finiteOrNull(current.engine.session.pathRttMs);
	const aec = current.engine.capture?.aec ?? null;
	return {
		rttMs: rttMs != null && rttMs > 0 ? Math.round(rttMs) : null,
		pathRttMs: pathRttMs != null && pathRttMs > 0 ? Math.round(pathRttMs) : null,
		lossPercent: lossPercent(current, previous),
		uplinkLossPercent: uplinkLossPercent(current, previous),
		bitrateKbps: bitrateKbps(current, previous),
		codec: current.videoCodec == null ? null : voiceVideoCodecFromInternalName(current.videoCodec),
		erlDb: roundTo(finiteOrNull(aec?.echoReturnLossDb), 1),
		erleDb: roundTo(finiteOrNull(aec?.echoReturnLossEnhancementDb), 1),
		echoDelayMs: roundTo(finiteOrNull(aec?.delayMs), 0),
		noise: current.engine.noiseDiagnostics ?? null,
		echoCanceller: current.engine.aecDiagnostics ?? null,
		captureProcessing: current.engine.captureProcessing ?? null,
		...screenStats(current.engine.screen),
		keyframeRequestsSent: counterOrNull(current.engine.host.remoteVideoKeyframeRequests),
		e2ee: e2eeStats(current.engine),
		inboundStreams: inboundStreams(current.engine.streams, current.engine.decodeDrops),
		qoe: fluxerVoiceQoeWindow(current, previous).block,
	};
}
