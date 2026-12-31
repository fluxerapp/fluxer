// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceConnectionFailureReason} from '@app/features/voice/engine/VoiceConnectionStateMachine';
import type {VoiceMuteTraceEntry} from '@app/features/voice/utils/VoiceMuteTrace';
import type {RtcRegionResponse} from '@fluxer/schema/src/domains/channel/ChannelSchemas';
import type {
	FluxerVoiceCaptureProcessing,
	FluxerVoicePrivacyStreamState,
	FluxerVoiceQoeBlock,
	FluxerVoiceStatsBlock,
} from '@fluxer/voice_client/room';
import type {
	VoiceConnectTimelineReconnect,
	VoiceConnectTimelineSnapshot,
	VoiceConnectTimelineStep,
} from '@fluxer/voice_client/support';
import type {
	VoiceEngineV2LatencyDataPoint,
	VoiceEngineV2TransportInfo,
	VoiceEngineV2VoiceStats,
} from '@fluxer/voice_engine_v2/src/protocol/types';

export const VOICE_DIAGNOSTICS_SCHEMA_VERSION = 3;

export const VOICE_CALL_PING_HISTORY_LENGTH = 30;

export type VoiceCallState = 'connecting' | 'reconnecting' | 'connected' | 'failed';
export type VoiceCallDevice = 'desktop' | 'web' | 'mobile';
export type VoiceCallTransport = 'sfu' | 'p2p';
export type VoiceCallE2eeState = 'off' | 'pending' | 'keyed' | 'alone' | 'unavailable';
export type VoiceCallStreamState = 'securing' | 'keyed' | 'notWatching' | 'noViewers';

export interface VoiceCallQoe {
	readonly audio: {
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
	};
	readonly videoReceive: {
		readonly streams: number;
		readonly framesRendered: number;
		readonly freezeCount: number;
		readonly freezeMs: number;
		readonly pauseCount: number;
		readonly pauseMs: number;
		readonly harmonicFps: number | null;
		readonly interFrameDelayMs: number | null;
		readonly decodeMs: number | null;
	};
	readonly videoSend: {
		readonly framesEncoded: number;
		readonly framesDroppedBySender: number;
		readonly encodeMs: number | null;
	};
	readonly avOffsetMs: number | null;
	readonly mouthToEarMs: number | null;
}

export interface VoiceCallNoiseSuppression {
	readonly mode: string | null;
	readonly fallback: string | null;
}

export interface VoiceCallCaptureProcessing {
	readonly inputChannels: string;
	readonly deviceChannels: number;
	readonly mode: string;
	readonly windowsAudioEffects: boolean;
	readonly rawProcessingSupported: boolean | null;
	readonly effectsProbe: string;
	readonly osEffects: {
		readonly echoCancellation: boolean;
		readonly noiseSuppression: boolean;
		readonly automaticGainControl: boolean;
		readonly deepNoiseSuppression: boolean;
	};
	readonly ducking: {
		readonly otherStreams: string;
		readonly session: string;
		readonly errorCode: number | null;
	};
}

export interface VoiceCallNoiseSuppressionInput {
	readonly mode: string | null;
	readonly fallback: string | null;
}

export interface VoiceCallDiagnostics {
	readonly state: VoiceCallState | null;
	readonly failure: {readonly code: NonNullable<VoiceConnectionFailureReason>; readonly message: string} | null;
	readonly guildId: string | null;
	readonly channelId: string | null;
	readonly connectionId: string | null;
	readonly device: VoiceCallDevice | null;
	readonly transport: VoiceCallTransport | null;
	readonly durationMs: number | null;
	readonly participants: number | null;
	readonly region: {
		readonly active: string | null;
		readonly activeName: string | null;
		readonly preferred: string | null;
		readonly closestAvailable: boolean | null;
	};
	readonly endpoint: string | null;
	readonly ping: {
		readonly currentMs: number | null;
		readonly averageMs: number | null;
		readonly historyMs: ReadonlyArray<number>;
	};
	readonly audio: {
		readonly packetLossPercent: number | null;
		readonly packetLossSource: 'incomingAudio' | null;
		readonly incoming: boolean | null;
		readonly jitterMs: number | null;
		readonly sendKbps: number | null;
		readonly receiveKbps: number | null;
	};
	readonly video: {
		readonly codec: string | null;
		readonly packetLossPercent: number | null;
		readonly jitterMs: number | null;
		readonly sendKbps: number | null;
		readonly receiveKbps: number | null;
	};
	readonly echo: {
		readonly returnLossDb: number | null;
		readonly cancellationGainDb: number | null;
		readonly delayMs: number | null;
	};
	readonly bandwidth: {
		readonly totalKbps: number | null;
		readonly sendKbps: number | null;
		readonly receiveKbps: number | null;
		readonly outgoingCapacityKbps: number | null;
		readonly incomingCapacityKbps: number | null;
	};
	readonly transports: {
		readonly publisher: string | null;
		readonly subscriber: string | null;
	};
	readonly e2ee: {
		readonly state: VoiceCallE2eeState | null;
		readonly unavailableReason: 'unsupported_participant' | null;
		readonly protocolVersion: number | null;
		readonly epoch: number | null;
		readonly savedIdentity: boolean | null;
		readonly savedIdentityUploadFailed: boolean | null;
		readonly peers: number | null;
		readonly verifiedPeers: number | null;
		readonly streams: ReadonlyArray<{
			readonly userId: string;
			readonly own: boolean;
			readonly state: VoiceCallStreamState;
			readonly previewUpload: boolean | null;
		}> | null;
	};
	readonly qoe: VoiceCallQoe | null;
	readonly noiseSuppression: VoiceCallNoiseSuppression;
	readonly muteTrace: ReadonlyArray<VoiceMuteTraceEntry>;
	readonly captureProcessing: VoiceCallCaptureProcessing | null;
	readonly timelineMs: {
		readonly click: number | null;
		readonly panelMounted: number | null;
		readonly op4Sent: number | null;
		readonly voiceServerUpdate: number | null;
		readonly signallingOpen: number | null;
		readonly ready: number | null;
		readonly mediaConnected: number | null;
		readonly daveKeyed: number | null;
		readonly micOpen: number | null;
		readonly firstAudioSent: number | null;
		readonly firstAudioPlayed: number | null;
		readonly sinkWantsSent: number | null;
		readonly firstVideoKeyframe: number | null;
		readonly navigated: number | null;
		readonly selfListed: number | null;
		readonly connectingShown: number | null;
		readonly audible: number | null;
		readonly revealed: number | null;
		readonly chimePlayed: number | null;
		readonly selfConfirmed: number | null;
		readonly ringSent: number | null;
		readonly ringbackStarted: number | null;
		readonly firstOwnFrame: number | null;
		readonly firstRemoteFrame: number | null;
		readonly prewarm: number | null;
		readonly nativeHostPort: number | null;
		readonly nativeHostReady: number | null;
		readonly nativeHost: 'warm' | 'cold' | 'reused' | null;
		readonly dialFamily: 'ipv4' | 'ipv6' | null;
		readonly reconnects: number;
		readonly reconnect: VoiceCallReconnectTimeline | null;
	};
}

type VoiceCallHandshakeStepKey =
	| 'signallingOpen'
	| 'ready'
	| 'mediaConnected'
	| 'daveKeyed'
	| 'firstAudioSent'
	| 'firstAudioPlayed'
	| 'sinkWantsSent'
	| 'firstVideoKeyframe';

type VoiceCallReconnectTimeline = {
	readonly index: number;
	readonly atMs: number;
	readonly dialFamily: 'ipv4' | 'ipv6' | null;
} & {readonly [key in VoiceCallHandshakeStepKey]: number | null};

export interface VoiceCallPrivacyStreamInput {
	readonly userId: string;
	readonly own: boolean;
	readonly hasViewers: boolean;
	readonly state: FluxerVoicePrivacyStreamState;
	readonly previewUpload: boolean | null;
}

export interface VoiceCallDiagnosticsInput {
	readonly connection: {
		readonly connected: boolean;
		readonly connecting: boolean;
		readonly reconnecting: boolean;
		readonly failed: boolean;
		readonly failureReason: VoiceConnectionFailureReason;
		readonly guildId: string | null;
		readonly channelId: string | null;
		readonly connectionId: string | null;
	};
	readonly device: VoiceCallDevice;
	readonly p2p: boolean;
	readonly fluxerVoice: boolean;
	readonly endpoint: string | null;
	readonly stats: VoiceEngineV2VoiceStats;
	readonly connectionStats: FluxerVoiceStatsBlock | null;
	readonly currentLatency: number | null;
	readonly averageLatency: number | null;
	readonly latencyHistory: ReadonlyArray<VoiceEngineV2LatencyDataPoint>;
	readonly publisherTransport: VoiceEngineV2TransportInfo | null;
	readonly subscriberTransport: VoiceEngineV2TransportInfo | null;
	readonly region: {
		readonly activeId: string | null;
		readonly preferredId: string | null;
		readonly regions: ReadonlyArray<RtcRegionResponse>;
	};
	readonly e2ee: {
		readonly privacy: {
			readonly keyed: boolean;
			readonly alone: boolean;
			readonly peers: ReadonlyArray<{readonly verified: boolean}>;
			readonly streams: ReadonlyArray<VoiceCallPrivacyStreamInput>;
		} | null;
		readonly transportEncrypted: boolean;
		readonly memberUnsupported: boolean;
		readonly savedIdentity: boolean;
		readonly identityThisCallOnly: boolean;
	};
	readonly timeline: VoiceConnectTimelineSnapshot | null;
	readonly noiseSuppression: VoiceCallNoiseSuppressionInput;
	readonly muteTrace: ReadonlyArray<VoiceMuteTraceEntry>;
}

const FAILURE_MESSAGES: Readonly<Record<NonNullable<VoiceConnectionFailureReason>, string>> = Object.freeze({
	connectTimeout: 'No voice server update arrived before the connect timeout',
	gatewayTimeout: 'The gateway did not answer the voice state update in time',
	transport: 'The media connection failed or closed with an error',
	audibleTimeout: 'Audio did not flow both ways within 15 seconds of the voice server update',
	engine: 'The voice engine could not run this call on this client',
	refused: 'This client cannot join the call on its voice engine',
	mediaUnreachable: 'The media transport could not connect over UDP',
	engineUnavailable: 'The voice server could not take this call',
	engineStopped: 'The voice engine stopped during the call',
	transportLost: 'The voice connection was lost and did not recover',
});

function emptyTimeline(): VoiceCallDiagnostics['timelineMs'] {
	return {
		click: null,
		panelMounted: null,
		op4Sent: null,
		voiceServerUpdate: null,
		signallingOpen: null,
		ready: null,
		mediaConnected: null,
		daveKeyed: null,
		micOpen: null,
		firstAudioSent: null,
		firstAudioPlayed: null,
		sinkWantsSent: null,
		firstVideoKeyframe: null,
		navigated: null,
		selfListed: null,
		connectingShown: null,
		audible: null,
		revealed: null,
		chimePlayed: null,
		selfConfirmed: null,
		ringSent: null,
		ringbackStarted: null,
		firstOwnFrame: null,
		firstRemoteFrame: null,
		prewarm: null,
		nativeHostPort: null,
		nativeHostReady: null,
		nativeHost: null,
		dialFamily: null,
		reconnects: 0,
		reconnect: null,
	};
}

export function emptyVoiceCallDiagnostics(): VoiceCallDiagnostics {
	return {
		state: null,
		failure: null,
		guildId: null,
		channelId: null,
		connectionId: null,
		device: null,
		transport: null,
		durationMs: null,
		participants: null,
		region: {active: null, activeName: null, preferred: null, closestAvailable: null},
		endpoint: null,
		ping: {currentMs: null, averageMs: null, historyMs: []},
		audio: {
			packetLossPercent: null,
			packetLossSource: null,
			incoming: null,
			jitterMs: null,
			sendKbps: null,
			receiveKbps: null,
		},
		video: {codec: null, packetLossPercent: null, jitterMs: null, sendKbps: null, receiveKbps: null},
		echo: {returnLossDb: null, cancellationGainDb: null, delayMs: null},
		bandwidth: {
			totalKbps: null,
			sendKbps: null,
			receiveKbps: null,
			outgoingCapacityKbps: null,
			incomingCapacityKbps: null,
		},
		transports: {publisher: null, subscriber: null},
		e2ee: {
			state: null,
			unavailableReason: null,
			protocolVersion: null,
			epoch: null,
			savedIdentity: null,
			savedIdentityUploadFailed: null,
			peers: null,
			verifiedPeers: null,
			streams: null,
		},
		qoe: null,
		noiseSuppression: {mode: null, fallback: null},
		muteTrace: [],
		captureProcessing: null,
		timelineMs: emptyTimeline(),
	};
}

export function voiceCallQoe(block: FluxerVoiceQoeBlock | null): VoiceCallQoe | null {
	if (block === null) return null;
	const {audio, videoReceive, videoSend} = block;
	return {
		audio: {
			streams: audio.streams,
			jitterBufferDelayMs: audio.jitterBufferDelayMs,
			targetDelayMs: audio.targetDelayMs,
			minimumDelayMs: audio.minimumDelayMs,
			concealmentPercent: audio.concealmentPercent,
			emittedSamples: audio.emittedSamples,
			concealedSamples: audio.concealedSamples,
			silentConcealedSamples: audio.silentConcealedSamples,
			concealmentEvents: audio.concealmentEvents,
			decelerationSamples: audio.decelerationSamples,
			accelerationSamples: audio.accelerationSamples,
			interruptions: audio.interruptions,
			interruptionMs: audio.interruptionMs,
			outputLatencyMs: audio.outputLatencyMs,
			underrunMs: audio.underrunMs,
			underrunEvents: audio.underrunEvents,
			workletQuantumP99Ms: audio.workletQuantumP99Ms,
		},
		videoReceive: {
			streams: videoReceive.streams,
			framesRendered: videoReceive.framesRendered,
			freezeCount: videoReceive.freezeCount,
			freezeMs: videoReceive.freezeMs,
			pauseCount: videoReceive.pauseCount,
			pauseMs: videoReceive.pauseMs,
			harmonicFps: videoReceive.harmonicFps,
			interFrameDelayMs: videoReceive.interFrameDelayMs,
			decodeMs: videoReceive.decodeMs,
		},
		videoSend: {
			framesEncoded: videoSend.framesEncoded,
			framesDroppedBySender: videoSend.framesDroppedBySender,
			encodeMs: videoSend.encodeMs,
		},
		avOffsetMs: block.avOffsetMs,
		mouthToEarMs: block.mouthToEarMs,
	};
}

export function voiceCallCaptureProcessing(
	capture: FluxerVoiceCaptureProcessing | null | undefined,
): VoiceCallCaptureProcessing | null {
	if (capture == null) {
		return null;
	}
	return {
		inputChannels: capture.inputChannels,
		deviceChannels: capture.deviceChannels,
		mode: capture.mode,
		windowsAudioEffects: capture.osEffectsRequested,
		rawProcessingSupported: capture.rawProcessingSupported,
		effectsProbe: capture.effectsProbe,
		osEffects: {
			echoCancellation: capture.osEchoCancellation,
			noiseSuppression: capture.osNoiseSuppression,
			automaticGainControl: capture.osAutomaticGainControl,
			deepNoiseSuppression: capture.osDeepNoiseSuppression,
		},
		ducking: {
			otherStreams: capture.duckingOtherStreams,
			session: capture.duckingSession,
			errorCode: capture.duckingErrorCode,
		},
	};
}

export function voiceCallNoiseSuppression(input: VoiceCallNoiseSuppressionInput): VoiceCallNoiseSuppression {
	return {mode: input.mode, fallback: input.fallback};
}

type TimelineStepKey = Exclude<
	keyof VoiceCallDiagnostics['timelineMs'],
	'click' | 'nativeHost' | 'dialFamily' | 'reconnects' | 'reconnect'
>;

const TIMELINE_STEP_KEYS: ReadonlyArray<TimelineStepKey> = Object.freeze([
	'panelMounted',
	'op4Sent',
	'voiceServerUpdate',
	'signallingOpen',
	'ready',
	'mediaConnected',
	'daveKeyed',
	'micOpen',
	'firstAudioSent',
	'firstAudioPlayed',
	'sinkWantsSent',
	'firstVideoKeyframe',
	'navigated',
	'selfListed',
	'connectingShown',
	'audible',
	'revealed',
	'chimePlayed',
	'selfConfirmed',
	'ringSent',
	'ringbackStarted',
	'firstOwnFrame',
	'firstRemoteFrame',
	'prewarm',
	'nativeHostPort',
	'nativeHostReady',
]);

const HANDSHAKE_STEP_KEYS: ReadonlyArray<VoiceCallHandshakeStepKey> = Object.freeze([
	'signallingOpen',
	'ready',
	'mediaConnected',
	'daveKeyed',
	'firstAudioSent',
	'firstAudioPlayed',
	'sinkWantsSent',
	'firstVideoKeyframe',
]);

function stepsMs<Key extends string>(
	keys: ReadonlyArray<Key>,
	recorded: ReadonlyArray<VoiceConnectTimelineStep>,
): Record<Key, number | null> {
	const steps = new Map(recorded.map((step) => [step.step, step.atMs]));
	return Object.fromEntries(keys.map((key) => [key, steps.get(key) ?? null])) as Record<Key, number | null>;
}

function reconnectDiagnostics(reconnect: VoiceConnectTimelineReconnect | undefined): VoiceCallReconnectTimeline | null {
	if (reconnect === undefined) return null;
	return {
		index: reconnect.index,
		atMs: reconnect.atMs,
		...stepsMs(HANDSHAKE_STEP_KEYS, reconnect.steps),
		dialFamily: dialFamily(reconnect.dialFamily),
	};
}

function nativeHost(origin: string | null): VoiceCallDiagnostics['timelineMs']['nativeHost'] {
	return origin === 'warm' || origin === 'cold' || origin === 'reused' ? origin : null;
}

function dialFamily(family: string | null): VoiceCallDiagnostics['timelineMs']['dialFamily'] {
	return family === 'ipv4' || family === 'ipv6' ? family : null;
}

function timelineDiagnostics(timeline: VoiceConnectTimelineSnapshot | null): VoiceCallDiagnostics['timelineMs'] {
	if (timeline === null) return emptyTimeline();
	return {
		click: 0,
		...stepsMs(TIMELINE_STEP_KEYS, timeline.steps),
		nativeHost: nativeHost(timeline.nativeHost),
		dialFamily: dialFamily(timeline.dialFamily),
		reconnects: Math.max(0, timeline.handshakes - 1),
		reconnect: reconnectDiagnostics(timeline.reconnects.at(-1)),
	};
}

function finiteOrNull(value: number | null | undefined, digits = 0): number | null {
	if (value == null || !Number.isFinite(value)) {
		return null;
	}
	const scale = 10 ** digits;
	return Math.round(value * scale) / scale;
}

function kbpsFromBps(bitsPerSecond: number | undefined): number | null {
	return bitsPerSecond !== undefined && Number.isFinite(bitsPerSecond) && bitsPerSecond > 0
		? Math.round(bitsPerSecond / 1000)
		: null;
}

function meanJitterMs(streams: FluxerVoiceStatsBlock['inboundStreams'], sources: ReadonlySet<string>): number | null {
	let sum = 0;
	let count = 0;
	for (const stream of streams) {
		if (sources.has(stream.source) && Number.isFinite(stream.jitterMs)) {
			sum += stream.jitterMs;
			count += 1;
		}
	}
	return count === 0 ? null : finiteOrNull(sum / count, 1);
}

const AUDIO_SOURCES: ReadonlySet<string> = new Set(['microphone']);
const VIDEO_SOURCES: ReadonlySet<string> = new Set(['camera', 'screen']);

function voiceTransportSummary(transport: VoiceEngineV2TransportInfo | null): string | null {
	if (transport === null) {
		return null;
	}
	const parts = [
		transport.localNetworkType,
		transport.localCandidateType,
		transport.localProtocol,
		transport.remoteCandidateType,
		transport.remoteProtocol,
		transport.candidatePairState,
		transport.iceState,
		transport.dtlsState,
	].filter((part): part is string => typeof part === 'string' && part.length > 0);
	return parts.length > 0 ? parts.join(' / ') : null;
}

function endpointHost(endpoint: string | null): string | null {
	if (endpoint === null || endpoint.length === 0) {
		return null;
	}
	try {
		const url = new URL(endpoint);
		return url.port ? `${url.hostname}:${url.port}` : url.hostname;
	} catch {
		return endpoint;
	}
}

function callState(connection: VoiceCallDiagnosticsInput['connection']): VoiceCallState | null {
	if (connection.failed) return 'failed';
	if (connection.reconnecting) return 'reconnecting';
	if (connection.connected) return 'connected';
	if (connection.connecting) return 'connecting';
	return null;
}

function streamState(stream: VoiceCallPrivacyStreamInput): VoiceCallStreamState {
	if (stream.own && !stream.hasViewers) return 'noViewers';
	if (stream.own && stream.state === 'notWatching') return 'securing';
	return stream.state;
}

function e2eeState(e2ee: VoiceCallDiagnosticsInput['e2ee']): VoiceCallE2eeState {
	if (e2ee.memberUnsupported && (e2ee.privacy !== null || e2ee.transportEncrypted)) return 'unavailable';
	if (e2ee.privacy?.alone === true) return 'alone';
	if (e2ee.privacy !== null) return e2ee.privacy.keyed ? 'keyed' : 'pending';
	return e2ee.transportEncrypted ? 'keyed' : 'off';
}

type VoiceCallMedia = Pick<VoiceCallDiagnostics, 'endpoint' | 'audio' | 'video' | 'echo' | 'bandwidth' | 'transports'>;

function fluxerVoiceMedia(stats: FluxerVoiceStatsBlock | null): VoiceCallMedia {
	const loss = stats?.lossPercent ?? null;
	return {
		endpoint: null,
		audio: {
			packetLossPercent: loss,
			packetLossSource: loss === null ? null : 'incomingAudio',
			incoming: stats === null ? null : loss !== null,
			jitterMs: stats === null ? null : meanJitterMs(stats.inboundStreams, AUDIO_SOURCES),
			sendKbps: null,
			receiveKbps: null,
		},
		video: {
			codec: stats?.codec?.toUpperCase() ?? null,
			packetLossPercent: null,
			jitterMs: stats === null ? null : meanJitterMs(stats.inboundStreams, VIDEO_SOURCES),
			sendKbps: null,
			receiveKbps: null,
		},
		echo: {
			returnLossDb: finiteOrNull(stats?.erlDb, 1),
			cancellationGainDb: finiteOrNull(stats?.erleDb, 1),
			delayMs: finiteOrNull(stats?.echoDelayMs),
		},
		bandwidth: {
			totalKbps: stats?.bitrateKbps ?? null,
			sendKbps: null,
			receiveKbps: null,
			outgoingCapacityKbps: null,
			incomingCapacityKbps: null,
		},
		transports: {publisher: null, subscriber: null},
	};
}

function liveKitMedia(input: VoiceCallDiagnosticsInput): VoiceCallMedia {
	const {stats, publisherTransport, subscriberTransport} = input;
	const audioIncoming = stats.audioRecvBitrate > 0;
	const videoIncoming = stats.videoRecvBitrate > 0;
	const loss = audioIncoming ? finiteOrNull(stats.audioPacketLoss, 1) : null;
	const send = stats.audioSendBitrate + stats.videoSendBitrate;
	const receive = stats.audioRecvBitrate + stats.videoRecvBitrate;
	return {
		endpoint: endpointHost(input.endpoint),
		audio: {
			packetLossPercent: loss,
			packetLossSource: loss === null ? null : 'incomingAudio',
			incoming: audioIncoming,
			jitterMs: audioIncoming ? finiteOrNull(stats.jitter, 1) : null,
			sendKbps: stats.audioSendBitrate,
			receiveKbps: stats.audioRecvBitrate,
		},
		video: {
			codec: null,
			packetLossPercent: videoIncoming ? finiteOrNull(stats.videoPacketLoss, 1) : null,
			jitterMs: null,
			sendKbps: stats.videoSendBitrate,
			receiveKbps: stats.videoRecvBitrate,
		},
		echo: {returnLossDb: null, cancellationGainDb: null, delayMs: null},
		bandwidth: {
			totalKbps: send + receive,
			sendKbps: send,
			receiveKbps: receive,
			outgoingCapacityKbps: kbpsFromBps(
				publisherTransport?.availableOutgoingBitrate ?? subscriberTransport?.availableOutgoingBitrate,
			),
			incomingCapacityKbps: kbpsFromBps(
				subscriberTransport?.availableIncomingBitrate ?? publisherTransport?.availableIncomingBitrate,
			),
		},
		transports: {
			publisher: voiceTransportSummary(publisherTransport),
			subscriber: voiceTransportSummary(subscriberTransport),
		},
	};
}

function regionDiagnostics(region: VoiceCallDiagnosticsInput['region']): VoiceCallDiagnostics['region'] {
	const {activeId, preferredId} = region;
	if (activeId === null) {
		return {active: null, activeName: null, preferred: preferredId, closestAvailable: null};
	}
	return {
		active: activeId,
		activeName: region.regions.find((entry) => entry.id === activeId)?.name ?? null,
		preferred: preferredId,
		closestAvailable: preferredId === null ? null : preferredId !== activeId,
	};
}

function e2eeDiagnostics(
	e2ee: VoiceCallDiagnosticsInput['e2ee'],
	stats: FluxerVoiceStatsBlock | null,
): VoiceCallDiagnostics['e2ee'] {
	const state = e2eeState(e2ee);
	const {privacy} = e2ee;
	return {
		state,
		unavailableReason: state === 'unavailable' ? 'unsupported_participant' : null,
		protocolVersion: stats?.e2ee.protocolVersion ?? null,
		epoch: stats?.e2ee.epoch ?? null,
		savedIdentity: privacy === null ? null : e2ee.savedIdentity,
		savedIdentityUploadFailed: privacy === null ? null : e2ee.identityThisCallOnly,
		peers: privacy === null ? null : privacy.peers.length,
		verifiedPeers: privacy === null ? null : privacy.peers.filter((peer) => peer.verified).length,
		streams:
			privacy === null
				? null
				: privacy.streams.map((stream) => ({
						userId: stream.userId,
						own: stream.own,
						state: streamState(stream),
						previewUpload: stream.previewUpload,
					})),
	};
}

export function buildVoiceCallDiagnostics(input: VoiceCallDiagnosticsInput): VoiceCallDiagnostics {
	const state = callState(input.connection);
	if (state === null) {
		return {...emptyVoiceCallDiagnostics(), muteTrace: input.muteTrace};
	}
	const failureCode = input.connection.failureReason ?? 'transport';
	const media = input.fluxerVoice ? fluxerVoiceMedia(input.connectionStats) : liveKitMedia(input);
	return {
		state,
		failure: state === 'failed' ? {code: failureCode, message: FAILURE_MESSAGES[failureCode]} : null,
		guildId: input.connection.guildId,
		channelId: input.connection.channelId,
		connectionId: input.connection.connectionId,
		device: input.device,
		transport: input.p2p ? 'p2p' : 'sfu',
		durationMs: finiteOrNull(input.stats.duration * 1000),
		participants: finiteOrNull(input.stats.participantCount),
		region: regionDiagnostics(input.region),
		endpoint: media.endpoint,
		ping: {
			currentMs: finiteOrNull(input.currentLatency),
			averageMs: finiteOrNull(input.averageLatency),
			historyMs: input.latencyHistory.slice(-VOICE_CALL_PING_HISTORY_LENGTH).map((point) => Math.round(point.latency)),
		},
		audio: media.audio,
		video: media.video,
		echo: media.echo,
		bandwidth: media.bandwidth,
		transports: media.transports,
		e2ee: e2eeDiagnostics(input.e2ee, input.connectionStats),
		qoe: input.fluxerVoice ? voiceCallQoe(input.connectionStats?.qoe ?? null) : null,
		noiseSuppression: voiceCallNoiseSuppression(input.noiseSuppression),
		muteTrace: input.muteTrace,
		captureProcessing: input.fluxerVoice ? voiceCallCaptureProcessing(input.connectionStats?.captureProcessing) : null,
		timelineMs: timelineDiagnostics(input.timeline),
	};
}
