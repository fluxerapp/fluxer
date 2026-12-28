// SPDX-License-Identifier: AGPL-3.0-or-later

import type {DAVEIdentityPersistence} from '../e2ee/DAVEIdentityStore';
import type {DAVEPersistentPublicKey} from '../e2ee/DAVEWASM';
import type {ErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import type {
	MediaEngineVideoContentHint,
	MediaEngineVideoScalabilityMode,
	MediaEngineVideoSource,
} from '../internal/MediaBridgeProtocolTypes';
import type {MediaEngineQUICTLSAuthentication, VoiceProcessingMode} from '../internal/MediaBridgeTypes';
import type {EngineDisconnectReason, ParticipantKey} from '../protocol/MediaEngineTypes';
import type {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import {
	type ApmConfig,
	type AudioSource,
	type CaptureStats,
	type ClientCoreAssets,
	type CpuPressure,
	type DaveInbound,
	type DaveOutbound,
	Degradation,
	type EncodeLimits,
	type EncoderSettings,
	type GroupFailure,
	type LayerGrant,
	type LayerLimit,
	type LimitsAck,
	type LimitsAckLayer,
	type MediaLimits,
	type MediaProtection,
	type NsMode,
	type ReceiveBudget,
	type ReceiveReport,
	type RemoteVideoGrant,
	type RemoteVideoSinkState,
	type SessionDescription,
	type SessionStats,
	type SinkWant,
	type SourceLimit,
	type SsrcAssignment,
	type VadThresholds,
	type VideoTrack,
} from './core/ClientCoreBinding';
import type {NativeScreenCaptureNotice, NativeScreenCursor} from './NativeScreenShare';
import type {PumpTrackFrames} from './TrackFramePort';
import type {WorkerFault} from './WasmPanicReport';

export const MEDIA_PUMP_REMOTE_AUDIO_STREAMS_MAX = 2_048;
export const MEDIA_PUMP_REMOTE_VIDEO_STREAMS_MAX = 4_096;
export const MEDIA_PUMP_REMOTE_VIDEO_SURFACES_MAX = 4_096;
export const MEDIA_PUMP_REMOTE_VIDEO_SURFACES_PER_TARGET_MAX = 32;
export const MEDIA_PUMP_LOCAL_VIDEO_SPATIAL_LAYERS_MAX = 3;
export const MEDIA_PUMP_REMOTE_VIDEO_FRAMES_IN_FLIGHT_MAX = 2;

export const RemoteVideoSurfaceKind = Object.freeze({
	CANVAS: 'canvas',
	FRAME_PORT: 'framePort',
} as const);

export type RemoteVideoSurfaceKind = (typeof RemoteVideoSurfaceKind)[keyof typeof RemoteVideoSurfaceKind];

export type RemoteVideoSurface =
	| {readonly kind: typeof RemoteVideoSurfaceKind.CANVAS; readonly canvas: OffscreenCanvas}
	| {readonly kind: typeof RemoteVideoSurfaceKind.FRAME_PORT; readonly port: MessagePort};

export const RemoteVideoFrameMessageKind = Object.freeze({
	FRAME: 'frame',
	FRAME_RELEASED: 'frameReleased',
} as const);

export type RemoteVideoFrameMessage =
	| {readonly type: typeof RemoteVideoFrameMessageKind.FRAME; readonly frame: VideoFrame}
	| {readonly type: typeof RemoteVideoFrameMessageKind.FRAME_RELEASED};

export interface PumpHostStats {
	readonly datagramsDroppedFull: number;
	readonly datagramWriteFailures: number;
	readonly datagramBytesSent: number;
	readonly datagramBytesReceived: number;
	readonly remoteAudioFrames: number;
	readonly remoteAudioFramesLost: number;
	readonly microphoneFramesDropped: number;
	readonly microphoneEncodeDrops: number;
	readonly videoEncodeDrops: number;
	readonly videoRateDrops: number;
	readonly remoteAudioPlayoutDrops: number;
	readonly remoteVideoDecodeDrops: number;
	readonly remoteVideoPaintFailures: number;
	readonly remoteVideoFramePortDrops: number;
	readonly remoteVideoRenderDrops: number;
	readonly remoteVideoKeyframeRequests: number;
	readonly referenceFramesDropped: number;
}

export interface PumpPreviewSurfaceStats {
	readonly announced: number;
	readonly acked: number;
	readonly skippedBusy: number;
	readonly ackTimeouts: number;
	readonly exported: number;
	readonly exportFailures: number;
	readonly retired: number;
	readonly refused: number;
}

export interface PumpScreenStats {
	readonly fpsRequested: number;
	readonly fpsEncoding: number;
	readonly fpsAchieved: number;
	readonly encoder: string;
	readonly codec: VoiceVideoCodecInternalName;
	readonly hardware: boolean;
	readonly width: number;
	readonly height: number;
	readonly previewSurfaces?: PumpPreviewSurfaceStats;
	readonly encoderDrops: number;
	readonly framesEncoded?: number;
	readonly totalEncodeTimeMs?: number;
	readonly hardwareGpuScheduling?: 'enabled' | 'disabled' | 'unknown';
	readonly gpuSchedulingClass?: 'idle' | 'below-normal' | 'normal' | 'above-normal' | 'high' | 'realtime';
}

export type PumpStreamSource = AudioSource | VideoTrack;

export interface PumpStreamStats {
	readonly key: ParticipantKey;
	readonly source: PumpStreamSource;
	readonly ssrc: number;
	readonly layer: number | null;
	readonly packetsReceived: number;
	readonly packetsLost: number;
	readonly jitterMs: number;
	readonly framesReceived: number;
	readonly framesConcealed: number;
	readonly framesDropped: number;
	readonly decryptFailures: number;
	readonly avOffsetMs?: number | null;
	readonly transitMs?: number | null;
}

export interface PumpPlayoutCounters {
	readonly emittedSamples: number;
	readonly concealedSamples: number;
	readonly silentConcealedSamples: number;
	readonly concealmentEvents: number;
	readonly insertedSamplesForDeceleration: number;
	readonly removedSamplesForAcceleration: number;
	readonly interruptions: number;
	readonly interruptionMicros: number;
	readonly jitterBufferEmittedSamples: number;
	readonly jitterBufferDelayMicros: number;
	readonly jitterBufferTargetMicros: number;
	readonly jitterBufferMinimumMicros: number;
}

export interface PumpPlayoutStats extends PumpPlayoutCounters {
	readonly key: ParticipantKey;
	readonly source: AudioSource;
	readonly sampleRateHz: number;
	readonly quantumP99Ms?: number | null;
}

export interface PumpOutputStats {
	readonly latencyMs: number;
	readonly underrunMs: number;
}

export interface PumpVideoRenderCounters {
	readonly framesRendered: number;
	readonly freezeCount: number;
	readonly freezeMicros: number;
	readonly pauseCount: number;
	readonly pauseMicros: number;
	readonly interFrameDelayMicros: number;
	readonly squaredInterFrameDelayMicros: number;
	readonly framesDecoded: number;
	readonly decodeMicros: number;
}

export interface PumpVideoRenderStats extends PumpVideoRenderCounters {
	readonly key: ParticipantKey;
	readonly source: VideoTrack;
}

export interface PumpVideoSendCounters {
	readonly framesEncoded: number;
	readonly framesDroppedBySender: number;
	readonly encodeMicros: number;
}

export interface PumpVideoSendStats extends PumpVideoSendCounters {
	readonly source: VideoTrack;
}

export interface PumpStreamDecodeDrops {
	readonly key: ParticipantKey;
	readonly source: PumpStreamSource;
	readonly drops: number;
}

export interface PumpEngineStats {
	readonly session: SessionStats;
	readonly streams: ReadonlyArray<PumpStreamStats>;
	readonly decodeDrops: ReadonlyArray<PumpStreamDecodeDrops>;
	readonly playout?: ReadonlyArray<PumpPlayoutStats>;
	readonly output?: PumpOutputStats | null;
	readonly videoRender?: ReadonlyArray<PumpVideoRenderStats>;
	readonly videoSend?: ReadonlyArray<PumpVideoSendStats>;
	readonly capture: CaptureStats | null;
	readonly host: PumpHostStats;
	readonly noiseDiagnostics?: string | null;
	readonly aecDiagnostics?: string | null;
	readonly audioDiagnostics?: string | null;
	readonly captureProcessing?: PumpCaptureProcessingStats | null;
	readonly screen: PumpScreenStats | null;
}

export interface PumpCaptureProcessingStats {
	readonly inputChannels: string;
	readonly deviceChannels: number;
	readonly mode: string;
	readonly osEffectsRequested: boolean;
	readonly rawProcessingSupported: boolean | null;
	readonly effectsProbe: string;
	readonly osEchoCancellation: boolean;
	readonly osNoiseSuppression: boolean;
	readonly osAutomaticGainControl: boolean;
	readonly osDeepNoiseSuppression: boolean;
	readonly duckingOtherStreams: string;
	readonly duckingSession: string;
	readonly duckingErrorCode: number | null;
}

export interface MediaPumpCapabilities {
	readonly native: boolean;
	readonly direct: boolean;
}

export const WEB_MEDIA_PUMP_CAPABILITIES: MediaPumpCapabilities = Object.freeze({native: false, direct: false});

export const NATIVE_MEDIA_PUMP_CAPABILITIES: MediaPumpCapabilities = Object.freeze({native: true, direct: false});

export function nativeMediaPumpCapabilities(direct: boolean): MediaPumpCapabilities {
	return direct ? Object.freeze({native: true, direct: true}) : NATIVE_MEDIA_PUMP_CAPABILITIES;
}

export interface PumpConnectRequest {
	readonly quicUrl: string;
	readonly connectToken: string;
	readonly localKey: ParticipantKey;
	readonly identityOwnerKey: string;
	readonly identityPersistence: DAVEIdentityPersistence;
	readonly staticClientSessionId: string | null;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication;
	readonly mediaCapabilities: number;
	readonly localSsrcs: ReadonlyArray<SsrcAssignment>;
	readonly localGrants: ReadonlyArray<LayerGrant>;
	readonly assets: ClientCoreAssets;
	readonly identityPrivateKey?: Uint8Array;
	readonly mediaProtection: MediaProtection;
	readonly receiveOnly: boolean;
	readonly publishGeneration: number;
	readonly packetPriority?: boolean;
	readonly selfDeaf?: boolean;
}

export interface PumpEarlyConnectRequest {
	readonly quicUrl: string;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication;
	readonly voiceToken: string;
	readonly binding: string;
	readonly assets: ClientCoreAssets;
	readonly packetPriority?: boolean;
}

export type PumpVideoCodecs = {
	readonly generation: number;
	readonly camera: VoiceVideoCodecInternalName;
	readonly screen: VoiceVideoCodecInternalName;
} & (
	| {readonly backup: null; readonly backupQuality: null}
	| {readonly backup: VoiceVideoCodecInternalName; readonly backupQuality: number}
);

export interface PumpMicGate {
	readonly published: boolean;
	readonly selfMuted: boolean;
	readonly speakingIntent: boolean;
	readonly pushToTalk?: boolean;
}

export interface PumpRemoteAudioMix {
	readonly volume: number;
	readonly muted: boolean;
	readonly pan: number;
}

export const PumpAudioDeviceDirection = Object.freeze({
	INPUT: 'input',
	OUTPUT: 'output',
} as const);

export type PumpAudioDeviceDirection = (typeof PumpAudioDeviceDirection)[keyof typeof PumpAudioDeviceDirection];

export const PumpStreamsOutputMode = Object.freeze({
	SAME_AS_VOICE: 'sameAsVoice',
	SYSTEM_DEFAULT: 'systemDefault',
	DEVICE: 'device',
} as const);

export type PumpStreamsOutputMode = (typeof PumpStreamsOutputMode)[keyof typeof PumpStreamsOutputMode];

export const PumpInputChannels = Object.freeze({
	FIRST: 'first',
	SECOND: 'second',
	FIRST_TWO: 'firstTwo',
} as const);

export type PumpInputChannels = (typeof PumpInputChannels)[keyof typeof PumpInputChannels];

export function isPumpInputChannels(value: unknown): value is PumpInputChannels {
	return (
		value === PumpInputChannels.FIRST || value === PumpInputChannels.SECOND || value === PumpInputChannels.FIRST_TWO
	);
}

export interface PumpReferenceClock {
	readonly outputLatencySeconds: number;
	readonly clockOffsetSeconds: number;
}

export interface PumpVideoEncoding {
	readonly maxBitrateBps: number | null;
	readonly maxFramerate: number | null;
	readonly scaleResolutionDownBy: number | null;
	readonly scalabilityMode: MediaEngineVideoScalabilityMode | null;
	readonly contentHint: MediaEngineVideoContentHint | null;
}

export const DEFAULT_VIDEO_ENCODING: PumpVideoEncoding = Object.freeze({
	maxBitrateBps: null,
	maxFramerate: null,
	scaleResolutionDownBy: null,
	scalabilityMode: null,
	contentHint: null,
});

export const PumpDegradation = Degradation;

export type PumpDegradation = Degradation;
export type PumpLayerLimit = LayerLimit;
export type PumpSourceLimit = SourceLimit;
export type PumpMediaLimits = MediaLimits;
export type PumpEncodeLimits = EncodeLimits;
export type PumpEncoderSettings = EncoderSettings;
export type PumpLimitsAckLayer = LimitsAckLayer;
export type PumpLimitsAck = LimitsAck;
export type PumpRemoteVideoGrant = RemoteVideoGrant;
export type PumpReceiveReport = ReceiveReport;
export type PumpReceiveBudget = ReceiveBudget;
export type PumpCpuPressure = CpuPressure;

export interface PumpRemoteVideoSink {
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly ssrc: number;
	readonly state: RemoteVideoSinkState;
	readonly rid: string | null;
}

export interface PumpLocalLayerGrant {
	readonly layer: number;
	readonly maxBitrateBps: number;
	readonly maxFramerate: number;
	readonly maxPixels: number | null;
	readonly maxLongEdge: number | null;
	readonly active: boolean;
}

export interface PumpMoveRequest {
	readonly moveId: string;
	readonly deadlineMs: number;
	readonly quicUrl: string;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication;
	readonly voiceToken: string;
	readonly binding: string;
	readonly nativeDesktop: boolean;
}

export interface PumpStandbyRequest {
	readonly quicUrl: string | null;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication | null;
	readonly voiceToken: string;
	readonly binding: string;
}

export interface PumpReadyMove {
	readonly bound: boolean;
	readonly leafIndex: number;
	readonly epoch: bigint;
	readonly transitionId: number;
}

export interface PumpMoveTrackSwitch {
	readonly ssrc: number;
	readonly firstSeq: number;
	readonly keyframe: boolean;
}

export const MediaPumpCommandKind = Object.freeze({
	PREWARM: 'prewarm',
	CONNECT: 'connect',
	EARLY_CONNECT: 'earlyConnect',
	SET_SESSION_DESCRIPTION: 'setSessionDescription',
	SET_VIDEO_CODECS: 'setVideoCodecs',
	SET_SINK_WANTS: 'setSinkWants',
	REPLACE_MEDIA_LIMITS: 'replaceMediaLimits',
	SET_REMOTE_VIDEO_GRANT: 'setRemoteVideoGrant',
	SET_VIDEO_PAUSED: 'setVideoPaused',
	REQUEST_RECEIVE_REPORTS: 'requestReceiveReports',
	SET_QOS_VERSION: 'setQosVersion',
	SET_CPU_PRESSURE: 'setCpuPressure',
	SET_DOWNLINK_ESTIMATE: 'setDownlinkEstimate',
	APPLY_MEDIA_SINK_STATE: 'applyMediaSinkState',
	RECOGNIZE_PARTICIPANTS: 'recognizeParticipants',
	FORGET_PARTICIPANT: 'forgetParticipant',
	SET_PARTICIPANT_SSRCS: 'setParticipantSsrcs',
	ATTACH_PLAYOUT_PORT: 'attachPlayoutPort',
	DETACH_PLAYOUT_PORT: 'detachPlayoutPort',
	ATTACH_REMOTE_AUDIO_PLAYOUT: 'attachRemoteAudioPlayout',
	DETACH_REMOTE_AUDIO_PLAYOUT: 'detachRemoteAudioPlayout',
	ATTACH_REMOTE_VIDEO_SURFACE: 'attachRemoteVideoSurface',
	DETACH_REMOTE_VIDEO_SURFACE: 'detachRemoteVideoSurface',
	DISPLAY_FRAME: 'displayFrame',
	DISPLAY_HIDDEN: 'displayHidden',
	PUBLISH_MICROPHONE: 'publishMicrophone',
	UNPUBLISH_MICROPHONE: 'unpublishMicrophone',
	SET_MIC_GATE: 'setMicGate',
	SET_AUDIO_DTX: 'setAudioDtx',
	SET_NOISE_SUPPRESSION: 'setNoiseSuppression',
	SET_APM_CONFIG: 'setApmConfig',
	SET_VAD_THRESHOLDS: 'setVadThresholds',
	SET_INPUT_GAIN: 'setInputGain',
	SET_CAPTURE_OS_EFFECTS: 'setCaptureOsEffects',
	SET_MICROPHONE_PROCESSING_MODE: 'setMicrophoneProcessingMode',
	ATTACH_REFERENCE_PORT: 'attachReferencePort',
	SET_REFERENCE_CLOCK: 'setReferenceClock',
	SET_MICROPHONE_CLOCK: 'setMicrophoneClock',
	DETACH_REFERENCE_PORT: 'detachReferencePort',
	PUBLISH_VIDEO: 'publishVideo',
	UNPUBLISH_VIDEO: 'unpublishVideo',
	RECONFIGURE_VIDEO: 'reconfigureVideo',
	PUBLISH_SCREEN_AUDIO: 'publishScreenAudio',
	UNPUBLISH_SCREEN_AUDIO: 'unpublishScreenAudio',
	PUSH_SCREEN_AUDIO_PCM: 'pushScreenAudioPcm',
	SET_SCREEN_AUDIO_MUTED: 'setScreenAudioMuted',
	SET_SELF_DEAF: 'setSelfDeaf',
	SET_MEMBERS_EXPECTED: 'setMembersExpected',
	DAVE_CONTROL: 'daveControl',
	DESTROY: 'destroy',
	START_SCREEN_NATIVE: 'startScreenNative',
	STOP_SCREEN_NATIVE: 'stopScreenNative',
	SNAPSHOT_SCREEN_FRAME: 'snapshotScreenFrame',
	SET_SCREEN_PREVIEW_SURFACES: 'setScreenPreviewSurfaces',
	ACK_SCREEN_PREVIEW_SURFACE: 'ackScreenPreviewSurface',
	SET_REMOTE_AUDIO_MIX: 'setRemoteAudioMix',
	SET_AUDIO_DEVICE: 'setAudioDevice',
	SET_STREAMS_OUTPUT: 'setStreamsOutput',
	BEGIN_MOVE: 'beginMove',
	BIND_MOVE: 'bindMove',
	SWITCH_MOVE_SIGNALLING: 'switchMoveSignalling',
	SWITCH_MOVE_TRACKS: 'switchMoveTracks',
	CANCEL_MOVE: 'cancelMove',
	SET_STANDBY: 'setStandby',
	SET_RECEIVE_ONLY: 'setReceiveOnly',
	START_MIC_TEST: 'startMicTest',
	SET_MIC_TEST_MONITOR: 'setMicTestMonitor',
	STOP_MIC_TEST: 'stopMicTest',
	DIRECT_PREPARE: 'directPrepare',
	DIRECT_REMOTE_OFFER: 'directRemoteOffer',
	DIRECT_REMOTE_CANDIDATE: 'directRemoteCandidate',
	DIRECT_ICE_SERVERS: 'directIceServers',
	DIRECT_GRANT: 'directGrant',
	DIRECT_SWITCH: 'directSwitch',
	DIRECT_END: 'directEnd',
	DIRECT_CONSENT: 'directConsent',
	DIRECT_CLOSE: 'directClose',
	DIRECT_WANTS: 'directWants',
} as const);

export const DIRECT_PAYLOAD_COMMAND_KINDS = Object.freeze([
	MediaPumpCommandKind.DIRECT_PREPARE,
	MediaPumpCommandKind.DIRECT_REMOTE_OFFER,
	MediaPumpCommandKind.DIRECT_REMOTE_CANDIDATE,
	MediaPumpCommandKind.DIRECT_ICE_SERVERS,
	MediaPumpCommandKind.DIRECT_GRANT,
	MediaPumpCommandKind.DIRECT_SWITCH,
	MediaPumpCommandKind.DIRECT_END,
	MediaPumpCommandKind.DIRECT_WANTS,
] as const);

export type DirectPayloadCommandKind = (typeof DIRECT_PAYLOAD_COMMAND_KINDS)[number];

export type MediaPumpCommandKind = (typeof MediaPumpCommandKind)[keyof typeof MediaPumpCommandKind];

export const MediaPumpEventKind = Object.freeze({
	PREWARMED: 'prewarmed',
	DESTROYED: 'destroyed',
	SESSION_OPENED: 'sessionOpened',
	MEDIA_MILESTONE: 'mediaMilestone',
	CONNECTED: 'connected',
	CONNECT_FAILED: 'connectFailed',
	MEDIA_WARNING: 'mediaWarning',
	MEDIA_WARNING_CLEARED: 'mediaWarningCleared',
	DISCONNECTED: 'disconnected',
	LOCAL_VIDEO_READABLE_ENDED: 'localVideoReadableEnded',
	LOCAL_VIDEO_ENCODE_FAILED: 'localVideoEncodeFailed',
	LOCAL_SCREEN_AUDIO_READABLE_ENDED: 'localScreenAudioReadableEnded',
	LOCAL_VIDEO_RATE_LOWERED: 'localVideoRateLowered',
	LOCAL_VIDEO_RATE_RESET: 'localVideoRateReset',
	LOCAL_VIDEO_PREVIEW_READY: 'localVideoPreviewReady',
	LOCAL_CAMERA_BACKUP: 'localCameraBackup',
	MEDIA_LIMITS_ACK: 'mediaLimitsAck',
	REMOTE_VIDEO_REFUSED: 'remoteVideoRefused',
	REMOTE_VIDEO_RESTORED: 'remoteVideoRestored',
	RECEIVE_REPORTS: 'receiveReports',
	RECEIVE_BUDGET: 'receiveBudget',
	REMOTE_VIDEO_SINKS: 'remoteVideoSinks',
	MIC_VAD_OPEN: 'micVadOpen',
	REMOTE_SPEAKING: 'remoteSpeaking',
	MIC_TEST_LEVEL: 'micTestLevel',
	MIC_TEST_ENDED: 'micTestEnded',
	NOISE_STAGE_FAILED: 'noiseStageFailed',
	NOISE_SUPPRESSION_FALLBACK: 'noiseSuppressionFallback',
	DEEP_FILTER_PENDING: 'deepFilterPending',
	ENHANCED_NOISE_AVAILABILITY: 'enhancedNoiseAvailability',
	STATS: 'stats',
	DAVE_OUTBOUND: 'daveOutbound',
	DAVE_CONTROL_RESULT: 'daveControlResult',
	DAVE_EPOCH_AUTHENTICATOR: 'daveEpochAuthenticator',
	DAVE_STREAM_PREVIEW_SECRET: 'daveStreamPreviewSecret',
	DAVE_PEER_IDENTITY: 'davePeerIdentity',
	DAVE_LOCAL_IDENTITY: 'daveLocalIdentity',
	DAVE_GROUP_KEYED: 'daveGroupKeyed',
	DAVE_GROUP_FAILED: 'daveGroupFailed',
	PARTICIPANT_STATE_RESULT: 'participantStateResult',
	VIDEO_DECODE_FAILED: 'videoDecodeFailed',
	VIDEO_DECODE_RECOVERED: 'videoDecodeRecovered',
	LOCAL_MICROPHONE_ENDED: 'localMicrophoneEnded',
	ENGINE_STOPPED: 'engineStopped',
	CORE_PANICKED: 'corePanicked',
	WORKER_FAULT: 'workerFault',
	REMOTE_VIDEO_WORKER_FAILED: 'remoteVideoWorkerFailed',
	SCREEN_PREVIEW_FRAME: 'screenPreviewFrame',
	SCREEN_PREVIEW_SURFACE_FRAME: 'screenPreviewSurfaceFrame',
	SCREEN_NATIVE_STARTED: 'screenNativeStarted',
	SCREEN_CAPTURE_NOTICE: 'screenCaptureNotice',
	REMOTE_VIDEO_SURFACE_PAINTED: 'remoteVideoSurfacePainted',
	REMOTE_VIDEO_FROZEN: 'remoteVideoFrozen',
	DISPLAY_FRAMES_WANTED: 'displayFramesWanted',
	MOVE_STATUS: 'moveStatus',
	MOVE_REQUEST_TRACKS: 'moveRequestTracks',
	MOVE_SOURCE_SWITCHED: 'moveSourceSwitched',
	MOVE_UPLINK_SWITCHED: 'moveUplinkSwitched',
	MOVE_PAYLOAD_MISMATCH: 'movePayloadMismatch',
	MOVE_COMPLETED: 'moveCompleted',
	MOVE_ABORTED: 'moveAborted',
	MOVE_DETACHED: 'moveDetached',
	MOVE_REATTACHED: 'moveReattached',
	MOVE_REFUSED: 'moveRefused',
	DIRECT_LOCAL_OFFER: 'directLocalOffer',
	DIRECT_LOCAL_CANDIDATE: 'directLocalCandidate',
	DIRECT_STATUS: 'directStatus',
	DIRECT_SUPPORTED: 'directSupported',
	UNSUPPORTED: 'unsupported',
} as const);

export type MediaPumpEventKind = (typeof MediaPumpEventKind)[keyof typeof MediaPumpEventKind];

export const MediaMilestone = Object.freeze({
	DIALLED: 'dialled',
	MIC_LIVE: 'micLive',
	FIRST_AUDIO_SENT: 'firstAudioSent',
	FIRST_AUDIO_PLAYED: 'firstAudioPlayed',
	FIRST_AUDIO_DECODED: 'firstAudioDecoded',
	EARLY_DIALLED: 'earlyDialled',
	EARLY_ADOPTED: 'earlyAdopted',
	EARLY_REFUSED: 'earlyRefused',
	FIRST_VIDEO_KEYFRAME: 'firstVideoKeyframe',
} as const);

export type MediaMilestone = (typeof MediaMilestone)[keyof typeof MediaMilestone];

export type MediaAddressFamily = 'ipv4' | 'ipv6';

export const NoiseStageFailure = Object.freeze({
	LOAD: 'load',
	RUNTIME: 'runtime',
} as const);

export type NoiseStageFailure = (typeof NoiseStageFailure)[keyof typeof NoiseStageFailure];

export const MediaPumpWarningOperation = Object.freeze({
	AUDIO_DECODER_CLOSE: 'audioDecoderClose',
	CORE_INPUT: 'coreInput',
	KEYFRAME_STREAM: 'keyframeStream',
	MICROPHONE_AUDIO_ENCODER: 'microphoneAudioEncoder',
	MICROPHONE_CAPTURE: 'microphoneCapture',
	MICROPHONE_PERMISSION: 'microphonePermission',
	MICROPHONE_PROCESSING: 'microphoneProcessing',
	MICROPHONE_ENCODER_CLOSE: 'microphoneEncoderClose',
	RECEIVE_ONLY: 'receiveOnly',
	REFERENCE_CAPTURE: 'referenceCapture',
	REMOTE_AUDIO_PLAYOUT: 'remoteAudioPlayout',
	REMOTE_AUDIO_PLAYOUT_CLOSE: 'remoteAudioPlayoutClose',
	REMOTE_VIDEO_SURFACE_ATTACH: 'remoteVideoSurfaceAttach',
	SCREEN_AUDIO_ENCODER: 'screenAudioEncoder',
	SCREEN_AUDIO_ENCODER_CLOSE: 'screenAudioEncoderClose',
	SCREEN_AUDIO_READER_CANCEL: 'screenAudioReaderCancel',
	VIDEO_DECODER_CLOSE: 'videoDecoderClose',
	VIDEO_ENCODER: 'videoEncoder',
	VIDEO_ENCODER_CLOSE: 'videoEncoderClose',
	VIDEO_READER_CANCEL: 'videoReaderCancel',
	WEB_TRANSPORT_CLOSE: 'webTransportClose',
	WEB_TRANSPORT_CONTROL_WRITE: 'webTransportControlWrite',
	WEB_TRANSPORT_DATAGRAM_WRITE: 'webTransportDatagramWrite',
	WEB_TRANSPORT_READER_CANCEL: 'webTransportReaderCancel',
	WEB_TRANSPORT_WRITER_CLOSE: 'webTransportWriterClose',
} as const);

export type MediaPumpWarningOperation = (typeof MediaPumpWarningOperation)[keyof typeof MediaPumpWarningOperation];

export type PumpCommand =
	| {
			readonly kind: typeof MediaPumpCommandKind.PREWARM;
			readonly assets: ClientCoreAssets;
			readonly deepFilter: boolean;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.CONNECT; readonly request: PumpConnectRequest}
	| {readonly kind: typeof MediaPumpCommandKind.EARLY_CONNECT; readonly request: PumpEarlyConnectRequest}
	| {readonly kind: typeof MediaPumpCommandKind.SET_SESSION_DESCRIPTION; readonly description: SessionDescription}
	| {readonly kind: typeof MediaPumpCommandKind.SET_VIDEO_CODECS; readonly codecs: PumpVideoCodecs}
	| {readonly kind: typeof MediaPumpCommandKind.SET_SINK_WANTS; readonly wants: ReadonlyArray<SinkWant>}
	| {readonly kind: typeof MediaPumpCommandKind.REPLACE_MEDIA_LIMITS; readonly limits: PumpMediaLimits}
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_REMOTE_VIDEO_GRANT;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly grant: PumpRemoteVideoGrant | null;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.SET_VIDEO_PAUSED; readonly ssrc: number; readonly paused: boolean}
	| {
			readonly kind: typeof MediaPumpCommandKind.REQUEST_RECEIVE_REPORTS;
			readonly ssrcs: ReadonlyArray<number>;
			readonly intervalMs: number;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.SET_QOS_VERSION; readonly version: number}
	| {readonly kind: typeof MediaPumpCommandKind.SET_CPU_PRESSURE; readonly pressure: PumpCpuPressure}
	| {readonly kind: typeof MediaPumpCommandKind.SET_DOWNLINK_ESTIMATE; readonly bps: number | null}
	| {readonly kind: typeof MediaPumpCommandKind.APPLY_MEDIA_SINK_STATE; readonly payload: string}
	| {
			readonly kind: typeof MediaPumpCommandKind.RECOGNIZE_PARTICIPANTS;
			readonly requestId: number;
			readonly keys: ReadonlyArray<ParticipantKey>;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.FORGET_PARTICIPANT;
			readonly requestId: number;
			readonly key: ParticipantKey;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_PARTICIPANT_SSRCS;
			readonly requestId: number;
			readonly key: ParticipantKey;
			readonly ssrcs: ReadonlyArray<SsrcAssignment>;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.ATTACH_PLAYOUT_PORT;
			readonly port: MessagePort;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.DETACH_PLAYOUT_PORT}
	| {
			readonly kind: typeof MediaPumpCommandKind.ATTACH_REMOTE_AUDIO_PLAYOUT;
			readonly key: ParticipantKey;
			readonly source: AudioSource;
			readonly stream: number;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.DETACH_REMOTE_AUDIO_PLAYOUT;
			readonly key: ParticipantKey;
			readonly source: AudioSource;
	  }
	| ({
			readonly kind: typeof MediaPumpCommandKind.SET_REMOTE_AUDIO_MIX;
			readonly key: ParticipantKey;
			readonly source: AudioSource;
	  } & PumpRemoteAudioMix)
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_AUDIO_DEVICE;
			readonly direction: PumpAudioDeviceDirection;
			readonly deviceId: string | null;
			readonly label: string | null;
			readonly inputChannels: PumpInputChannels | null;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_STREAMS_OUTPUT;
			readonly mode: PumpStreamsOutputMode;
			readonly deviceId: string | null;
			readonly label: string | null;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.ATTACH_REMOTE_VIDEO_SURFACE;
			readonly surfaceId: number;
			readonly key: ParticipantKey;
			readonly source: MediaEngineVideoSource;
			readonly surface: RemoteVideoSurface;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.DETACH_REMOTE_VIDEO_SURFACE; readonly surfaceId: number}
	| {readonly kind: typeof MediaPumpCommandKind.DISPLAY_FRAME; readonly atEpochUs: number}
	| {readonly kind: typeof MediaPumpCommandKind.DISPLAY_HIDDEN; readonly hidden: boolean}
	| {
			readonly kind: typeof MediaPumpCommandKind.PUBLISH_MICROPHONE;
			readonly generation: number;
			readonly port: MessagePort;
			readonly bitrateBps: number;
			readonly channels: number;
			readonly processingMode: VoiceProcessingMode;
			readonly apm: ApmConfig;
			readonly noiseMode: NsMode;
			readonly vad: VadThresholds;
			readonly clockOffsetSeconds: number;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.UNPUBLISH_MICROPHONE}
	| {
			readonly kind: typeof MediaPumpCommandKind.START_MIC_TEST;
			readonly generation: number;
			readonly capture: MessagePort | null;
			readonly playout: MessagePort | null;
			readonly assets: ClientCoreAssets | null;
			readonly channels: number;
			readonly apm: ApmConfig;
			readonly noiseMode: NsMode;
			readonly vad: VadThresholds;
			readonly monitor: boolean;
			readonly monitorGain: number;
			readonly monitorDelayMs: number;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_MIC_TEST_MONITOR;
			readonly monitor: boolean;
			readonly monitorGain: number;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.STOP_MIC_TEST; readonly generation: number}
	| {readonly kind: typeof MediaPumpCommandKind.SET_MIC_GATE; readonly gate: PumpMicGate}
	| {readonly kind: typeof MediaPumpCommandKind.SET_AUDIO_DTX; readonly enabled: boolean}
	| {readonly kind: DirectPayloadCommandKind; readonly payload: string}
	| {readonly kind: typeof MediaPumpCommandKind.DIRECT_CONSENT; readonly consent: boolean; readonly relayOnly: boolean}
	| {readonly kind: typeof MediaPumpCommandKind.DIRECT_CLOSE; readonly directId: string; readonly generation: number}
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_NOISE_SUPPRESSION;
			readonly mode: NsMode;
			readonly generation: number;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.SET_APM_CONFIG; readonly apm: ApmConfig}
	| {readonly kind: typeof MediaPumpCommandKind.SET_VAD_THRESHOLDS; readonly vad: VadThresholds}
	| {readonly kind: typeof MediaPumpCommandKind.SET_INPUT_GAIN; readonly gain: number}
	| {readonly kind: typeof MediaPumpCommandKind.SET_CAPTURE_OS_EFFECTS; readonly enabled: boolean}
	| {readonly kind: typeof MediaPumpCommandKind.SET_MICROPHONE_PROCESSING_MODE; readonly mode: VoiceProcessingMode}
	| {
			readonly kind: typeof MediaPumpCommandKind.ATTACH_REFERENCE_PORT;
			readonly port: MessagePort;
			readonly clock: PumpReferenceClock;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.SET_REFERENCE_CLOCK; readonly clock: PumpReferenceClock}
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_MICROPHONE_CLOCK;
			readonly generation: number;
			readonly clockOffsetSeconds: number;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.DETACH_REFERENCE_PORT}
	| {
			readonly kind: typeof MediaPumpCommandKind.PUBLISH_VIDEO;
			readonly generation: number;
			readonly source: MediaEngineVideoSource;
			readonly frames: PumpTrackFrames<VideoFrame>;
			readonly captureWidth: number;
			readonly captureHeight: number;
			readonly framerate: number;
			readonly encoding: PumpVideoEncoding;
			readonly preview: WritableStream<VideoFrame> | null;
			readonly previewInWorker: boolean;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.UNPUBLISH_VIDEO; readonly source: MediaEngineVideoSource}
	| {
			readonly kind: typeof MediaPumpCommandKind.RECONFIGURE_VIDEO;
			readonly source: MediaEngineVideoSource;
			readonly generation: number;
			readonly encoding: PumpVideoEncoding;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.PUBLISH_SCREEN_AUDIO;
			readonly generation: number;
			readonly frames: PumpTrackFrames<AudioData>;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.UNPUBLISH_SCREEN_AUDIO}
	| {
			readonly kind: typeof MediaPumpCommandKind.PUSH_SCREEN_AUDIO_PCM;
			readonly generation: number;
			readonly samples: Float32Array;
			readonly sampleRate: number;
			readonly channels: number;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.SET_SCREEN_AUDIO_MUTED; readonly muted: boolean}
	| {readonly kind: typeof MediaPumpCommandKind.SET_SELF_DEAF; readonly deaf: boolean}
	| {readonly kind: typeof MediaPumpCommandKind.SET_MEMBERS_EXPECTED; readonly expected: boolean}
	| {
			readonly kind: typeof MediaPumpCommandKind.DAVE_CONTROL;
			readonly requestId: number;
			readonly message: DaveInbound;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.DESTROY}
	| {
			readonly kind: typeof MediaPumpCommandKind.START_SCREEN_NATIVE;
			readonly generation: number;
			readonly sourceId: string;
			readonly fps: number;
			readonly maxBitrate: number;
			readonly maxWidth: number;
			readonly maxHeight: number;
			readonly codecs: ReadonlyArray<VoiceVideoCodecInternalName>;
			readonly cursor: NativeScreenCursor;
			readonly encoderMode: 'auto' | 'hardware' | 'software';
	  }
	| {readonly kind: typeof MediaPumpCommandKind.STOP_SCREEN_NATIVE}
	| {
			readonly kind: typeof MediaPumpCommandKind.SNAPSHOT_SCREEN_FRAME;
			readonly requestId: number;
			readonly maxEdge: number;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.SET_SCREEN_PREVIEW_SURFACES; readonly enabled: boolean}
	| {readonly kind: typeof MediaPumpCommandKind.ACK_SCREEN_PREVIEW_SURFACE; readonly seq: number}
	| {readonly kind: typeof MediaPumpCommandKind.BEGIN_MOVE; readonly request: PumpMoveRequest}
	| ({readonly kind: typeof MediaPumpCommandKind.BIND_MOVE; readonly moveId: string} & PumpReadyMove)
	| {
			readonly kind: typeof MediaPumpCommandKind.SWITCH_MOVE_SIGNALLING;
			readonly moveId: string;
			readonly lastSeq: number;
	  }
	| {
			readonly kind: typeof MediaPumpCommandKind.SWITCH_MOVE_TRACKS;
			readonly moveId: string;
			readonly tracks: ReadonlyArray<PumpMoveTrackSwitch>;
	  }
	| {readonly kind: typeof MediaPumpCommandKind.CANCEL_MOVE; readonly moveId: string}
	| {readonly kind: typeof MediaPumpCommandKind.SET_STANDBY; readonly standby: PumpStandbyRequest | null}
	| {
			readonly kind: typeof MediaPumpCommandKind.SET_RECEIVE_ONLY;
			readonly receiveOnly: boolean;
			readonly generation: number;
	  };

export interface MediaPumpCommandTarget {
	postMessage(command: PumpCommand, transfer: Array<Transferable>): void;
}

export interface MediaPumpChannelMessage {
	readonly data: PumpEvent;
}

export interface MediaPumpChannelError {
	readonly error?: unknown;
	readonly message?: string;
	readonly filename?: string;
	readonly lineno?: number;
	readonly colno?: number;
}

export interface MediaPumpChannel extends MediaPumpCommandTarget {
	addEventListener(type: 'message', listener: (event: MediaPumpChannelMessage) => void): void;
	addEventListener(type: 'error', listener: (event: MediaPumpChannelError) => void): void;
	removeEventListener(type: 'message', listener: (event: MediaPumpChannelMessage) => void): void;
	removeEventListener(type: 'error', listener: (event: MediaPumpChannelError) => void): void;
	terminate(): void;
}

export type PumpEvent =
	| {readonly kind: typeof MediaPumpEventKind.PREWARMED; readonly ok: boolean}
	| {readonly kind: typeof MediaPumpEventKind.DESTROYED}
	| {readonly kind: typeof MediaPumpEventKind.SESSION_OPENED}
	| {
			readonly kind: typeof MediaPumpEventKind.MEDIA_MILESTONE;
			readonly milestone: MediaMilestone;
			readonly family: MediaAddressFamily | null;
	  }
	| {readonly kind: typeof MediaPumpEventKind.CONNECTED}
	| {
			readonly kind: typeof MediaPumpEventKind.CONNECT_FAILED;
			readonly errorType: ErrorDiagnosticType | null;
			readonly reason: EngineDisconnectReason;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.MEDIA_WARNING;
			readonly operation: MediaPumpWarningOperation;
			readonly errorType: ErrorDiagnosticType;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.MEDIA_WARNING_CLEARED;
			readonly operation: MediaPumpWarningOperation;
	  }
	| {readonly kind: typeof MediaPumpEventKind.DISCONNECTED; readonly reason: EngineDisconnectReason}
	| {
			readonly kind: typeof MediaPumpEventKind.LOCAL_VIDEO_READABLE_ENDED;
			readonly source: MediaEngineVideoSource;
			readonly generation: number;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.LOCAL_VIDEO_ENCODE_FAILED;
			readonly source: MediaEngineVideoSource;
			readonly generation: number;
			readonly detail: string;
			readonly codecs: ReadonlyArray<VoiceVideoCodecInternalName>;
	  }
	| {readonly kind: typeof MediaPumpEventKind.LOCAL_SCREEN_AUDIO_READABLE_ENDED; readonly generation: number}
	| ({readonly kind: typeof MediaPumpEventKind.MEDIA_LIMITS_ACK} & PumpLimitsAck)
	| {
			readonly kind: typeof MediaPumpEventKind.REMOTE_VIDEO_REFUSED;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly maxPixelCount: number;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.REMOTE_VIDEO_RESTORED;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.RECEIVE_REPORTS;
			readonly reports: ReadonlyArray<PumpReceiveReport>;
	  }
	| {readonly kind: typeof MediaPumpEventKind.RECEIVE_BUDGET; readonly budget: PumpReceiveBudget}
	| {
			readonly kind: typeof MediaPumpEventKind.REMOTE_VIDEO_SINKS;
			readonly revision: number;
			readonly sinks: ReadonlyArray<PumpRemoteVideoSink>;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.LOCAL_VIDEO_RATE_LOWERED;
			readonly source: MediaEngineVideoSource;
			readonly generation: number;
			readonly framerate: number;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.LOCAL_VIDEO_RATE_RESET;
			readonly source: MediaEngineVideoSource;
			readonly generation: number;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.LOCAL_VIDEO_PREVIEW_READY;
			readonly source: MediaEngineVideoSource;
			readonly generation: number;
			readonly track: MediaStreamTrack | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.LOCAL_CAMERA_BACKUP;
			readonly codecGeneration: number;
			readonly active: boolean;
	  }
	| {readonly kind: typeof MediaPumpEventKind.MIC_VAD_OPEN; readonly open: boolean}
	| {
			readonly kind: typeof MediaPumpEventKind.REMOTE_SPEAKING;
			readonly key: ParticipantKey;
			readonly source: AudioSource;
			readonly speaking: boolean;
	  }
	| {readonly kind: typeof MediaPumpEventKind.MIC_TEST_LEVEL; readonly generation: number; readonly rms: number}
	| {readonly kind: typeof MediaPumpEventKind.MIC_TEST_ENDED; readonly generation: number}
	| {readonly kind: typeof MediaPumpEventKind.ENHANCED_NOISE_AVAILABILITY; readonly available: boolean}
	| {
			readonly kind: typeof MediaPumpEventKind.NOISE_STAGE_FAILED;
			readonly errorType: ErrorDiagnosticType;
			readonly stage: NoiseStageFailure;
			readonly reason: string | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.NOISE_SUPPRESSION_FALLBACK;
			readonly generation: number;
			readonly active: boolean;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.DEEP_FILTER_PENDING;
			readonly generation: number;
			readonly pending: boolean;
	  }
	| {readonly kind: typeof MediaPumpEventKind.STATS; readonly stats: PumpEngineStats}
	| {readonly kind: typeof MediaPumpEventKind.DAVE_OUTBOUND; readonly message: DaveOutbound}
	| {
			readonly kind: typeof MediaPumpEventKind.DAVE_CONTROL_RESULT;
			readonly requestId: number;
			readonly errorType: ErrorDiagnosticType | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.DAVE_EPOCH_AUTHENTICATOR;
			readonly bytes: Uint8Array;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.DAVE_STREAM_PREVIEW_SECRET;
			readonly epoch: bigint;
			readonly secret: Uint8Array;
			readonly membersAdded: boolean;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.DAVE_PEER_IDENTITY;
			readonly key: ParticipantKey;
			readonly publicKey: Uint8Array;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.DAVE_LOCAL_IDENTITY;
			readonly publicKey: Uint8Array;
			readonly persistentPublicKey: DAVEPersistentPublicKey | null;
	  }
	| {readonly kind: typeof MediaPumpEventKind.DAVE_GROUP_KEYED}
	| {
			readonly kind: typeof MediaPumpEventKind.DAVE_GROUP_FAILED;
			readonly reason: GroupFailure;
			readonly detail: string | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.PARTICIPANT_STATE_RESULT;
			readonly requestId: number;
			readonly error: string | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.VIDEO_DECODE_FAILED;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly codec: VoiceVideoCodecInternalName;
			readonly errorType: ErrorDiagnosticType;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.VIDEO_DECODE_RECOVERED;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
	  }
	| {readonly kind: typeof MediaPumpEventKind.LOCAL_MICROPHONE_ENDED; readonly generation: number}
	| {readonly kind: typeof MediaPumpEventKind.ENGINE_STOPPED; readonly cause: string}
	| {
			readonly kind: typeof MediaPumpEventKind.CORE_PANICKED;
			readonly report: string;
			readonly coreMemoryBytes: number | null;
	  }
	| {readonly kind: typeof MediaPumpEventKind.WORKER_FAULT; readonly fault: WorkerFault; readonly coreStopped: boolean}
	| {
			readonly kind: typeof MediaPumpEventKind.REMOTE_VIDEO_WORKER_FAILED;
			readonly errorType: ErrorDiagnosticType;
			readonly message: string;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.SCREEN_PREVIEW_FRAME;
			readonly requestId: number;
			readonly width: number;
			readonly height: number;
			readonly rgba: Uint8Array<ArrayBuffer> | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.SCREEN_PREVIEW_SURFACE_FRAME;
			readonly generation: number;
			readonly seq: number;
			readonly frame: VideoFrame;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.SCREEN_NATIVE_STARTED;
			readonly generation: number;
			readonly error: string | null;
			readonly detail: string | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.SCREEN_CAPTURE_NOTICE;
			readonly generation: number;
			readonly notice: NativeScreenCaptureNotice | null;
	  }
	| {readonly kind: typeof MediaPumpEventKind.REMOTE_VIDEO_SURFACE_PAINTED; readonly surfaceId: number}
	| {
			readonly kind: typeof MediaPumpEventKind.REMOTE_VIDEO_FROZEN;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly frozen: boolean;
	  }
	| {readonly kind: typeof MediaPumpEventKind.DISPLAY_FRAMES_WANTED; readonly wanted: boolean}
	| PumpMoveEvent
	| PumpDirectEvent;

export type PumpDirectPayloadEventKind =
	| typeof MediaPumpEventKind.DIRECT_LOCAL_OFFER
	| typeof MediaPumpEventKind.DIRECT_LOCAL_CANDIDATE
	| typeof MediaPumpEventKind.DIRECT_STATUS;

export type PumpDirectEvent =
	| {readonly kind: PumpDirectPayloadEventKind; readonly payload: string}
	| {readonly kind: typeof MediaPumpEventKind.DIRECT_SUPPORTED; readonly supported: boolean};

export type PumpMoveEvent =
	| {
			readonly kind: typeof MediaPumpEventKind.MOVE_STATUS;
			readonly moveId: string;
			readonly state: string;
			readonly reason: string | null;
			readonly rttMs: number | null;
			readonly gapAudioMs: number | null;
			readonly gapVideoMs: number | null;
			readonly overlapMs: number | null;
	  }
	| {
			readonly kind: typeof MediaPumpEventKind.MOVE_REQUEST_TRACKS;
			readonly moveId: string;
			readonly ssrcs: ReadonlyArray<number>;
	  }
	| {readonly kind: typeof MediaPumpEventKind.MOVE_SOURCE_SWITCHED; readonly ssrc: number}
	| {readonly kind: typeof MediaPumpEventKind.MOVE_UPLINK_SWITCHED; readonly track: VideoTrack}
	| {readonly kind: typeof MediaPumpEventKind.MOVE_PAYLOAD_MISMATCH; readonly ssrc: number; readonly video: boolean}
	| {readonly kind: typeof MediaPumpEventKind.MOVE_COMPLETED; readonly moveId: string}
	| {readonly kind: typeof MediaPumpEventKind.MOVE_ABORTED; readonly moveId: string; readonly reason: string}
	| {readonly kind: typeof MediaPumpEventKind.MOVE_DETACHED}
	| {readonly kind: typeof MediaPumpEventKind.MOVE_REATTACHED}
	| {readonly kind: typeof MediaPumpEventKind.MOVE_REFUSED; readonly moveId: string; readonly error: string}
	| {
			readonly kind: typeof MediaPumpEventKind.UNSUPPORTED;
			readonly command: string;
			readonly generation: number | null;
	  };

export function pumpCommandTransfer(command: PumpCommand): Array<Transferable> {
	switch (command.kind) {
		case MediaPumpCommandKind.ATTACH_PLAYOUT_PORT:
		case MediaPumpCommandKind.PUBLISH_MICROPHONE:
		case MediaPumpCommandKind.ATTACH_REFERENCE_PORT:
			return [command.port];
		case MediaPumpCommandKind.ATTACH_REMOTE_VIDEO_SURFACE:
			return command.surface.kind === RemoteVideoSurfaceKind.CANVAS ? [command.surface.canvas] : [command.surface.port];
		case MediaPumpCommandKind.PUBLISH_VIDEO:
			return command.preview == null ? [command.frames] : [command.frames, command.preview];
		case MediaPumpCommandKind.PUBLISH_SCREEN_AUDIO:
			return [command.frames];
		case MediaPumpCommandKind.START_MIC_TEST:
			return [command.capture, command.playout].filter((port): port is MessagePort => port !== null);
		default:
			return [];
	}
}

export function pumpEventTransfer(event: PumpEvent): Array<Transferable> {
	if (event.kind === MediaPumpEventKind.LOCAL_VIDEO_PREVIEW_READY && event.track !== null) {
		return [event.track as unknown as Transferable];
	}
	return [];
}

export function postPumpCommand(target: MediaPumpCommandTarget, command: PumpCommand): void {
	target.postMessage(command, pumpCommandTransfer(command));
}
