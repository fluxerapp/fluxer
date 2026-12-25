// SPDX-License-Identifier: AGPL-3.0-or-later

import type {DAVEIdentityPersistence} from '../../e2ee/DAVEIdentityStore';
import type {DAVEPersistentPublicKey} from '../../e2ee/DAVEWASM';

export type Micros = number;

export const TransportKind = Object.freeze({
	NATIVE_QUIC: 'nativeQuic',
	WEB_TRANSPORT: 'webTransport',
} as const);

export type TransportKind = (typeof TransportKind)[keyof typeof TransportKind];

export interface PathInfo {
	readonly maxDatagramSize: number | null;
	readonly kind: TransportKind;
}

export const TransportEnd = Object.freeze({
	CLOSED: 'closed',
	TIMED_OUT: 'timedOut',
	TRANSPORT_FAILURE: 'transportFailure',
	MEDIA_UNREACHABLE: 'mediaUnreachable',
	PROTOCOL_VIOLATION: 'protocolViolation',
} as const);

export type TransportEnd = (typeof TransportEnd)[keyof typeof TransportEnd];

export const SendError = Object.freeze({
	FULL: 'full',
	CLOSED: 'closed',
} as const);

export type SendError = (typeof SendError)[keyof typeof SendError];

export const TransmitKind = Object.freeze({
	DATAGRAM: 0,
	CONTROL: 1,
	OPEN_KEYFRAME_STREAM: 2,
	KEYFRAME_CHUNK: 3,
	STOP_KEYFRAME_STREAM: 4,
	CLOSE: 5,
} as const);

export type TransmitKind = (typeof TransmitKind)[keyof typeof TransmitKind];

export interface TransmitRecord {
	kind: TransmitKind;
	offset: number;
	length: number;
	id: number;
	sendOrder: number;
	fin: boolean;
	realtime: boolean;
	code: number;
}

export interface TransmitFields {
	readonly id?: number;
	readonly sendOrder?: number;
	readonly fin?: boolean;
	readonly realtime?: boolean;
	readonly code?: number;
}

export class TransmitBatch {
	readonly bytes: Uint8Array;
	readonly records: ReadonlyArray<TransmitRecord>;
	private used = 0;
	private filled = 0;

	constructor(byteCapacity: number, recordCapacity: number) {
		if (!Number.isSafeInteger(byteCapacity) || byteCapacity <= 0) {
			throw new RangeError('Transmit batch byte capacity must be a positive safe integer');
		}
		if (!Number.isSafeInteger(recordCapacity) || recordCapacity <= 0) {
			throw new RangeError('Transmit batch record capacity must be a positive safe integer');
		}
		this.bytes = new Uint8Array(byteCapacity);
		this.records = Array.from({length: recordCapacity}, () => ({
			kind: TransmitKind.DATAGRAM,
			offset: 0,
			length: 0,
			id: 0,
			sendOrder: 0,
			fin: false,
			realtime: false,
			code: 0,
		}));
	}

	get count(): number {
		return this.filled;
	}

	get full(): boolean {
		return this.filled === this.records.length;
	}

	get remainingBytes(): number {
		return this.bytes.byteLength - this.used;
	}

	reset(): void {
		this.used = 0;
		this.filled = 0;
	}

	push(kind: TransmitKind, payload: Uint8Array, fields: TransmitFields): boolean {
		if (this.full || this.used + payload.byteLength > this.bytes.byteLength) {
			return false;
		}
		const record = this.records[this.filled];
		if (record == null) {
			return false;
		}
		this.bytes.set(payload, this.used);
		record.kind = kind;
		record.offset = this.used;
		record.length = payload.byteLength;
		record.id = fields.id ?? 0;
		record.sendOrder = fields.sendOrder ?? 0;
		record.fin = fields.fin ?? false;
		record.realtime = fields.realtime ?? false;
		record.code = fields.code ?? 0;
		this.used += payload.byteLength;
		this.filled += 1;
		return true;
	}

	payload(record: TransmitRecord): Uint8Array {
		return this.bytes.slice(record.offset, record.offset + record.length);
	}
}

export const AudioSource = Object.freeze({
	MICROPHONE: 'microphone',
	SCREEN_AUDIO: 'screenAudio',
} as const);

export type AudioSource = (typeof AudioSource)[keyof typeof AudioSource];

export const VoiceGate = Object.freeze({
	CLOSED: 'closed',
	ONSET: 'onset',
	OPEN: 'open',
} as const);

export type VoiceGate = (typeof VoiceGate)[keyof typeof VoiceGate];

export interface OpusSettings {
	readonly complexity: number;
	readonly packetLossPerc: number;
	readonly dtx: boolean;
}

export const VideoTrack = Object.freeze({
	CAMERA: 'camera',
	SCREEN: 'screen',
} as const);

export type VideoTrack = (typeof VideoTrack)[keyof typeof VideoTrack];

export const VideoRtpCodec = Object.freeze({
	VP8: 1,
	VP9: 2,
	H264: 3,
	H265: 4,
	AV1: 5,
} as const);

export type VideoRtpCodec = (typeof VideoRtpCodec)[keyof typeof VideoRtpCodec];

export type MediaTrack =
	| {readonly kind: 'audio'; readonly source: AudioSource}
	| {readonly kind: 'video'; readonly track: VideoTrack; readonly layer: number};

export type SsrcKind =
	| {readonly kind: 'audio'; readonly source: AudioSource}
	| {readonly kind: 'video'; readonly track: VideoTrack; readonly layer: number}
	| {readonly kind: 'rtx'; readonly track: VideoTrack; readonly layer: number};

export interface SsrcAssignment {
	readonly ssrc: number;
	readonly kind: SsrcKind;
}

export interface LayerGrant {
	readonly track: VideoTrack;
	readonly layer: number;
	readonly maxBitrateBps: number;
	readonly maxFramerate: number;
	readonly maxPixels?: number | null;
	readonly maxLongEdge?: number | null;
}

export interface PeerConnection {
	readonly userId: bigint;
	readonly connectionId: string;
}

export interface SessionDescription {
	readonly mediaSessionId: bigint;
	readonly daveProtocolVersion: number;
	readonly earlyKeyPackage?: boolean;
}

export interface SinkWant {
	readonly ssrc: number;
	readonly quality: number;
	readonly pixelCount: number | null;
}

export interface VideoFrameInput {
	readonly track: VideoTrack;
	readonly layer: number;
	readonly codec: VideoRtpCodec;
	readonly accessUnit: Uint8Array;
	readonly keyframe: boolean;
	readonly rtpTimestamp: number;
	readonly temporalId: number;
	readonly temporalLayers: number;
}

export type DaveInbound =
	| {readonly kind: 'executeTransition'; readonly transitionId: number}
	| {
			readonly kind: 'prepareEpoch';
			readonly transitionId: number;
			readonly epochId: bigint;
			readonly protocolVersion: number;
	  }
	| {readonly kind: 'externalSenderPackage'; readonly bytes: Uint8Array}
	| {readonly kind: 'proposals'; readonly bytes: Uint8Array}
	| {readonly kind: 'announceCommit'; readonly transitionId: number; readonly commit: Uint8Array}
	| {readonly kind: 'welcome'; readonly transitionId: number; readonly welcome: Uint8Array};

export type DaveOutbound =
	| {readonly kind: 'keyPackage'; readonly bytes: Uint8Array}
	| {readonly kind: 'commitWelcome'; readonly bytes: Uint8Array}
	| {readonly kind: 'transitionReady'; readonly transitionId: number}
	| {readonly kind: 'invalidCommitWelcome'; readonly transitionId: number};

export const GroupFailure = Object.freeze({
	BACKEND_UNAVAILABLE: 'backendUnavailable',
	MLS_REJECTED: 'mlsRejected',
	RESET: 'reset',
} as const);

export type GroupFailure = (typeof GroupFailure)[keyof typeof GroupFailure];

export interface SessionDaveStats {
	readonly epoch: number;
	readonly protocolVersion: number;
	readonly transitions: number;
	readonly groupResets: number;
	readonly groupFailures: number;
	readonly messagesRejected: number;
	readonly encryptFailures: number;
	readonly decryptFailuresUnkeyed: number;
	readonly decryptFailuresUnmapped: number;
	readonly decryptFailuresUndecryptable: number;
}

export interface SessionUplinkStats {
	readonly reportsReceived: number;
	readonly audioPacketsExpected: number;
	readonly audioPacketsLost: number;
	readonly videoPacketsExpected: number;
	readonly videoPacketsLost: number;
	readonly audioJitterMs: number;
	readonly videoJitterMs: number;
}

export interface CoreStreamStats {
	readonly peer: PeerConnection;
	readonly ssrc: number;
	readonly source: AudioSource | VideoTrack;
	readonly layer: number | null;
	readonly packetsReceived: number;
	readonly packetsLost: number;
	readonly jitterMs: number;
	readonly framesReceived: number;
	readonly framesConcealed: number;
	readonly framesDropped: number;
	readonly decryptFailures: number;
	readonly avOffsetMs: number | null;
	readonly transitMs: number | null;
}

export interface SessionStats {
	readonly datagramsReceived: number;
	readonly datagramsDroppedMalformed: number;
	readonly datagramsDroppedEarly: number;
	readonly datagramsDroppedSendFull: number;
	readonly keyframeStreamsReceived: number;
	readonly keyframeStreamsDropped: number;
	readonly keyframeRequestsReceived: number;
	readonly eventsDropped: number;
	readonly audioPacketsSent: number;
	readonly videoPacketsSent: number;
	readonly keyframeStreamsQueued: number;
	readonly videoFramesDropped: number;
	readonly datagramsDroppedPaced: number;
	readonly retransmitsSent: number;
	readonly retransmitsRefusedBudget: number;
	readonly dave: SessionDaveStats;
	readonly pathRttMs: number | null;
	readonly uplink: SessionUplinkStats;
}

export const Degradation = Object.freeze({
	MAINTAIN_RESOLUTION: 'maintainResolution',
	MAINTAIN_FRAMERATE: 'maintainFramerate',
	BALANCED: 'balanced',
} as const);

export type Degradation = (typeof Degradation)[keyof typeof Degradation];

export interface LayerLimit {
	readonly track: VideoTrack;
	readonly layer: number;
	readonly maxBitrateBps: number;
	readonly maxFramerate: number;
	readonly maxPixels: number | null;
	readonly maxLongEdge: number | null;
	readonly active: boolean;
}

export interface SourceLimit {
	readonly source: VideoTrack;
	readonly degradation: Degradation;
	readonly active: boolean;
}

export interface MediaLimits {
	readonly revision: number;
	readonly layers: ReadonlyArray<LayerLimit>;
	readonly sources: ReadonlyArray<SourceLimit>;
	readonly microphoneMaxBps: number | null;
	readonly screenAudioMaxBps: number | null;
}

export interface EncodeLimits {
	readonly maxPixels: number;
	readonly maxLongEdge: number;
	readonly maxFramerate: number;
	readonly degradation: Degradation;
	readonly active: boolean;
}

export interface EncoderSettings {
	readonly width: number;
	readonly height: number;
	readonly framerate: number;
	readonly bitrateBps: number;
}

export interface LimitsAckLayer extends EncoderSettings {
	readonly track: VideoTrack;
	readonly layer: number;
	readonly ssrc: number;
}

export interface LimitsAck {
	readonly revision: number;
	readonly applied: boolean;
	readonly layers: ReadonlyArray<LimitsAckLayer>;
}

export interface RemoteVideoGrant {
	readonly maxWidth: number;
	readonly maxHeight: number;
	readonly maxFramerate: number | null;
}

export interface ReceiveReport {
	readonly ssrc: number;
	readonly decodedWidth: number;
	readonly decodedHeight: number;
	readonly decodedFps: number;
	readonly framesDropped: number;
}

export const CpuPressure = Object.freeze({
	NOMINAL: 'nominal',
	FAIR: 'fair',
	SERIOUS: 'serious',
	CRITICAL: 'critical',
} as const);

export type CpuPressure = (typeof CpuPressure)[keyof typeof CpuPressure];

export interface ReceiveBudget {
	readonly maxLiveVideos: number;
	readonly maxDecodedPixelsPerSecond: number;
	readonly cpuPressure: CpuPressure;
}

export const RemoteVideoSinkState = Object.freeze({
	FORWARDED: 'forwarded',
	PAUSED: 'paused',
} as const);

export type RemoteVideoSinkState = (typeof RemoteVideoSinkState)[keyof typeof RemoteVideoSinkState];

export interface RemoteVideoSink {
	readonly peer: PeerConnection;
	readonly track: VideoTrack;
	readonly ssrc: number;
	readonly state: RemoteVideoSinkState;
	readonly rid: string | null;
}

export interface DecodeTiming {
	readonly decodeUs: number;
	readonly hardware: boolean;
}

const DECODED_FRAME_HARDWARE_BIT = 0x8000_0000;
const DECODED_FRAME_SCREEN_BIT = 0x4000_0000;
const DECODED_FRAME_MICROS_MAX = 0x3fff_ffff;

export function decodedFrameCode(track: VideoTrack, timing: DecodeTiming): number {
	const micros = Math.min(Math.max(Math.round(timing.decodeUs), 0), DECODED_FRAME_MICROS_MAX);
	return (
		micros +
		(track === VideoTrack.SCREEN ? DECODED_FRAME_SCREEN_BIT : 0) +
		(timing.hardware ? DECODED_FRAME_HARDWARE_BIT : 0)
	);
}

export type SessionEvent =
	| {readonly kind: 'connected'; readonly capabilities: number}
	| {readonly kind: 'ended'; readonly end: TransportEnd}
	| {
			readonly kind: 'audioFrame';
			readonly peer: PeerConnection;
			readonly source: AudioSource;
			readonly timestamp: number;
			readonly marker: boolean;
			readonly voiceActivity: boolean | null;
			readonly arrival: Micros;
			readonly opus: Uint8Array;
	  }
	| {readonly kind: 'jitterFloor'; readonly ms: number}
	| {
			readonly kind: 'videoAccessUnit';
			readonly peer: PeerConnection;
			readonly track: VideoTrack;
			readonly codec: VideoRtpCodec;
			readonly data: Uint8Array;
			readonly keyframe: boolean;
			readonly rtpTimestamp: number;
	  }
	| {readonly kind: 'targetBitrate'; readonly track: MediaTrack; readonly bps: number}
	| ({readonly kind: 'audioEncoder'} & OpusSettings)
	| {readonly kind: 'keyframeRequest'; readonly track: VideoTrack; readonly layer: number}
	| {readonly kind: 'daveOutbound'; readonly message: DaveOutbound}
	| {readonly kind: 'epochAuthenticator'; readonly bytes: Uint8Array}
	| {
			readonly kind: 'streamPreviewSecret';
			readonly epoch: bigint;
			readonly secret: Uint8Array;
			readonly membersAdded: boolean;
	  }
	| {readonly kind: 'peerIdentity'; readonly peer: PeerConnection; readonly publicKey: Uint8Array}
	| {readonly kind: 'groupKeyed'}
	| {readonly kind: 'groupFailed'; readonly reason: GroupFailure; readonly detail: string | null}
	| {readonly kind: 'stats'; readonly stats: SessionStats; readonly streams: ReadonlyArray<CoreStreamStats>}
	| {
			readonly kind: 'playoutDelay';
			readonly peer: PeerConnection;
			readonly track: VideoTrack;
			readonly audioMs: number;
			readonly videoMs: number;
	  }
	| ({readonly kind: 'limitsAck'} & LimitsAck)
	| {readonly kind: 'encodeLimits'; readonly track: VideoTrack; readonly limits: EncodeLimits}
	| {
			readonly kind: 'remoteVideoRefused';
			readonly peer: PeerConnection;
			readonly track: VideoTrack;
			readonly maxPixelCount: number;
	  }
	| {readonly kind: 'remoteVideoRestored'; readonly peer: PeerConnection; readonly track: VideoTrack}
	| {readonly kind: 'receiveReports'; readonly reports: ReadonlyArray<ReceiveReport>}
	| {readonly kind: 'receiveBudget'; readonly budget: ReceiveBudget}
	| {readonly kind: 'remoteVideoSinks'; readonly revision: number; readonly sinks: ReadonlyArray<RemoteVideoSink>}
	| CoreMoveEvent;

export type CoreMoveEvent =
	| {
			readonly kind: 'moveStatus';
			readonly moveId: string;
			readonly state: string;
			readonly reason: string | null;
			readonly rttMs: number | null;
			readonly gapAudioMs: number | null;
			readonly gapVideoMs: number | null;
			readonly overlapMs: number | null;
	  }
	| {readonly kind: 'moveRequestTracks'; readonly moveId: string; readonly ssrcs: Uint32Array}
	| {readonly kind: 'moveSourceSwitched'; readonly ssrc: number}
	| {readonly kind: 'movePayloadMismatch'; readonly ssrc: number; readonly video: boolean}
	| {readonly kind: 'moveUplinkSwitched'; readonly track: VideoTrack}
	| {readonly kind: 'moveCompleted'; readonly primary: PathSlot; readonly moveId: string; readonly generation: number}
	| {
			readonly kind: 'moveAborted';
			readonly slot: PathSlot;
			readonly moveId: string;
			readonly generation: number;
			readonly reason: string;
	  }
	| {readonly kind: 'moveDetached'; readonly slot: PathSlot}
	| {readonly kind: 'moveReattached'};

export type PathSlot = number;

export interface CoreReadyMove {
	readonly bound: boolean;
	readonly leafIndex: number;
	readonly epoch: bigint;
	readonly transitionId: number;
}

export interface CoreMoveTrackSwitch {
	readonly ssrc: number;
	readonly firstSeq: number;
	readonly keyframe: boolean;
}

export type PlayoutStream =
	| {readonly kind: 'audio'; readonly source: AudioSource}
	| {readonly kind: 'video'; readonly track: VideoTrack};

export const MediaError = Object.freeze({
	NOT_CONNECTED: 'notConnected',
	NOT_KEYED: 'notKeyed',
	UNASSIGNED_SOURCE: 'unassignedSource',
	PROTECTION_FAILED: 'protectionFailed',
	INVALID_FRAME: 'invalidFrame',
	INVALID_AUDIO_LEVEL: 'invalidAudioLevel',
	KEYFRAME_REQUIRED: 'keyframeRequired',
	QUEUE_FULL: 'queueFull',
	SESSION_ENDED: 'sessionEnded',
	RECEIVE_ONLY: 'receiveOnly',
	MEDIA_FAILED: 'mediaFailed',
} as const);

export type MediaError = (typeof MediaError)[keyof typeof MediaError];

export type CoreInputError = string;

export interface ClientCoreIdentityRequest {
	readonly identityOwnerKey: string;
	readonly persistence: DAVEIdentityPersistence;
	readonly staticClientSessionId: string | null;
}

export interface ClientCoreIdentity {
	readonly publicKey: Uint8Array;
	readonly persistentPublicKey: DAVEPersistentPublicKey | null;
	free(): void;
}

export const MediaProtection = Object.freeze({
	DAVE: 'dave',
	TRANSPORT: 'transport',
} as const);

export type MediaProtection = (typeof MediaProtection)[keyof typeof MediaProtection];

export const STAGE_DAVE_PROTOCOL_VERSION = 0;

export function mediaProtectionForJoin(stageChannel: boolean, stageRole: string | null): MediaProtection {
	return stageChannel && stageRole != null ? MediaProtection.TRANSPORT : MediaProtection.DAVE;
}

export interface ClientSessionConfig {
	readonly mediaProtection: MediaProtection;
	readonly identity: ClientCoreIdentity | null;
	readonly receiveOnly: boolean;
	readonly publishGeneration: number;
	readonly connectToken: Uint8Array;
	readonly advertisedCapabilities: number;
	readonly localUserId: bigint;
	readonly connectionId: string;
	readonly identityOwnerKey: string;
	readonly localSsrcs: ReadonlyArray<SsrcAssignment>;
	readonly localGrants: ReadonlyArray<LayerGrant>;
	readonly onDaveEffects: (apply: (now: Micros) => void) => void;
}

export interface ClientCoreSession {
	onConnected(path: PathInfo, now: Micros): void;
	onEarlyConnected(path: PathInfo, now: Micros): void;
	onEarlyTransportLost(now: Micros): boolean;
	onDatagram(bytes: Uint8Array, now: Micros): void;
	onControlBytes(chunk: Uint8Array, now: Micros): void;
	onKeyframeStream(id: number, chunk: Uint8Array, fin: boolean, now: Micros): void;
	onTransportClosed(end: TransportEnd, now: Micros): void;
	pollTransmits(batch: TransmitBatch): number;
	reportSendFailure(error: SendError): void;
	setDatagramRoom(room: number): void;
	pollTimeout(): Micros | null;
	onTimeout(now: Micros): void;
	pollEvent(): SessionEvent | null;
	close(now: Micros): void;
	setAudioLevel(source: AudioSource, levelDbov: number): MediaError | null;
	pushAudioFrame(source: AudioSource, opus: Uint8Array, now: Micros): MediaError | null;
	pushVoiceFrame(opus: Uint8Array, levelDbov: number, gate: VoiceGate, now: Micros): MediaError | null;
	skipAudio(source: AudioSource, now: Micros): MediaError | null;
	resumeAudio(source: AudioSource, now: Micros): MediaError | null;
	setAudioDtx(enabled: boolean, now: Micros): void;
	pushVideoFrame(frame: VideoFrameInput, now: Micros): MediaError | null;
	setReceiveOnly(receiveOnly: boolean, generation: number): CoreInputError | null;
	onDave(input: DaveInbound, now: Micros): void;
	onSessionDescription(description: SessionDescription): CoreInputError | null;
	sinkWants(wants: ReadonlyArray<SinkWant>): CoreInputError | null;
	setCameraBackup(rung: number | null): MediaError | null;
	setVideoPublished(track: VideoTrack, published: boolean): MediaError | null;
	membersJoined(members: ReadonlyArray<PeerConnection>): CoreInputError | null;
	memberLeft(member: PeerConnection): CoreInputError | null;
	peerSsrcs(member: PeerConnection, ssrcs: ReadonlyArray<SsrcAssignment>): CoreInputError | null;
	decoderNeedsKeyframe(peer: PeerConnection, track: VideoTrack, now: Micros): CoreInputError | null;
	reportPlayoutDelay(peer: PeerConnection, stream: PlayoutStream, delay: Micros): CoreInputError | null;
	reportAudioPlayoutTarget(
		peer: PeerConnection,
		source: AudioSource,
		target: Micros,
		now: Micros,
	): CoreInputError | null;
	replaceGrants(limits: MediaLimits): CoreInputError | null;
	setAudioCeiling(source: AudioSource, bps: number): CoreInputError | null;
	encodeLimits(track: VideoTrack): EncodeLimits;
	encoderConfigured(track: VideoTrack, layer: number, settings: EncoderSettings | null): CoreInputError | null;
	setRemoteVideoGrant(peer: PeerConnection, track: VideoTrack, grant: RemoteVideoGrant | null): CoreInputError | null;
	videoDecoded(
		peer: PeerConnection,
		track: VideoTrack,
		width: number,
		height: number,
		timing: DecodeTiming,
		now: Micros,
	): boolean;
	videoFramesDropped(peer: PeerConnection, track: VideoTrack, frames: number): CoreInputError | null;
	requestReceiveReports(ssrcs: ReadonlyArray<number>, intervalMs: number): CoreInputError | null;
	setQosVersion(version: number, now: Micros): void;
	setCpuPressure(pressure: CpuPressure, now: Micros): CoreInputError | null;
	setDownlinkEstimate(bps: number | null, now: Micros): void;
	applyMediaSinkState(payload: string): CoreInputError | null;
	primarySlot(): PathSlot;
	beginMove(moveId: string, deadlineMs: number, now: Micros): PathSlot;
	bindMove(moveId: string, ready: CoreReadyMove, now: Micros): CoreInputError | null;
	switchMoveSignalling(moveId: string, lastSeq: number, now: Micros): CoreInputError | null;
	switchMoveTracks(moveId: string, tracks: ReadonlyArray<CoreMoveTrackSwitch>, now: Micros): CoreInputError | null;
	cancelMove(moveId: string, now: Micros): CoreInputError | null;
	setStandby(held: boolean): void;
	setVideoPaused(ssrc: number, paused: boolean): void;
	onPathConnected(slot: PathSlot, path: PathInfo, now: Micros): void;
	onPathDatagram(slot: PathSlot, bytes: Uint8Array, now: Micros): void;
	onPathControlBytes(slot: PathSlot, chunk: Uint8Array, now: Micros): void;
	onPathKeyframeStream(slot: PathSlot, id: number, chunk: Uint8Array, fin: boolean, now: Micros): void;
	onPathClosed(slot: PathSlot, end: TransportEnd, now: Micros): void;
	pollPathTransmits(slot: PathSlot, batch: TransmitBatch): number;
	reportPathSendFailure(slot: PathSlot, error: SendError): void;
	setPathDatagramRoom(slot: PathSlot, room: number): void;
	setPathWriteBacklog(slot: PathSlot, oldestUs: Micros): void;
	setPathRtt(slot: PathSlot, rttUs: Micros): void;
	free(): void;
}

export const ReferenceSource = Object.freeze({
	LOOPBACK: 'loopback',
	PLAYOUT: 'playout',
	MISSING: 'missing',
} as const);

export type ReferenceSource = (typeof ReferenceSource)[keyof typeof ReferenceSource];

export const NsMode = Object.freeze({
	OFF: 'off',
	RNNOISE: 'rnnoise',
	DEEP_FILTER: 'deepFilter',
} as const);

export type NsMode = (typeof NsMode)[keyof typeof NsMode];

export interface ApmConfig {
	readonly aecEnabled: boolean;
	readonly highPassEnabled: boolean;
	readonly agcEnabled: boolean;
}

export interface VadThresholds {
	readonly on: number;
	readonly off: number;
}

export const DEFAULT_VAD_THRESHOLDS: VadThresholds = Object.freeze({on: 0.6, off: 0.3});

export interface CaptureConfig {
	readonly channels: number;
	readonly apm: ApmConfig;
	readonly vad: VadThresholds;
}

export interface CaptureFrame {
	readonly pcm: Float32Array<ArrayBuffer>;
	readonly channels: number;
	readonly stamp: number;
	readonly speaking: boolean;
	readonly voiceProbability: number;
	readonly reference: ReferenceSource;
}

export interface AecMetrics {
	readonly echoReturnLossDb: number | null;
	readonly echoReturnLossEnhancementDb: number | null;
	readonly delayMs: number | null;
}

export interface CaptureStats {
	readonly frames: number;
	readonly aec: AecMetrics;
	readonly reference: ReferenceSource;
	readonly noise: NsMode;
	readonly speaking: boolean;
	readonly voiceProbability: number;
	readonly droppedReferenceFrames: number;
	readonly droppedOutputFrames: number;
	readonly sanitizedSamples: number;
	readonly silencedFrames: number;
	readonly noiseStageErrors: number;
	readonly deepFilterSuspended?: boolean;
}

export interface ClientCoreDeepFilterModel {
	free(): void;
}

export interface ClientCoreCaptureChain {
	process(pcm: Float32Array, rate: number, channels: number, stamp: number): CaptureFrame | null;
	nextFrame(): CaptureFrame | null;
	prepareReference(source: ReferenceSource, rate: number, channels: number): void;
	pushReference(source: ReferenceSource, pcm: Float32Array, rate: number, channels: number, stamp: number): void;
	setApmConfig(config: ApmConfig): void;
	setVadThresholds(vad: VadThresholds): void;
	setNoiseMode(mode: NsMode): void;
	installDeepFilter(model: ClientCoreDeepFilterModel): void;
	reportDeepFilterCost(frames: number, elapsedUs: number): void;
	suspendDeepFilter(): void;
	stats(): CaptureStats;
	free(): void;
}

export interface MicrophoneEncoderConfig {
	readonly channels: number;
	readonly bitrateBps: number;
	readonly music: boolean;
}

export interface ClientCoreMicrophoneEncoder {
	setPushToTalk(pushToTalk: boolean): void;
	setDtx(dtx: boolean): void;
	setBitrate(bps: number): void;
	apply(settings: OpusSettings): void;
	reset(): void;
	encode(pcm: Float32Array, speaking: boolean): Uint8Array | null;
	gate(): VoiceGate | null;
	levelDbov(): number;
	free(): void;
}

export interface ClientCoreModule {
	prepareIdentity(request: ClientCoreIdentityRequest): Promise<ClientCoreIdentity>;
	prewarmDave(): void;
	createSession(config: ClientSessionConfig, now: Micros): ClientCoreSession;
	createCaptureChain(config: CaptureConfig): ClientCoreCaptureChain;
	loadDeepFilterModel(archive: Uint8Array): ClientCoreDeepFilterModel;
	createMicrophoneEncoder(config: MicrophoneEncoderConfig): ClientCoreMicrophoneEncoder;
	earlyClientSetup(binding: Uint8Array, voiceToken: Uint8Array): Uint8Array;
	onPanic(listener: (report: string) => void): void;
	wasmMemoryBytes(): number;
	takeFailedAllocationBytes(): number;
}

export interface ClientCoreAssets {
	readonly libfluxvoiceUrl: string;
	readonly libdaveUrl: string;
	readonly deepFilterModelUrl: string;
}

export type ClientCoreLoader = (assets: ClientCoreAssets) => Promise<ClientCoreModule>;
