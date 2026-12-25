// SPDX-License-Identifier: AGPL-3.0-or-later

import {ErrorDiagnosticType, getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import type {MediaEngineVideoSource} from '../internal/MediaBridgeProtocolTypes';
import {type MediaEngineQUICTLSAuthentication, VoiceProcessingMode} from '../internal/MediaBridgeTypes';
import {EngineDisconnectReason, type ParticipantKey} from '../protocol/MediaEngineTypes';
import {VOICE_OPUS_CODEC_PARAMETERS} from '../protocol/VoiceCodecContract.generated';
import {VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS} from '../protocol/VoiceMigrate';
import {decodeEarlyMediaBinding, decodeVoiceConnectToken} from '../protocol/VoiceProtocol';
import {VoiceQUICTLSAuthenticationMode} from '../protocol/VoiceQUICTLS';
import {audioClockOffsetFrames} from './AudioClockOrigin';
import {
	type ApmConfig,
	AudioSource,
	type CaptureFrame,
	type CaptureStats,
	type ClientCoreAssets,
	type ClientCoreCaptureChain,
	type ClientCoreDeepFilterModel,
	type ClientCoreIdentity,
	type ClientCoreLoader,
	type ClientCoreMicrophoneEncoder,
	type ClientCoreModule,
	type ClientCoreSession,
	type CoreInputError,
	type CoreMoveEvent,
	type CoreMoveTrackSwitch,
	type CoreReadyMove,
	type CoreStreamStats,
	type DaveInbound,
	type DecodeTiming,
	type LayerGrant,
	MediaProtection,
	type MediaTrack,
	type Micros,
	NsMode,
	type OpusSettings,
	type PathSlot,
	type PeerConnection,
	ReferenceSource,
	SendError,
	type SessionDescription,
	type SessionEvent,
	type SinkWant,
	type SsrcAssignment,
	TransmitBatch,
	TransmitKind,
	type TransmitRecord,
	TransportEnd,
	TransportKind,
	type VadThresholds,
	VideoTrack,
	VoiceGate,
} from './core/ClientCoreBinding';
import type {AnimationFrameScheduler} from './DisplayFrameClock';
import {EncoderInputLevel} from './EncoderInputLevel';
import {InputGainStage} from './InputGain';
import {cancelKeyframeStreamWithDeadline} from './KeyframeStreamCancellation';
import {
	grantsWithLayerLimits,
	type LocalVideoFrame,
	LocalVideoPublishing,
	localLayerGrants,
	type PublishVideoRequest,
	type ReconfigureVideoRequest,
} from './LocalVideoPublishing';
import type {MediaPumpEventSink} from './MediaPumpCommandDispatcher';
import {
	MediaMilestone,
	type MediaPumpCommandKind,
	MediaPumpEventKind,
	MediaPumpWarningOperation,
	NoiseStageFailure,
	type PumpCommand,
	type PumpConnectRequest,
	type PumpCpuPressure,
	type PumpEarlyConnectRequest,
	type PumpEvent,
	type PumpHostStats,
	type PumpMediaLimits,
	type PumpMicGate,
	type PumpMoveRequest,
	type PumpReferenceClock,
	type PumpRemoteAudioMix,
	type PumpRemoteVideoGrant,
	type PumpStandbyRequest,
	type PumpStreamStats,
	type PumpVideoCodecs,
	pumpEventTransfer,
	type RemoteVideoSurface,
} from './MediaPumpProtocol';
import {MicTestStage} from './MicTestStage';
import type {TimeoutScheduler} from './PromiseTimeout';
import {RemotePlayout} from './RemotePlayout';
import {closeRemoteVideoSurface, type RemoteVideoDecodingStats} from './RemoteVideoDecoding';
import {
	createRemoteVideoDecodingStats,
	type RemoteVideoStatsSnapshot,
	RemoteVideoWorkerClient,
	type RemoteVideoWorkerStart,
} from './RemoteVideoWorker';
import {
	isTrackCaptureErrorMessage,
	isTrackCaptureFrameMessage,
	type TrackCaptureFrameMessage,
	TrackCaptureMessageKind,
} from './TrackCaptureWorklet';
import {type PumpTrackFrames, TRACK_FRAME_PORT_AUDIO_CREDITS, trackFramesReadable} from './TrackFramePort';
import {
	type ClosableMediaResource,
	chunkBytes,
	closeMediaResource,
	participantKeyId,
	requirePublicationGeneration,
} from './VideoCodecSupport';
import {VOICE_AUDIO_SAMPLE_RATE_HZ} from './VoiceAudioContract';
import {describeWorkerFault, isWasmTrap, WORKER_FAULT_REPORTS_MAX, type WorkerFault} from './WasmPanicReport';
import {webTransportSmoothedRtt} from './WebTransportRtt';

export interface WebMediaFactory {
	createWebTransport(url: string, options: WebTransportOptions): WebTransport;
	transportRtt(transport: WebTransport): Promise<number | null>;
	createAudioEncoder(init: AudioEncoderInit): AudioEncoder;
	createVideoEncoder(init: VideoEncoderInit): VideoEncoder;
	isVideoEncoderConfigSupported(config: VideoEncoderConfig): Promise<VideoEncoderSupport>;
	createAudioData(init: AudioDataInit): AudioData;
}

export interface MediaPumpEnvironment {
	readonly sink: MediaPumpEventSink;
	readonly scheduler: TimeoutScheduler;
	readonly animationFrames?: AnimationFrameScheduler | null;
	readonly now: () => Micros;
	readonly epochOffsetMicros: Micros;
	readonly loadCore: ClientCoreLoader;
	readonly loadDeepFilterArchive: (url: string) => Promise<Uint8Array>;
	readonly media: WebMediaFactory;
	readonly startRemoteVideo: RemoteVideoWorkerStart;
}

export type StartMicTestRequest = Extract<PumpCommand, {readonly kind: typeof MediaPumpCommandKind.START_MIC_TEST}>;

export interface PublishMicrophoneRequest {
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

export interface AttachRemoteAudioPlayoutRequest {
	readonly key: ParticipantKey;
	readonly source: AudioSource;
	readonly stream: number;
}

const CAPTURE_BACKLOG_SECONDS = 0.5;
const TRANSMIT_BATCH_BYTES = 256 * 1024;
const TRANSMIT_BATCH_RECORDS = 256;
const DATAGRAM_BUFFERED_MAX = 64;
const DATAGRAM_INCOMING_MAX_AGE_MS = 500;
const DATAGRAMS_PER_PUMP_MAX = 64;
const DATAGRAM_OUTGOING_QUEUE_SECONDS = 0.1;
const DATAGRAM_TYPICAL_BYTES = 1_150;
const DATAGRAM_OUTGOING_HIGH_WATER_MARK_MIN = 8;
const UPLINK_INITIAL_BPS = 2_500_000;
const DATAGRAM_WRITES_PENDING_MAX = 256;
const DATAGRAM_WRITE_STALL_US = 100_000;
const DATAGRAM_PACED_STALL_US = 20_000;
const DATAGRAM_DRAIN_QUEUE_US = 20_000;
const DATAGRAM_DRAIN_WINDOW_MIN = 1;
const WORKER_TIMER_SLACK_US = 4_000;
const INCOMING_KEYFRAME_STREAMS_MAX = 64;
const KEYFRAME_STREAM_ID_MAX = 0xffff_ffff;
const AUDIO_CODEC_QUEUE_MAX = 4;
const OPUS_PACKET_LOSS_PERCENT = 10;
const OPUS_FRAME_DURATION_US = 20_000;
const DATAGRAM_OUTGOING_MAX_AGE_MIN_MS =
	(DATAGRAM_OUTGOING_HIGH_WATER_MARK_MIN * OPUS_FRAME_DURATION_US + DATAGRAM_WRITE_STALL_US) / 1_000;
const DATAGRAM_OUTGOING_MAX_AGE_RTTS = 1.25;
const CAPTURE_FRAME_DURATION_US = 10_000;
const PLAYOUT_REFERENCE_FRAME_SAMPLES = 480;
const DEFAULT_OPUS_SETTINGS: OpusSettings = Object.freeze({complexity: 10, packetLossPerc: 1, dtx: false});
const DEFAULT_SCREEN_AUDIO_BITRATE_BPS = 128_000;
const SCREEN_AUDIO_CHANNELS = 2;
const QUAD_CHANNELS = 4;
const SURROUND_5_1_CHANNELS = 6;
const QUAD_DOWNMIX_GAIN = 0.5;
const TRANSMIT_CLOSE_REASONS = new TextDecoder();
const CSP_VIOLATION_GRACE_MS = 250;
const DEEP_FILTER_ALONE_SETTLE_US = 1_000_000;
const CSP_CONNECT_DIRECTIVE = 'connect-src';
const CSP_ENFORCE_DISPOSITION = 'enforce';
const PATH_RTT_SAMPLE_INTERVAL_MS = 250;
const MOVE_REFUSED_NOT_CONNECTED = 'media session is not connected';
const MOVE_REFUSED_NATIVE_TARGET = 'move target is a native desktop node';
const MOVE_REFUSED_STANDBY_INVALID = 'standby dial is invalid';

interface OpusEncoderOptions {
	readonly application: 'audio';
	readonly signal: 'music';
	readonly useinbandfec: true;
	readonly usedtx: boolean;
	readonly packetlossperc: number;
}

interface OpusAudioEncoderConfig extends AudioEncoderConfig {
	readonly opus: OpusEncoderOptions;
}

interface OutgoingKeyframeStream {
	readonly writer: Promise<WritableStreamDefaultWriter<Uint8Array>>;
	tail: Promise<void>;
}

export function outgoingDatagramHighWaterMark(targetBps: number): number {
	const datagrams = Math.ceil((targetBps * DATAGRAM_OUTGOING_QUEUE_SECONDS) / 8 / DATAGRAM_TYPICAL_BYTES);
	return Math.min(DATAGRAM_WRITES_PENDING_MAX, Math.max(DATAGRAM_OUTGOING_HIGH_WATER_MARK_MIN, datagrams));
}

export function outgoingDatagramMaxAgeMs(rttMs: number | null): number {
	if (rttMs == null) {
		return DATAGRAM_OUTGOING_MAX_AGE_MIN_MS;
	}
	return Math.max(DATAGRAM_OUTGOING_MAX_AGE_MIN_MS, Math.ceil(rttMs * DATAGRAM_OUTGOING_MAX_AGE_RTTS));
}

export class PendingDatagramWrites {
	private readonly startedAt = new Float64Array(DATAGRAM_WRITES_PENDING_MAX);
	private readonly paced = new Uint8Array(DATAGRAM_WRITES_PENDING_MAX);
	private head = 0;
	private count = 0;
	private progressAt: Micros = 0;
	private stallUs: Micros = outgoingDatagramMaxAgeMs(null) * 1_000;
	private window = DATAGRAM_DRAIN_WINDOW_MIN;
	private growth = 0;
	private slowStart = true;
	private observeBy: Micros = Number.POSITIVE_INFINITY;
	private unobservedUntil: Micros = Number.NEGATIVE_INFINITY;
	private backedOffAt: Micros = Number.NEGATIVE_INFINITY;
	private windowLimited = false;
	private pacedGrant = 0;
	private waitingForRoom = false;
	rateWindow = outgoingDatagramHighWaterMark(UPLINK_INITIAL_BPS);

	setOutgoingMaxAge(maxAgeMs: number): void {
		this.stallUs = maxAgeMs * 1_000;
	}

	drainWindow(): number {
		return Math.max(DATAGRAM_DRAIN_WINDOW_MIN, Math.min(this.window, this.rateWindow));
	}

	transportHighWaterMark(): number {
		return Math.ceil(this.drainWindow() / 2);
	}

	pacedWindow(): number {
		const drainWindow = this.drainWindow();
		return drainWindow - Math.ceil(drainWindow / 2) + 1;
	}

	admitsRealtime(now: Micros): boolean {
		return this.count === 0 || (this.count < DATAGRAM_WRITES_PENDING_MAX && now - this.progressAt < this.stallUs);
	}

	admitsPaced(): boolean {
		return this.pacedGrant > 0;
	}

	oldestAge(now: Micros): Micros {
		return this.count === 0 ? 0 : now - (this.startedAt[this.head] ?? now);
	}

	room(now: Micros): number {
		this.observe(now);
		const window = this.pacedWindow();
		const open = this.count === 0 || (this.count < window && this.oldestAge(now) < DATAGRAM_PACED_STALL_US);
		this.pacedGrant = open ? window - this.count : 0;
		if (this.pacedGrant === 0) {
			this.waitingForRoom = true;
		}
		return this.pacedGrant;
	}

	started(now: Micros, realtime: boolean): void {
		this.observe(now);
		const index = (this.head + this.count) % DATAGRAM_WRITES_PENDING_MAX;
		this.startedAt[index] = now;
		this.paced[index] = realtime ? 0 : 1;
		if (this.count === 0) {
			this.progressAt = now;
		}
		this.count += 1;
		this.pacedGrant = Math.max(0, this.pacedGrant - 1);
		if (this.count >= this.pacedWindow()) {
			this.waitingForRoom = true;
			this.windowLimited = true;
		}
	}

	settled(now: Micros): boolean {
		this.observe(now);
		this.adaptWindow(now, this.startedAt[this.head] ?? now, this.paced[this.head] === 1);
		this.head = (this.head + 1) % DATAGRAM_WRITES_PENDING_MAX;
		this.count -= 1;
		this.progressAt = now;
		if (this.count === 0) {
			this.windowLimited = false;
		}
		if (!this.waitingForRoom || this.count > this.pacedWindow() / 2) {
			return false;
		}
		this.waitingForRoom = false;
		return true;
	}

	expectObservation(at: Micros): void {
		this.observeBy = at;
	}

	private observe(now: Micros): void {
		if (now < this.observeBy) {
			return;
		}
		if (now - this.observeBy > WORKER_TIMER_SLACK_US) {
			this.unobservedUntil = now;
		}
		this.observeBy = Number.POSITIVE_INFINITY;
	}

	private adaptWindow(now: Micros, startedAt: Micros, paced: boolean): void {
		if (now - startedAt > DATAGRAM_DRAIN_QUEUE_US) {
			if (startedAt < this.unobservedUntil || startedAt <= this.backedOffAt) {
				return;
			}
			this.window = Math.max(DATAGRAM_DRAIN_WINDOW_MIN, Math.floor(this.drainWindow() / 2));
			this.slowStart = false;
			this.growth = 0;
			this.backedOffAt = now;
			return;
		}
		if (!paced || !this.windowLimited || this.window >= this.rateWindow) {
			return;
		}
		if (this.slowStart) {
			this.window += 1;
			return;
		}
		this.growth += 1;
		if (this.growth >= this.window) {
			this.growth = 0;
			this.window += 1;
		}
	}
}

class EarlyTransport {
	control: WebTransportBidirectionalStream | null = null;
	controlWriter: WritableStreamDefaultWriter<Uint8Array> | null = null;
	closed = false;
	discarded = false;

	constructor(
		readonly quicUrl: string,
		readonly transport: WebTransport,
		readonly settled: Promise<boolean>,
	) {}
}

function mediaNode(quicUrl: string): string | null {
	try {
		const {hostname, port} = new URL(quicUrl);
		return `${hostname.endsWith('.') ? hostname.slice(0, -1) : hostname}:${port}`;
	} catch {
		return null;
	}
}

interface PathDial {
	readonly quicUrl: string;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication;
	readonly setup: Uint8Array | null;
}

class MediaPath {
	generation = 0;
	datagramWriter: WritableStreamDefaultWriter<Uint8Array> | null = null;
	readonly datagramWrites = new PendingDatagramWrites();
	rttMs: number | null = null;
	controlWriter: WritableStreamDefaultWriter<Uint8Array> | null = null;
	readonly readers = new Set<ReadableStreamDefaultReader<unknown>>();
	readonly incomingKeyframes = new Map<number, ReadableStreamDefaultReader<Uint8Array>>();
	readonly outgoingKeyframes = new Map<number, OutgoingKeyframeStream>();
	nextIncomingKeyframeId = 0;
	awaitingReady = true;
	transportClosing = false;
	released = false;
	releaseTimer: number | null = null;

	constructor(
		readonly slot: PathSlot,
		public transport: WebTransport,
		public early: EarlyTransport | null,
		readonly dial: PathDial,
	) {}
}

class MediaConnection {
	readonly paths = new Map<PathSlot, MediaPath>();
	timer: {readonly id: number; readonly deadline: Micros} | null = null;
	rttTimer: number | null = null;
	movingSlot: PathSlot | null = null;
	detachedSlot: PathSlot | null = null;
	connected = false;
	described = false;
	keyed = false;
	readonly members = new Set<string>();
	aloneSince: Micros | null = null;
	cspBlocked = false;
	released = false;
	pumping = false;
	repump = false;
	datagramsSincePump = 0;
	readonly participantKeys = new Map<string, {readonly userId: bigint; readonly key: ParticipantKey}>();

	constructor(
		readonly session: ClientCoreSession,
		readonly request: PumpConnectRequest,
		readonly origin: string | null,
		public localGrants: ReadonlyArray<LayerGrant>,
	) {}

	participantKey(peer: PeerConnection): ParticipantKey {
		const known = this.participantKeys.get(peer.connectionId);
		if (known != null && known.userId === peer.userId) {
			return known.key;
		}
		const key = participantKey(peer);
		this.participantKeys.set(peer.connectionId, {userId: peer.userId, key});
		return key;
	}
}

function urlOrigin(value: string): string | null {
	try {
		return new URL(value).origin;
	} catch {
		return null;
	}
}

interface LocalAudioChunkClock {
	readonly connection: MediaConnection;
	readonly timestampUs: number;
}

interface LocalAudioPublisher {
	readonly encoder: AudioEncoder;
	readonly channelBitrateBps: number;
	readonly inputLevel: EncoderInputLevel;
	config: OpusAudioEncoderConfig;
	lastChunk: LocalAudioChunkClock | null;
	sending: boolean;
	flushesPending: number;
}

interface MicrophonePublisher {
	readonly generation: number;
	readonly port: MessagePort;
	readonly chain: ClientCoreCaptureChain;
	readonly channels: number;
	readonly channelBitrateBps: number;
	encoder: ClientCoreMicrophoneEncoder;
	music: boolean;
	targetBitrateBps: number | null;
	clockOffsetSeconds: number;
	interleaved: Float32Array;
	timestampUs: number;
	speaking: boolean;
	lastStamp48k: number;
	live: boolean;
	resumePending: boolean;
	framesSinceDeepFilterArmed: number;
}

interface ReferenceTap {
	readonly port: MessagePort;
	clock: PumpReferenceClock;
	preparedRate: number;
	mono: Float32Array;
}

interface ScreenAudioPublisher extends LocalAudioPublisher {
	readonly generation: number;
	readonly reader: ReadableStreamDefaultReader<AudioData>;
	planes: Float32Array<ArrayBuffer>;
	stereo: Float32Array<ArrayBuffer>;
}

type MutablePumpHostStats = {
	-readonly [K in Exclude<keyof PumpHostStats, keyof RemoteVideoDecodingStats>]: PumpHostStats[K];
};

function participantKey(peer: PeerConnection): ParticipantKey {
	return {userId: peer.userId.toString(), sessionId: peer.connectionId};
}

function pumpStreamStats(stream: CoreStreamStats): PumpStreamStats {
	const {peer, ...counters} = stream;
	return {key: participantKey(peer), ...counters};
}

function peerConnection(key: ParticipantKey): PeerConnection {
	return {userId: BigInt(key.userId), connectionId: key.sessionId};
}

function engineDisconnectReason(end: TransportEnd): EngineDisconnectReason {
	switch (end) {
		case TransportEnd.CLOSED:
			return EngineDisconnectReason.CLOSED;
		case TransportEnd.MEDIA_UNREACHABLE:
			return EngineDisconnectReason.MEDIA_UNREACHABLE;
		case TransportEnd.PROTOCOL_VIOLATION:
			return EngineDisconnectReason.ERROR;
		case TransportEnd.TIMED_OUT:
		case TransportEnd.TRANSPORT_FAILURE:
			return EngineDisconnectReason.TRANSPORT;
	}
}

function transportEndFromClose(info: WebTransportCloseInfo): TransportEnd {
	if (info.closeCode == null || info.closeCode === 0) {
		return TransportEnd.CLOSED;
	}
	return TransportEnd.TRANSPORT_FAILURE;
}

function buildTransportOptions(authentication: MediaEngineQUICTLSAuthentication): WebTransportOptions {
	const options: WebTransportOptions = {congestionControl: 'low-latency', requireUnreliable: true};
	if (authentication.mode === VoiceQUICTLSAuthenticationMode.WEB_PKI) {
		return options;
	}
	options.serverCertificateHashes = authentication.leafCertificateSHA256s.map((certificateHash) => {
		return {algorithm: 'sha-256', value: certificateHash as BufferSource};
	});
	options.allowPooling = false;
	return options;
}

function buildScreenAudioOpusEncoderConfig(bitrateBps: number): OpusAudioEncoderConfig {
	return {
		codec: VOICE_OPUS_CODEC_PARAMETERS.name,
		sampleRate: VOICE_AUDIO_SAMPLE_RATE_HZ,
		numberOfChannels: SCREEN_AUDIO_CHANNELS,
		bitrate: bitrateBps,
		opus: {
			application: 'audio',
			signal: 'music',
			useinbandfec: true,
			usedtx: false,
			packetlossperc: OPUS_PACKET_LOSS_PERCENT,
		},
	};
}

function downmixToStereo(planes: Float32Array, channels: number, frames: number, stereo: Float32Array): void {
	const left = stereo.subarray(0, frames);
	const right = stereo.subarray(frames, frames * SCREEN_AUDIO_CHANNELS);
	const plane = (channel: number): Float32Array => planes.subarray(channel * frames, (channel + 1) * frames);
	if (channels === 1) {
		left.set(plane(0));
		right.set(plane(0));
		return;
	}
	if (channels === QUAD_CHANNELS) {
		const [frontLeft, frontRight, surroundLeft, surroundRight] = [plane(0), plane(1), plane(2), plane(3)];
		for (let index = 0; index < frames; index += 1) {
			left[index] = QUAD_DOWNMIX_GAIN * ((frontLeft[index] ?? 0) + (surroundLeft[index] ?? 0));
			right[index] = QUAD_DOWNMIX_GAIN * ((frontRight[index] ?? 0) + (surroundRight[index] ?? 0));
		}
		return;
	}
	if (channels === SURROUND_5_1_CHANNELS) {
		const [frontLeft, frontRight, centre, surroundLeft, surroundRight] = [
			plane(0),
			plane(1),
			plane(2),
			plane(4),
			plane(5),
		];
		for (let index = 0; index < frames; index += 1) {
			const centreShare = centre[index] ?? 0;
			left[index] = (frontLeft[index] ?? 0) + Math.SQRT1_2 * (centreShare + (surroundLeft[index] ?? 0));
			right[index] = (frontRight[index] ?? 0) + Math.SQRT1_2 * (centreShare + (surroundRight[index] ?? 0));
		}
		return;
	}
	left.set(plane(0));
	right.set(plane(1));
}

function readPlanes(message: TrackCaptureFrameMessage): Float32Array {
	return new Float32Array(message.buffer);
}

function createHostStats(): MutablePumpHostStats {
	return {
		datagramsDroppedFull: 0,
		datagramWriteFailures: 0,
		datagramBytesSent: 0,
		datagramBytesReceived: 0,
		remoteAudioFrames: 0,
		remoteAudioFramesLost: 0,
		microphoneFramesDropped: 0,
		microphoneEncodeDrops: 0,
		videoEncodeDrops: 0,
		videoRateDrops: 0,
		remoteAudioPlayoutDrops: 0,
		referenceFramesDropped: 0,
	};
}

function faultKey(fault: WorkerFault): string {
	return `${fault.kind}\n${fault.message}`;
}

function requireClockSeconds(value: number, name: string): void {
	if (!Number.isFinite(value) || value < 0) {
		throw new RangeError(`${name} must be a finite non-negative number of seconds`);
	}
}

function requireReferenceClock(clock: PumpReferenceClock): void {
	requireClockSeconds(clock.outputLatencySeconds, 'Reference output latency');
	requireClockSeconds(clock.clockOffsetSeconds, 'Reference clock offset');
}

export class QUICMediaPump {
	private core: ClientCoreModule | null = null;
	private coreFailure: string | null = null;
	private readonly reportedFaults = new Set<string>();
	private coreLoad: Promise<ClientCoreModule> | null = null;
	private readonly milestones = new Set<MediaMilestone>();
	private connection: MediaConnection | null = null;
	private readonly uplinkTargets = new Map<string, number>();
	private early: EarlyTransport | null = null;
	private readonly closingTransports = new Set<Promise<WebTransportCloseInfo>>();
	private standby: PumpStandbyRequest | null = null;
	private connecting = false;
	private destroyed = false;
	private pumpWake: MessageChannel | null = null;
	private pumpWakeConnection: MediaConnection | null = null;
	private readonly batch = new TransmitBatch(TRANSMIT_BATCH_BYTES, TRANSMIT_BATCH_RECORDS);
	private readonly hostStats = createHostStats();
	private microphone: MicrophonePublisher | null = null;
	private reference: ReferenceTap | null = null;
	private outputLatency: Micros = 0;
	private noiseMode: NsMode = NsMode.OFF;
	private noiseGeneration = 0;
	private noiseFallbackReported: {readonly generation: number; readonly active: boolean} | null = null;
	private deepFilterPendingReported: {readonly generation: number; readonly pending: boolean} | null = null;
	private assets: ClientCoreAssets | null = null;
	private deepFilterModel: ClientCoreDeepFilterModel | null = null;
	private deepFilterLoad: Promise<void> | null = null;
	private deepFilterArchive: Uint8Array | null = null;
	private deepFilterBuildTimer: number | null = null;
	private callReleased = false;
	private membersExpected = true;
	private readonly inputGain = new InputGainStage();
	private micTest: MicTestStage | null = null;
	private micTestGeneration = 0;
	private nextPlayoutReferenceStamp = 0;
	private readonly playout = new RemotePlayout({onReferenceFrame: (frame) => this.pushPlayoutReference(frame)});
	private readonly remoteVideo: RemoteVideoWorkerClient;
	private remoteVideoCounters: Readonly<RemoteVideoDecodingStats> = createRemoteVideoDecodingStats();
	private readonly localVideo: LocalVideoPublishing;
	private screenAudio: ScreenAudioPublisher | null = null;
	private micGate: PumpMicGate = {published: false, selfMuted: true, speakingIntent: false};
	private roomDtx = false;
	private opusSettings: OpusSettings = DEFAULT_OPUS_SETTINGS;
	private selfDeaf = false;
	private screenAudioMuted = false;
	private receiveOnly = false;
	private publishGeneration = 0;

	constructor(private readonly env: MediaPumpEnvironment) {
		this.remoteVideo = new RemoteVideoWorkerClient({
			start: this.env.startRemoteVideo,
			animationFrames: this.env.animationFrames ?? null,
			epochOffsetMicros: this.env.epochOffsetMicros,
			post: (event) => this.post(event),
			requestKeyframe: (key, track) =>
				this.reportCoreInput(
					this.withSession((session) => session.decoderNeedsKeyframe(peerConnection(key), track, this.env.now())),
				),
			decoded: (key, track, width, height, timing) => this.remoteVideoDecoded(key, track, width, height, timing),
			dropped: (key, track, frames) =>
				this.reportCoreInput(
					this.withSession((session) => session.videoFramesDropped(peerConnection(key), track, frames)),
				),
		});
		this.localVideo = new LocalVideoPublishing({
			media: this.env.media,
			now: () => this.env.now(),
			scheduler: this.env.scheduler,
			stats: this.hostStats,
			output: {
				grants: () => this.connection?.localGrants ?? null,
				pushVideoFrame: (frame) => this.pushLocalVideo(frame),
				setCameraBackup: (rung) => this.reportCoreInput(this.withSession((session) => session.setCameraBackup(rung))),
				videoPublished: (track, published) => {
					if (this.connection != null) {
						this.reportCoreInput(this.withSession((session) => session.setVideoPublished(track, published)));
					}
				},
				encoderConfigured: (track, layer, settings) =>
					this.reportCoreInput(this.withSession((session) => session.encoderConfigured(track, layer, settings))),
			},
			post: (event) => this.post(event),
			warn: (operation, error) => this.warn(operation, error),
		});
	}

	async prewarm(assets: ClientCoreAssets, deepFilter: boolean): Promise<void> {
		const core = await this.ensureCore(assets).catch(() => null);
		if (this.destroyed) {
			return;
		}
		const ok = core != null;
		this.post({kind: MediaPumpEventKind.PREWARMED, ok});
		core?.prewarmDave();
		if (ok && deepFilter) {
			this.ensureDeepFilterModel(NsMode.DEEP_FILTER);
		}
	}

	async earlyConnect(request: PumpEarlyConnectRequest): Promise<void> {
		if (this.destroyed || this.connecting || this.connection != null || this.early != null) {
			return;
		}
		let binding: Uint8Array;
		let transport: WebTransport;
		try {
			binding = decodeEarlyMediaBinding(request.binding);
			transport = this.env.media.createWebTransport(
				request.quicUrl,
				buildTransportOptions(request.quicTlsAuthentication),
			);
		} catch {
			return;
		}
		let settle: (ready: boolean) => void = () => {};
		const settled = new Promise<boolean>((resolve) => {
			settle = resolve;
		});
		const early = new EarlyTransport(request.quicUrl, transport, settled);
		this.early = early;
		const closed = (): void => {
			early.closed = true;
		};
		transport.closed.then(closed, closed);
		const core = this.ensureCore(request.assets);
		core.catch(() => {});
		try {
			await transport.ready;
			const control = await transport.createBidirectionalStream();
			const setup = (await core).earlyClientSetup(binding, new TextEncoder().encode(request.voiceToken));
			const writer = control.writable.getWriter();
			early.control = control;
			early.controlWriter = writer;
			await writer.write(setup);
		} catch {
			settle(false);
			this.closeEarlyTransport(early);
			return;
		}
		const ready = !early.closed && !early.discarded;
		settle(ready);
		if (ready) {
			this.post({kind: MediaPumpEventKind.MEDIA_MILESTONE, milestone: MediaMilestone.EARLY_DIALLED, family: null});
		}
	}

	private takeEarly(request: PumpConnectRequest): EarlyTransport | null {
		const early = this.early;
		this.early = null;
		if (early == null) {
			return null;
		}
		const node = mediaNode(early.quicUrl);
		if (node != null && node === mediaNode(request.quicUrl)) {
			return early;
		}
		this.discardEarly(early);
		this.postEarlyMilestone(MediaMilestone.EARLY_REFUSED);
		return null;
	}

	private discardEarly(early: EarlyTransport): void {
		if (early.discarded) {
			return;
		}
		early.discarded = true;
		if (this.early === early) {
			this.early = null;
		}
		this.closeEarlyTransport(early);
	}

	private closeEarlyTransport(early: EarlyTransport): void {
		if (early.closed) {
			return;
		}
		early.closed = true;
		early.controlWriter?.releaseLock();
		early.controlWriter = null;
		this.retireWebTransport(early.transport, {closeCode: 0, reason: ''});
	}

	private retireWebTransport(transport: WebTransport, info: WebTransportCloseInfo): void {
		const {closed} = transport;
		this.closingTransports.add(closed);
		const settled = (): void => {
			this.closingTransports.delete(closed);
		};
		closed.then(settled, settled);
		try {
			transport.close(info);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.WEB_TRANSPORT_CLOSE, error);
		}
	}

	private postEarlyMilestone(milestone: MediaMilestone): void {
		if (!this.destroyed) {
			this.post({kind: MediaPumpEventKind.MEDIA_MILESTONE, milestone, family: null});
		}
	}

	async connect(request: PumpConnectRequest): Promise<void> {
		if (this.destroyed || this.connecting || this.connection != null) {
			this.postConnectFailed(ErrorDiagnosticType.ERROR);
			return;
		}
		this.connecting = true;
		this.milestones.clear();
		this.receiveOnly = request.receiveOnly;
		this.publishGeneration = request.publishGeneration;
		if (request.selfDeaf !== undefined) this.setSelfDeaf(request.selfDeaf);
		let connection: MediaConnection | null = null;
		let path: MediaPath | null = null;
		try {
			const connectToken = decodeVoiceConnectToken(request.connectToken);
			const core = await this.ensureCore(request.assets);
			if (this.destroyed) {
				return;
			}
			const identity = await this.prepareIdentity(core, request);
			if (this.destroyed) {
				identity?.free();
				return;
			}
			path = this.openConnection(core, request, connectToken, identity);
			connection = this.connection;
			this.post({kind: MediaPumpEventKind.SESSION_OPENED});
			if (connection != null) {
				await this.establish(connection, path);
			}
		} catch (error) {
			this.coreStoppedBy(error);
			if (connection != null && path != null && connection === this.connection) {
				this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
			} else if (connection == null) {
				this.postConnectFailed(getErrorDiagnosticType(error));
			}
		} finally {
			this.connecting = false;
			this.buildDeepFilterModel();
		}
	}

	private async prepareIdentity(
		core: ClientCoreModule,
		request: PumpConnectRequest,
	): Promise<ClientCoreIdentity | null> {
		if (request.mediaProtection === MediaProtection.TRANSPORT) {
			return null;
		}
		const identity = await core.prepareIdentity({
			identityOwnerKey: request.identityOwnerKey,
			persistence: request.identityPersistence,
			staticClientSessionId: request.staticClientSessionId,
		});
		if (!this.destroyed) {
			this.post({
				kind: MediaPumpEventKind.DAVE_LOCAL_IDENTITY,
				publicKey: identity.publicKey,
				persistentPublicKey: identity.persistentPublicKey,
			});
		}
		return identity;
	}

	setReceiveOnly(receiveOnly: boolean, generation: number): void {
		if (!Number.isSafeInteger(generation) || generation <= this.publishGeneration) {
			this.warn(
				MediaPumpWarningOperation.RECEIVE_ONLY,
				new RangeError('Media pump refuses a receive-only change that is not newer than the last one'),
			);
			return;
		}
		this.publishGeneration = generation;
		this.receiveOnly = receiveOnly;
		if (receiveOnly) {
			this.unpublishMicrophone();
			this.unpublishScreenAudio();
			this.localVideo.destroy();
		}
		const connection = this.connection;
		if (connection == null || connection.released) {
			return;
		}
		this.reportCoreInput(connection.session.setReceiveOnly(receiveOnly, generation));
		this.pump(connection);
	}

	private refuseWhileReceiveOnly(release: () => void): boolean {
		if (!this.receiveOnly) {
			return false;
		}
		release();
		this.warn(
			MediaPumpWarningOperation.RECEIVE_ONLY,
			new Error('Media pump refuses publishing while the session is receive-only'),
		);
		return true;
	}

	private ensureCore(assets: ClientCoreAssets): Promise<ClientCoreModule> {
		this.assets = assets;
		if (this.coreFailure != null) {
			return Promise.reject(new Error(`libfluxvoice failed: ${this.coreFailure}`));
		}
		if (this.coreLoad != null) {
			return this.coreLoad;
		}
		const loading = this.env.loadCore(assets).then(
			(core) => {
				this.core = core;
				core.onPanic((report) => this.corePanicked(report));
				return core;
			},
			(error: unknown) => {
				if (this.coreLoad === loading) {
					this.coreLoad = null;
				}
				throw error;
			},
		);
		this.coreLoad = loading;
		return loading;
	}

	private openConnection(
		core: ClientCoreModule,
		request: PumpConnectRequest,
		connectToken: Uint8Array,
		identity: ClientCoreIdentity | null,
	): MediaPath {
		let created: ClientCoreSession | null = null;
		const session = core.createSession(
			{
				onDaveEffects: (apply) => {
					const connection = this.connection;
					if (created == null || connection?.session !== created) {
						return;
					}
					apply(this.env.now());
					this.pump(connection);
				},
				mediaProtection: request.mediaProtection,
				identity,
				receiveOnly: this.receiveOnly,
				publishGeneration: this.publishGeneration,
				connectToken,
				advertisedCapabilities: request.mediaCapabilities,
				localUserId: BigInt(request.localKey.userId),
				connectionId: request.localKey.sessionId,
				identityOwnerKey: request.identityOwnerKey,
				localSsrcs: request.localSsrcs,
				localGrants: request.localGrants,
			},
			this.env.now(),
		);
		created = session;
		const early = this.takeEarly(request);
		let transport: WebTransport;
		try {
			transport =
				early?.transport ??
				this.env.media.createWebTransport(request.quicUrl, buildTransportOptions(request.quicTlsAuthentication));
		} catch (error) {
			session.free();
			throw error;
		}
		const connection = new MediaConnection(session, request, urlOrigin(request.quicUrl), request.localGrants);
		if (request.mediaProtection === MediaProtection.TRANSPORT) {
			this.markKeyed(connection);
		}
		const path = new MediaPath(session.primarySlot(), transport, early, {
			quicUrl: request.quicUrl,
			quicTlsAuthentication: request.quicTlsAuthentication,
			setup: null,
		});
		connection.paths.set(path.slot, path);
		this.connection = connection;
		session.setAudioDtx(this.microphoneDtx(), this.env.now());
		for (const track of this.localVideo.publishedTracks()) {
			this.reportCoreInput(session.setVideoPublished(track, true));
		}
		this.uplinkTargets.clear();
		if (this.microphone != null) {
			this.microphone.resumePending = true;
		}
		this.watchTransport(connection, path);
		this.pump(connection);
		return path;
	}

	private watchTransport(connection: MediaConnection, path: MediaPath): void {
		const {transport, generation} = path;
		const current = (): boolean => path.generation === generation && !path.released;
		transport.closed.then(
			(info) => {
				if (current() && !(path.early != null && path.awaitingReady)) {
					this.transportClosed(connection, path, transportEndFromClose(info));
				}
			},
			() => {
				if (current() && !path.awaitingReady) {
					this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
				}
			},
		);
	}

	private establish(connection: MediaConnection, path: MediaPath): Promise<void> {
		if (path.early != null) {
			return this.establishEarly(connection, path, path.early);
		}
		return path.dial.setup == null ? this.establishFresh(connection, path) : this.establishDialled(connection, path);
	}

	private async establishEarly(connection: MediaConnection, path: MediaPath, early: EarlyTransport): Promise<void> {
		const ready = await early.settled;
		if (connection !== this.connection || connection.released || path.released || path.early !== early) {
			return;
		}
		const control = early.control;
		const controlWriter = early.controlWriter;
		if (!ready || early.closed || control == null || controlWriter == null) {
			this.redial(connection, path);
			return;
		}
		path.awaitingReady = false;
		const {transport} = path;
		this.prepareDatagrams(path);
		path.controlWriter = controlWriter;
		early.controlWriter = null;
		connection.session.onEarlyConnected(
			{maxDatagramSize: transport.datagrams.maxDatagramSize, kind: TransportKind.WEB_TRANSPORT},
			this.env.now(),
		);
		this.postEarlyMilestone(MediaMilestone.EARLY_ADOPTED);
		this.pump(connection);
		this.startReading(connection, path, control);
	}

	private redial(connection: MediaConnection, path: MediaPath): void {
		const early = path.early;
		path.early = null;
		path.generation += 1;
		this.postEarlyMilestone(MediaMilestone.EARLY_REFUSED);
		this.dropTransportStreams(path);
		if (early != null) {
			this.discardEarly(early);
		}
		path.awaitingReady = true;
		path.transportClosing = false;
		try {
			path.transport = this.env.media.createWebTransport(
				path.dial.quicUrl,
				buildTransportOptions(path.dial.quicTlsAuthentication),
			);
		} catch {
			path.awaitingReady = false;
			this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
			return;
		}
		this.watchTransport(connection, path);
		this.establishFresh(connection, path).catch((error: unknown) => {
			if (!this.coreStoppedBy(error) && connection === this.connection) {
				this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
			}
		});
	}

	private dropTransportStreams(path: MediaPath): void {
		for (const reader of path.readers) {
			reader.cancel().catch(() => {});
		}
		path.readers.clear();
		for (const reader of path.incomingKeyframes.values()) {
			this.cancelIncomingKeyframeStream(reader);
		}
		path.incomingKeyframes.clear();
		path.datagramWriter?.releaseLock();
		path.datagramWriter = null;
		path.controlWriter?.releaseLock();
		path.controlWriter = null;
	}

	private prepareDatagrams(path: MediaPath): void {
		const {transport} = path;
		transport.datagrams.incomingHighWaterMark = DATAGRAM_BUFFERED_MAX;
		transport.datagrams.incomingMaxAge = DATAGRAM_INCOMING_MAX_AGE_MS;
		this.applyOutgoingMaxAge(path, outgoingDatagramMaxAgeMs(path.rttMs));
		this.sizeOutgoingDatagrams(path);
		path.datagramWriter = transport.datagrams.writable.getWriter();
	}

	private applyPathRtt(path: MediaPath, rttMs: number): void {
		path.rttMs = rttMs;
		if (path.awaitingReady || path.released) {
			return;
		}
		this.applyOutgoingMaxAge(path, outgoingDatagramMaxAgeMs(rttMs));
	}

	private applyOutgoingMaxAge(path: MediaPath, maxAgeMs: number): void {
		path.datagramWrites.setOutgoingMaxAge(maxAgeMs);
		if (path.transport.datagrams.outgoingMaxAge !== maxAgeMs) {
			path.transport.datagrams.outgoingMaxAge = maxAgeMs;
		}
	}

	private sizeOutgoingDatagrams(path: MediaPath): void {
		path.datagramWrites.rateWindow = outgoingDatagramHighWaterMark(this.uplinkTargetBps());
		this.syncOutgoingHighWaterMark(path);
	}

	private syncOutgoingHighWaterMark(path: MediaPath): void {
		const highWaterMark = path.datagramWrites.transportHighWaterMark();
		if (path.transport.datagrams.outgoingHighWaterMark !== highWaterMark) {
			path.transport.datagrams.outgoingHighWaterMark = highWaterMark;
		}
	}

	private uplinkTargetBps(): number {
		if (this.uplinkTargets.size === 0) {
			return UPLINK_INITIAL_BPS;
		}
		let total = 0;
		for (const bps of this.uplinkTargets.values()) {
			total += bps;
		}
		return total;
	}

	private pathCurrent(connection: MediaConnection, path: MediaPath, generation: number): boolean {
		return connection === this.connection && !connection.released && !path.released && path.generation === generation;
	}

	private async establishFresh(connection: MediaConnection, path: MediaPath): Promise<void> {
		const {transport, generation} = path;
		try {
			await transport.ready;
		} catch {
			this.readyRejected(connection, path);
			return;
		}
		if (path.generation !== generation) {
			return;
		}
		path.awaitingReady = false;
		if (!this.pathCurrent(connection, path, generation)) {
			return;
		}
		this.prepareDatagrams(path);
		const control = await transport.createBidirectionalStream();
		if (!this.pathCurrent(connection, path, generation)) {
			await control.writable.abort();
			return;
		}
		path.controlWriter = control.writable.getWriter();
		connection.session.onConnected(
			{maxDatagramSize: transport.datagrams.maxDatagramSize, kind: TransportKind.WEB_TRANSPORT},
			this.env.now(),
		);
		this.pump(connection);
		this.startReading(connection, path, control);
	}

	private async establishDialled(connection: MediaConnection, path: MediaPath): Promise<void> {
		const {transport, generation} = path;
		const setup = path.dial.setup;
		if (setup == null) {
			return;
		}
		try {
			await transport.ready;
		} catch {
			this.readyRejected(connection, path);
			return;
		}
		if (path.generation !== generation) {
			return;
		}
		path.awaitingReady = false;
		if (!this.pathCurrent(connection, path, generation)) {
			return;
		}
		this.prepareDatagrams(path);
		const control = await transport.createBidirectionalStream();
		if (!this.pathCurrent(connection, path, generation)) {
			await control.writable.abort();
			return;
		}
		const writer = control.writable.getWriter();
		path.controlWriter = writer;
		await writer.write(setup);
		if (!this.pathCurrent(connection, path, generation)) {
			return;
		}
		connection.session.onPathConnected(
			path.slot,
			{maxDatagramSize: transport.datagrams.maxDatagramSize, kind: TransportKind.WEB_TRANSPORT},
			this.env.now(),
		);
		this.pump(connection);
		this.startReading(connection, path, control);
	}

	private startReading(connection: MediaConnection, path: MediaPath, control: WebTransportBidirectionalStream): void {
		const {transport, generation, slot} = path;
		const {session} = connection;
		this.readChunks(connection, path, control.readable.getReader(), (chunk) =>
			session.onPathControlBytes(slot, chunk, this.env.now()),
		).then(() => {
			if (path.generation === generation && !path.released) {
				this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
			}
		});
		void this.readChunks(
			connection,
			path,
			transport.datagrams.readable.getReader(),
			(datagram) => {
				this.hostStats.datagramBytesReceived += datagram.byteLength;
				session.onPathDatagram(slot, datagram, this.env.now());
			},
			() => this.afterDatagram(connection),
		);
		void this.acceptKeyframeStreams(connection, path);
	}

	private async readChunks(
		connection: MediaConnection,
		path: MediaPath,
		reader: ReadableStreamDefaultReader<Uint8Array>,
		onChunk: (chunk: Uint8Array) => void,
		afterChunk: () => void = () => this.pump(connection),
	): Promise<void> {
		const {generation} = path;
		path.readers.add(reader);
		try {
			for (;;) {
				const {value, done} = await reader.read();
				if (!this.pathCurrent(connection, path, generation) || done) {
					return;
				}
				if (value.byteLength > 0) {
					onChunk(value);
					afterChunk();
				}
			}
		} catch (error) {
			this.coreCallFailed(error);
		} finally {
			path.readers.delete(reader);
		}
	}

	private async acceptKeyframeStreams(connection: MediaConnection, path: MediaPath): Promise<void> {
		const {generation} = path;
		const reader = path.transport.incomingUnidirectionalStreams.getReader();
		path.readers.add(reader);
		try {
			for (;;) {
				const {value, done} = await reader.read();
				if (!this.pathCurrent(connection, path, generation) || done) {
					return;
				}
				this.startIncomingKeyframeStream(connection, path, value);
			}
		} catch {
			return;
		} finally {
			path.readers.delete(reader);
		}
	}

	private startIncomingKeyframeStream(
		connection: MediaConnection,
		path: MediaPath,
		stream: ReadableStream<Uint8Array>,
	): void {
		if (path.incomingKeyframes.size >= INCOMING_KEYFRAME_STREAMS_MAX) {
			this.cancelIncomingKeyframeStream(stream.getReader());
			return;
		}
		const id = path.nextIncomingKeyframeId;
		path.nextIncomingKeyframeId = id === KEYFRAME_STREAM_ID_MAX ? 0 : id + 1;
		const reader = stream.getReader();
		path.incomingKeyframes.set(id, reader);
		void this.readKeyframeStream(connection, path, id, reader);
	}

	private async readKeyframeStream(
		connection: MediaConnection,
		path: MediaPath,
		id: number,
		reader: ReadableStreamDefaultReader<Uint8Array>,
	): Promise<void> {
		const {session} = connection;
		const {slot} = path;
		try {
			for (;;) {
				const {value, done} = await reader.read();
				if (connection !== this.connection || path.released || path.incomingKeyframes.get(id) !== reader) {
					return;
				}
				if (done) {
					path.incomingKeyframes.delete(id);
					session.onPathKeyframeStream(slot, id, new Uint8Array(0), true, this.env.now());
					this.pump(connection);
					return;
				}
				session.onPathKeyframeStream(slot, id, value, false, this.env.now());
				this.pump(connection);
			}
		} catch (error) {
			if (this.coreCallFailed(error)) {
				return;
			}
			if (path.incomingKeyframes.get(id) === reader) {
				path.incomingKeyframes.delete(id);
			}
		}
	}

	private cancelIncomingKeyframeStream(reader: ReadableStreamDefaultReader<Uint8Array>): void {
		cancelKeyframeStreamWithDeadline({
			scheduler: this.env.scheduler,
			target: reader,
			reason: new Error('WebTransport keyframe stream stopped'),
		}).catch((error: unknown) => this.warn(MediaPumpWarningOperation.KEYFRAME_STREAM, error));
	}

	reportFault(error: unknown): void {
		const trapped = isWasmTrap(error);
		if (trapped && this.coreFailure != null) {
			return;
		}
		const failedAllocationBytes = trapped ? this.takeFailedAllocationBytes() : null;
		if (failedAllocationBytes != null) {
			this.stopCoreForFault(error, failedAllocationBytes);
			return;
		}
		const fault = describeWorkerFault(error, this.coreMemoryBytes(), null);
		const key = faultKey(fault);
		if (this.reportedFaults.has(key) || this.reportedFaults.size >= WORKER_FAULT_REPORTS_MAX) {
			return;
		}
		this.reportedFaults.add(key);
		this.post({kind: MediaPumpEventKind.WORKER_FAULT, fault, coreStopped: false});
	}

	private coreStoppedBy(error: unknown): boolean {
		if (!isWasmTrap(error)) {
			return false;
		}
		this.reportFault(error);
		return this.coreFailure != null;
	}

	private coreCallFailed(error: unknown): boolean {
		if (!isWasmTrap(error)) {
			return false;
		}
		if (this.coreFailure == null) {
			this.stopCoreForFault(error, this.takeFailedAllocationBytes());
		}
		return true;
	}

	private stopCoreForFault(error: unknown, failedAllocationBytes: number | null): void {
		const fault = describeWorkerFault(error, this.coreMemoryBytes(), failedAllocationBytes);
		this.stopCore(fault.message ?? fault.kind, {kind: MediaPumpEventKind.WORKER_FAULT, fault, coreStopped: true});
	}

	private coreMemoryBytes(): number | null {
		return this.core?.wasmMemoryBytes() ?? null;
	}

	private takeFailedAllocationBytes(): number | null {
		const bytes = this.core?.takeFailedAllocationBytes() ?? 0;
		return bytes > 0 ? bytes : null;
	}

	reportSecurityPolicyViolation(effectiveDirective: string, blockedURI: string, disposition: string): void {
		const connection = this.connection;
		const path = connection?.paths.get(connection.session.primarySlot());
		if (
			connection == null ||
			path == null ||
			path.dial.setup != null ||
			!path.awaitingReady ||
			effectiveDirective !== CSP_CONNECT_DIRECTIVE ||
			disposition !== CSP_ENFORCE_DISPOSITION
		) {
			return;
		}
		if (connection.origin != null && urlOrigin(blockedURI) === connection.origin) {
			connection.cspBlocked = true;
		}
	}

	private readyRejected(connection: MediaConnection, path: MediaPath): void {
		if (path.dial.setup != null || connection.cspBlocked) {
			path.awaitingReady = false;
			this.transportClosed(connection, path, TransportEnd.MEDIA_UNREACHABLE);
			return;
		}
		this.env.scheduler.setTimeout(() => {
			path.awaitingReady = false;
			this.transportClosed(connection, path, TransportEnd.MEDIA_UNREACHABLE);
		}, CSP_VIOLATION_GRACE_MS);
	}

	private transportClosed(connection: MediaConnection, path: MediaPath, end: TransportEnd): void {
		if (connection !== this.connection || connection.released || path.released) {
			return;
		}
		const {session} = connection;
		if (path.early != null && session.onEarlyTransportLost(this.env.now())) {
			this.redial(connection, path);
			return;
		}
		const primary = session.primarySlot();
		const detached = connection.detachedSlot === path.slot;
		session.onPathClosed(path.slot, end, this.env.now());
		if (path.slot !== primary || detached) {
			this.releasePath(connection, path);
		}
		this.pump(connection);
	}

	private corePanicked(report: string): void {
		if (this.coreFailure != null) {
			return;
		}
		this.stopCore(report, {kind: MediaPumpEventKind.CORE_PANICKED, report, coreMemoryBytes: this.coreMemoryBytes()});
	}

	private stopCore(failure: string, event: PumpEvent): void {
		this.coreFailure = failure;
		this.core = null;
		this.deepFilterModel = null;
		this.deepFilterArchive = null;
		this.cancelDeepFilterBuild();
		this.post(event);
		if (this.connection != null) {
			this.releaseConnection(this.connection);
		}
		this.unpublishMicrophone();
		if (this.micTestGeneration !== 0) {
			this.failMicTest(this.micTestGeneration, new Error(`libfluxvoice failed: ${failure}`));
		}
	}

	private afterDatagram(connection: MediaConnection): void {
		connection.datagramsSincePump += 1;
		if (connection.datagramsSincePump >= DATAGRAMS_PER_PUMP_MAX) {
			this.pump(connection);
			return;
		}
		this.schedulePump(connection);
	}

	private schedulePump(connection: MediaConnection): void {
		const pending = this.pumpWakeConnection !== null;
		this.pumpWakeConnection = connection;
		if (pending) {
			return;
		}
		const wake = this.pumpWake ?? this.openPumpWake();
		wake.port2.postMessage(null);
	}

	private openPumpWake(): MessageChannel {
		const wake = new MessageChannel();
		wake.port1.onmessage = () => {
			const connection = this.pumpWakeConnection;
			this.pumpWakeConnection = null;
			if (connection !== null) {
				this.pump(connection);
			}
		};
		this.pumpWake = wake;
		return wake;
	}

	private closePumpWake(): void {
		this.pumpWakeConnection = null;
		this.pumpWake?.port1.close();
		this.pumpWake?.port2.close();
		this.pumpWake = null;
	}

	private pump(connection: MediaConnection): void {
		if (connection !== this.connection || connection.released || this.coreFailure != null) {
			return;
		}
		if (connection.pumping) {
			connection.repump = true;
			return;
		}
		connection.pumping = true;
		try {
			do {
				connection.repump = false;
				connection.datagramsSincePump = 0;
				this.drainTransmits(connection);
				this.drainEvents(connection);
			} while (connection.repump && connection === this.connection && !connection.released);
		} finally {
			connection.pumping = false;
		}
		if (connection === this.connection && !connection.released) {
			this.armTimer(connection);
		}
	}

	private drainTransmits(connection: MediaConnection): void {
		for (const path of connection.paths.values()) {
			this.drainPathTransmits(connection, path);
		}
	}

	private drainPathTransmits(connection: MediaConnection, path: MediaPath): void {
		const {batch} = this;
		for (;;) {
			if (path.released || connection.released) {
				return;
			}
			batch.reset();
			const now = this.env.now();
			this.syncOutgoingHighWaterMark(path);
			connection.session.setPathDatagramRoom(path.slot, path.datagramWrites.room(now));
			connection.session.setPathWriteBacklog(path.slot, path.datagramWrites.oldestAge(now));
			const count = connection.session.pollPathTransmits(path.slot, batch);
			for (let index = 0; index < count; index += 1) {
				const record = batch.records[index];
				if (record != null) {
					this.sendTransmit(connection, path, record);
				}
			}
			if (count === 0) {
				return;
			}
		}
	}

	private sendTransmit(connection: MediaConnection, path: MediaPath, record: TransmitRecord): void {
		switch (record.kind) {
			case TransmitKind.DATAGRAM:
				this.sendDatagram(connection, path, record);
				return;
			case TransmitKind.CONTROL:
				this.writeControl(connection, path, this.batch.payload(record));
				return;
			case TransmitKind.OPEN_KEYFRAME_STREAM:
				this.openKeyframeStream(path, record.id, record.sendOrder);
				return;
			case TransmitKind.KEYFRAME_CHUNK:
				this.writeKeyframeChunk(path, record.id, this.batch.payload(record), record.fin);
				return;
			case TransmitKind.STOP_KEYFRAME_STREAM:
				this.stopIncomingKeyframeStream(path, record.id);
				return;
			case TransmitKind.CLOSE:
				this.closeTransport(path, record.code, this.batch.payload(record));
				return;
		}
	}

	private sendDatagram(connection: MediaConnection, path: MediaPath, record: TransmitRecord): void {
		const writer = path.datagramWriter;
		const now = this.env.now();
		const writes = path.datagramWrites;
		if (writer == null || !(record.realtime ? writes.admitsRealtime(now) : writes.admitsPaced())) {
			this.hostStats.datagramsDroppedFull += 1;
			connection.session.reportPathSendFailure(path.slot, SendError.FULL);
			return;
		}
		const payload = this.batch.payload(record);
		this.hostStats.datagramBytesSent += payload.byteLength;
		writes.started(now, record.realtime);
		writer.write(payload).then(
			() => this.datagramSettled(connection, path),
			() => {
				this.hostStats.datagramWriteFailures += 1;
				this.datagramSettled(connection, path);
			},
		);
	}

	private datagramSettled(connection: MediaConnection, path: MediaPath): void {
		if (path.datagramWrites.settled(this.env.now())) {
			this.pump(connection);
		}
	}

	private writeControl(connection: MediaConnection, path: MediaPath, bytes: Uint8Array): void {
		const writer = path.controlWriter;
		if (writer == null) {
			this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
			return;
		}
		writer.write(bytes).catch((error: unknown) => {
			this.warn(MediaPumpWarningOperation.WEB_TRANSPORT_CONTROL_WRITE, error);
			this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
		});
	}

	private openKeyframeStream(path: MediaPath, id: number, sendOrder: number): void {
		const writer = path.transport.createUnidirectionalStream({sendOrder}).then((stream) => stream.getWriter());
		path.outgoingKeyframes.set(id, {writer, tail: writer.then(() => {})});
	}

	private writeKeyframeChunk(path: MediaPath, id: number, bytes: Uint8Array, fin: boolean): void {
		const stream = path.outgoingKeyframes.get(id);
		if (stream == null) {
			return;
		}
		if (fin) {
			path.outgoingKeyframes.delete(id);
		}
		stream.tail = stream.tail
			.then(async () => {
				const writer = await stream.writer;
				await writer.write(bytes);
				if (fin) {
					await writer.close();
				}
			})
			.catch((error: unknown) => {
				path.outgoingKeyframes.delete(id);
				this.abortKeyframeStream(stream, error);
			});
	}

	private abortKeyframeStream(stream: OutgoingKeyframeStream, reason: unknown): void {
		stream.writer
			.then((writer) => writer.abort(reason))
			.catch((error: unknown) => this.warn(MediaPumpWarningOperation.KEYFRAME_STREAM, error));
	}

	private stopIncomingKeyframeStream(path: MediaPath, id: number): void {
		const reader = path.incomingKeyframes.get(id);
		if (reader == null) {
			return;
		}
		path.incomingKeyframes.delete(id);
		this.cancelIncomingKeyframeStream(reader);
	}

	private closeTransport(path: MediaPath, code: number, reason: Uint8Array): void {
		if (path.transportClosing) {
			return;
		}
		path.transportClosing = true;
		this.retireWebTransport(path.transport, {closeCode: code, reason: TRANSMIT_CLOSE_REASONS.decode(reason)});
	}

	private armTimer(connection: MediaConnection): void {
		const deadline = connection.session.pollTimeout();
		const now = this.env.now();
		const pending = connection.timer;
		if (pending != null) {
			if (deadline != null && (pending.deadline === deadline || (pending.deadline <= now && deadline <= now))) {
				return;
			}
			this.env.scheduler.clearTimeout(pending.id);
			connection.timer = null;
		}
		if (deadline == null) {
			this.expectObservation(connection, Number.POSITIVE_INFINITY);
			return;
		}
		const delayMs = Math.max(0, Math.ceil((deadline - now) / 1_000));
		this.expectObservation(connection, now + delayMs * 1_000);
		const id = this.env.scheduler.setTimeout(() => {
			connection.timer = null;
			if (connection !== this.connection || connection.released) {
				return;
			}
			connection.session.onTimeout(this.env.now());
			this.pump(connection);
		}, delayMs);
		connection.timer = {id, deadline};
	}

	private expectObservation(connection: MediaConnection, at: Micros): void {
		for (const path of connection.paths.values()) {
			path.datagramWrites.expectObservation(at);
		}
	}

	private drainEvents(connection: MediaConnection): void {
		for (;;) {
			if (connection !== this.connection || connection.released) {
				break;
			}
			const event = connection.session.pollEvent();
			if (event == null) {
				break;
			}
			this.handleEvent(connection, event);
		}
		this.playout.flush();
	}

	private handleEvent(connection: MediaConnection, event: SessionEvent): void {
		switch (event.kind) {
			case 'connected':
				connection.connected = true;
				this.syncAudioCeilings();
				this.post({kind: MediaPumpEventKind.CONNECTED});
				return;
			case 'ended':
				this.endConnection(connection, event.end);
				return;
			case 'audioFrame':
				this.hostStats.remoteAudioFrames += 1;
				this.handleRemoteAudioFrame(connection, event);
				return;
			case 'jitterFloor':
				this.playout.setJitterFloor(event.ms);
				return;
			case 'videoAccessUnit':
				if (event.keyframe) {
					this.reachMilestone(MediaMilestone.FIRST_VIDEO_KEYFRAME);
				}
				this.remoteVideo.decode({
					key: connection.participantKey(event.peer),
					track: event.track,
					codec: event.codec,
					data: event.data,
					keyframe: event.keyframe,
					rtpTimestamp: event.rtpTimestamp,
				});
				return;
			case 'targetBitrate':
				this.applyTargetBitrate(event.track, event.bps);
				return;
			case 'audioEncoder':
				this.applyOpusSettings({complexity: event.complexity, packetLossPerc: event.packetLossPerc, dtx: event.dtx});
				return;
			case 'keyframeRequest':
				this.localVideo.requestKeyframe(event.track, event.layer);
				return;
			case 'daveOutbound':
				this.post({kind: MediaPumpEventKind.DAVE_OUTBOUND, message: event.message});
				return;
			case 'epochAuthenticator':
				this.post({kind: MediaPumpEventKind.DAVE_EPOCH_AUTHENTICATOR, bytes: event.bytes});
				return;
			case 'streamPreviewSecret':
				this.post({
					kind: MediaPumpEventKind.DAVE_STREAM_PREVIEW_SECRET,
					epoch: event.epoch,
					secret: event.secret,
					membersAdded: event.membersAdded,
				});
				return;
			case 'peerIdentity':
				this.post({
					kind: MediaPumpEventKind.DAVE_PEER_IDENTITY,
					key: participantKey(event.peer),
					publicKey: event.publicKey,
				});
				return;
			case 'groupKeyed':
				this.post({kind: MediaPumpEventKind.DAVE_GROUP_KEYED});
				this.markKeyed(connection);
				return;
			case 'groupFailed':
				this.post({kind: MediaPumpEventKind.DAVE_GROUP_FAILED, reason: event.reason, detail: event.detail});
				return;
			case 'playoutDelay':
				this.applyPlayoutDelay(event.peer, event.track, event.audioMs, event.videoMs);
				return;
			case 'limitsAck':
				this.post({
					kind: MediaPumpEventKind.MEDIA_LIMITS_ACK,
					revision: Number(event.revision),
					applied: event.applied,
					layers: event.layers,
				});
				return;
			case 'encodeLimits':
				this.localVideo.setEncodeLimits(event.track, event.limits);
				return;
			case 'remoteVideoRefused':
				this.post({
					kind: MediaPumpEventKind.REMOTE_VIDEO_REFUSED,
					key: participantKey(event.peer),
					track: event.track,
					maxPixelCount: Number(event.maxPixelCount),
				});
				return;
			case 'remoteVideoRestored':
				this.post({
					kind: MediaPumpEventKind.REMOTE_VIDEO_RESTORED,
					key: participantKey(event.peer),
					track: event.track,
				});
				return;
			case 'receiveReports':
				this.post({kind: MediaPumpEventKind.RECEIVE_REPORTS, reports: event.reports});
				return;
			case 'receiveBudget':
				this.post({kind: MediaPumpEventKind.RECEIVE_BUDGET, budget: event.budget});
				return;
			case 'remoteVideoSinks': {
				const sinks = event.sinks.map((sink) => ({
					key: participantKey(sink.peer),
					track: sink.track,
					ssrc: sink.ssrc,
					state: sink.state,
					rid: sink.rid,
				}));
				this.remoteVideo.setSinks(sinks);
				this.post({kind: MediaPumpEventKind.REMOTE_VIDEO_SINKS, revision: Number(event.revision), sinks});
				return;
			}
			case 'stats': {
				this.applyPrimaryPathRtt(connection, event.stats.pathRttMs);
				const capture = this.microphone?.chain.stats() ?? null;
				const streams = event.streams.map(pumpStreamStats);
				this.hostStats.remoteAudioFramesLost = event.streams.reduce(
					(lost, stream) => (stream.layer === null ? lost + stream.framesConcealed : lost),
					0,
				);
				const session = event.stats;
				const videoSend = this.localVideo.sendStats();
				const host = {...this.hostStats};
				this.playout.requestStats((playout) => {
					if (connection !== this.connection || connection.released) {
						return;
					}
					this.reportAudioPlayoutDelays(connection);
					this.remoteVideo.stats(streams, (video, fresh) => {
						if (connection !== this.connection || connection.released) {
							return;
						}
						if (fresh) {
							this.applyRemoteVideoStats(connection, video);
						}
						this.post({
							kind: MediaPumpEventKind.STATS,
							stats: {
								session,
								streams,
								decodeDrops: video.decodeDrops,
								playout,
								videoRender: video.videoRender,
								videoSend,
								capture,
								host: {...host, ...this.remoteVideoCounters},
								screen: null,
							},
						});
					});
				});
				this.reportNoiseFallback(capture);
				this.reportDeepFilterPending(capture);
				return;
			}
			default:
				this.handleMoveEvent(connection, event);
		}
	}

	private handleMoveEvent(connection: MediaConnection, event: CoreMoveEvent): void {
		switch (event.kind) {
			case 'moveStatus':
				this.post({
					kind: MediaPumpEventKind.MOVE_STATUS,
					moveId: event.moveId,
					state: event.state,
					reason: event.reason,
					rttMs: event.rttMs,
					gapAudioMs: event.gapAudioMs,
					gapVideoMs: event.gapVideoMs,
					overlapMs: event.overlapMs,
				});
				return;
			case 'moveRequestTracks':
				this.post({kind: MediaPumpEventKind.MOVE_REQUEST_TRACKS, moveId: event.moveId, ssrcs: [...event.ssrcs]});
				return;
			case 'moveSourceSwitched':
				this.post({kind: MediaPumpEventKind.MOVE_SOURCE_SWITCHED, ssrc: event.ssrc});
				return;
			case 'movePayloadMismatch':
				this.post({kind: MediaPumpEventKind.MOVE_PAYLOAD_MISMATCH, ssrc: event.ssrc, video: event.video});
				return;
			case 'moveUplinkSwitched':
				this.post({kind: MediaPumpEventKind.MOVE_UPLINK_SWITCHED, track: event.track});
				return;
			case 'moveCompleted':
				connection.movingSlot = null;
				this.retirePaths(connection, event.primary);
				this.syncPathRtt(connection);
				this.post({kind: MediaPumpEventKind.MOVE_COMPLETED, moveId: event.moveId});
				return;
			case 'moveAborted':
				if (connection.movingSlot === event.slot) {
					connection.movingSlot = null;
				}
				this.retirePaths(connection, connection.session.primarySlot());
				this.syncPathRtt(connection);
				this.post({kind: MediaPumpEventKind.MOVE_ABORTED, moveId: event.moveId, reason: event.reason});
				return;
			case 'moveDetached': {
				const lost = connection.paths.get(event.slot);
				if (lost != null) {
					this.releasePath(connection, lost);
				}
				connection.detachedSlot = event.slot;
				this.dialStandby(connection);
				this.post({kind: MediaPumpEventKind.MOVE_DETACHED});
				return;
			}
			case 'moveReattached':
				connection.detachedSlot = null;
				this.post({kind: MediaPumpEventKind.MOVE_REATTACHED});
				return;
		}
	}

	private retirePaths(connection: MediaConnection, primary: PathSlot): void {
		for (const path of [...connection.paths.values()]) {
			if (path.slot === primary || path.slot === connection.movingSlot || path.releaseTimer != null) {
				continue;
			}
			if (path.awaitingReady) {
				this.transportClosed(connection, path, TransportEnd.CLOSED);
				continue;
			}
			path.releaseTimer = this.env.scheduler.setTimeout(() => {
				path.releaseTimer = null;
				if (!path.released && connection === this.connection) {
					this.transportClosed(connection, path, TransportEnd.CLOSED);
				}
			}, VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS);
		}
	}

	beginMove(request: PumpMoveRequest): void {
		const connection = this.connection;
		const core = this.core;
		if (connection == null || core == null || !connection.connected) {
			this.refuseMove(request.moveId, MOVE_REFUSED_NOT_CONNECTED);
			return;
		}
		if (request.nativeDesktop) {
			this.refuseMove(request.moveId, MOVE_REFUSED_NATIVE_TARGET);
			return;
		}
		let setup: Uint8Array;
		let slot: PathSlot;
		try {
			setup = core.earlyClientSetup(
				decodeEarlyMediaBinding(request.binding),
				new TextEncoder().encode(request.voiceToken),
			);
			slot = connection.session.beginMove(request.moveId, request.deadlineMs, this.env.now());
		} catch (error) {
			if (this.coreCallFailed(error)) {
				return;
			}
			this.refuseMove(request.moveId, error instanceof Error ? error.message : String(error));
			this.pump(connection);
			return;
		}
		connection.movingSlot = slot;
		this.dialPath(connection, slot, {
			quicUrl: request.quicUrl,
			quicTlsAuthentication: request.quicTlsAuthentication,
			setup,
		});
		this.syncPathRtt(connection);
	}

	bindMove(moveId: string, ready: CoreReadyMove): void {
		this.moveInput(moveId, (session) => session.bindMove(moveId, ready, this.env.now()));
	}

	switchMoveSignalling(moveId: string, lastSeq: number): void {
		this.moveInput(moveId, (session) => session.switchMoveSignalling(moveId, lastSeq, this.env.now()));
	}

	switchMoveTracks(moveId: string, tracks: ReadonlyArray<CoreMoveTrackSwitch>): void {
		this.moveInput(moveId, (session) => session.switchMoveTracks(moveId, tracks, this.env.now()));
	}

	cancelMove(moveId: string): void {
		this.moveInput(moveId, (session) => session.cancelMove(moveId, this.env.now()));
	}

	setStandby(standby: PumpStandbyRequest | null): void {
		this.standby = standby;
		const connection = this.connection;
		if (connection == null) {
			return;
		}
		connection.session.setStandby(standby != null);
		this.dialStandby(connection);
		this.pump(connection);
	}

	private moveInput(moveId: string, apply: (session: ClientCoreSession) => CoreInputError | null): void {
		const error = this.withSession(apply);
		if (error != null) {
			this.refuseMove(moveId, error);
		}
	}

	private refuseMove(moveId: string, error: string): void {
		this.post({kind: MediaPumpEventKind.MOVE_REFUSED, moveId, error});
	}

	private dialStandby(connection: MediaConnection): void {
		const slot = connection.detachedSlot;
		const standby = this.standby;
		const core = this.core;
		if (
			slot == null ||
			core == null ||
			standby?.quicUrl == null ||
			standby.quicTlsAuthentication == null ||
			connection.paths.has(slot)
		) {
			return;
		}
		let setup: Uint8Array;
		try {
			setup = core.earlyClientSetup(
				decodeEarlyMediaBinding(standby.binding),
				new TextEncoder().encode(standby.voiceToken),
			);
		} catch {
			this.reportCoreInput(MOVE_REFUSED_STANDBY_INVALID);
			return;
		}
		this.dialPath(connection, slot, {
			quicUrl: standby.quicUrl,
			quicTlsAuthentication: standby.quicTlsAuthentication,
			setup,
		});
	}

	private dialPath(connection: MediaConnection, slot: PathSlot, dial: PathDial): void {
		let transport: WebTransport;
		try {
			transport = this.env.media.createWebTransport(dial.quicUrl, buildTransportOptions(dial.quicTlsAuthentication));
		} catch {
			connection.session.onPathClosed(slot, TransportEnd.MEDIA_UNREACHABLE, this.env.now());
			this.pump(connection);
			return;
		}
		const path = new MediaPath(slot, transport, null, dial);
		connection.paths.set(slot, path);
		this.watchTransport(connection, path);
		this.establishDialled(connection, path).catch((error: unknown) => {
			if (!this.coreStoppedBy(error) && connection === this.connection) {
				this.transportClosed(connection, path, TransportEnd.TRANSPORT_FAILURE);
			}
		});
		this.pump(connection);
	}

	private syncPathRtt(connection: MediaConnection): void {
		if (connection.movingSlot == null) {
			if (connection.rttTimer != null) {
				this.env.scheduler.clearTimeout(connection.rttTimer);
				connection.rttTimer = null;
			}
			return;
		}
		if (connection.rttTimer != null) {
			return;
		}
		connection.rttTimer = this.env.scheduler.setTimeout(() => {
			connection.rttTimer = null;
			if (connection !== this.connection || connection.released) {
				return;
			}
			this.samplePathRtt(connection);
			this.syncPathRtt(connection);
		}, PATH_RTT_SAMPLE_INTERVAL_MS);
	}

	private samplePathRtt(connection: MediaConnection): void {
		for (const path of connection.paths.values()) {
			if (path.awaitingReady || path.released) {
				continue;
			}
			const {generation} = path;
			this.env.media.transportRtt(path.transport).then(
				(rttMs) => {
					if (rttMs == null || !this.pathCurrent(connection, path, generation)) {
						return;
					}
					connection.session.setPathRtt(path.slot, Math.round(rttMs * 1_000));
					this.applyPathRtt(path, rttMs);
					this.pump(connection);
				},
				() => {},
			);
		}
	}

	private applyPrimaryPathRtt(connection: MediaConnection, rttMs: number | null): void {
		if (rttMs == null) {
			return;
		}
		const path = connection.paths.get(connection.session.primarySlot());
		if (path != null) {
			this.applyPathRtt(path, rttMs);
		}
	}

	private applyPlayoutDelay(peer: PeerConnection, track: VideoTrack, audioMs: number, videoMs: number): void {
		const key = participantKey(peer);
		this.remoteVideo.setMinimumDelay(key, track, Math.round(videoMs * 1_000));
		const source = track === VideoTrack.CAMERA ? AudioSource.MICROPHONE : AudioSource.SCREEN_AUDIO;
		this.playout.setLipSyncDelay(key, source, audioMs);
	}

	private reportAudioPlayoutDelays(connection: MediaConnection): void {
		const now = this.env.now();
		for (const delay of this.playout.playoutDelays()) {
			const peer = peerConnection(delay.key);
			connection.session.reportPlayoutDelay(
				peer,
				{kind: 'audio', source: delay.source},
				delay.micros + this.outputLatency,
			);
			connection.session.reportAudioPlayoutTarget(peer, delay.source, delay.micros, now);
		}
	}

	private applyRemoteVideoStats(connection: MediaConnection, video: RemoteVideoStatsSnapshot): void {
		this.remoteVideoCounters = video.counters;
		for (const delay of video.playoutDelays) {
			connection.session.reportPlayoutDelay(
				peerConnection(delay.key),
				{kind: 'video', track: delay.track},
				delay.delay,
			);
		}
	}

	private endConnection(connection: MediaConnection, end: TransportEnd): void {
		const reason = connection.cspBlocked ? EngineDisconnectReason.CSP_BLOCKED : engineDisconnectReason(end);
		const wasConnected = connection.connected;
		this.releaseConnection(connection);
		if (wasConnected) {
			this.post({kind: MediaPumpEventKind.DISCONNECTED, reason});
		} else {
			this.post({kind: MediaPumpEventKind.CONNECT_FAILED, errorType: null, reason});
		}
	}

	private releasePath(connection: MediaConnection, path: MediaPath): void {
		if (path.released) {
			return;
		}
		path.released = true;
		path.generation += 1;
		if (connection.paths.get(path.slot) === path) {
			connection.paths.delete(path.slot);
		}
		if (path.releaseTimer != null) {
			this.env.scheduler.clearTimeout(path.releaseTimer);
			path.releaseTimer = null;
		}
		for (const reader of path.readers) {
			reader.cancel().catch(() => {});
		}
		path.readers.clear();
		for (const reader of path.incomingKeyframes.values()) {
			this.cancelIncomingKeyframeStream(reader);
		}
		path.incomingKeyframes.clear();
		for (const stream of path.outgoingKeyframes.values()) {
			this.abortKeyframeStream(stream, new Error('Media connection closed'));
		}
		path.outgoingKeyframes.clear();
		path.datagramWriter?.releaseLock();
		path.datagramWriter = null;
		const controlWriter = path.controlWriter;
		path.controlWriter = null;
		controlWriter?.close().catch(() => {});
		this.closeTransport(path, 0, new Uint8Array(0));
	}

	private releaseConnection(connection: MediaConnection): void {
		if (connection.released) {
			return;
		}
		connection.released = true;
		this.callReleased = true;
		this.cancelDeepFilterBuild();
		this.deepFilterArchive = null;
		if (this.connection === connection) {
			this.connection = null;
		}
		if (connection.timer != null) {
			this.env.scheduler.clearTimeout(connection.timer.id);
			connection.timer = null;
		}
		if (connection.rttTimer != null) {
			this.env.scheduler.clearTimeout(connection.rttTimer);
			connection.rttTimer = null;
		}
		for (const path of [...connection.paths.values()]) {
			this.releasePath(connection, path);
		}
		this.playout.clear();
		this.remoteVideo.closeStreams();
		this.standby = null;
		this.roomDtx = false;
		this.opusSettings = DEFAULT_OPUS_SETTINGS;
		if (this.coreFailure != null) {
			return;
		}
		this.microphone?.encoder.setDtx(false);
		this.applyMicrophoneSettings(this.microphone);
		connection.session.free();
	}

	setSessionDescription(description: SessionDescription): void {
		const connection = this.connection;
		const error = this.withSession((session) => session.onSessionDescription(description));
		if (error == null && connection != null) {
			connection.described = true;
		}
		this.reportCoreInput(error);
	}

	setVideoCodecs(codecs: PumpVideoCodecs): void {
		this.localVideo.setVideoCodecs(codecs);
	}

	setSinkWants(wants: ReadonlyArray<SinkWant>): void {
		this.reportCoreInput(this.withSession((session) => session.sinkWants(wants)));
	}

	replaceMediaLimits(limits: PumpMediaLimits): void {
		const connection = this.connection;
		if (connection == null) {
			return;
		}
		const error = this.withSession((session) => session.replaceGrants(limits));
		if (error != null) {
			this.reportCoreInput(error);
			return;
		}
		for (const track of [VideoTrack.CAMERA, VideoTrack.SCREEN]) {
			const layers = localLayerGrants(limits, track);
			connection.localGrants = grantsWithLayerLimits(connection.localGrants, track, layers) ?? connection.localGrants;
			this.localVideo.setLayerLimits(track, layers);
		}
	}

	setRemoteVideoGrant(key: ParticipantKey, track: VideoTrack, grant: PumpRemoteVideoGrant | null): void {
		this.remoteVideo.setGranted(key, track, grant != null);
		this.reportCoreInput(this.withSession((session) => session.setRemoteVideoGrant(peerConnection(key), track, grant)));
	}

	setVideoPaused(ssrc: number, paused: boolean): void {
		this.reportCoreInput(
			this.withSession((session) => {
				session.setVideoPaused(ssrc, paused);
				return null;
			}),
		);
	}

	requestReceiveReports(ssrcs: ReadonlyArray<number>, intervalMs: number): void {
		this.reportCoreInput(this.withSession((session) => session.requestReceiveReports(ssrcs, intervalMs)));
	}

	setQosVersion(version: number): void {
		this.reportCoreInput(
			this.withSession((session) => {
				session.setQosVersion(version, this.env.now());
				return null;
			}),
		);
	}

	setCpuPressure(pressure: PumpCpuPressure): void {
		this.localVideo.setCpuPressure(pressure);
		this.reportCoreInput(this.withSession((session) => session.setCpuPressure(pressure, this.env.now())));
	}

	setDownlinkEstimate(bps: number | null): void {
		this.reportCoreInput(
			this.withSession((session) => {
				session.setDownlinkEstimate(bps, this.env.now());
				return null;
			}),
		);
	}

	applyMediaSinkState(payload: string): void {
		this.reportCoreInput(this.withSession((session) => session.applyMediaSinkState(payload)));
	}

	private syncAudioCeilings(): void {
		if (this.connection?.connected !== true) {
			return;
		}
		for (const [source, publisher] of [
			[AudioSource.MICROPHONE, this.microphone],
			[AudioSource.SCREEN_AUDIO, this.screenAudio],
		] as const) {
			if (publisher != null) {
				this.reportCoreInput(
					this.withSession((session) => session.setAudioCeiling(source, publisher.channelBitrateBps)),
				);
			}
		}
	}

	private remoteVideoDecoded(
		key: ParticipantKey,
		track: VideoTrack,
		width: number,
		height: number,
		timing: DecodeTiming,
	): boolean {
		const connection = this.connection;
		if (connection == null) {
			return true;
		}
		const render = connection.session.videoDecoded(peerConnection(key), track, width, height, timing, this.env.now());
		this.pump(connection);
		return render;
	}

	handleDAVEControl(message: DaveInbound): void {
		const connection = this.requireConnection();
		if (!connection.described) {
			throw new Error('DAVE control arrived before the session description');
		}
		connection.session.onDave(message, this.env.now());
		this.pump(connection);
	}

	recognizeParticipants(keys: ReadonlyArray<ParticipantKey>): string | null {
		const connection = this.connection;
		if (connection != null) {
			for (const key of keys) {
				connection.members.add(participantKeyId(key));
			}
			this.noteMembers(connection);
		}
		return this.withSession((session) => session.membersJoined(keys.map(peerConnection)));
	}

	forgetParticipant(key: ParticipantKey): string | null {
		const error = this.withSession((session) => session.memberLeft(peerConnection(key)));
		this.releaseParticipant(key);
		const connection = this.connection;
		if (connection != null) {
			connection.participantKeys.delete(key.sessionId);
			connection.members.delete(participantKeyId(key));
			this.noteMembers(connection);
		}
		return error;
	}

	private markKeyed(connection: MediaConnection): void {
		if (connection.keyed) {
			return;
		}
		connection.keyed = true;
		this.noteMembers(connection);
	}

	setMembersExpected(expected: boolean): void {
		if (this.membersExpected === expected) {
			return;
		}
		this.membersExpected = expected;
		const connection = this.connection;
		if (connection != null) {
			this.noteMembers(connection);
		}
	}

	private noteMembers(connection: MediaConnection): void {
		if (!connection.keyed || connection.members.size > 0 || this.membersExpected) {
			connection.aloneSince = null;
			return;
		}
		connection.aloneSince ??= this.env.now();
		this.buildDeepFilterModel();
	}

	setParticipantSsrcs(key: ParticipantKey, ssrcs: ReadonlyArray<SsrcAssignment>): string | null {
		this.remoteVideo.setParticipantSsrcs(key, ssrcs);
		return this.withSession((session) => session.peerSsrcs(peerConnection(key), ssrcs));
	}

	private withSession(apply: (session: ClientCoreSession) => CoreInputError | null): string | null {
		const connection = this.connection;
		if (connection == null) {
			return 'media session is not connected';
		}
		if (this.coreFailure != null) {
			return `libfluxvoice failed: ${this.coreFailure}`;
		}
		let error: string | null;
		try {
			error = apply(connection.session);
		} catch (failure) {
			error = failure instanceof Error ? failure.message : String(failure);
			this.coreCallFailed(failure);
		}
		this.pump(connection);
		return error;
	}

	private reportCoreInput(error: string | null): void {
		if (error != null) {
			this.post({
				kind: MediaPumpEventKind.MEDIA_WARNING,
				operation: MediaPumpWarningOperation.CORE_INPUT,
				errorType: ErrorDiagnosticType.ERROR,
			});
		}
	}

	private requireConnection(): MediaConnection {
		const connection = this.connection;
		if (connection == null) {
			throw new Error('Media pump has no active connection');
		}
		return connection;
	}

	private releaseParticipant(participant: ParticipantKey): void {
		this.playout.forgetParticipant(participant);
		this.remoteVideo.releaseParticipant(participant);
	}

	attachPlayoutPort(port: MessagePort): void {
		this.refuseAfterDestroy(() => port.close());
		this.playout.attachPort(port);
	}

	detachPlayoutPort(): void {
		this.playout.detachPort();
	}

	attachRemoteAudioPlayout(request: AttachRemoteAudioPlayoutRequest): void {
		this.playout.attachStream(request.key, request.source, request.stream);
	}

	detachRemoteAudioPlayout(key: ParticipantKey, source: AudioSource): void {
		this.playout.detachStream(key, source);
	}

	setRemoteAudioMix(key: ParticipantKey, source: AudioSource, mix: PumpRemoteAudioMix): void {
		this.playout.setMix(key, source, mix);
	}

	attachRemoteVideoSurface(
		surfaceId: number,
		key: ParticipantKey,
		source: MediaEngineVideoSource,
		surface: RemoteVideoSurface,
	): void {
		this.refuseAfterDestroy(() => closeRemoteVideoSurface(surface));
		this.remoteVideo.attachSurface(surfaceId, key, source, surface);
	}

	displayFrame(atEpochUs: Micros): void {
		this.remoteVideo.mainThreadDisplayFrame(atEpochUs);
	}

	setDisplayHidden(hidden: boolean): void {
		this.remoteVideo.setDisplayHidden(hidden);
	}

	detachRemoteVideoSurface(surfaceId: number): void {
		this.remoteVideo.detachSurface(surfaceId);
	}

	setSelfDeaf(deaf: boolean): void {
		if (this.selfDeaf === deaf) {
			return;
		}
		this.selfDeaf = deaf;
		this.playout.setDeaf(deaf);
	}

	private handleRemoteAudioFrame(
		connection: MediaConnection,
		event: Extract<SessionEvent, {readonly kind: 'audioFrame'}>,
	): void {
		const pushed = this.playout.push({
			key: connection.participantKey(event.peer),
			source: event.source,
			timestamp: event.timestamp,
			marker: event.marker,
			voiceActivity: event.voiceActivity,
			arrival: event.arrival + this.env.epochOffsetMicros,
			opus: event.opus,
		});
		if (!pushed) {
			this.hostStats.remoteAudioPlayoutDrops += 1;
			return;
		}
		this.reachMilestone(MediaMilestone.FIRST_AUDIO_DECODED);
		this.reachMilestone(MediaMilestone.FIRST_AUDIO_PLAYED);
	}

	publishMicrophone(request: PublishMicrophoneRequest): void {
		this.refuseAfterDestroy(() => request.port.close());
		requirePublicationGeneration(request.generation);
		if (this.refuseWhileReceiveOnly(() => request.port.close())) {
			return;
		}
		this.unpublishMicrophone();
		const core = this.core;
		if (core == null) {
			request.port.close();
			throw new Error('Media pump cannot publish the microphone before the client core is loaded');
		}
		try {
			requireClockSeconds(request.clockOffsetSeconds, 'Microphone clock offset');
		} catch (error) {
			request.port.close();
			throw error;
		}
		const chain = core.createCaptureChain({channels: request.channels, apm: request.apm, vad: request.vad});
		const music = request.processingMode === VoiceProcessingMode.STUDIO;
		let encoder: ClientCoreMicrophoneEncoder;
		try {
			encoder = this.createMicrophoneEncoder(core, request.channels, request.bitrateBps, music);
		} catch (error) {
			chain.free();
			request.port.close();
			throw error;
		}
		const publisher: MicrophonePublisher = {
			generation: request.generation,
			port: request.port,
			chain,
			encoder,
			music,
			targetBitrateBps: null,
			channelBitrateBps: request.bitrateBps,
			channels: request.channels,
			clockOffsetSeconds: request.clockOffsetSeconds,
			interleaved: new Float32Array(0),
			timestampUs: 0,
			speaking: false,
			lastStamp48k: 0,
			live: false,
			resumePending: true,
			framesSinceDeepFilterArmed: 0,
		};
		this.microphone = publisher;
		this.syncReferenceWanted();
		this.syncAudioCeilings();
		this.noiseMode = request.noiseMode;
		this.installDeepFilter(chain);
		this.applyNoiseMode(publisher);
		this.ensureDeepFilterModel();
		request.port.onmessage = (event: MessageEvent<unknown>) => this.handleCaptureMessage(publisher, event.data);
		request.port.start();
	}

	unpublishMicrophone(): void {
		const publisher = this.microphone;
		if (publisher == null) {
			return;
		}
		this.microphone = null;
		publisher.port.onmessage = null;
		publisher.port.close();
		if (this.coreFailure == null) {
			publisher.encoder.free();
			publisher.chain.free();
		}
		this.syncReferenceWanted();
		if (publisher.speaking) {
			this.post({kind: MediaPumpEventKind.MIC_VAD_OPEN, open: false});
		}
	}

	async startMicTest(request: StartMicTestRequest): Promise<void> {
		const {capture, playout, generation} = request;
		const close = (): void => {
			capture?.close();
			playout?.close();
		};
		this.refuseAfterDestroy(close);
		this.stopMicTest(this.micTestGeneration);
		this.micTestGeneration = generation;
		if (capture === null || request.assets === null) {
			close();
			this.failMicTest(generation, new Error('A web mic test needs a capture port and the client core assets'));
			return;
		}
		let chain: ClientCoreCaptureChain;
		try {
			const core = await this.ensureCore(request.assets);
			if (this.destroyed || this.micTestGeneration !== generation) {
				close();
				return;
			}
			chain = core.createCaptureChain({channels: request.channels, apm: request.apm, vad: request.vad});
			this.installDeepFilter(chain);
		} catch (error) {
			close();
			this.failMicTest(generation, error);
			return;
		}
		this.micTest = new MicTestStage({...request, capture, playout}, chain, {
			applyInputGain: (pcm) => this.inputGain.process(pcm),
			level: (level, rms) => {
				if (this.micTest?.generation === level) {
					this.post({kind: MediaPumpEventKind.MIC_TEST_LEVEL, generation: level, rms});
				}
			},
			failed: (failed, error) => this.failMicTest(failed, error),
		});
		this.ensureDeepFilterModel(request.noiseMode);
	}

	setMicTestMonitor(monitor: boolean, gain: number): void {
		this.micTest?.setMonitor(monitor, gain);
	}

	stopMicTest(generation: number): void {
		if (this.micTestGeneration !== generation) {
			return;
		}
		this.micTestGeneration = 0;
		const test = this.micTest;
		this.micTest = null;
		if (this.coreFailure == null) {
			test?.dispose();
		} else {
			test?.abandon();
		}
	}

	private failMicTest(generation: number, error: unknown): void {
		if (this.micTestGeneration !== generation) {
			return;
		}
		this.warn(MediaPumpWarningOperation.MICROPHONE_PROCESSING, error);
		this.stopMicTest(generation);
		if (!this.destroyed) {
			this.post({kind: MediaPumpEventKind.MIC_TEST_ENDED, generation});
		}
	}

	setMicrophoneClock(generation: number, clockOffsetSeconds: number): void {
		requireClockSeconds(clockOffsetSeconds, 'Microphone clock offset');
		const publisher = this.microphone;
		if (publisher?.generation === generation) {
			publisher.clockOffsetSeconds = clockOffsetSeconds;
		}
	}

	setMicGate(gate: PumpMicGate): void {
		this.micGate = gate;
		this.microphone?.encoder.setPushToTalk(gate.pushToTalk === true);
	}

	setAudioDtx(enabled: boolean): void {
		this.roomDtx = enabled;
		this.syncAudioDtx();
	}

	private microphoneDtx(): boolean {
		return this.roomDtx && this.microphone?.music !== true;
	}

	private syncAudioDtx(): void {
		const dtx = this.microphoneDtx();
		this.microphone?.encoder.setDtx(dtx);
		const connection = this.connection;
		if (connection != null && !connection.released) {
			connection.session.setAudioDtx(dtx, this.env.now());
		}
	}

	private applyOpusSettings(settings: OpusSettings): void {
		this.opusSettings = settings;
		this.applyMicrophoneSettings(this.microphone);
	}

	private applyMicrophoneSettings(publisher: MicrophonePublisher | null): void {
		if (publisher == null) {
			return;
		}
		try {
			publisher.encoder.apply(this.opusSettings);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_AUDIO_ENCODER, error);
		}
	}

	private createMicrophoneEncoder(
		core: ClientCoreModule,
		channels: number,
		bitrateBps: number,
		music: boolean,
	): ClientCoreMicrophoneEncoder {
		const encoder = core.createMicrophoneEncoder({channels, bitrateBps, music});
		try {
			encoder.apply(this.opusSettings);
			encoder.setDtx(this.roomDtx && !music);
			encoder.setPushToTalk(this.micGate.pushToTalk === true);
		} catch (error) {
			encoder.free();
			throw error;
		}
		return encoder;
	}

	setNoiseSuppression(mode: NsMode, generation: number): void {
		this.noiseMode = mode;
		this.noiseGeneration = generation;
		this.noiseFallbackReported = null;
		this.deepFilterPendingReported = null;
		if (this.microphone != null) {
			this.applyNoiseMode(this.microphone);
		}
		this.micTest?.setNoiseMode(mode);
		this.ensureDeepFilterModel(mode);
	}

	private ensureDeepFilterModel(mode: NsMode = this.noiseMode): void {
		if (
			mode !== NsMode.DEEP_FILTER ||
			this.callEnded() ||
			this.deepFilterModel != null ||
			this.deepFilterLoad != null ||
			this.deepFilterArchive != null
		) {
			return;
		}
		const url = this.assets?.deepFilterModelUrl;
		if (this.core == null || url == null) {
			return;
		}
		const loading = this.env
			.loadDeepFilterArchive(url)
			.then((archive) => {
				if (this.destroyed || this.coreFailure != null || this.callEnded()) {
					return;
				}
				this.deepFilterArchive = archive;
				this.buildDeepFilterModel();
			})
			.catch((error: unknown) => this.deepFilterLoadFailed(error))
			.finally(() => {
				if (this.deepFilterLoad === loading) {
					this.deepFilterLoad = null;
				}
			});
		this.deepFilterLoad = loading;
	}

	private buildDeepFilterModel(): void {
		const archive = this.deepFilterArchive;
		const core = this.core;
		if (archive == null || core == null || this.destroyed || this.coreFailure != null) {
			return;
		}
		const waitUs = this.deepFilterBuildWaitUs();
		if (waitUs == null) {
			this.cancelDeepFilterBuild();
			return;
		}
		if (waitUs > 0) {
			this.cancelDeepFilterBuild();
			this.deepFilterBuildTimer = this.env.scheduler.setTimeout(
				() => {
					this.deepFilterBuildTimer = null;
					this.buildDeepFilterModel();
				},
				Math.ceil(waitUs / 1_000),
			);
			return;
		}
		this.cancelDeepFilterBuild();
		this.deepFilterArchive = null;
		try {
			this.deepFilterModel = core.loadDeepFilterModel(archive);
		} catch (error) {
			this.deepFilterLoadFailed(error);
			return;
		}
		if (this.microphone != null) {
			this.installDeepFilter(this.microphone.chain);
			this.microphone.framesSinceDeepFilterArmed = 0;
		}
		this.micTest?.installDeepFilter(this.deepFilterModel);
	}

	private deepFilterBuildWaitUs(): Micros | null {
		if (this.connecting) {
			return null;
		}
		const connection = this.connection;
		if (connection == null) {
			return this.callEnded() ? null : 0;
		}
		if (connection.aloneSince == null) {
			return null;
		}
		return Math.max(0, connection.aloneSince + DEEP_FILTER_ALONE_SETTLE_US - this.env.now());
	}

	private callEnded(): boolean {
		return this.callReleased && this.connection == null && !this.connecting;
	}

	private cancelDeepFilterBuild(): void {
		if (this.deepFilterBuildTimer != null) {
			this.env.scheduler.clearTimeout(this.deepFilterBuildTimer);
			this.deepFilterBuildTimer = null;
		}
	}

	private deepFilterLoadFailed(error: unknown): void {
		if (this.destroyed || this.coreFailure != null) {
			return;
		}
		this.warn(MediaPumpWarningOperation.MICROPHONE_PROCESSING, error);
		this.post({
			kind: MediaPumpEventKind.NOISE_STAGE_FAILED,
			errorType: getErrorDiagnosticType(error),
			stage: NoiseStageFailure.LOAD,
			reason: error instanceof Error ? error.message : null,
		});
	}

	private installDeepFilter(chain: ClientCoreCaptureChain): void {
		if (this.deepFilterModel == null) {
			return;
		}
		try {
			chain.installDeepFilter(this.deepFilterModel);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_PROCESSING, error);
		}
	}

	private reportNoiseFallback(capture: CaptureStats | null): void {
		const active = this.noiseMode === NsMode.DEEP_FILTER && capture?.deepFilterSuspended === true;
		const reported = this.noiseFallbackReported;
		if (reported == null ? !active : reported.generation === this.noiseGeneration && reported.active === active) {
			return;
		}
		this.noiseFallbackReported = {generation: this.noiseGeneration, active};
		this.post({kind: MediaPumpEventKind.NOISE_SUPPRESSION_FALLBACK, generation: this.noiseGeneration, active});
	}

	private reportDeepFilterPending(capture: CaptureStats | null): void {
		const pending =
			this.noiseMode === NsMode.DEEP_FILTER &&
			capture?.noise === NsMode.RNNOISE &&
			this.deepFilterModel == null &&
			(this.deepFilterLoad != null || this.deepFilterArchive != null);
		const reported = this.deepFilterPendingReported;
		if (reported == null ? !pending : reported.generation === this.noiseGeneration && reported.pending === pending) {
			return;
		}
		this.deepFilterPendingReported = {generation: this.noiseGeneration, pending};
		this.post({kind: MediaPumpEventKind.DEEP_FILTER_PENDING, generation: this.noiseGeneration, pending});
	}

	setApmConfig(apm: ApmConfig): void {
		this.microphone?.chain.setApmConfig(apm);
		this.micTest?.setApmConfig(apm);
	}

	setVadThresholds(vad: VadThresholds): void {
		try {
			this.microphone?.chain.setVadThresholds(vad);
			this.micTest?.setVadThresholds(vad);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_PROCESSING, error);
		}
	}

	setInputGain(gain: number): void {
		this.inputGain.setGain(gain);
	}

	setMicrophoneProcessingMode(mode: VoiceProcessingMode): void {
		const publisher = this.microphone;
		const core = this.core;
		const music = mode === VoiceProcessingMode.STUDIO;
		if (publisher == null || core == null || publisher.music === music) {
			return;
		}
		const bitrateBps = publisher.targetBitrateBps ?? publisher.channelBitrateBps;
		let encoder: ClientCoreMicrophoneEncoder;
		try {
			encoder = this.createMicrophoneEncoder(core, publisher.channels, bitrateBps, music);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_AUDIO_ENCODER, error);
			return;
		}
		publisher.encoder.free();
		publisher.encoder = encoder;
		publisher.music = music;
		publisher.live = false;
		publisher.resumePending = true;
		this.syncAudioDtx();
	}

	private applyNoiseMode(publisher: MicrophonePublisher): void {
		publisher.framesSinceDeepFilterArmed = 0;
		try {
			publisher.chain.setNoiseMode(this.noiseMode);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_PROCESSING, error);
		}
	}

	private handleCaptureMessage(publisher: MicrophonePublisher, message: unknown): void {
		if (this.microphone !== publisher) {
			return;
		}
		if (isTrackCaptureErrorMessage(message)) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_PROCESSING, new Error(message.message));
			return;
		}
		if (!isTrackCaptureFrameMessage(message)) {
			this.hostStats.microphoneFramesDropped += 1;
			return;
		}
		this.hostStats.microphoneFramesDropped += message.droppedFrames;
		try {
			const backlogFrames = Math.ceil(message.sampleRate * CAPTURE_BACKLOG_SECONDS) + message.numberOfFrames;
			const queuedBeforeArming = publisher.framesSinceDeepFilterArmed < backlogFrames;
			publisher.framesSinceDeepFilterArmed += message.numberOfFrames;
			if (message.droppedFrames > 0 && this.noiseMode === NsMode.DEEP_FILTER && !queuedBeforeArming) {
				publisher.chain.suspendDeepFilter();
			}
			if (message.numberOfChannels !== publisher.channels) {
				this.hostStats.microphoneFramesDropped += message.numberOfFrames;
				return;
			}
			const pcm = this.interleaveCapture(publisher, message);
			this.inputGain.process(pcm);
			const stamp = message.stamp + audioClockOffsetFrames(publisher.clockOffsetSeconds, message.sampleRate);
			const started = this.env.now();
			let frame = publisher.chain.process(pcm, message.sampleRate, message.numberOfChannels, stamp);
			const elapsedUs = this.env.now() - started;
			let frames = 0;
			while (frame != null) {
				frames += 1;
				this.handleCaptureFrame(publisher, frame);
				frame = publisher.chain.nextFrame();
			}
			if (frames > 0 && this.noiseMode === NsMode.DEEP_FILTER) {
				publisher.chain.reportDeepFilterCost(frames, elapsedUs);
			}
			publisher.lastStamp48k = Math.round(
				((stamp + message.numberOfFrames) * VOICE_AUDIO_SAMPLE_RATE_HZ) / message.sampleRate,
			);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_PROCESSING, error);
		} finally {
			publisher.port.postMessage({type: TrackCaptureMessageKind.RECYCLE, buffer: message.buffer}, [message.buffer]);
		}
	}

	private interleaveCapture(publisher: MicrophonePublisher, message: TrackCaptureFrameMessage): Float32Array {
		const planes = readPlanes(message);
		if (message.numberOfChannels === 1) {
			return planes;
		}
		const length = message.numberOfFrames * message.numberOfChannels;
		if (publisher.interleaved.length < length) {
			publisher.interleaved = new Float32Array(length);
		}
		const interleaved = publisher.interleaved.subarray(0, length);
		for (let channel = 0; channel < message.numberOfChannels; channel += 1) {
			const offset = channel * message.numberOfFrames;
			for (let index = 0; index < message.numberOfFrames; index += 1) {
				interleaved[index * message.numberOfChannels + channel] = planes[offset + index] ?? 0;
			}
		}
		return interleaved;
	}

	private handleCaptureFrame(publisher: MicrophonePublisher, frame: CaptureFrame): void {
		this.reachMilestone(MediaMilestone.MIC_LIVE);
		if (frame.speaking !== publisher.speaking) {
			publisher.speaking = frame.speaking;
			this.post({kind: MediaPumpEventKind.MIC_VAD_OPEN, open: frame.speaking});
		}
		publisher.timestampUs += CAPTURE_FRAME_DURATION_US;
		const gate = this.micGate;
		if (!(gate.published && !gate.selfMuted && gate.speakingIntent)) {
			if (publisher.live) {
				publisher.live = false;
				this.resetMicrophoneEncoder(publisher);
			}
			return;
		}
		if (!publisher.live) {
			publisher.live = true;
			publisher.resumePending = true;
		}
		this.encodeMicrophone(publisher, frame.pcm, frame.speaking);
	}

	private resetMicrophoneEncoder(publisher: MicrophonePublisher): void {
		try {
			publisher.encoder.reset();
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_AUDIO_ENCODER, error);
		}
	}

	private encodeMicrophone(publisher: MicrophonePublisher, pcm: Float32Array<ArrayBuffer>, speaking: boolean): void {
		let opus: Uint8Array | null;
		try {
			opus = publisher.encoder.encode(pcm, speaking);
		} catch (error) {
			this.hostStats.microphoneEncodeDrops += 1;
			publisher.resumePending = true;
			this.warn(MediaPumpWarningOperation.MICROPHONE_AUDIO_ENCODER, error);
			return;
		}
		const gate = publisher.encoder.gate();
		if (opus == null || gate == null) {
			return;
		}
		const connection = this.connection;
		if (connection == null || connection.released) {
			publisher.resumePending = true;
			return;
		}
		const now = this.env.now();
		if (publisher.resumePending) {
			publisher.resumePending = false;
			connection.session.resumeAudio(AudioSource.MICROPHONE, now);
		}
		const refused = connection.session.pushVoiceFrame(opus, publisher.encoder.levelDbov(), gate, now);
		if (refused == null && gate !== VoiceGate.CLOSED) {
			this.reachMilestone(MediaMilestone.FIRST_AUDIO_SENT);
		}
		this.pump(connection);
	}

	private pauseLocalAudio(
		source: AudioSource,
		publisher: LocalAudioPublisher,
		timestampUs: number,
		operation: MediaPumpWarningOperation,
	): void {
		if (publisher.sending) {
			publisher.sending = false;
			this.flushLocalAudioEncoder(publisher, operation);
			return;
		}
		if (publisher.flushesPending === 0) {
			this.fillLocalAudioGap(source, publisher, timestampUs);
		}
	}

	private flushLocalAudioEncoder(publisher: LocalAudioPublisher, operation: MediaPumpWarningOperation): void {
		if (publisher.encoder.state !== 'configured') {
			return;
		}
		publisher.flushesPending += 1;
		publisher.encoder.flush().then(
			() => {
				publisher.flushesPending -= 1;
			},
			(error: unknown) => {
				publisher.flushesPending -= 1;
				if (this.screenAudio === publisher) {
					this.warn(operation, error);
				}
			},
		);
	}

	attachReferencePort(port: MessagePort, clock: PumpReferenceClock): void {
		this.refuseAfterDestroy(() => port.close());
		try {
			requireReferenceClock(clock);
		} catch (error) {
			port.close();
			throw error;
		}
		this.detachReferencePort();
		const tap: ReferenceTap = {port, clock, preparedRate: 0, mono: new Float32Array(0)};
		this.reference = tap;
		this.outputLatency = Math.round(clock.outputLatencySeconds * 1_000_000);
		this.syncReferenceWanted();
		port.onmessage = (event: MessageEvent<unknown>) => this.handleReferenceMessage(tap, event.data);
		port.start();
	}

	setReferenceClock(clock: PumpReferenceClock): void {
		requireReferenceClock(clock);
		this.outputLatency = Math.round(clock.outputLatencySeconds * 1_000_000);
		if (this.reference != null) {
			this.reference.clock = clock;
		}
	}

	detachReferencePort(): void {
		const tap = this.reference;
		if (tap == null) {
			return;
		}
		this.reference = null;
		tap.port.onmessage = null;
		tap.port.close();
		this.syncReferenceWanted();
	}

	private syncReferenceWanted(): void {
		this.playout.setReferenceWanted(this.microphone != null && this.reference == null);
	}

	private handleReferenceMessage(tap: ReferenceTap, message: unknown): void {
		if (this.reference !== tap || !isTrackCaptureFrameMessage(message)) {
			return;
		}
		this.hostStats.referenceFramesDropped += message.droppedFrames;
		try {
			const chain = this.microphone?.chain;
			if (chain == null) {
				return;
			}
			if (tap.preparedRate !== message.sampleRate) {
				chain.prepareReference(ReferenceSource.LOOPBACK, message.sampleRate, 1);
				tap.preparedRate = message.sampleRate;
			}
			const mono = this.downmixReference(tap, message);
			const shift = audioClockOffsetFrames(
				tap.clock.outputLatencySeconds + tap.clock.clockOffsetSeconds,
				message.sampleRate,
			);
			chain.pushReference(ReferenceSource.LOOPBACK, mono, message.sampleRate, 1, message.stamp + shift);
		} catch (error) {
			this.hostStats.referenceFramesDropped += message.numberOfFrames;
			this.warn(MediaPumpWarningOperation.REFERENCE_CAPTURE, error);
		} finally {
			tap.port.postMessage({type: TrackCaptureMessageKind.RECYCLE, buffer: message.buffer}, [message.buffer]);
		}
	}

	private downmixReference(tap: ReferenceTap, message: TrackCaptureFrameMessage): Float32Array {
		const planes = readPlanes(message);
		if (message.numberOfChannels === 1) {
			return planes;
		}
		if (tap.mono.length < message.numberOfFrames) {
			tap.mono = new Float32Array(message.numberOfFrames);
		}
		const mono = tap.mono.subarray(0, message.numberOfFrames);
		mono.fill(0);
		const scale = 1 / message.numberOfChannels;
		for (let channel = 0; channel < message.numberOfChannels; channel += 1) {
			const offset = channel * message.numberOfFrames;
			for (let index = 0; index < message.numberOfFrames; index += 1) {
				mono[index] = (mono[index] ?? 0) + (planes[offset + index] ?? 0) * scale;
			}
		}
		return mono;
	}

	private pushPlayoutReference(frame: Float32Array): void {
		const publisher = this.microphone;
		if (publisher == null || this.reference != null) {
			return;
		}
		const stamp = Math.max(this.nextPlayoutReferenceStamp, publisher.lastStamp48k);
		this.nextPlayoutReferenceStamp = stamp + PLAYOUT_REFERENCE_FRAME_SAMPLES;
		try {
			publisher.chain.pushReference(ReferenceSource.PLAYOUT, frame, VOICE_AUDIO_SAMPLE_RATE_HZ, 1, stamp);
		} catch (error) {
			this.hostStats.referenceFramesDropped += PLAYOUT_REFERENCE_FRAME_SAMPLES;
			this.warn(MediaPumpWarningOperation.REFERENCE_CAPTURE, error);
		}
	}

	publishScreenAudio(generation: number, frames: PumpTrackFrames<AudioData>): void {
		const readable = trackFramesReadable(frames, TRACK_FRAME_PORT_AUDIO_CREDITS);
		this.refuseAfterDestroy(() =>
			this.cancelReader(readable.getReader(), MediaPumpWarningOperation.SCREEN_AUDIO_READER_CANCEL),
		);
		requirePublicationGeneration(generation);
		if (this.refuseWhileReceiveOnly(() => void readable.cancel().catch(() => {}))) {
			return;
		}
		this.unpublishScreenAudio();
		const config = buildScreenAudioOpusEncoderConfig(DEFAULT_SCREEN_AUDIO_BITRATE_BPS);
		const reader = readable.getReader();
		let encoder: AudioEncoder;
		try {
			encoder = this.env.media.createAudioEncoder({
				output: (chunk) => {
					const current = this.screenAudio;
					if (current?.encoder === encoder) {
						this.pushLocalAudio(AudioSource.SCREEN_AUDIO, current, chunk);
					}
				},
				error: (error) => this.warn(MediaPumpWarningOperation.SCREEN_AUDIO_ENCODER, error),
			});
			encoder.configure(config);
		} catch (error) {
			this.cancelReader(reader, MediaPumpWarningOperation.SCREEN_AUDIO_READER_CANCEL);
			throw error;
		}
		const publisher: ScreenAudioPublisher = {
			generation,
			reader,
			encoder,
			channelBitrateBps: DEFAULT_SCREEN_AUDIO_BITRATE_BPS,
			config,
			inputLevel: new EncoderInputLevel(),
			lastChunk: null,
			sending: false,
			flushesPending: 0,
			planes: new Float32Array(0),
			stereo: new Float32Array(0),
		};
		this.screenAudio = publisher;
		this.syncAudioCeilings();
		void this.readScreenAudio(publisher);
	}

	unpublishScreenAudio(): void {
		const publisher = this.screenAudio;
		if (publisher == null) {
			return;
		}
		this.screenAudio = null;
		this.cancelReader(publisher.reader, MediaPumpWarningOperation.SCREEN_AUDIO_READER_CANCEL);
		this.closeCodec(publisher.encoder, MediaPumpWarningOperation.SCREEN_AUDIO_ENCODER_CLOSE);
	}

	setScreenAudioMuted(muted: boolean): void {
		this.screenAudioMuted = muted;
	}

	private async readScreenAudio(publisher: ScreenAudioPublisher): Promise<void> {
		try {
			for (;;) {
				const {value, done} = await publisher.reader.read();
				if (done) {
					break;
				}
				if (this.screenAudio !== publisher) {
					value.close();
					return;
				}
				this.encodeScreenAudio(publisher, value);
			}
		} catch (error) {
			if (this.screenAudio === publisher) {
				this.warn(MediaPumpWarningOperation.SCREEN_AUDIO_ENCODER, error);
			}
		}
		if (this.screenAudio === publisher) {
			this.unpublishScreenAudio();
			this.post({kind: MediaPumpEventKind.LOCAL_SCREEN_AUDIO_READABLE_ENDED, generation: publisher.generation});
		}
	}

	private encodeScreenAudio(publisher: ScreenAudioPublisher, data: AudioData): void {
		try {
			if (this.connection == null) {
				return;
			}
			if (this.screenAudioMuted) {
				this.pauseLocalAudio(
					AudioSource.SCREEN_AUDIO,
					publisher,
					data.timestamp,
					MediaPumpWarningOperation.SCREEN_AUDIO_ENCODER,
				);
				return;
			}
			publisher.sending = true;
			if (publisher.encoder.state !== 'configured' || publisher.encoder.encodeQueueSize > AUDIO_CODEC_QUEUE_MAX) {
				return;
			}
			this.matchScreenAudioSampleRate(publisher, data.sampleRate);
			const stereo = this.screenAudioAsStereo(publisher, data);
			try {
				publisher.encoder.encode(stereo ?? data);
			} finally {
				stereo?.close();
			}
			publisher.inputLevel.recordAudioData(data);
		} finally {
			data.close();
		}
	}

	private matchScreenAudioSampleRate(publisher: ScreenAudioPublisher, sampleRate: number): void {
		if (publisher.config.sampleRate === sampleRate) {
			return;
		}
		publisher.config = {...publisher.config, sampleRate};
		publisher.encoder.configure(publisher.config);
	}

	private screenAudioAsStereo(publisher: ScreenAudioPublisher, data: AudioData): AudioData | null {
		const channels = data.numberOfChannels;
		if (channels === SCREEN_AUDIO_CHANNELS) {
			return null;
		}
		const frames = data.numberOfFrames;
		if (publisher.planes.length < frames * channels) {
			publisher.planes = new Float32Array(frames * channels);
		}
		if (publisher.stereo.length < frames * SCREEN_AUDIO_CHANNELS) {
			publisher.stereo = new Float32Array(frames * SCREEN_AUDIO_CHANNELS);
		}
		const planes = publisher.planes.subarray(0, frames * channels);
		for (let channel = 0; channel < channels; channel += 1) {
			data.copyTo(planes.subarray(channel * frames, (channel + 1) * frames), {
				planeIndex: channel,
				format: 'f32-planar',
			});
		}
		const stereo = publisher.stereo.subarray(0, frames * SCREEN_AUDIO_CHANNELS);
		downmixToStereo(planes, channels, frames, stereo);
		return this.env.media.createAudioData({
			format: 'f32-planar',
			sampleRate: data.sampleRate,
			numberOfFrames: frames,
			numberOfChannels: SCREEN_AUDIO_CHANNELS,
			timestamp: data.timestamp,
			data: stereo,
		});
	}

	private pushLocalAudio(source: AudioSource, publisher: LocalAudioPublisher, chunk: EncodedAudioChunk): void {
		const connection = this.connection;
		if (connection == null || connection.released) {
			return;
		}
		this.fillLocalAudioGap(source, publisher, chunk.timestamp);
		const last = publisher.lastChunk;
		publisher.lastChunk = {
			connection,
			timestampUs: last?.connection === connection ? Math.max(last.timestampUs, chunk.timestamp) : chunk.timestamp,
		};
		connection.session.setAudioLevel(source, publisher.inputLevel.take(chunk.timestamp, OPUS_FRAME_DURATION_US));
		const refused = connection.session.pushAudioFrame(source, chunkBytes(chunk), this.env.now());
		if (refused == null && source === AudioSource.MICROPHONE) {
			this.reachMilestone(MediaMilestone.FIRST_AUDIO_SENT);
		}
		this.pump(connection);
	}

	private fillLocalAudioGap(source: AudioSource, publisher: LocalAudioPublisher, timestampUs: number): void {
		const connection = this.connection;
		const last = publisher.lastChunk;
		if (connection == null || connection.released || last?.connection !== connection) {
			return;
		}
		const skipped = Math.floor((timestampUs - last.timestampUs) / OPUS_FRAME_DURATION_US) - 1;
		if (skipped <= 0) {
			return;
		}
		const now = this.env.now();
		for (let index = 0; index < skipped; index += 1) {
			connection.session.skipAudio(source, now);
		}
		publisher.lastChunk = {connection, timestampUs: last.timestampUs + skipped * OPUS_FRAME_DURATION_US};
	}

	publishVideo(request: PublishVideoRequest): void {
		const refused = this.refuseWhileReceiveOnly(() => this.localVideo.discardVideo(request));
		if (refused) {
			return;
		}
		this.localVideo.publishVideo(request);
	}

	reconfigureVideo(request: ReconfigureVideoRequest): void {
		this.localVideo.reconfigureVideo(request);
	}

	unpublishVideo(source: MediaEngineVideoSource): void {
		this.localVideo.unpublishVideo(source);
	}

	private pushLocalVideo(frame: LocalVideoFrame): void {
		const connection = this.connection;
		if (connection == null || connection.released) {
			return;
		}
		connection.session.pushVideoFrame(
			{
				track: frame.track,
				layer: frame.layer,
				codec: frame.codec,
				accessUnit: frame.accessUnit,
				keyframe: frame.keyframe,
				rtpTimestamp: frame.rtpTimestamp,
				temporalId: frame.temporalId,
				temporalLayers: frame.temporalLayers,
			},
			this.env.now(),
		);
		this.pump(connection);
	}

	private applyTargetBitrate(track: MediaTrack, bps: number): void {
		const key = track.kind === 'audio' ? `audio:${track.source}` : `video:${track.track}:${track.layer}`;
		if (bps > 0) {
			this.uplinkTargets.set(key, bps);
		} else {
			this.uplinkTargets.delete(key);
		}
		for (const path of this.connection?.paths.values() ?? []) {
			if (!path.released) {
				this.sizeOutgoingDatagrams(path);
			}
		}
		if (track.kind === 'audio' && track.source === AudioSource.MICROPHONE) {
			this.applyMicrophoneBitrate(bps);
			return;
		}
		if (track.kind === 'audio') {
			const publisher = this.screenAudio;
			const bitrate = Math.min(publisher?.channelBitrateBps ?? 0, bps);
			if (
				publisher == null ||
				bitrate <= 0 ||
				publisher.config.bitrate === bitrate ||
				publisher.encoder.state !== 'configured'
			) {
				return;
			}
			publisher.config = {...publisher.config, bitrate};
			publisher.encoder.configure(publisher.config);
			return;
		}
		this.localVideo.applyTargetBitrate(track.track, track.layer, bps);
	}

	private applyMicrophoneBitrate(bps: number): void {
		const publisher = this.microphone;
		const bitrate = Math.min(publisher?.channelBitrateBps ?? 0, bps);
		if (publisher == null || bitrate <= 0 || publisher.targetBitrateBps === bitrate) {
			return;
		}
		publisher.targetBitrateBps = bitrate;
		try {
			publisher.encoder.setBitrate(bitrate);
		} catch (error) {
			this.warn(MediaPumpWarningOperation.MICROPHONE_AUDIO_ENCODER, error);
		}
	}

	destroy(): void {
		if (this.destroyed) {
			return;
		}
		this.destroyed = true;
		this.stopMicTest(this.micTestGeneration);
		this.unpublishMicrophone();
		this.unpublishScreenAudio();
		this.localVideo.destroy();
		this.detachReferencePort();
		this.deepFilterModel?.free();
		this.deepFilterModel = null;
		this.deepFilterArchive = null;
		this.cancelDeepFilterBuild();
		if (this.early != null) {
			this.discardEarly(this.early);
		}
		const connection = this.connection;
		if (connection != null) {
			connection.session.close(this.env.now());
			this.pump(connection);
			this.releaseConnection(connection);
		}
		this.closePumpWake();
		this.playout.detachPort();
		this.remoteVideo.clear();
		void Promise.allSettled([this.localVideo.readersRetired(), ...this.closingTransports]).then(() =>
			this.post({kind: MediaPumpEventKind.DESTROYED}),
		);
	}

	private refuseAfterDestroy(release: () => void): void {
		if (!this.destroyed) {
			return;
		}
		release();
		throw new Error('Media pump refuses commands after it is destroyed');
	}

	private closeCodec(resource: ClosableMediaResource, operation: MediaPumpWarningOperation): void {
		closeMediaResource(resource, operation, (failed, error) => this.warn(failed, error));
	}

	private cancelReader(reader: ReadableStreamDefaultReader<unknown>, operation: MediaPumpWarningOperation): void {
		reader.cancel().catch((error: unknown) => this.warn(operation, error));
	}

	private postConnectFailed(errorType: ErrorDiagnosticType): void {
		this.post({kind: MediaPumpEventKind.CONNECT_FAILED, errorType, reason: EngineDisconnectReason.ERROR});
	}

	private warn(operation: MediaPumpWarningOperation, error: unknown): void {
		this.post({kind: MediaPumpEventKind.MEDIA_WARNING, operation, errorType: getErrorDiagnosticType(error)});
	}

	private reachMilestone(milestone: MediaMilestone): void {
		if (this.connection == null || this.milestones.has(milestone)) {
			return;
		}
		this.milestones.add(milestone);
		this.post({kind: MediaPumpEventKind.MEDIA_MILESTONE, milestone, family: null});
	}

	private post(event: PumpEvent): void {
		this.env.sink.postMessage(event, pumpEventTransfer(event));
	}
}

export function browserWebMediaFactory(): WebMediaFactory {
	return {
		createWebTransport: (url, options) => new WebTransport(url, options),
		transportRtt: (transport) => webTransportSmoothedRtt(transport),
		createAudioEncoder: (init) => new AudioEncoder(init),
		createVideoEncoder: (init) => new VideoEncoder(init),
		isVideoEncoderConfigSupported: (config) => VideoEncoder.isConfigSupported(config),
		createAudioData: (init) => new AudioData(init),
	};
}
