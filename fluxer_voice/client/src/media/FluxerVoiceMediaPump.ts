// SPDX-License-Identifier: AGPL-3.0-or-later

import {EventEmitter} from 'eventemitter3';
import type {DAVEDeviceSigningKeySource} from '../e2ee/DAVEDeviceSigningKey';
import {DAVEIdentityPersistence} from '../e2ee/DAVEIdentityStore';
import {type ErrorDiagnosticType, getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import {MediaEngineVideoSource} from '../internal/MediaBridgeProtocolTypes';
import {VoiceProcessingMode} from '../internal/MediaBridgeTypes';
import {EngineDisconnectReason, type ParticipantKey} from '../protocol/MediaEngineTypes';
import type {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import {participantKeyId} from '../session/FluxerVoiceRoster';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {audioClockOffsetSeconds} from './AudioClockOrigin';
import {
	type ApmConfig,
	type AudioSource,
	type ClientCoreAssets,
	CpuPressure,
	type DaveInbound,
	DEFAULT_VAD_THRESHOLDS,
	NsMode,
	type SessionDescription,
	type SinkWant,
	type SsrcAssignment,
	type VadThresholds,
	type VideoTrack,
} from './core/ClientCoreBinding';
import {
	type AnimationFrameScheduler,
	type DisplayVisibility,
	documentVisibility,
	MainThreadDisplayFrames,
	workerAnimationFrames,
} from './DisplayFrameClock';
import {FrameBatch} from './FrameBatch';
import {clampInputGain} from './InputGain';
import {createLocalVideoPreviewTrack, type LocalVideoPreviewTrack} from './LocalVideoPreviewTrack';
import {
	type DirectPayloadCommandKind,
	type MediaAddressFamily,
	MediaMilestone,
	type MediaPumpCapabilities,
	type MediaPumpChannel,
	type MediaPumpChannelError,
	type MediaPumpChannelMessage,
	MediaPumpCommandKind,
	MediaPumpEventKind,
	MediaPumpWarningOperation,
	type NoiseStageFailure,
	type PumpAudioDeviceDirection,
	type PumpCommand,
	type PumpConnectRequest,
	type PumpDirectEvent,
	type PumpEarlyConnectRequest,
	type PumpEngineStats,
	type PumpEvent,
	PumpInputChannels,
	type PumpLimitsAck,
	type PumpMediaLimits,
	type PumpMicGate,
	type PumpMoveEvent,
	type PumpMoveRequest,
	type PumpMoveTrackSwitch,
	type PumpReadyMove,
	type PumpReceiveBudget,
	type PumpReceiveReport,
	type PumpReferenceClock,
	type PumpRemoteAudioMix,
	type PumpRemoteVideoGrant,
	type PumpRemoteVideoSink,
	type PumpStandbyRequest,
	type PumpStreamsOutputMode,
	type PumpVideoCodecs,
	type PumpVideoEncoding,
	postPumpCommand,
	type RemoteVideoSurface,
	RemoteVideoSurfaceKind,
	WEB_MEDIA_PUMP_CAPABILITIES,
} from './MediaPumpProtocol';
import {createTrackProcessor, type TrackProcessorSource} from './MediaStreamTrackProcessorPolyfill';
import {createMediaWorker} from './MediaWorkerPrewarm';
import {createMicTestPlayoutNode, type MicTestPlayoutHandle} from './MicTestPlayoutWorklet';
import {
	NATIVE_SCREEN_AUDIO_CHANNELS,
	NATIVE_SCREEN_AUDIO_SAMPLE_RATE_HZ,
	startNativeScreenAudioRelay,
} from './NativeScreenAudioRelay';
import {
	isNativeScreenAudioTrack,
	isNativeScreenCaptureNotice,
	isNativeScreenStartErrorKind,
	NATIVE_SCREEN_SNAPSHOT_MAX_EDGE,
	NATIVE_SCREEN_SNAPSHOT_TIMEOUT_MS,
	NativeScreenCursor,
	NativeScreenEncoderMode,
	type NativeScreenShare,
	type NativeScreenShareRequest,
	NativeScreenShareStartError,
	type NativeScreenSnapshot,
	NativeScreenStartErrorKind,
	nativeScreenShareOf,
} from './NativeScreenShare';
import {
	type NetworkInformationLike,
	type PressureObserverFactory,
	platformNetworkInformation,
	platformPressureObserverFactory,
	ReceiveBudgetDownlink,
	ReceiveBudgetPressure,
} from './ReceiveBudget';
import {
	attachTrackCaptureDelivery,
	createTrackCaptureNode,
	ensureTrackCaptureWorklet,
	TRACK_CAPTURE_CHANNELS_MAX,
} from './TrackCaptureWorklet';
import {trackFrameVideoBuffer} from './TrackFramePort';
import type {VoiceAudioContextLease, VoiceInputContexts} from './VoiceAudioContexts';
import {WebWorkerRequestSettlers} from './WebWorkerRequestSettlers';

export const FluxerVoicePublishSource = Object.freeze({
	MICROPHONE: 'microphone',
	CAMERA: MediaEngineVideoSource.CAMERA,
	SCREEN: MediaEngineVideoSource.SCREEN,
	SCREEN_AUDIO: 'screenAudio',
} as const);

export type FluxerVoicePublishSource = (typeof FluxerVoicePublishSource)[keyof typeof FluxerVoicePublishSource];

export const FluxerVoiceMediaPumpState = Object.freeze({
	IDLE: 'idle',
	CONNECTING: 'connecting',
	CONNECTED: 'connected',
	CLOSED: 'closed',
	DESTROYED: 'destroyed',
} as const);

export type FluxerVoiceMediaPumpState = (typeof FluxerVoiceMediaPumpState)[keyof typeof FluxerVoiceMediaPumpState];

export interface MicrophonePublishOptions {
	readonly bitrateBps: number;
	readonly channels: number;
	readonly inputChannels: PumpInputChannels;
	readonly processingMode: VoiceProcessingMode;
	readonly apm: ApmConfig;
	readonly noiseMode: NsMode;
	readonly vad: VadThresholds;
}

export const DEFAULT_MICROPHONE_PUBLISH_OPTIONS: MicrophonePublishOptions = Object.freeze({
	bitrateBps: 64_000,
	channels: 1,
	inputChannels: PumpInputChannels.FIRST_TWO,
	processingMode: VoiceProcessingMode.VOICE,
	apm: Object.freeze({aecEnabled: true, highPassEnabled: true, agcEnabled: true}),
	noiseMode: NsMode.DEEP_FILTER,
	vad: DEFAULT_VAD_THRESHOLDS,
});

const DEFAULT_VIDEO_CAPTURE = Object.freeze({width: 1280, height: 720, framerate: 30});
const MEDIA_PUMP_RETIRE_MAX_MS = 1_000;

export type FluxerVoiceDaveEvent = Extract<
	PumpEvent,
	{
		readonly kind:
			| typeof MediaPumpEventKind.DAVE_OUTBOUND
			| typeof MediaPumpEventKind.DAVE_EPOCH_AUTHENTICATOR
			| typeof MediaPumpEventKind.DAVE_STREAM_PREVIEW_SECRET
			| typeof MediaPumpEventKind.DAVE_PEER_IDENTITY
			| typeof MediaPumpEventKind.DAVE_LOCAL_IDENTITY
			| typeof MediaPumpEventKind.DAVE_GROUP_KEYED
			| typeof MediaPumpEventKind.DAVE_GROUP_FAILED;
	}
>;

export type FluxerVoiceVideoDecodeFailure = Omit<
	Extract<PumpEvent, {readonly kind: typeof MediaPumpEventKind.VIDEO_DECODE_FAILED}>,
	'kind'
>;

export type RemoteAudioPlayoutAttachment = Omit<
	Extract<PumpCommand, {readonly kind: typeof MediaPumpCommandKind.ATTACH_REMOTE_AUDIO_PLAYOUT}>,
	'kind'
>;

export interface RemoteSpeakingEdge {
	readonly key: ParticipantKey;
	readonly source: AudioSource;
	readonly speaking: boolean;
}

export interface FluxerVoiceMediaPumpEvents {
	disconnected: (reason: EngineDisconnectReason) => void;
	stats: (stats: PumpEngineStats) => void;
	micVadOpen: (open: boolean) => void;
	remoteSpeaking: (edges: ReadonlyArray<RemoteSpeakingEdge>) => void;
	microphoneError: (failing: boolean) => void;
	mediaMilestone: (milestone: MediaMilestone, family: MediaAddressFamily | null) => void;
	noiseStageFailed: (stage: NoiseStageFailure, reason: string | null) => void;
	enhancedNoiseAvailability: (available: boolean) => void;
	noiseSuppressionFallback: (active: boolean) => void;
	deepFilterPending: (pending: boolean) => void;
	publicationEnded: (source: FluxerVoicePublishSource) => void;
	rateLowered: (source: MediaEngineVideoSource, framerate: number) => void;
	rateReset: (source: MediaEngineVideoSource) => void;
	localVideoPreview: (capture: MediaStreamTrack, preview: MediaStreamTrack | null) => void;
	cameraBackup: (codecGeneration: number, active: boolean) => void;
	dave: (event: FluxerVoiceDaveEvent) => void;
	videoDecodeFailed: (failure: FluxerVoiceVideoDecodeFailure) => void;
	videoDecodeRecovered: (key: ParticipantKey, track: VideoTrack) => void;
	videoEncodeFailed: (
		source: FluxerVoicePublishSource,
		detail: string,
		codecs: ReadonlyArray<VoiceVideoCodecInternalName>,
	) => void;
	limitsAck: (ack: PumpLimitsAck) => void;
	receiveReports: (reports: ReadonlyArray<PumpReceiveReport>) => void;
	receiveBudget: (budget: PumpReceiveBudget) => void;
	remoteVideoSinks: (revision: number, sinks: ReadonlyArray<PumpRemoteVideoSink>) => void;
	remoteVideoRefused: (key: ParticipantKey, track: VideoTrack, maxPixelCount: number) => void;
	remoteVideoRestored: (key: ParticipantKey, track: VideoTrack) => void;
	remoteVideoSurfacePainted: (surfaceId: number) => void;
	remoteVideoFrozen: (key: ParticipantKey, track: VideoTrack, frozen: boolean) => void;
	move: (event: PumpMoveEvent) => void;
	direct: (event: PumpDirectEvent) => void;
	micTestLevel: (generation: number, rms: number) => void;
	micTestEnded: (generation: number) => void;
}

export interface FluxerVoiceMicTestPlayout {
	readonly context: AudioContext;
	readonly destination: AudioNode;
}

export interface FluxerVoiceMicTestRequest {
	readonly track: MediaStreamTrack | null;
	readonly playout: FluxerVoiceMicTestPlayout | null;
	readonly assets: ClientCoreAssets | null;
	readonly channels: number;
	readonly inputChannels: PumpInputChannels;
	readonly apm: ApmConfig;
	readonly noiseMode: NsMode;
	readonly vad: VadThresholds;
	readonly monitor: boolean;
	readonly monitorGain: number;
	readonly monitorDelayMs: number;
}

export class FluxerVoiceMicTestSupersededError extends Error {
	constructor() {
		super('A newer mic test replaced this one');
		this.name = 'FluxerVoiceMicTestSupersededError';
	}
}

interface MicrophoneCaptureGraph {
	readonly context: AudioContext;
	readonly source: MediaStreamAudioSourceNode;
	release(): void;
}

export interface FluxerVoiceReceiveBudgetWatcher {
	readonly budget: FluxerVoiceMediaPumpEvents['receiveBudget'];
	readonly sinks: FluxerVoiceMediaPumpEvents['remoteVideoSinks'];
}

export interface FluxerVoiceMediaPumpOptions {
	readonly logger: VoiceClientLogger;
	readonly createChannel?: () => MediaPumpChannel;
	readonly capabilities?: MediaPumpCapabilities;
	readonly deviceSigningKey?: DAVEDeviceSigningKeySource | null;
	readonly inputContexts?: VoiceInputContexts;
	readonly prewarmMicrophoneCapture?: boolean;
	readonly pressureObserverFactory?: PressureObserverFactory | null;
	readonly networkInformation?: NetworkInformationLike | null;
	readonly animationFrames?: AnimationFrameScheduler | null;
	readonly displayVisibility?: DisplayVisibility | null;
	readonly timeOriginMs?: number;
}

export class FluxerVoiceMediaPumpUnavailableError extends Error {
	constructor(readonly state: FluxerVoiceMediaPumpState) {
		super(`Fluxer voice media pump refuses this call while ${state}`);
		this.name = 'FluxerVoiceMediaPumpUnavailableError';
	}
}

export class FluxerVoicePublicationSupersededError extends Error {
	constructor(readonly source: FluxerVoicePublishSource) {
		super(`Fluxer voice ${source} publication was superseded before the media worker received it`);
		this.name = 'FluxerVoicePublicationSupersededError';
	}
}

export class FluxerVoiceReceiveOnlyError extends Error {
	constructor(readonly source: FluxerVoicePublishSource) {
		super(`Fluxer voice ${source} cannot publish while the session is receive-only`);
		this.name = 'FluxerVoiceReceiveOnlyError';
	}
}

export class FluxerVoiceMediaConnectError extends Error {
	constructor(
		readonly reason: EngineDisconnectReason,
		readonly errorType: ErrorDiagnosticType | null,
	) {
		super(`Fluxer voice media connection failed: ${reason}`);
		this.name = 'FluxerVoiceMediaConnectError';
	}
}

export class FluxerVoiceMediaRequestError extends Error {
	constructor(readonly detail: string) {
		super(`Fluxer voice media worker refused the request: ${detail}`);
		this.name = 'FluxerVoiceMediaRequestError';
	}
}

const PendingRequestKind = Object.freeze({
	PARTICIPANT: 'participant',
	DAVE: 'dave',
} as const);

type PendingRequestKind = (typeof PendingRequestKind)[keyof typeof PendingRequestKind];

interface PendingRequest {
	readonly kind: PendingRequestKind;
	readonly resolve: () => void;
	readonly reject: (error: Error) => void;
}

interface Publication {
	readonly generation: number;
	readonly release: () => void;
	readonly stopCommand?: PumpCommand;
	readonly nativeScreen?: NativeScreenPublication;
	readonly preview?: LocalVideoPreviewTrack;
}

interface NativeScreenPublication {
	readonly share: NativeScreenShare;
	encoding: PumpVideoEncoding;
}

interface NativeScreenStart {
	readonly share: NativeScreenShare;
	readonly resolve: () => void;
	readonly reject: (error: Error) => void;
	timer: ReturnType<typeof globalThis.setTimeout> | null;
}

interface PendingSnapshot {
	readonly resolve: (snapshot: NativeScreenSnapshot | null) => void;
	readonly timer: ReturnType<typeof globalThis.setTimeout>;
}

const SYSTEM_DEFAULT_DEVICE_IDS: ReadonlySet<string> = new Set(['', 'default', 'communications']);

export function isSystemDefaultDeviceId(deviceId: string | undefined): boolean {
	return SYSTEM_DEFAULT_DEVICE_IDS.has(deviceId ?? '');
}

export function nativeDeviceLabel(deviceId: string | undefined, label: string): string | null {
	const trimmed = label.trim();
	return isSystemDefaultDeviceId(deviceId) || trimmed === '' ? null : trimmed;
}

function isMicrophoneWarning(operation: MediaPumpWarningOperation): boolean {
	return (
		operation === MediaPumpWarningOperation.MICROPHONE_CAPTURE ||
		operation === MediaPumpWarningOperation.MICROPHONE_PERMISSION
	);
}

function nativeScreenRate(ceiling: number, value: number | null): number {
	const limit = Math.max(1, Math.round(ceiling));
	if (value === null || !Number.isFinite(value) || value < 1) {
		return limit;
	}
	return Math.min(limit, Math.round(value));
}

export function nativeScreenStartCommand(
	request: NativeScreenShareRequest,
	generation: number,
	encoding: PumpVideoEncoding,
	screenCodec: VoiceVideoCodecInternalName | null,
): Extract<PumpCommand, {kind: typeof MediaPumpCommandKind.START_SCREEN_NATIVE}> {
	return {
		kind: MediaPumpCommandKind.START_SCREEN_NATIVE,
		generation,
		sourceId: request.sourceId,
		fps: nativeScreenRate(request.fps, encoding.maxFramerate),
		maxBitrate: nativeScreenRate(request.maxBitrate, encoding.maxBitrateBps),
		maxWidth: request.maxWidth,
		maxHeight: request.maxHeight,
		codecs: screenCodec === null ? request.codecs : [screenCodec],
		cursor: request.cursor ?? NativeScreenCursor.AUTO,
		encoderMode: request.encoderMode ?? NativeScreenEncoderMode.AUTO,
	};
}

function validSnapshot(
	width: number,
	height: number,
	rgba: Uint8Array<ArrayBuffer> | null,
): NativeScreenSnapshot | null {
	if (
		rgba === null ||
		!Number.isInteger(width) ||
		!Number.isInteger(height) ||
		width < 1 ||
		height < 1 ||
		Math.max(width, height) > NATIVE_SCREEN_SNAPSHOT_MAX_EDGE ||
		rgba.byteLength !== width * height * 4
	) {
		return null;
	}
	return {width, height, rgba};
}

function inputLatencySeconds(track: MediaStreamTrack): number {
	const latency = (track.getSettings() as {readonly latency?: unknown}).latency;
	return typeof latency === 'number' && Number.isFinite(latency) && latency > 0 ? latency : 0;
}

function trackChannelCount(track: MediaStreamTrack, publishChannels: number): number {
	const channelCount = track.getSettings().channelCount;
	if (channelCount == null || !Number.isSafeInteger(channelCount) || channelCount <= publishChannels) {
		return publishChannels;
	}
	return Math.min(channelCount, TRACK_CAPTURE_CHANNELS_MAX);
}

function positiveSetting(value: number | undefined, fallback: number): number {
	return value != null && Number.isFinite(value) && value > 0 ? value : fallback;
}

export class FluxerVoiceMediaPump extends EventEmitter<FluxerVoiceMediaPumpEvents> {
	private readonly channel: MediaPumpChannel;
	private failedBeforeConnect: EngineDisconnectReason | null = null;
	private workerReplied = false;
	private stateValue: FluxerVoiceMediaPumpState = FluxerVoiceMediaPumpState.IDLE;
	private readonly settlers = new WebWorkerRequestSettlers({
		setTimeout: (callback, timeoutMs) => globalThis.setTimeout(callback, timeoutMs) as unknown as number,
		clearTimeout: (timeout) => globalThis.clearTimeout(timeout),
	});
	private generation = 0;
	private requestId = 0;
	private surfaceId = 0;
	private readonly claims = new Map<FluxerVoicePublishSource, number>();
	private readonly publications = new Map<FluxerVoicePublishSource, Publication>();
	private readonly requests = new Map<number, PendingRequest>();
	private readonly snapshots = new Map<number, PendingSnapshot>();
	private noiseGeneration = 0;
	private readonly nativeStarts = new Map<number, NativeScreenStart>();
	private nativeScreenRunning = false;
	private enhancedNoiseAvailable: boolean | null = null;
	private microphoneProcessingMode: VoiceProcessingMode = DEFAULT_MICROPHONE_PUBLISH_OPTIONS.processingMode;
	private microphoneApm: ApmConfig = DEFAULT_MICROPHONE_PUBLISH_OPTIONS.apm;
	private microphoneNoiseMode: NsMode = DEFAULT_MICROPHONE_PUBLISH_OPTIONS.noiseMode;
	private microphoneVad: VadThresholds = DEFAULT_MICROPHONE_PUBLISH_OPTIONS.vad;
	private videoCodecs: PumpVideoCodecs | null = null;
	private pendingDescription: SessionDescription | null = null;
	private pendingVideoCodecs: PumpVideoCodecs | null = null;
	private pendingSinkWants: ReadonlyArray<SinkWant> | null = null;
	private pendingMediaLimits: PumpMediaLimits | null = null;
	private readonly pendingRemoteVideoGrants = new Map<string, PumpCommand>();
	private readonly pendingVideoPauses = new Map<number, PumpCommand>();
	private pendingReceiveReports: PumpCommand | null = null;
	private pendingQosVersion: PumpCommand | null = null;
	private readonly cpuPressure: ReceiveBudgetPressure | null;
	private readonly downlink: ReceiveBudgetDownlink;
	private sessionOpen = false;
	private opened: Promise<void> | null = null;
	private openedSettler: {readonly resolve: () => void; readonly reject: (error: Error) => void} | null = null;
	private warmMicrophoneInput: VoiceAudioContextLease | null = null;
	private receiveOnlyValue = false;
	private publishGenerationValue = 0;
	private readonly displayFrames: MainThreadDisplayFrames;
	private readonly speakingEdges = new FrameBatch<string, RemoteSpeakingEdge>((edges) =>
		this.emit('remoteSpeaking', edges),
	);
	private micTestCounter = 0;
	private micTestGeneration = 0;
	private micTestRelease: (() => void) | null = null;
	private corePanic: string | null = null;

	constructor(private readonly options: FluxerVoiceMediaPumpOptions) {
		super();
		this.channel = (options.createChannel ?? createMediaWorker)();
		this.channel.addEventListener('message', this.onWorkerMessage);
		this.channel.addEventListener('error', this.onWorkerError);
		this.displayFrames = new MainThreadDisplayFrames({
			frames: options.animationFrames === undefined ? workerAnimationFrames(globalThis) : options.animationFrames,
			timeOriginMs: options.timeOriginMs ?? globalThis.performance?.timeOrigin ?? 0,
			visibility:
				options.displayVisibility === undefined ? documentVisibility(globalThis.document) : options.displayVisibility,
			tick: (atEpochUs) => this.post({kind: MediaPumpCommandKind.DISPLAY_FRAME, atEpochUs}),
			hidden: (hidden) => this.post({kind: MediaPumpCommandKind.DISPLAY_HIDDEN, hidden}),
		});
		this.cpuPressure = this.native
			? null
			: new ReceiveBudgetPressure(
					options.pressureObserverFactory === undefined
						? platformPressureObserverFactory()
						: options.pressureObserverFactory,
					(pressure) => this.postConnected({kind: MediaPumpCommandKind.SET_CPU_PRESSURE, pressure}),
				);
		this.downlink = new ReceiveBudgetDownlink(
			options.networkInformation === undefined ? platformNetworkInformation() : options.networkInformation,
			(bps) => this.postConnected({kind: MediaPumpCommandKind.SET_DOWNLINK_ESTIMATE, bps}),
		);
		if (options.prewarmMicrophoneCapture === true && !this.native) {
			this.warmMicrophoneInput = this.warmMicrophoneCapture();
		}
	}

	get state(): FluxerVoiceMediaPumpState {
		return this.stateValue;
	}

	get receiveOnly(): boolean {
		return this.receiveOnlyValue;
	}

	get publishGeneration(): number {
		return this.publishGenerationValue;
	}

	setReceiveOnly(receiveOnly: boolean, generation: number): boolean {
		if (
			this.stateValue === FluxerVoiceMediaPumpState.DESTROYED ||
			this.stateValue === FluxerVoiceMediaPumpState.CLOSED ||
			!Number.isSafeInteger(generation) ||
			generation <= this.publishGenerationValue
		) {
			return false;
		}
		this.publishGenerationValue = generation;
		this.receiveOnlyValue = receiveOnly;
		if (receiveOnly) {
			this.endPublicationsForReceiveOnly();
		}
		if (this.stateValue !== FluxerVoiceMediaPumpState.IDLE) {
			this.post({kind: MediaPumpCommandKind.SET_RECEIVE_ONLY, receiveOnly, generation});
		}
		return true;
	}

	private endPublicationsForReceiveOnly(): void {
		const sources = [...this.publications.keys()];
		this.claims.clear();
		this.nativeScreenRunning = false;
		this.dropNativeStarts(new FluxerVoiceReceiveOnlyError(FluxerVoicePublishSource.SCREEN));
		this.releasePublications();
		this.settleSnapshotsWithoutScreen();
		for (const source of sources) {
			this.emit('publicationEnded', source);
		}
	}

	async connect(request: PumpConnectRequest): Promise<void> {
		this.requireState(FluxerVoiceMediaPumpState.IDLE);
		this.receiveOnlyValue = request.receiveOnly;
		this.publishGenerationValue = request.publishGeneration;
		if (this.failedBeforeConnect != null) {
			this.stateValue = FluxerVoiceMediaPumpState.CLOSED;
			throw new FluxerVoiceMediaConnectError(this.failedBeforeConnect, null);
		}
		this.stateValue = FluxerVoiceMediaPumpState.CONNECTING;
		this.cpuPressure?.start();
		this.downlink.start();
		this.armSessionOpened();
		const connected = this.settlers.createConnectPromise();
		if (this.suppliesDeviceSigningKey(request)) {
			void this.postDeviceConnect(request);
		} else {
			this.postConnect(request);
		}
		try {
			await connected;
		} catch (error) {
			if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
				this.stateValue = FluxerVoiceMediaPumpState.CLOSED;
			}
			this.dropPendingSessionState();
			this.stopReceiveBudgetInputs();
			this.rejectRequests();
			this.settleSessionOpened(error instanceof Error ? error : new Error('Media worker connect failed'));
			throw error;
		}
	}

	earlyConnect(request: PumpEarlyConnectRequest): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.IDLE || this.failedBeforeConnect != null) {
			return;
		}
		try {
			this.post({kind: MediaPumpCommandKind.EARLY_CONNECT, request});
		} catch {
			return;
		}
	}

	sessionOpened(): Promise<void> {
		return this.opened ?? Promise.reject(new FluxerVoiceMediaPumpUnavailableError(this.stateValue));
	}

	private armSessionOpened(): void {
		this.sessionOpen = false;
		const opened = new Promise<void>((resolve, reject) => {
			this.openedSettler = {resolve, reject};
		});
		opened.catch(() => {});
		this.opened = opened;
	}

	private settleSessionOpened(error: Error | null): void {
		const settler = this.openedSettler;
		this.openedSettler = null;
		if (settler == null) {
			return;
		}
		if (error == null) {
			this.sessionOpen = true;
			settler.resolve();
		} else {
			settler.reject(error);
		}
	}

	private suppliesDeviceSigningKey(request: PumpConnectRequest): boolean {
		return this.native && request.identityPersistence === DAVEIdentityPersistence.DEVICE;
	}

	get native(): boolean {
		return (this.options.capabilities ?? WEB_MEDIA_PUMP_CAPABILITIES).native;
	}

	private postConnect(request: PumpConnectRequest): void {
		try {
			this.post({kind: MediaPumpCommandKind.CONNECT, request});
		} catch (error) {
			this.settlers.settleConnect(error instanceof Error ? error : new Error('Media worker refused the connect'));
		}
	}

	private async postDeviceConnect(request: PumpConnectRequest): Promise<void> {
		const source = this.options.deviceSigningKey ?? null;
		const staticClientSessionId = request.staticClientSessionId;
		let identityPrivateKey: Uint8Array;
		try {
			if (source == null || staticClientSessionId == null) {
				throw new Error('A device DAVE identity on the native engine needs a signing key source');
			}
			identityPrivateKey = await source(staticClientSessionId);
		} catch (error) {
			this.settlers.settleConnect(error instanceof Error ? error : new Error('DAVE device signing key failed'));
			return;
		}
		try {
			if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
				this.postConnect({...request, identityPrivateKey});
			}
		} finally {
			identityPrivateKey.fill(0);
		}
	}

	setSessionDescription(description: SessionDescription): void {
		this.requireLive();
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING && !this.sessionOpen) {
			this.pendingDescription = description;
			return;
		}
		this.post({kind: MediaPumpCommandKind.SET_SESSION_DESCRIPTION, description});
	}

	setVideoCodecs(codecs: PumpVideoCodecs): void {
		this.requireLive();
		this.videoCodecs = codecs;
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
			this.pendingVideoCodecs = codecs;
			return;
		}
		this.post({kind: MediaPumpCommandKind.SET_VIDEO_CODECS, codecs});
	}

	sendSinkWants(wants: ReadonlyArray<SinkWant>): void {
		this.requireLive();
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
			this.pendingSinkWants = wants;
			return;
		}
		this.post({kind: MediaPumpCommandKind.SET_SINK_WANTS, wants});
	}

	replaceMediaLimits(limits: PumpMediaLimits): void {
		this.requireLive();
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
			this.pendingMediaLimits = limits;
			return;
		}
		this.post({kind: MediaPumpCommandKind.REPLACE_MEDIA_LIMITS, limits});
	}

	setRemoteVideoGrant(key: ParticipantKey, track: VideoTrack, grant: PumpRemoteVideoGrant | null): void {
		this.requireLive();
		const command: PumpCommand = {kind: MediaPumpCommandKind.SET_REMOTE_VIDEO_GRANT, key, track, grant};
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
			this.pendingRemoteVideoGrants.set(`${key.userId}:${key.sessionId}:${track}`, command);
			return;
		}
		this.post(command);
	}

	setVideoPaused(ssrc: number, paused: boolean): void {
		this.requireLive();
		const command: PumpCommand = {kind: MediaPumpCommandKind.SET_VIDEO_PAUSED, ssrc, paused};
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
			this.pendingVideoPauses.set(ssrc, command);
			return;
		}
		this.post(command);
	}

	beginMove(request: PumpMoveRequest): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED) {
			this.emit('move', {kind: MediaPumpEventKind.MOVE_REFUSED, moveId: request.moveId, error: this.stateValue});
			return;
		}
		this.post({kind: MediaPumpCommandKind.BEGIN_MOVE, request});
	}

	bindMove(moveId: string, ready: PumpReadyMove): void {
		this.postMove({kind: MediaPumpCommandKind.BIND_MOVE, moveId, ...ready});
	}

	switchMoveSignalling(moveId: string, lastSeq: number): void {
		this.postMove({kind: MediaPumpCommandKind.SWITCH_MOVE_SIGNALLING, moveId, lastSeq});
	}

	switchMoveTracks(moveId: string, tracks: ReadonlyArray<PumpMoveTrackSwitch>): void {
		this.postMove({kind: MediaPumpCommandKind.SWITCH_MOVE_TRACKS, moveId, tracks});
	}

	cancelMove(moveId: string): void {
		this.postMove({kind: MediaPumpCommandKind.CANCEL_MOVE, moveId});
	}

	setStandby(standby: PumpStandbyRequest | null): void {
		this.postMove({kind: MediaPumpCommandKind.SET_STANDBY, standby});
	}

	private postMove(command: PumpCommand): void {
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
			this.post(command);
		}
	}

	setQosVersion(version: number): void {
		if (
			this.stateValue === FluxerVoiceMediaPumpState.CLOSED ||
			this.stateValue === FluxerVoiceMediaPumpState.DESTROYED
		) {
			return;
		}
		const command: PumpCommand = {kind: MediaPumpCommandKind.SET_QOS_VERSION, version};
		if (
			this.stateValue === FluxerVoiceMediaPumpState.IDLE ||
			this.stateValue === FluxerVoiceMediaPumpState.CONNECTING
		) {
			this.pendingQosVersion = command;
			return;
		}
		this.post(command);
	}

	watchReceiveBudget(watcher: FluxerVoiceReceiveBudgetWatcher): void {
		this.on('receiveBudget', watcher.budget);
		this.on('remoteVideoSinks', watcher.sinks);
	}

	applyMediaSinkState(payload: string): void {
		this.postConnected({kind: MediaPumpCommandKind.APPLY_MEDIA_SINK_STATE, payload});
	}

	get directCapable(): boolean {
		return (this.options.capabilities ?? WEB_MEDIA_PUMP_CAPABILITIES).direct;
	}

	sendDirect(kind: DirectPayloadCommandKind, payload: string): boolean {
		if (!this.directCapable || this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED) {
			return false;
		}
		this.post({kind, payload});
		return true;
	}

	setDirectConsent(consent: boolean, relayOnly: boolean): boolean {
		if (!this.directCapable || this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED) {
			return false;
		}
		this.post({kind: MediaPumpCommandKind.DIRECT_CONSENT, consent, relayOnly});
		return true;
	}

	closeDirect(directId: string, generation: number): void {
		if (this.directCapable && this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
			this.post({kind: MediaPumpCommandKind.DIRECT_CLOSE, directId, generation});
		}
	}

	private postConnected(command: PumpCommand): void {
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
			this.post(command);
		}
	}

	private stopReceiveBudgetInputs(): void {
		this.cpuPressure?.stop();
		this.downlink.stop();
	}

	requestReceiveReports(ssrcs: ReadonlyArray<number>, intervalMs: number): void {
		this.requireLive();
		const command: PumpCommand = {kind: MediaPumpCommandKind.REQUEST_RECEIVE_REPORTS, ssrcs, intervalMs};
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
			this.pendingReceiveReports = command;
			return;
		}
		this.post(command);
	}

	setMicGate(gate: PumpMicGate): void {
		this.requireLive();
		this.post({kind: MediaPumpCommandKind.SET_MIC_GATE, gate});
	}

	setAudioDtx(enabled: boolean): void {
		this.requireLive();
		this.post({kind: MediaPumpCommandKind.SET_AUDIO_DTX, enabled});
	}

	setSelfDeaf(deaf: boolean): void {
		this.requireLive();
		this.post({kind: MediaPumpCommandKind.SET_SELF_DEAF, deaf});
	}

	setMembersExpected(expected: boolean): void {
		this.requireLive();
		this.post({kind: MediaPumpCommandKind.SET_MEMBERS_EXPECTED, expected});
	}

	setScreenAudioMuted(muted: boolean): void {
		this.requireLive();
		this.post({kind: MediaPumpCommandKind.SET_SCREEN_AUDIO_MUTED, muted});
	}

	recognizeParticipants(keys: ReadonlyArray<ParticipantKey>): Promise<void> {
		return this.request(PendingRequestKind.PARTICIPANT, (requestId) => ({
			kind: MediaPumpCommandKind.RECOGNIZE_PARTICIPANTS,
			requestId,
			keys,
		}));
	}

	forgetParticipant(key: ParticipantKey): Promise<void> {
		return this.request(PendingRequestKind.PARTICIPANT, (requestId) => ({
			kind: MediaPumpCommandKind.FORGET_PARTICIPANT,
			requestId,
			key,
		}));
	}

	setParticipantSsrcs(key: ParticipantKey, ssrcs: ReadonlyArray<SsrcAssignment>): Promise<void> {
		return this.request(PendingRequestKind.PARTICIPANT, (requestId) => ({
			kind: MediaPumpCommandKind.SET_PARTICIPANT_SSRCS,
			requestId,
			key,
			ssrcs,
		}));
	}

	daveControl(message: DaveInbound): Promise<void> {
		return this.request(PendingRequestKind.DAVE, (requestId) => ({
			kind: MediaPumpCommandKind.DAVE_CONTROL,
			requestId,
			message,
		}));
	}

	attachReferencePort(port: MessagePort, clock: PumpReferenceClock): void {
		this.requireNotDestroyedOrRelease(() => port.close());
		this.post({kind: MediaPumpCommandKind.ATTACH_REFERENCE_PORT, port, clock});
	}

	setReferenceClock(clock: PumpReferenceClock): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.SET_REFERENCE_CLOCK, clock});
		}
	}

	setNoiseSuppression(mode: NsMode): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.microphoneNoiseMode = mode;
			this.noiseGeneration += 1;
			this.post({kind: MediaPumpCommandKind.SET_NOISE_SUPPRESSION, mode, generation: this.noiseGeneration});
			this.emit('noiseSuppressionFallback', false);
			this.emit('deepFilterPending', false);
		}
	}

	onNoiseSuppressionFallback(listener: (active: boolean) => void): () => void {
		this.on('noiseSuppressionFallback', listener);
		return () => {
			this.off('noiseSuppressionFallback', listener);
		};
	}

	onDeepFilterPending(listener: (pending: boolean) => void): () => void {
		this.on('deepFilterPending', listener);
		return () => {
			this.off('deepFilterPending', listener);
		};
	}

	setApmConfig(apm: ApmConfig): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.microphoneApm = apm;
			this.post({kind: MediaPumpCommandKind.SET_APM_CONFIG, apm});
		}
	}

	setVadThresholds(vad: VadThresholds): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.microphoneVad = vad;
			this.post({kind: MediaPumpCommandKind.SET_VAD_THRESHOLDS, vad});
		}
	}

	setInputGain(gain: number): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.SET_INPUT_GAIN, gain: clampInputGain(gain)});
		}
	}

	setCaptureOsEffects(enabled: boolean): void {
		if (this.native && this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.SET_CAPTURE_OS_EFFECTS, enabled});
		}
	}

	setMicrophoneProcessingMode(mode: VoiceProcessingMode): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.microphoneProcessingMode = mode;
			this.post({kind: MediaPumpCommandKind.SET_MICROPHONE_PROCESSING_MODE, mode});
		}
	}

	onRemoteVideoFrozen(listener: FluxerVoiceMediaPumpEvents['remoteVideoFrozen']): () => void {
		this.on('remoteVideoFrozen', listener);
		return () => {
			this.off('remoteVideoFrozen', listener);
		};
	}

	onRemoteVideoSurfacePainted(listener: (surfaceId: number) => void): () => void {
		this.on('remoteVideoSurfacePainted', listener);
		return () => {
			this.off('remoteVideoSurfacePainted', listener);
		};
	}

	onEnhancedNoiseAvailability(listener: (available: boolean) => void): () => void {
		this.on('enhancedNoiseAvailability', listener);
		if (this.enhancedNoiseAvailable !== null) {
			listener(this.enhancedNoiseAvailable);
		}
		return () => {
			this.off('enhancedNoiseAvailability', listener);
		};
	}

	onNoiseStageFailed(listener: (stage: NoiseStageFailure, reason: string | null) => void): () => void {
		this.on('noiseStageFailed', listener);
		return () => {
			this.off('noiseStageFailed', listener);
		};
	}

	detachReferencePort(): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.DETACH_REFERENCE_PORT});
		}
	}

	attachPlayoutPort(port: MessagePort): void {
		this.requireNotDestroyedOrRelease(() => port.close());
		this.post({kind: MediaPumpCommandKind.ATTACH_PLAYOUT_PORT, port});
	}

	detachPlayoutPort(): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.DETACH_PLAYOUT_PORT});
		}
	}

	attachRemoteAudioPlayout(attachment: RemoteAudioPlayoutAttachment): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.ATTACH_REMOTE_AUDIO_PLAYOUT, ...attachment});
		}
	}

	detachRemoteAudioPlayout(key: ParticipantKey, source: AudioSource): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.DETACH_REMOTE_AUDIO_PLAYOUT, key, source});
		}
	}

	setRemoteAudioMix(key: ParticipantKey, source: AudioSource, mix: PumpRemoteAudioMix): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.SET_REMOTE_AUDIO_MIX, key, source, ...mix});
		}
	}

	setAudioDevice(
		direction: PumpAudioDeviceDirection,
		label: string | null,
		inputChannels: PumpInputChannels | null,
	): void {
		if (this.native && this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.SET_AUDIO_DEVICE, direction, deviceId: null, label, inputChannels});
		}
	}

	setStreamsOutput(mode: PumpStreamsOutputMode, label: string | null): void {
		if (this.native && this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.SET_STREAMS_OUTPUT, mode, deviceId: null, label});
		}
	}

	attachRemoteVideoSurface(key: ParticipantKey, source: MediaEngineVideoSource, surface: RemoteVideoSurface): number {
		this.requireNotDestroyedOrRelease(() => {
			if (surface.kind === RemoteVideoSurfaceKind.FRAME_PORT) {
				surface.port.close();
			}
		});
		this.surfaceId += 1;
		const surfaceId = this.surfaceId;
		this.post({kind: MediaPumpCommandKind.ATTACH_REMOTE_VIDEO_SURFACE, surfaceId, key, source, surface});
		return surfaceId;
	}

	detachRemoteVideoSurface(surfaceId: number): void {
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.DETACH_REMOTE_VIDEO_SURFACE, surfaceId});
		}
	}

	async publishMicrophone(
		track: MediaStreamTrack,
		options: MicrophonePublishOptions = DEFAULT_MICROPHONE_PUBLISH_OPTIONS,
	): Promise<void> {
		const source = FluxerVoicePublishSource.MICROPHONE;
		const generation = this.claim(source);
		this.microphoneProcessingMode = options.processingMode;
		this.microphoneApm = options.apm;
		this.microphoneNoiseMode = options.noiseMode;
		this.microphoneVad = options.vad;
		if (this.native) {
			this.publishNativeMicrophone(options, generation);
			return;
		}
		const graph = this.acquireMicrophoneSource(track);
		let node: AudioWorkletNode | null = null;
		const onStateChange = (): void => {
			if (graph.context.state === 'running' && this.publications.get(source)?.generation === generation) {
				this.post({
					kind: MediaPumpCommandKind.SET_MICROPHONE_CLOCK,
					generation,
					clockOffsetSeconds: audioClockOffsetSeconds(graph.context),
				});
			}
		};
		const release = (): void => {
			graph.context.removeEventListener('statechange', onStateChange);
			const failures: Array<unknown> = [];
			for (const step of [() => graph.source.disconnect(), () => node?.disconnect(), () => node?.port.close()]) {
				try {
					step();
				} catch (error) {
					failures.push(error);
				}
			}
			graph.release();
			if (failures.length > 0) {
				this.options.logger.warn('voice.fluxer_voice_microphone_release.failed', {
					error: new AggregateError(failures, 'Microphone capture graph release failed'),
				});
			}
		};
		try {
			node = await createTrackCaptureNode({
				context: graph.context,
				channelCount: trackChannelCount(track, options.channels),
				latencySeconds: graph.context.baseLatency + inputLatencySeconds(track),
				selection: {inputChannels: options.inputChannels, outputChannels: options.channels},
			});
			this.requireClaim(source, generation);
			graph.source.connect(node);
			node.connect(graph.context.destination);
			await graph.context.resume();
			this.requireClaim(source, generation);
			const clockOffsetSeconds = audioClockOffsetSeconds(graph.context);
			const port = attachTrackCaptureDelivery({port: node.port});
			this.commitPublication(source, {generation, release}, () =>
				this.postOrClose(port, {
					kind: MediaPumpCommandKind.PUBLISH_MICROPHONE,
					generation,
					port,
					bitrateBps: options.bitrateBps,
					channels: options.channels,
					processingMode: this.microphoneProcessingMode,
					apm: this.microphoneApm,
					noiseMode: this.microphoneNoiseMode,
					vad: this.microphoneVad,
					clockOffsetSeconds,
				}),
			);
			graph.context.addEventListener('statechange', onStateChange);
		} catch (error) {
			release();
			throw error;
		}
	}

	async publishVideo(
		track: MediaStreamTrack,
		source: MediaEngineVideoSource,
		encoding: PumpVideoEncoding,
	): Promise<void> {
		const generation = this.claim(source);
		const nativeScreen = source === MediaEngineVideoSource.SCREEN ? nativeScreenShareOf(track) : null;
		if (source === MediaEngineVideoSource.SCREEN) {
			this.supersedeNativeStarts(nativeScreen);
			if (nativeScreen === null) {
				this.nativeScreenRunning = false;
			}
		}
		if (nativeScreen !== null) {
			return this.publishNativeScreen(nativeScreen, generation, encoding);
		}
		const settings = track.getSettings();
		const framerate = positiveSetting(settings.frameRate, DEFAULT_VIDEO_CAPTURE.framerate);
		const processor = createTrackProcessor<VideoFrame>(track, trackFrameVideoBuffer(framerate), this.options.logger);
		const preview = createLocalVideoPreviewTrack(track);
		this.publishReadable(
			source,
			generation,
			processor,
			{
				kind: MediaPumpCommandKind.PUBLISH_VIDEO,
				generation,
				source,
				frames: processor.frames,
				captureWidth: positiveSetting(settings.width, DEFAULT_VIDEO_CAPTURE.width),
				captureHeight: positiveSetting(settings.height, DEFAULT_VIDEO_CAPTURE.height),
				framerate,
				encoding,
				preview: preview.writable,
				previewInWorker: preview.writable === null,
			},
			preview,
		);
	}

	snapshotScreenFrame(maxEdge: number): Promise<NativeScreenSnapshot | null> {
		if (
			this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED ||
			this.publications.get(FluxerVoicePublishSource.SCREEN)?.stopCommand === undefined
		) {
			return Promise.resolve(null);
		}
		this.requestId += 1;
		const requestId = this.requestId;
		return new Promise<NativeScreenSnapshot | null>((resolve) => {
			const timer = globalThis.setTimeout(
				() => this.settleSnapshot(requestId, null),
				NATIVE_SCREEN_SNAPSHOT_TIMEOUT_MS,
			);
			this.snapshots.set(requestId, {resolve, timer});
			try {
				this.post({kind: MediaPumpCommandKind.SNAPSHOT_SCREEN_FRAME, requestId, maxEdge});
			} catch (error) {
				this.options.logger.warn('voice.fluxer_voice_screen_snapshot.failed', {error});
				this.settleSnapshot(requestId, null);
			}
		});
	}

	reconfigureVideo(source: MediaEngineVideoSource, encoding: PumpVideoEncoding): void {
		this.requireNotDestroyed();
		const publication = this.publications.get(source);
		if (publication == null) {
			return;
		}
		if (publication.nativeScreen !== undefined) {
			publication.nativeScreen.encoding = encoding;
		}
		this.post({kind: MediaPumpCommandKind.RECONFIGURE_VIDEO, source, generation: publication.generation, encoding});
	}

	setScreenPreviewSurfaces(share: NativeScreenShare, enabled: boolean): void {
		const native = this.publications.get(FluxerVoicePublishSource.SCREEN)?.nativeScreen;
		if (this.stateValue === FluxerVoiceMediaPumpState.DESTROYED || native?.share !== share) {
			return;
		}
		this.postQuietly({kind: MediaPumpCommandKind.SET_SCREEN_PREVIEW_SURFACES, enabled});
	}

	retargetNativeScreen(share: NativeScreenShare): void {
		const publication = this.publications.get(FluxerVoicePublishSource.SCREEN);
		const native = publication?.nativeScreen;
		if (
			this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED ||
			publication === undefined ||
			native === undefined ||
			native.share !== share
		) {
			return;
		}
		this.post(
			nativeScreenStartCommand(
				share.request,
				publication.generation,
				native.encoding,
				this.videoCodecs?.screen ?? null,
			),
		);
	}

	async publishScreenAudio(track: MediaStreamTrack): Promise<void> {
		const source = FluxerVoicePublishSource.SCREEN_AUDIO;
		const generation = this.claim(source);
		if (this.native && !isNativeScreenAudioTrack(track)) {
			return this.publishRendererScreenAudio(track, generation);
		}
		const processor = createTrackProcessor<AudioData>(track, null, this.options.logger);
		this.publishReadable(source, generation, processor, {
			kind: MediaPumpCommandKind.PUBLISH_SCREEN_AUDIO,
			generation,
			frames: processor.frames,
		});
	}

	unpublish(source: FluxerVoicePublishSource): void {
		this.requireNotDestroyed();
		this.claims.delete(source);
		const publication = this.publications.get(source);
		if (publication == null) {
			return;
		}
		this.publications.delete(source);
		if (source === FluxerVoicePublishSource.SCREEN) {
			this.nativeScreenRunning = false;
			this.dropNativeStarts(new FluxerVoicePublicationSupersededError(source));
		}
		this.post(publication.stopCommand ?? this.unpublishCommand(source));
		publication.release();
		this.settleSnapshotsWithoutScreen();
	}

	async startMicTest(request: FluxerVoiceMicTestRequest): Promise<number> {
		if (
			this.stateValue === FluxerVoiceMediaPumpState.DESTROYED ||
			this.stateValue === FluxerVoiceMediaPumpState.CLOSED
		) {
			throw new FluxerVoiceMediaPumpUnavailableError(this.stateValue);
		}
		this.endMicTest(false);
		this.micTestCounter += 1;
		const generation = this.micTestCounter;
		this.micTestGeneration = generation;
		const command = {
			kind: MediaPumpCommandKind.START_MIC_TEST,
			generation,
			channels: request.channels,
			apm: request.apm,
			noiseMode: request.noiseMode,
			vad: request.vad,
			monitor: request.monitor,
			monitorGain: request.monitorGain,
			monitorDelayMs: request.monitorDelayMs,
		} as const;
		if (this.native) {
			this.post({...command, capture: null, playout: null, assets: null});
			return generation;
		}
		const {track, assets} = request;
		if (track === null || assets === null) {
			this.micTestGeneration = 0;
			throw new Error('A web mic test needs the microphone track and the client core assets');
		}
		const graph = this.acquireMicrophoneSource(track);
		let node: AudioWorkletNode | null = null;
		let playout: MicTestPlayoutHandle | null = null;
		const release = (): void => {
			const failures: Array<unknown> = [];
			for (const step of [
				() => graph.source.disconnect(),
				() => node?.disconnect(),
				() => node?.port.close(),
				() => playout?.dispose(),
			]) {
				try {
					step();
				} catch (error) {
					failures.push(error);
				}
			}
			graph.release();
			if (failures.length > 0) {
				this.options.logger.warn('voice.fluxer_voice_mic_test_release.failed', {
					error: new AggregateError(failures, 'Mic test graph release failed'),
				});
			}
		};
		const requireCurrent = (): void => {
			if (this.micTestGeneration !== generation || this.stateValue === FluxerVoiceMediaPumpState.DESTROYED) {
				throw new FluxerVoiceMicTestSupersededError();
			}
		};
		try {
			node = await createTrackCaptureNode({
				context: graph.context,
				channelCount: trackChannelCount(track, request.channels),
				latencySeconds: graph.context.baseLatency + inputLatencySeconds(track),
				selection: {inputChannels: request.inputChannels, outputChannels: request.channels},
			});
			if (request.playout !== null) {
				const target = request.playout;
				playout = await createMicTestPlayoutNode({
					context: target.context,
					channelCount: request.channels,
					onProcessorError: (error) => this.options.logger.warn('voice.fluxer_voice_mic_test_playout.failed', {error}),
				});
				playout.node.connect(target.destination);
			}
			requireCurrent();
			graph.source.connect(node);
			node.connect(graph.context.destination);
			await graph.context.resume();
			requireCurrent();
			const capture = attachTrackCaptureDelivery({port: node.port});
			const playoutPort = playout?.replaceDeliveryPort() ?? null;
			this.micTestRelease = release;
			this.post({...command, capture, playout: playoutPort, assets});
			return generation;
		} catch (error) {
			if (this.micTestRelease === release) {
				this.micTestRelease = null;
			}
			if (this.micTestGeneration === generation) {
				this.micTestGeneration = 0;
			}
			release();
			throw error;
		}
	}

	setMicTestMonitor(monitor: boolean, monitorGain: number): void {
		if (this.micTestGeneration !== 0 && this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			this.post({kind: MediaPumpCommandKind.SET_MIC_TEST_MONITOR, monitor, monitorGain});
		}
	}

	stopMicTest(generation: number): void {
		if (generation === this.micTestGeneration) {
			this.endMicTest(false);
		}
	}

	private endMicTest(notify: boolean): void {
		const generation = this.micTestGeneration;
		if (generation === 0) {
			return;
		}
		this.micTestGeneration = 0;
		const release = this.micTestRelease;
		this.micTestRelease = null;
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			try {
				this.post({kind: MediaPumpCommandKind.STOP_MIC_TEST, generation});
			} catch (error) {
				this.options.logger.warn('voice.fluxer_voice_mic_test_stop.failed', {error});
			}
		}
		release?.();
		if (notify) {
			this.emit('micTestEnded', generation);
		}
	}

	destroy(): void {
		if (this.stateValue === FluxerVoiceMediaPumpState.DESTROYED) {
			return;
		}
		this.stateValue = FluxerVoiceMediaPumpState.DESTROYED;
		this.displayFrames.dispose();
		this.speakingEdges.dispose();
		this.endMicTest(true);
		this.claims.clear();
		this.dropPendingSessionState();
		this.stopReceiveBudgetInputs();
		this.closeWarmMicrophoneCapture();
		const publications = [...this.publications.values()];
		this.publications.clear();
		this.rejectRequests();
		this.settleSnapshots();
		this.emit('noiseSuppressionFallback', false);
		this.emit('deepFilterPending', false);
		this.nativeScreenRunning = false;
		this.dropNativeStarts(new FluxerVoiceMediaPumpUnavailableError(FluxerVoiceMediaPumpState.DESTROYED));
		this.settlers.settleConnect(new FluxerVoiceMediaPumpUnavailableError(FluxerVoiceMediaPumpState.DESTROYED));
		this.settleSessionOpened(new FluxerVoiceMediaPumpUnavailableError(FluxerVoiceMediaPumpState.DESTROYED));
		this.channel.removeEventListener('message', this.onWorkerMessage);
		this.channel.removeEventListener('error', this.onWorkerError);
		try {
			postPumpCommand(this.channel, {kind: MediaPumpCommandKind.DESTROY});
			this.retireChannel();
		} catch (error) {
			this.options.logger.warn('voice.fluxer_voice_media_pump_destroy.failed', {error});
			this.channel.terminate();
		}
		for (const publication of publications) {
			publication.release();
		}
		this.removeAllListeners();
	}

	private retireChannel(): void {
		const channel = this.channel;
		if (this.native) {
			channel.terminate();
			return;
		}
		const terminate = (): void => {
			globalThis.clearTimeout(deadline);
			channel.removeEventListener('message', onMessage);
			channel.removeEventListener('error', terminate);
			channel.terminate();
		};
		const onMessage = (event: MediaPumpChannelMessage): void => {
			const message = event.data;
			if (message.kind === MediaPumpEventKind.DESTROYED) {
				terminate();
			} else if (message.kind === MediaPumpEventKind.LOCAL_VIDEO_PREVIEW_READY) {
				message.track?.stop();
			}
		};
		const deadline = globalThis.setTimeout(terminate, MEDIA_PUMP_RETIRE_MAX_MS);
		channel.addEventListener('message', onMessage);
		channel.addEventListener('error', terminate);
	}

	private publishReadable(
		source: FluxerVoicePublishSource,
		generation: number,
		processor: TrackProcessorSource<VideoFrame> | TrackProcessorSource<AudioData>,
		command: PumpCommand,
		preview: LocalVideoPreviewTrack | null = null,
	): void {
		const release = (): void => {
			processor.stop().catch((error: unknown) => {
				this.options.logger.warn('voice.fluxer_voice_publication_release.failed', {error, source});
			});
			if (preview != null) {
				this.releasePreview(preview);
			}
		};
		try {
			this.requireClaim(source, generation);
			this.commitPublication(source, preview == null ? {generation, release} : {generation, release, preview}, () =>
				this.post(command),
			);
		} catch (error) {
			processor.abandon().catch((cancelError: unknown) => {
				this.options.logger.warn('voice.fluxer_voice_publication_cancel.failed', {error: cancelError});
			});
			preview?.track?.stop();
			throw error;
		}
	}

	private async publishRendererScreenAudio(track: MediaStreamTrack, generation: number): Promise<void> {
		const source = FluxerVoicePublishSource.SCREEN_AUDIO;
		const relay = await startNativeScreenAudioRelay({
			track,
			inputContexts: this.requireInputContexts(),
			logger: this.options.logger,
			send: (samples) => this.pushRendererScreenAudio(generation, samples),
			failed: (error) => this.endRendererScreenAudio(generation, error),
		});
		const channel = new MessageChannel();
		channel.port2.close();
		const port = channel.port1;
		const onEnded = (): void => this.endRendererScreenAudio(generation, null);
		const release = (): void => {
			track.removeEventListener('ended', onEnded);
			relay.stop();
			port.close();
		};
		try {
			this.requireClaim(source, generation);
			this.commitPublication(source, {generation, release}, () =>
				this.post({kind: MediaPumpCommandKind.PUBLISH_SCREEN_AUDIO, generation, frames: port}),
			);
		} catch (error) {
			release();
			throw error;
		}
		track.addEventListener('ended', onEnded);
		if (track.readyState === 'ended') {
			onEnded();
		}
	}

	private pushRendererScreenAudio(generation: number, samples: Float32Array): void {
		if (
			this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED ||
			this.publications.get(FluxerVoicePublishSource.SCREEN_AUDIO)?.generation !== generation
		) {
			return;
		}
		this.post({
			kind: MediaPumpCommandKind.PUSH_SCREEN_AUDIO_PCM,
			generation,
			samples,
			sampleRate: NATIVE_SCREEN_AUDIO_SAMPLE_RATE_HZ,
			channels: NATIVE_SCREEN_AUDIO_CHANNELS,
		});
	}

	private endRendererScreenAudio(generation: number, error: unknown): void {
		const source = FluxerVoicePublishSource.SCREEN_AUDIO;
		if (this.publications.get(source)?.generation !== generation) {
			return;
		}
		if (error !== null) {
			this.options.logger.warn('voice.fluxer_voice_native_screen_audio.failed', {error});
		}
		this.failPublication(source, generation);
	}

	private failPublication(source: FluxerVoicePublishSource, generation: number): void {
		const publication = this.publications.get(source);
		if (publication?.generation !== generation) {
			return;
		}
		if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
			try {
				this.post(publication.stopCommand ?? this.unpublishCommand(source));
			} catch (postError) {
				this.options.logger.warn('voice.fluxer_voice_unpublish.failed', {error: postError, source});
			}
		}
		this.endPublication(source, generation);
	}

	private onUnsupported(command: string, generation: number | null): void {
		this.options.logger.warn('voice.fluxer_voice_native_command.unsupported', {command, generation});
		if (command === MediaPumpCommandKind.START_MIC_TEST) {
			if (generation === this.micTestGeneration) {
				this.endMicTest(true);
			}
			return;
		}
		if (generation === null) {
			return;
		}
		for (const [source, publication] of this.publications) {
			if (publication.generation === generation) {
				this.failPublication(source, generation);
				return;
			}
		}
	}

	private releasePreview(preview: LocalVideoPreviewTrack): void {
		preview.track?.stop();
		if (preview.ready) {
			preview.ready = false;
			this.emit('localVideoPreview', preview.capture, null);
		}
	}

	private previewReady(source: MediaEngineVideoSource, generation: number, generated: MediaStreamTrack | null): void {
		const publication = this.publications.get(source);
		const preview = publication?.generation === generation ? publication.preview : undefined;
		if (this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED || preview == null || preview.ready) {
			generated?.stop();
			return;
		}
		if (generated !== null) {
			if (preview.track === null) {
				preview.track = generated;
			} else {
				generated.stop();
			}
		}
		if (preview.track === null) {
			return;
		}
		preview.ready = true;
		this.emit('localVideoPreview', preview.capture, preview.track);
	}

	private publishNativeScreen(
		share: NativeScreenShare,
		generation: number,
		encoding: PumpVideoEncoding,
	): Promise<void> {
		const source = FluxerVoicePublishSource.SCREEN;
		this.requireClaim(source, generation);
		const running = this.nativeScreenRunning;
		const command = nativeScreenStartCommand(share.request, generation, encoding, this.videoCodecs?.screen ?? null);
		let detach = (): void => {};
		return new Promise<void>((resolve, reject) => {
			const start: NativeScreenStart = {share, resolve, reject, timer: null};
			this.commitPublication(
				source,
				{
					generation,
					release: () => detach(),
					stopCommand: {kind: MediaPumpCommandKind.STOP_SCREEN_NATIVE},
					nativeScreen: {share, encoding},
				},
				() => {
					this.post(command);
					this.nativeStarts.set(generation, start);
					detach = share.attach(this);
				},
			);
			if (running) {
				resolve();
			} else if (share.started) {
				start.timer = globalThis.setTimeout(
					() =>
						this.failNativeStart(generation, new NativeScreenShareStartError(NativeScreenStartErrorKind.TIMEOUT, null)),
					share.startTimeoutMs,
				);
			} else {
				share.whenStarted().catch((error: unknown) => {
					this.failNativeStart(generation, error instanceof Error ? error : new Error('Native screen start failed'));
				});
			}
		});
	}

	private takeNativeStart(generation: number): NativeScreenStart | null {
		const start = this.nativeStarts.get(generation);
		if (start === undefined) {
			return null;
		}
		this.nativeStarts.delete(generation);
		if (start.timer !== null) {
			globalThis.clearTimeout(start.timer);
			start.timer = null;
		}
		return start;
	}

	private failNativeStart(generation: number, error: Error): void {
		const start = this.takeNativeStart(generation);
		if (start !== null) {
			this.rejectNativeStart(start, generation, error);
		}
	}

	private rejectNativeStart(start: NativeScreenStart, generation: number, error: Error): void {
		const source = FluxerVoicePublishSource.SCREEN;
		const publication = this.publications.get(source);
		if (!this.nativeScreenRunning && publication?.generation === generation) {
			this.publications.delete(source);
			if (this.claims.get(source) === generation) {
				this.claims.delete(source);
			}
			try {
				this.post(publication.stopCommand ?? this.unpublishCommand(source));
			} catch (postError) {
				this.options.logger.warn('voice.fluxer_voice_unpublish.failed', {error: postError, source});
			}
			publication.release();
			this.settleSnapshotsWithoutScreen();
		}
		start.reject(error);
	}

	private dropNativeStarts(error: Error): void {
		for (const generation of [...this.nativeStarts.keys()]) {
			this.failNativeStart(generation, error);
		}
	}

	private supersedeNativeStarts(next: NativeScreenShare | null): void {
		for (const generation of [...this.nativeStarts.keys()]) {
			const start = this.takeNativeStart(generation);
			if (start === null) {
				continue;
			}
			start.reject(new FluxerVoicePublicationSupersededError(FluxerVoicePublishSource.SCREEN));
			if (start.share !== next) {
				start.share.settleStart(NativeScreenStartErrorKind.SUPERSEDED, null);
			}
		}
	}

	private onNativeScreenStarted(generation: number, error: string | null, detail: string | null): void {
		const start = this.takeNativeStart(generation);
		if (start === null) {
			return;
		}
		const {share} = start;
		if (error === null) {
			this.nativeScreenRunning = true;
			share.settleStart(null, null);
			start.resolve();
			return;
		}
		const kind = isNativeScreenStartErrorKind(error) ? error : NativeScreenStartErrorKind.FAILED;
		if (share.started) {
			this.options.logger.warn('voice.fluxer_voice_screen_native_restart.failed', {kind, detail});
			if (this.nativeScreenRunning) {
				start.resolve();
			} else {
				this.rejectNativeStart(start, generation, new NativeScreenShareStartError(kind, detail));
			}
			return;
		}
		share.settleStart(kind, detail);
		this.rejectNativeStart(start, generation, share.startError ?? new NativeScreenShareStartError(kind, detail));
	}

	private onNativeScreenCaptureNotice(generation: number, notice: unknown): void {
		const publication = this.publications.get(FluxerVoicePublishSource.SCREEN);
		const share = publication?.generation === generation ? publication.nativeScreen?.share : undefined;
		share?.setCaptureNotice(isNativeScreenCaptureNotice(notice) ? notice : null);
	}

	private presentNativeSurface(generation: number, seq: number, frame: VideoFrame): void {
		const publication = this.publications.get(FluxerVoicePublishSource.SCREEN);
		const share = publication?.generation === generation ? publication.nativeScreen?.share : undefined;
		const acknowledge = (): void => {
			if (this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED) {
				this.postQuietly({kind: MediaPumpCommandKind.ACK_SCREEN_PREVIEW_SURFACE, seq});
			}
		};
		if (share === undefined) {
			frame.close();
			acknowledge();
			return;
		}
		void share.presentSurfaceFrame(frame).then(acknowledge, acknowledge);
	}

	private postQuietly(command: PumpCommand): void {
		try {
			this.post(command);
		} catch (error) {
			this.options.logger.warn('voice.fluxer_voice_screen_preview_surface.failed', {error});
		}
	}

	private settleSnapshot(requestId: number, snapshot: NativeScreenSnapshot | null): void {
		const pending = this.snapshots.get(requestId);
		if (pending === undefined) {
			return;
		}
		this.snapshots.delete(requestId);
		globalThis.clearTimeout(pending.timer);
		pending.resolve(snapshot);
	}

	private settleSnapshots(): void {
		for (const requestId of [...this.snapshots.keys()]) {
			this.settleSnapshot(requestId, null);
		}
	}

	private settleSnapshotsWithoutScreen(): void {
		if (this.publications.get(FluxerVoicePublishSource.SCREEN)?.stopCommand === undefined) {
			this.settleSnapshots();
		}
	}

	private requireInputContexts(): VoiceInputContexts {
		const inputContexts = this.options.inputContexts;
		if (inputContexts === undefined) {
			throw new Error('The media pump needs the shared voice input AudioContext to capture a renderer audio track');
		}
		return inputContexts;
	}

	private warmMicrophoneCapture(): VoiceAudioContextLease | null {
		const lease = this.requireInputContexts().acquire();
		if (lease === null) return null;
		ensureTrackCaptureWorklet(lease.context).catch((error: unknown) => {
			this.options.logger.warn('voice.fluxer_voice_capture_warmup.failed', {error});
		});
		return lease;
	}

	private acquireMicrophoneSource(track: MediaStreamTrack): MicrophoneCaptureGraph {
		const acquired = this.requireInputContexts().acquireSource(track);
		this.closeWarmMicrophoneCapture();
		if (acquired === null) {
			throw new Error('The shared voice input AudioContext cannot read this microphone');
		}
		return Object.freeze({
			context: acquired.lease.context,
			source: acquired.source,
			release: () => acquired.lease.release(),
		});
	}

	private closeWarmMicrophoneCapture(): void {
		const warm = this.warmMicrophoneInput;
		this.warmMicrophoneInput = null;
		warm?.release();
	}

	private publishNativeMicrophone(options: MicrophonePublishOptions, generation: number): void {
		const channel = new MessageChannel();
		channel.port2.close();
		const port = channel.port1;
		this.commitPublication(FluxerVoicePublishSource.MICROPHONE, {generation, release: () => port.close()}, () =>
			this.postOrClose(port, {
				kind: MediaPumpCommandKind.PUBLISH_MICROPHONE,
				generation,
				port,
				bitrateBps: options.bitrateBps,
				channels: options.channels,
				processingMode: this.microphoneProcessingMode,
				apm: this.microphoneApm,
				noiseMode: this.microphoneNoiseMode,
				vad: this.microphoneVad,
				clockOffsetSeconds: 0,
			}),
		);
	}

	private commitPublication(source: FluxerVoicePublishSource, publication: Publication, post: () => void): void {
		post();
		const previous = this.publications.get(source);
		this.publications.set(source, publication);
		if (previous != null) {
			previous.release();
		}
	}

	private postOrClose(port: MessagePort, command: PumpCommand): void {
		try {
			this.post(command);
		} catch (error) {
			port.close();
			throw error;
		}
	}

	private unpublishCommand(source: FluxerVoicePublishSource): PumpCommand {
		switch (source) {
			case FluxerVoicePublishSource.MICROPHONE:
				return {kind: MediaPumpCommandKind.UNPUBLISH_MICROPHONE};
			case FluxerVoicePublishSource.SCREEN_AUDIO:
				return {kind: MediaPumpCommandKind.UNPUBLISH_SCREEN_AUDIO};
			default:
				return {kind: MediaPumpCommandKind.UNPUBLISH_VIDEO, source};
		}
	}

	private claim(source: FluxerVoicePublishSource): number {
		this.requireState(FluxerVoiceMediaPumpState.CONNECTED);
		if (this.receiveOnlyValue) {
			throw new FluxerVoiceReceiveOnlyError(source);
		}
		this.generation += 1;
		this.claims.set(source, this.generation);
		return this.generation;
	}

	private requireClaim(source: FluxerVoicePublishSource, generation: number): void {
		this.requireState(FluxerVoiceMediaPumpState.CONNECTED);
		if (this.claims.get(source) !== generation) {
			throw new FluxerVoicePublicationSupersededError(source);
		}
	}

	private endPublication(source: FluxerVoicePublishSource, generation: number): void {
		const publication = this.publications.get(source);
		if (publication == null || publication.generation !== generation) {
			return;
		}
		this.publications.delete(source);
		if (this.claims.get(source) === generation) {
			this.claims.delete(source);
		}
		if (source === FluxerVoicePublishSource.SCREEN) {
			this.nativeScreenRunning = false;
		}
		const start = this.takeNativeStart(generation);
		if (start !== null) {
			start.share.settleStart(NativeScreenStartErrorKind.STOPPED, null);
			start.reject(start.share.startError ?? new NativeScreenShareStartError(NativeScreenStartErrorKind.STOPPED, null));
		}
		publication.release();
		this.settleSnapshotsWithoutScreen();
		this.emit('publicationEnded', source);
	}

	private request(kind: PendingRequestKind, build: (requestId: number) => PumpCommand): Promise<void> {
		if (!(this.stateValue === FluxerVoiceMediaPumpState.CONNECTING && this.sessionOpen)) {
			try {
				this.requireState(FluxerVoiceMediaPumpState.CONNECTED);
			} catch (error) {
				return Promise.reject(error);
			}
		}
		this.requestId += 1;
		const requestId = this.requestId;
		return new Promise<void>((resolve, reject) => {
			this.requests.set(requestId, {kind, resolve, reject});
			try {
				this.post(build(requestId));
			} catch (error) {
				this.requests.delete(requestId);
				reject(error);
			}
		});
	}

	private settleRequest(kind: PendingRequestKind, requestId: number, error: Error | null): void {
		const pending = this.requests.get(requestId);
		if (pending == null || pending.kind !== kind) {
			return;
		}
		this.requests.delete(requestId);
		if (error == null) {
			pending.resolve();
		} else {
			pending.reject(error);
		}
	}

	private rejectRequests(): void {
		const error = new FluxerVoiceMediaPumpUnavailableError(this.stateValue);
		const pending = [...this.requests.values()];
		this.requests.clear();
		for (const request of pending) {
			request.reject(error);
		}
	}

	private requireState(expected: FluxerVoiceMediaPumpState): void {
		if (this.stateValue !== expected) {
			throw new FluxerVoiceMediaPumpUnavailableError(this.stateValue);
		}
	}

	private requireNotDestroyed(): void {
		if (this.stateValue === FluxerVoiceMediaPumpState.DESTROYED) {
			throw new FluxerVoiceMediaPumpUnavailableError(this.stateValue);
		}
	}

	private requireLive(): void {
		if (
			this.stateValue !== FluxerVoiceMediaPumpState.CONNECTING &&
			this.stateValue !== FluxerVoiceMediaPumpState.CONNECTED
		) {
			throw new FluxerVoiceMediaPumpUnavailableError(this.stateValue);
		}
	}

	private requireNotDestroyedOrRelease(release: () => void): void {
		try {
			this.requireNotDestroyed();
		} catch (error) {
			release();
			throw error;
		}
	}

	private post(command: PumpCommand): void {
		postPumpCommand(this.channel, command);
	}

	private dropPendingSessionState(): void {
		this.pendingDescription = null;
		this.pendingVideoCodecs = null;
		this.pendingSinkWants = null;
		this.pendingMediaLimits = null;
		this.pendingRemoteVideoGrants.clear();
		this.pendingVideoPauses.clear();
		this.pendingReceiveReports = null;
		this.pendingQosVersion = null;
	}

	private flushPendingDescription(): void {
		const description = this.pendingDescription;
		this.pendingDescription = null;
		if (description != null) {
			this.post({kind: MediaPumpCommandKind.SET_SESSION_DESCRIPTION, description});
		}
	}

	private flushPendingSessionState(): void {
		this.flushPendingDescription();
		const codecs = this.pendingVideoCodecs;
		const wants = this.pendingSinkWants;
		const limits = this.pendingMediaLimits;
		const grants = [...this.pendingRemoteVideoGrants.values()];
		const pauses = [...this.pendingVideoPauses.values()];
		const reports = this.pendingReceiveReports;
		const qosVersion = this.pendingQosVersion;
		this.dropPendingSessionState();
		if (codecs != null) {
			this.post({kind: MediaPumpCommandKind.SET_VIDEO_CODECS, codecs});
		}
		if (wants != null) {
			this.post({kind: MediaPumpCommandKind.SET_SINK_WANTS, wants});
		}
		if (limits != null) {
			this.post({kind: MediaPumpCommandKind.REPLACE_MEDIA_LIMITS, limits});
		}
		for (const grant of grants) {
			this.post(grant);
		}
		for (const pause of pauses) {
			this.post(pause);
		}
		if (reports != null) {
			this.post(reports);
		}
		const pressure = this.cpuPressure?.pressure ?? CpuPressure.NOMINAL;
		if (pressure !== CpuPressure.NOMINAL) {
			this.post({kind: MediaPumpCommandKind.SET_CPU_PRESSURE, pressure});
		}
		const bps = this.downlink.estimateBps;
		if (bps != null) {
			this.post({kind: MediaPumpCommandKind.SET_DOWNLINK_ESTIMATE, bps});
		}
		if (qosVersion != null) {
			this.post(qosVersion);
		}
	}

	private releasePublications(): void {
		const publications = [...this.publications];
		this.publications.clear();
		for (const [source, publication] of publications) {
			try {
				this.post(publication.stopCommand ?? this.unpublishCommand(source));
			} catch (error) {
				this.options.logger.warn('voice.fluxer_voice_unpublish.failed', {error, source});
			}
			publication.release();
		}
	}

	private close(reason: EngineDisconnectReason): void {
		const wasConnected = this.stateValue === FluxerVoiceMediaPumpState.CONNECTED;
		this.endMicTest(true);
		this.stateValue = FluxerVoiceMediaPumpState.CLOSED;
		this.claims.clear();
		this.dropPendingSessionState();
		this.stopReceiveBudgetInputs();
		this.closeWarmMicrophoneCapture();
		this.rejectRequests();
		this.releasePublications();
		this.settleSnapshots();
		this.emit('noiseSuppressionFallback', false);
		this.emit('deepFilterPending', false);
		this.nativeScreenRunning = false;
		this.dropNativeStarts(new FluxerVoiceMediaPumpUnavailableError(FluxerVoiceMediaPumpState.CLOSED));
		if (wasConnected) {
			this.emit('disconnected', reason);
		}
	}

	private onEngineStopped(cause: string): void {
		this.options.logger.warn('voice.fluxer_voice_media_engine.stopped', {cause});
		this.endMicTest(true);
		switch (this.stateValue) {
			case FluxerVoiceMediaPumpState.IDLE:
				this.failedBeforeConnect = EngineDisconnectReason.ENGINE_STOPPED;
				return;
			case FluxerVoiceMediaPumpState.CONNECTING:
				this.settlers.settleConnect(new FluxerVoiceMediaConnectError(EngineDisconnectReason.ENGINE_STOPPED, null));
				return;
			case FluxerVoiceMediaPumpState.CONNECTED:
				this.close(EngineDisconnectReason.ENGINE_STOPPED);
				return;
			case FluxerVoiceMediaPumpState.CLOSED:
			case FluxerVoiceMediaPumpState.DESTROYED:
				return;
		}
	}

	private readonly onWorkerError = (event: MediaPumpChannelError): void => {
		this.options.logger.warn('voice.fluxer_voice_media_worker.failed', {
			errorType: getErrorDiagnosticType(event.error),
			message: event.message ?? null,
			filename: event.filename ?? null,
			lineno: event.lineno ?? null,
			colno: event.colno ?? null,
			panic: this.corePanic,
			workerReplied: this.workerReplied,
		});
		this.failWorker();
	};

	private onCorePanicked(report: string, coreMemoryBytes: number | null): void {
		this.corePanic = report;
		this.options.logger.warn('voice.fluxer_voice_media_worker.failed', {
			errorType: 'panic',
			message: null,
			filename: null,
			lineno: null,
			colno: null,
			panic: report,
			coreMemoryBytes,
			workerReplied: this.workerReplied,
		});
		this.failWorker();
	}

	private failWorker(): void {
		if (this.stateValue === FluxerVoiceMediaPumpState.IDLE) {
			this.failedBeforeConnect ??= EngineDisconnectReason.ERROR;
			return;
		}
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
			this.settlers.settleConnect(new FluxerVoiceMediaConnectError(EngineDisconnectReason.ERROR, null));
			return;
		}
		if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
			this.close(EngineDisconnectReason.ERROR);
		}
	}

	private readonly onWorkerMessage = (event: MediaPumpChannelMessage): void => {
		this.workerReplied = true;
		const message = event.data;
		switch (message.kind) {
			case MediaPumpEventKind.PREWARMED:
			case MediaPumpEventKind.DESTROYED:
				return;
			case MediaPumpEventKind.SESSION_OPENED:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING && !this.sessionOpen) {
					try {
						this.flushPendingDescription();
					} catch (error) {
						this.settlers.settleConnect(
							error instanceof Error ? error : new Error('Media worker refused the session description'),
						);
						return;
					}
					this.settleSessionOpened(null);
				}
				return;
			case MediaPumpEventKind.MEDIA_MILESTONE:
				if (
					this.stateValue === FluxerVoiceMediaPumpState.CONNECTING ||
					this.stateValue === FluxerVoiceMediaPumpState.CONNECTED ||
					(this.stateValue === FluxerVoiceMediaPumpState.IDLE && message.milestone === MediaMilestone.EARLY_DIALLED)
				) {
					this.emit('mediaMilestone', message.milestone, message.family);
				}
				return;
			case MediaPumpEventKind.CONNECTED:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
					this.settleSessionOpened(null);
					this.stateValue = FluxerVoiceMediaPumpState.CONNECTED;
					try {
						this.flushPendingSessionState();
					} catch (error) {
						this.stateValue = FluxerVoiceMediaPumpState.CLOSED;
						this.settlers.settleConnect(
							error instanceof Error ? error : new Error('Media worker refused the session state'),
						);
						return;
					}
					this.settlers.settleConnect(null);
				}
				return;
			case MediaPumpEventKind.CONNECT_FAILED:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTING) {
					this.stateValue = FluxerVoiceMediaPumpState.CLOSED;
					this.dropPendingSessionState();
					this.settlers.settleConnect(new FluxerVoiceMediaConnectError(message.reason, message.errorType));
				}
				return;
			case MediaPumpEventKind.DISCONNECTED:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.close(message.reason);
				}
				return;
			case MediaPumpEventKind.MEDIA_WARNING:
				this.options.logger.warn('voice.fluxer_voice_media_operation.failed', {
					operation: message.operation,
					errorType: message.errorType,
				});
				if (isMicrophoneWarning(message.operation)) {
					this.emit('microphoneError', true);
				}
				return;
			case MediaPumpEventKind.MEDIA_WARNING_CLEARED:
				this.options.logger.info('voice.fluxer_voice_media_operation.recovered', {operation: message.operation});
				if (isMicrophoneWarning(message.operation)) {
					this.emit('microphoneError', false);
				}
				return;
			case MediaPumpEventKind.LOCAL_VIDEO_READABLE_ENDED:
				this.endPublication(message.source, message.generation);
				return;
			case MediaPumpEventKind.LOCAL_VIDEO_ENCODE_FAILED:
				if (this.publications.get(message.source)?.generation === message.generation) {
					this.emit('videoEncodeFailed', message.source, message.detail, message.codecs);
				}
				this.endPublication(message.source, message.generation);
				return;
			case MediaPumpEventKind.LOCAL_SCREEN_AUDIO_READABLE_ENDED:
				this.endPublication(FluxerVoicePublishSource.SCREEN_AUDIO, message.generation);
				return;
			case MediaPumpEventKind.LOCAL_MICROPHONE_ENDED:
				this.endPublication(FluxerVoicePublishSource.MICROPHONE, message.generation);
				return;
			case MediaPumpEventKind.ENGINE_STOPPED:
				this.onEngineStopped(message.cause);
				return;
			case MediaPumpEventKind.CORE_PANICKED:
				this.onCorePanicked(message.report, message.coreMemoryBytes);
				return;
			case MediaPumpEventKind.WORKER_FAULT:
				this.options.logger.warn('voice.fluxer_voice_media_worker.fault', {
					...message.fault,
					coreStopped: message.coreStopped,
				});
				if (message.coreStopped) {
					this.failWorker();
				}
				return;
			case MediaPumpEventKind.REMOTE_VIDEO_WORKER_FAILED:
				this.options.logger.warn('voice.fluxer_voice_remote_video_worker.failed', {
					errorType: message.errorType,
					message: message.message,
				});
				this.failWorker();
				return;
			case MediaPumpEventKind.UNSUPPORTED:
				this.onUnsupported(message.command, message.generation);
				return;
			case MediaPumpEventKind.LOCAL_VIDEO_RATE_LOWERED:
				if (this.publications.get(message.source)?.generation === message.generation) {
					this.emit('rateLowered', message.source, message.framerate);
				}
				return;
			case MediaPumpEventKind.LOCAL_VIDEO_RATE_RESET:
				if (this.publications.get(message.source)?.generation === message.generation) {
					this.emit('rateReset', message.source);
				}
				return;
			case MediaPumpEventKind.LOCAL_VIDEO_PREVIEW_READY:
				this.previewReady(message.source, message.generation, message.track ?? null);
				return;
			case MediaPumpEventKind.LOCAL_CAMERA_BACKUP:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('cameraBackup', message.codecGeneration, message.active);
				}
				return;
			case MediaPumpEventKind.MIC_VAD_OPEN:
				this.emit('micVadOpen', message.open);
				return;
			case MediaPumpEventKind.REMOTE_SPEAKING:
				this.speakingEdges.add(`${participantKeyId(message.key)}:${message.source}`, {
					key: message.key,
					source: message.source,
					speaking: message.speaking,
				});
				return;
			case MediaPumpEventKind.MIC_TEST_LEVEL:
				if (message.generation === this.micTestGeneration) {
					this.emit('micTestLevel', message.generation, message.rms);
				}
				return;
			case MediaPumpEventKind.MIC_TEST_ENDED:
				if (message.generation === this.micTestGeneration) {
					this.endMicTest(true);
				}
				return;
			case MediaPumpEventKind.NOISE_STAGE_FAILED:
				this.emit('noiseStageFailed', message.stage, message.reason ?? null);
				return;
			case MediaPumpEventKind.NOISE_SUPPRESSION_FALLBACK:
				if (message.generation === this.noiseGeneration) {
					this.emit('noiseSuppressionFallback', message.active);
				}
				return;
			case MediaPumpEventKind.DEEP_FILTER_PENDING:
				if (message.generation === this.noiseGeneration) {
					this.emit('deepFilterPending', message.pending);
				}
				return;
			case MediaPumpEventKind.ENHANCED_NOISE_AVAILABILITY:
				this.enhancedNoiseAvailable = message.available;
				this.emit('enhancedNoiseAvailability', message.available);
				return;
			case MediaPumpEventKind.STATS:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('stats', message.stats);
				}
				return;
			case MediaPumpEventKind.PARTICIPANT_STATE_RESULT:
				this.settleRequest(
					PendingRequestKind.PARTICIPANT,
					message.requestId,
					message.error == null ? null : new FluxerVoiceMediaRequestError(message.error),
				);
				return;
			case MediaPumpEventKind.DAVE_CONTROL_RESULT:
				this.settleRequest(
					PendingRequestKind.DAVE,
					message.requestId,
					message.errorType == null ? null : new FluxerVoiceMediaRequestError(message.errorType),
				);
				return;
			case MediaPumpEventKind.SCREEN_PREVIEW_FRAME:
				this.settleSnapshot(message.requestId, validSnapshot(message.width, message.height, message.rgba));
				return;
			case MediaPumpEventKind.SCREEN_PREVIEW_SURFACE_FRAME:
				this.presentNativeSurface(message.generation, message.seq, message.frame);
				return;
			case MediaPumpEventKind.SCREEN_NATIVE_STARTED:
				this.onNativeScreenStarted(message.generation, message.error, message.detail);
				return;
			case MediaPumpEventKind.SCREEN_CAPTURE_NOTICE:
				this.onNativeScreenCaptureNotice(message.generation, message.notice);
				return;
			case MediaPumpEventKind.VIDEO_DECODE_FAILED:
				this.emit('videoDecodeFailed', {
					key: message.key,
					track: message.track,
					codec: message.codec,
					errorType: message.errorType,
				});
				return;
			case MediaPumpEventKind.VIDEO_DECODE_RECOVERED:
				this.emit('videoDecodeRecovered', message.key, message.track);
				return;
			case MediaPumpEventKind.MEDIA_LIMITS_ACK:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('limitsAck', {revision: message.revision, applied: message.applied, layers: message.layers});
				}
				return;
			case MediaPumpEventKind.RECEIVE_REPORTS:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('receiveReports', message.reports);
				}
				return;
			case MediaPumpEventKind.RECEIVE_BUDGET:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('receiveBudget', message.budget);
				}
				return;
			case MediaPumpEventKind.REMOTE_VIDEO_SINKS:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('remoteVideoSinks', message.revision, message.sinks);
				}
				return;
			case MediaPumpEventKind.REMOTE_VIDEO_REFUSED:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('remoteVideoRefused', message.key, message.track, message.maxPixelCount);
				}
				return;
			case MediaPumpEventKind.REMOTE_VIDEO_RESTORED:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('remoteVideoRestored', message.key, message.track);
				}
				return;
			case MediaPumpEventKind.REMOTE_VIDEO_SURFACE_PAINTED:
				this.emit('remoteVideoSurfacePainted', message.surfaceId);
				return;
			case MediaPumpEventKind.REMOTE_VIDEO_FROZEN:
				this.emit('remoteVideoFrozen', message.key, message.track, message.frozen);
				return;
			case MediaPumpEventKind.DISPLAY_FRAMES_WANTED:
				this.displayFrames.setWanted(message.wanted && this.stateValue !== FluxerVoiceMediaPumpState.DESTROYED);
				return;
			case MediaPumpEventKind.MOVE_STATUS:
			case MediaPumpEventKind.MOVE_REQUEST_TRACKS:
			case MediaPumpEventKind.MOVE_SOURCE_SWITCHED:
			case MediaPumpEventKind.MOVE_UPLINK_SWITCHED:
			case MediaPumpEventKind.MOVE_PAYLOAD_MISMATCH:
			case MediaPumpEventKind.MOVE_COMPLETED:
			case MediaPumpEventKind.MOVE_ABORTED:
			case MediaPumpEventKind.MOVE_DETACHED:
			case MediaPumpEventKind.MOVE_REATTACHED:
			case MediaPumpEventKind.MOVE_REFUSED:
				if (this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('move', message);
				}
				return;
			case MediaPumpEventKind.DIRECT_LOCAL_OFFER:
			case MediaPumpEventKind.DIRECT_LOCAL_CANDIDATE:
			case MediaPumpEventKind.DIRECT_STATUS:
			case MediaPumpEventKind.DIRECT_SUPPORTED:
				if (this.directCapable && this.stateValue === FluxerVoiceMediaPumpState.CONNECTED) {
					this.emit('direct', message);
				}
				return;
			default:
				this.emit('dave', message);
		}
	};
}
