// SPDX-License-Identifier: AGPL-3.0-or-later

import type {EventEmitter} from 'eventemitter3';
import {
	type AddTrackRequest,
	ConnectionQuality,
	ConnectionQualityInfo,
	ConnectionQualityUpdate,
	DisconnectReason,
	EngineEvent,
	type InternalRoomOptions,
	JoinResponse,
	type LocalTrack,
	LocalVideoTrack,
	ParticipantInfo,
	ParticipantInfo_State,
	ParticipantPermission,
	type PCTransportManager,
	PCTransportState,
	ProtoConnectionQuality,
	ProtoStreamState,
	type RemoteParticipant,
	type Room,
	RoomEvent,
	RTCEngine,
	type SignalOptions,
	SpeakerInfo,
	StreamStateInfo,
	StreamStateUpdate,
	Track,
	TrackInfo,
	TrackInvalidError,
	type TrackPublishOptions,
	VideoQuality,
} from 'livekit-client';
import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import {MediaEngineVideoSource} from '../internal/MediaBridgeProtocolTypes';
import {AudioSource, VideoTrack} from '../media/core/ClientCoreBinding';
import {workerAnimationFrames} from '../media/DisplayFrameClock';
import {DisplayFrameInterval} from '../media/DisplayFrameInterval';
import {
	type FluxerVoiceMediaPumpEvents,
	FluxerVoiceMediaPumpUnavailableError,
	FluxerVoicePublicationSupersededError,
	FluxerVoicePublishSource,
	type FluxerVoiceVideoDecodeFailure,
	isSystemDefaultDeviceId,
	type MicrophonePublishOptions,
	nativeDeviceLabel,
	type RemoteSpeakingEdge,
} from '../media/FluxerVoiceMediaPump';
import {
	DEFAULT_VIDEO_ENCODING,
	type NoiseStageFailure,
	PumpAudioDeviceDirection,
	type PumpEngineStats,
	type PumpInputChannels,
	type PumpMicGate,
	PumpStreamsOutputMode,
	type PumpVideoEncoding,
} from '../media/MediaPumpProtocol';
import {nativeScreenShareOf, nativeScreenShareOfAudio} from '../media/NativeScreenShare';
import {CallQoe, type CallQoeSummary} from '../media/QoeCounters';
import {isCameraBackupRid} from '../media/ScreenShareCodecNegotiationCore';
import {VOICE_AUDIO_SAMPLE_RATE_HZ} from '../media/VoiceAudioContract';
import {fluxerVoiceCaptureChannels} from '../policy/CapturePolicy';
import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import type {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import {FluxerVoiceOutcome} from '../session/FluxerVoiceOutcome';
import {
	type FluxerVoiceParticipant,
	type FluxerVoiceParticipantVideo,
	participantKeyId,
} from '../session/FluxerVoiceRoster';
import {
	FluxerVoiceOwnStreamEndReason,
	type FluxerVoiceSessionDiagnostics,
	type FluxerVoiceSessionEvents,
	type FluxerVoiceSessionPump,
	FluxerVoiceSessionState,
} from '../session/FluxerVoiceSession';
import {
	type FluxerVoiceStreamConnection,
	type FluxerVoiceStreamTarget,
	FluxerVoiceStreamWatchEndReason,
	FluxerVoiceStreamWatchState,
} from '../session/FluxerVoiceStreamWatch';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import type {VoiceMediaSinkWantLayer} from '../signalling/VoiceGatewaySocketContracts';
import {
	FluxerVoiceCaptureProcessing,
	type FluxerVoiceCaptureProcessingPump,
	type FluxerVoiceCaptureSource,
} from './FluxerVoiceCaptureProcessing';
import {
	FluxerVoiceConnectionQuality,
	type MeasuredConnectionQuality,
	type ParticipantConnectionQuality,
} from './FluxerVoiceConnectionQuality';
import {FluxerVoiceLocalPreviews, showLocalPreviews} from './FluxerVoiceLocalPreviews';
import {type FluxerVoiceOutputSample, type FluxerVoiceQoeWindow, fluxerVoiceQoeWindow} from './FluxerVoiceQoe';
import {
	clampPan,
	type FluxerVoiceRemoteAudio,
	type FluxerVoiceRemoteMedia,
	type FluxerVoiceRemoteMediaPump,
	type FluxerVoiceRemoteVideo,
} from './FluxerVoiceRemoteMedia';
import {FluxerVoiceSender, fluxerVoiceVideoEncoding} from './FluxerVoiceSender';
import {FluxerVoiceSignalClient, type FluxerVoiceTrackSettings} from './FluxerVoiceSignalClient';
import {
	cameraQualityForPixels,
	type EarlyCameraCandidate,
	orderSinkWants,
	SINK_WANT_QUALITY_FULL,
	type SinkWantCandidate,
	SinkWantTier,
	selectEarlyCameras,
	sinkWantMaxFps,
} from './FluxerVoiceSinkWantPriority';
import {
	type FluxerVoiceCaptureProcessing as FluxerVoiceCapturePath,
	type FluxerVoiceStatsBlock,
	type FluxerVoiceStatsSample,
	formatFluxerVoiceStats,
	sameFluxerVoiceCaptureProcessing,
} from './FluxerVoiceStats';

export const FLUXER_VOICE_SERVER_VERSION = 'fluxer-voice';

export const FLUXER_VOICE_EARLY_SINK_WANTS_GRACE_MS = 2_000;
export const FLUXER_VOICE_STREAM_RELOCATE_WINDOW_MS = 30_000;
export const FLUXER_VOICE_STREAM_RELOCATE_RETRY_MS = 2_000;
const EMPTY_SIDS: ReadonlySet<string> = new Set();
const LIVEKIT_QUALITY_RUNG: Readonly<Record<VideoQuality, number>> = Object.freeze({
	[VideoQuality.LOW]: 0,
	[VideoQuality.MEDIUM]: 1,
	[VideoQuality.HIGH]: 2,
});
export const PRIORITY_SPEAKER_ATTENUATION_GAIN = 0.25;
const UNPUBLISHED_MIC_GATE: PumpMicGate = Object.freeze({published: false, selfMuted: true, speakingIntent: false});
const FAKE_RECEIVER = Object.freeze({}) as RTCRtpReceiver;

const PUBLISH_SOURCES: ReadonlyArray<readonly [Track.Source, FluxerVoicePublishSource]> = [
	[Track.Source.Microphone, FluxerVoicePublishSource.MICROPHONE],
	[Track.Source.Camera, FluxerVoicePublishSource.CAMERA],
	[Track.Source.ScreenShare, FluxerVoicePublishSource.SCREEN],
	[Track.Source.ScreenShareAudio, FluxerVoicePublishSource.SCREEN_AUDIO],
];

const RemoteSource = Object.freeze({
	MICROPHONE: 'microphone',
	CAMERA: 'camera',
	SCREEN: 'screen',
	SCREEN_AUDIO: 'screenAudio',
} as const);

type RemoteSource = (typeof RemoteSource)[keyof typeof RemoteSource];

interface RemoteVolume {
	readonly volume: number;
	readonly muted: boolean;
}

function remoteVolumeId(identity: string, source: AudioSource): string {
	return `${identity}:${source}`;
}

async function outputDeviceLabel(deviceId: string): Promise<string | null> {
	if (isSystemDefaultDeviceId(deviceId)) {
		return null;
	}
	const devices = await navigator.mediaDevices.enumerateDevices();
	const device = devices.find((candidate) => candidate.kind === 'audiooutput' && candidate.deviceId === deviceId);
	return device == null ? null : nativeDeviceLabel(deviceId, device.label);
}

interface StreamsOutput {
	readonly mode: PumpStreamsOutputMode;
	readonly label: string | null;
}

async function streamsOutput(deviceId: string | null): Promise<StreamsOutput> {
	if (deviceId === null) {
		return {mode: PumpStreamsOutputMode.SAME_AS_VOICE, label: null};
	}
	const label = await outputDeviceLabel(deviceId);
	return label === null
		? {mode: PumpStreamsOutputMode.SYSTEM_DEFAULT, label: null}
		: {mode: PumpStreamsOutputMode.DEVICE, label};
}

export interface FluxerVoiceEnginePump
	extends FluxerVoiceSessionPump,
		FluxerVoiceRemoteMediaPump,
		FluxerVoiceCaptureProcessingPump {
	publishMicrophone(track: MediaStreamTrack, options: MicrophonePublishOptions): Promise<void>;
	publishVideo(track: MediaStreamTrack, source: MediaEngineVideoSource, encoding: PumpVideoEncoding): Promise<void>;
	reconfigureVideo(source: MediaEngineVideoSource, encoding: PumpVideoEncoding): void;
	publishScreenAudio(track: MediaStreamTrack): Promise<void>;
	unpublish(source: FluxerVoicePublishSource): void;
	setMicGate(gate: PumpMicGate): void;
	setSelfDeaf(deaf: boolean): void;
	setMembersExpected(expected: boolean): void;
	setAudioDevice(
		direction: PumpAudioDeviceDirection,
		label: string | null,
		inputChannels: PumpInputChannels | null,
	): void;
	setStreamsOutput(mode: PumpStreamsOutputMode, label: string | null): void;
	on(event: 'disconnected', listener: FluxerVoiceMediaPumpEvents['disconnected']): unknown;
	on(event: 'rateLowered', listener: FluxerVoiceMediaPumpEvents['rateLowered']): unknown;
	on(event: 'rateReset', listener: FluxerVoiceMediaPumpEvents['rateReset']): unknown;
	on(event: 'localVideoPreview', listener: FluxerVoiceMediaPumpEvents['localVideoPreview']): unknown;
	on(event: 'cameraBackup', listener: FluxerVoiceMediaPumpEvents['cameraBackup']): unknown;
	on(event: 'publicationEnded', listener: FluxerVoiceMediaPumpEvents['publicationEnded']): unknown;
	on(event: 'dave', listener: FluxerVoiceMediaPumpEvents['dave']): unknown;
	on(event: 'stats', listener: FluxerVoiceMediaPumpEvents['stats']): unknown;
	on(event: 'micVadOpen', listener: FluxerVoiceMediaPumpEvents['micVadOpen']): unknown;
	on(event: 'remoteSpeaking', listener: FluxerVoiceMediaPumpEvents['remoteSpeaking']): unknown;
	on(event: 'microphoneError', listener: FluxerVoiceMediaPumpEvents['microphoneError']): unknown;
	on(event: 'mediaMilestone', listener: FluxerVoiceMediaPumpEvents['mediaMilestone']): unknown;
	on(event: 'limitsAck', listener: FluxerVoiceMediaPumpEvents['limitsAck']): unknown;
	on(event: 'receiveReports', listener: FluxerVoiceMediaPumpEvents['receiveReports']): unknown;
	on(event: 'remoteVideoRefused', listener: FluxerVoiceMediaPumpEvents['remoteVideoRefused']): unknown;
	on(event: 'remoteVideoRestored', listener: FluxerVoiceMediaPumpEvents['remoteVideoRestored']): unknown;
	on(event: 'move', listener: FluxerVoiceMediaPumpEvents['move']): unknown;
	on(event: 'videoDecodeFailed', listener: FluxerVoiceMediaPumpEvents['videoDecodeFailed']): unknown;
	on(event: 'videoDecodeRecovered', listener: FluxerVoiceMediaPumpEvents['videoDecodeRecovered']): unknown;
	on(event: 'remoteVideoFrozen', listener: FluxerVoiceMediaPumpEvents['remoteVideoFrozen']): unknown;
	on(event: 'videoEncodeFailed', listener: FluxerVoiceMediaPumpEvents['videoEncodeFailed']): unknown;
}

export interface FluxerVoiceEngineSession<Pump extends FluxerVoiceEnginePump> {
	readonly participants: ReadonlyArray<FluxerVoiceParticipant>;
	readonly outcome: FluxerVoiceOutcome | null;
	readonly videoCodec: VoiceVideoCodecInternalName | null;
	readonly diagnostics: FluxerVoiceSessionDiagnostics;
	readonly receiveOnly: boolean;
	connect(): Promise<void>;
	close(): void;
	grantedFramerate(source: FluxerVoicePublishSource): number | null;
	setMediaSinkWants(layers: ReadonlyArray<VoiceMediaSinkWantLayer>): void;
	setLocalPublished(source: FluxerVoicePublishSource, published: boolean): void;
	setMicrophoneSpeaking(speaking: boolean, priority: boolean): void;
	setReceiveOnly(receiveOnly: boolean): number;
	setLiveVideoCap(cap: number | null): void;
	requestRejoin(): void;
	readonly receiveLiveVideos: number | null;
	remoteVideoPaused(key: ParticipantKey, track: VideoTrack): boolean;
	stopDecodingVideoCodec(codec: VoiceVideoCodecInternalName): boolean;
	stopEncodingVideoCodec(codec: VoiceVideoCodecInternalName): boolean;
	on<E extends EventEmitter.EventNames<FluxerVoiceSessionEvents<Pump>>>(
		event: E,
		listener: EventEmitter.EventListener<FluxerVoiceSessionEvents<Pump>, E>,
	): unknown;
}

export type FluxerVoiceEngineRemoteMedia = Pick<
	FluxerVoiceRemoteMedia,
	| 'createRemoteAudioNode'
	| 'attachRemoteVideoCanvas'
	| 'attachReferenceTap'
	| 'onRemoteSpeaking'
	| 'setPlayoutHeld'
	| 'dispose'
>;

export interface FluxerVoiceEngineTarget<Pump extends FluxerVoiceEnginePump> {
	readonly userId: string;
	readonly connectionId: string;
	readonly buildIdentity: (userId: string, connectionId: string) => string;
	readonly createSession: (selfDeaf: () => boolean) => FluxerVoiceEngineSession<Pump>;
	readonly createStreamSession: (
		spec: FluxerVoiceStreamSessionSpec,
		selfDeaf: () => boolean,
	) => FluxerVoiceEngineSession<Pump>;
	readonly createRemoteMedia: (pump: Pump) => FluxerVoiceEngineRemoteMedia;
	readonly audioContext: () => AudioContext;
	readonly referenceTapNode: (context: AudioContext) => AudioNode | null;
	readonly capture: FluxerVoiceCaptureSource;
	readonly onEnhancedNoiseFailed: (stage: NoiseStageFailure) => void;
	readonly onEnhancedNoiseAvailability: (available: boolean) => void;
	readonly onNoiseSuppressionFallback: (active: boolean) => void;
	readonly onDeepFilterPending: (pending: boolean) => void;
	readonly onMicrophoneError: (failing: boolean) => void;
	readonly logger: VoiceClientLogger;
}

export interface FluxerVoiceStreamSessionSpec {
	readonly streamKey: string;
	readonly own: boolean;
	readonly connection: FluxerVoiceStreamConnection;
}

export interface FluxerVoiceEngineStreams {
	current(): ReadonlyArray<FluxerVoiceStreamTarget>;
	subscribe(listener: () => void): () => void;
	linkState(streamKey: string, state: FluxerVoiceStreamWatchState): void;
	watchEnded(streamKey: string, reason: FluxerVoiceStreamWatchEndReason): void;
	relocate(streamKey: string): void;
}

export interface FluxerVoicePrioritySpeakerSource {
	current(): boolean;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoicePushToTalkSource {
	current(): boolean;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoiceSelfDeafSource {
	current(): boolean;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoiceMembersExpectedSource {
	current(): boolean;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoicePlayoutHeldSource {
	current(): boolean;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoiceCallView {
	readonly hiddenVideoUserIds: ReadonlySet<string>;
	readonly focusedVideo: ReadonlySet<string>;
	readonly onScreenVideo: ReadonlySet<string>;
	readonly pageSize: number | null;
}

export interface FluxerVoiceLiveVideoCapSource {
	current(): number | null;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoiceCallViewSource {
	current(): FluxerVoiceCallView | null;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoiceEngineHooks {
	readonly callView: FluxerVoiceCallViewSource;
	readonly liveVideoCap: FluxerVoiceLiveVideoCapSource;
	readonly prioritySpeaker: FluxerVoicePrioritySpeakerSource;
	readonly pushToTalk: FluxerVoicePushToTalkSource;
	readonly selfDeaf: FluxerVoiceSelfDeafSource;
	readonly membersExpected: FluxerVoiceMembersExpectedSource;
	readonly playoutHeld: FluxerVoicePlayoutHeldSource;
	readonly streams: FluxerVoiceEngineStreams;
	readonly onOwnStreamEnded: (reason: FluxerVoiceOwnStreamEndReason) => void;
	readonly onLocalIdentityUnsaved: () => void;
	readonly onCaptureProcessing: (processing: FluxerVoiceCapturePath | null) => void;
	readonly onLocalVideoEncodeFailed: (source: MediaEngineVideoSource) => void;
	readonly onScreenEncoder: (encoder: FluxerVoiceScreenEncoderReport) => void;
}

export interface FluxerVoiceScreenEncoderReport {
	readonly encoder: string;
	readonly codec: VoiceVideoCodecInternalName;
	readonly hardware: boolean;
}

type EngineLifecycle = 'new' | 'joining' | 'joined' | 'closed';

interface LocalPublication {
	readonly source: FluxerVoicePublishSource;
	readonly cid: string;
	sid: string | null;
	muted: boolean;
	sender: FluxerVoiceSender | null;
	localTrack: LocalTrack | null;
}

interface PublishedLocal {
	readonly publication: LocalPublication;
	readonly track: MediaStreamTrack;
	readonly bitrateBps: number | null;
	readonly channels: number | null;
	readonly inputChannels: PumpInputChannels | null;
	encoding: PumpVideoEncoding | null;
}

interface RemoteAttachment {
	readonly participant: FluxerVoiceParticipant;
	readonly source: RemoteSource;
	readonly pump: FluxerVoiceEnginePump;
	media: FluxerVoiceRemoteAudio | FluxerVoiceRemoteVideo | null;
}

export type FluxerVoiceRemoteVideoPresentationListener = (track: MediaStreamTrack | null) => void;

interface RemoteVideoPresentation {
	readonly identity: string;
	readonly source: MediaEngineVideoSource;
	readonly ownerDocument: Document;
	readonly listener: FluxerVoiceRemoteVideoPresentationListener;
	shown: {readonly sid: string; readonly video: FluxerVoiceRemoteVideo} | null;
}

interface MediaBinding<Pump extends FluxerVoiceEnginePump> {
	readonly pump: Pump;
	readonly remoteMedia: FluxerVoiceEngineRemoteMedia;
	readonly published: Map<FluxerVoicePublishSource, PublishedLocal>;
	readonly publishing: Map<FluxerVoicePublishSource, Promise<void>>;
	live: boolean;
}

interface StreamLink<Pump extends FluxerVoiceEnginePump> {
	target: FluxerVoiceStreamTarget;
	readonly connection: FluxerVoiceStreamConnection;
	readonly grants: Set<string>;
	connected: boolean;
	readonly session: FluxerVoiceEngineSession<Pump>;
	binding: MediaBinding<Pump> | null;
	unsubscribePlayoutHeld: (() => void) | null;
}

function isStreamSource(source: FluxerVoicePublishSource): boolean {
	return source === FluxerVoicePublishSource.SCREEN || source === FluxerVoicePublishSource.SCREEN_AUDIO;
}

function isStreamRemote(source: RemoteSource): boolean {
	return source === RemoteSource.SCREEN || source === RemoteSource.SCREEN_AUDIO;
}

function streamLinkId(streamKey: string, connection: FluxerVoiceStreamConnection): string {
	return JSON.stringify([streamKey, connection.endpoint, connection.token, connection.daveGroupId]);
}

function sameStreamServer(left: FluxerVoiceStreamConnection, right: FluxerVoiceStreamConnection): boolean {
	return left.endpoint === right.endpoint && left.daveGroupId === right.daveGroupId;
}

function sameParticipantKey(left: ParticipantKey, right: ParticipantKey): boolean {
	return left.userId === right.userId && left.sessionId === right.sessionId;
}

function relocatesStream(outcome: FluxerVoiceOutcome | null): boolean {
	switch (outcome) {
		case FluxerVoiceOutcome.SERVER_SHUTDOWN:
		case FluxerVoiceOutcome.TRANSPORT_LOST:
		case FluxerVoiceOutcome.MEDIA_STALLED:
		case FluxerVoiceOutcome.SESSION_EXPIRED:
			return true;
		default:
			return false;
	}
}

interface StreamRelocation {
	readonly target: FluxerVoiceStreamTarget;
	readonly outcome: FluxerVoiceOutcome | null;
	readonly expiry: ReturnType<typeof setTimeout>;
	retry: ReturnType<typeof setTimeout> | null;
}

function ownStreamEndReason(outcome: FluxerVoiceOutcome | null): FluxerVoiceOwnStreamEndReason | null {
	switch (outcome) {
		case FluxerVoiceOutcome.STREAM_INGRESS_FULL:
			return FluxerVoiceOwnStreamEndReason.INGRESS_FULL;
		case FluxerVoiceOutcome.STREAM_QOS_LIMIT:
			return FluxerVoiceOwnStreamEndReason.QOS_LIMIT;
		case FluxerVoiceOutcome.DAVE_CONTROL:
			return FluxerVoiceOwnStreamEndReason.SECURE_FAILED;
		case FluxerVoiceOutcome.REMOVED:
		case null:
			return null;
		default:
			return FluxerVoiceOwnStreamEndReason.RESTART_FAILED;
	}
}

interface PumpBinding<Pump extends FluxerVoiceEnginePump> extends MediaBinding<Pump> {
	readonly processing: FluxerVoiceCaptureProcessing;
	readonly unsubscribeCapture: () => void;
	readonly unsubscribePrioritySpeaker: () => void;
	readonly unsubscribePushToTalk: () => void;
	readonly unsubscribeSelfDeaf: () => void;
	readonly unsubscribeMembersExpected: () => void;
	readonly unsubscribePlayoutHeld: () => void;
	readonly unsubscribeRemoteSpeaking: () => void;
	inputDevice: SentInputDevice | null;
}

interface SentInputDevice {
	readonly label: string | null;
	readonly inputChannels: PumpInputChannels;
}

function captureTrackOf(track: LocalTrack | null): MediaStreamTrack | null {
	return track?.mediaStream?.getAudioTracks()[0] ?? null;
}

export function fluxerVoiceDisconnectReason(outcome: FluxerVoiceOutcome | null): DisconnectReason {
	switch (outcome) {
		case null:
			return DisconnectReason.CLIENT_INITIATED;
		case FluxerVoiceOutcome.MEDIA_UNREACHABLE:
		case FluxerVoiceOutcome.CSP_BLOCKED:
		case FluxerVoiceOutcome.VOICE_ENGINE_STOPPED:
			return DisconnectReason.MEDIA_FAILURE;
		case FluxerVoiceOutcome.DAVE_CONTROL:
			return DisconnectReason.STATE_MISMATCH;
		case FluxerVoiceOutcome.REMOVED:
		case FluxerVoiceOutcome.OVER_LIMIT:
		case FluxerVoiceOutcome.STREAM_INGRESS_FULL:
		case FluxerVoiceOutcome.STREAM_QOS_LIMIT:
			return DisconnectReason.PARTICIPANT_REMOVED;
		case FluxerVoiceOutcome.TOKEN_REJECTED:
		case FluxerVoiceOutcome.CHUNK_LOAD_FAILED:
		case FluxerVoiceOutcome.ENGINE_UNAVAILABLE:
		case FluxerVoiceOutcome.CHANNEL_FULL:
			return DisconnectReason.JOIN_FAILURE;
		case FluxerVoiceOutcome.SERVER_SHUTDOWN:
		case FluxerVoiceOutcome.SESSION_EXPIRED:
		case FluxerVoiceOutcome.MEDIA_STALLED:
			return DisconnectReason.SERVER_SHUTDOWN;
		case FluxerVoiceOutcome.TRANSPORT_LOST:
			return DisconnectReason.SIGNAL_CLOSE;
	}
}

function participantSid(key: ParticipantKey): string {
	return `PA_${key.userId}_${key.sessionId}`;
}

const PROTO_CONNECTION_QUALITY: Readonly<Record<MeasuredConnectionQuality, ProtoConnectionQuality>> = Object.freeze({
	[ConnectionQuality.Excellent]: ProtoConnectionQuality.EXCELLENT,
	[ConnectionQuality.Good]: ProtoConnectionQuality.GOOD,
	[ConnectionQuality.Poor]: ProtoConnectionQuality.POOR,
	[ConnectionQuality.Lost]: ProtoConnectionQuality.LOST,
});

type FluxerVoiceRoomInfo = NonNullable<JoinResponse['room']>;

function fluxerVoiceRoomInfo(numParticipants: number): FluxerVoiceRoomInfo {
	const room = new JoinResponse({room: {numParticipants}}).room;
	if (room == null) {
		throw new Error('Fluxer voice room info was not built');
	}
	return room;
}

function trackSid(key: ParticipantKey, source: string): string {
	return `TR_${key.userId}_${key.sessionId}_${source}`;
}

function publishSourceOf(source: Track.Source): FluxerVoicePublishSource {
	const entry = PUBLISH_SOURCES.find(([candidate]) => candidate === source);
	if (entry == null) {
		throw new TrackInvalidError(`Fluxer voice cannot publish a ${source} track`);
	}
	return entry[1];
}

function videoMuted(video: FluxerVoiceParticipantVideo): boolean {
	return video.streams.every((stream) => !stream.active);
}

function localVideoSource(source: FluxerVoicePublishSource): MediaEngineVideoSource | null {
	switch (source) {
		case FluxerVoicePublishSource.CAMERA:
		case FluxerVoicePublishSource.SCREEN:
			return source;
		default:
			return null;
	}
}

function remoteVideoSource(source: RemoteSource): MediaEngineVideoSource | null {
	switch (source) {
		case RemoteSource.CAMERA:
			return MediaEngineVideoSource.CAMERA;
		case RemoteSource.SCREEN:
			return MediaEngineVideoSource.SCREEN;
		default:
			return null;
	}
}

function remoteVideoTrack(source: RemoteSource): VideoTrack | null {
	switch (source) {
		case RemoteSource.CAMERA:
			return VideoTrack.CAMERA;
		case RemoteSource.SCREEN:
			return VideoTrack.SCREEN;
		default:
			return null;
	}
}

function remoteAudioSource(source: RemoteSource): AudioSource {
	return source === RemoteSource.SCREEN_AUDIO ? AudioSource.SCREEN_AUDIO : AudioSource.MICROPHONE;
}

function microphoneBitrateOf(publication: LocalPublication): number | null {
	if (publication.source !== FluxerVoicePublishSource.MICROPHONE) {
		return null;
	}
	const maxBitrate = publication.sender?.getParameters().encodings[0]?.maxBitrate;
	return maxBitrate != null && Number.isFinite(maxBitrate) && maxBitrate > 0 ? maxBitrate : null;
}

function sameVideoEncoding(left: PumpVideoEncoding, right: PumpVideoEncoding): boolean {
	return (
		left.maxBitrateBps === right.maxBitrateBps &&
		left.maxFramerate === right.maxFramerate &&
		left.scaleResolutionDownBy === right.scaleResolutionDownBy &&
		left.scalabilityMode === right.scalabilityMode &&
		left.contentHint === right.contentHint
	);
}

function cameraRungs(video: FluxerVoiceParticipantVideo): Array<number> {
	return video.streams
		.filter((stream) => !isCameraBackupRid(stream.rid) && stream.quality > 0)
		.map((stream) => Math.min(stream.quality, SINK_WANT_QUALITY_FULL))
		.sort((left, right) => left - right);
}

function cameraSinkWantQuality(
	video: FluxerVoiceParticipantVideo,
	settings: FluxerVoiceTrackSettings | undefined,
	focused: boolean,
): number {
	if (focused) {
		return SINK_WANT_QUALITY_FULL;
	}
	const rungs = cameraRungs(video);
	if (settings == null) {
		return rungs.at(-2) ?? SINK_WANT_QUALITY_FULL;
	}
	if (settings.width > 0 && settings.height > 0) {
		return cameraQualityForPixels(rungs, settings.width * settings.height);
	}
	const rung = LIVEKIT_QUALITY_RUNG[settings.quality as VideoQuality];
	if (rung == null || rung >= rungs.length - 1) {
		return SINK_WANT_QUALITY_FULL;
	}
	return rungs[rung] ?? SINK_WANT_QUALITY_FULL;
}

export class FluxerVoiceEngine<Pump extends FluxerVoiceEnginePump> extends RTCEngine {
	private readonly signal: FluxerVoiceSignalClient;
	private readonly localKey: ParticipantKey;
	private readonly publications: Array<LocalPublication> = [];
	private readonly localPreviews = new FluxerVoiceLocalPreviews();
	private readonly endedTracks = new WeakSet<MediaStreamTrack>();
	private readonly remote = new Map<string, RemoteAttachment>();
	private readonly presentations = new Set<RemoteVideoPresentation>();
	private readonly infoVersions = new Map<string, number>();
	private readonly trackSettings = new Map<string, FluxerVoiceTrackSettings>();
	private readonly subscriptionDecided = new Set<string>();
	private readonly displayInterval = new DisplayFrameInterval(
		workerAnimationFrames(globalThis),
		() => Math.round(performance.now() * 1_000),
		(intervalUs, previousUs) => {
			if (Math.round(1_000_000 / intervalUs) !== Math.round(1_000_000 / previousUs)) {
				this.syncSinkWants();
			}
		},
	);
	private earlySinkWantsGrace: ReturnType<typeof setTimeout> | null = null;
	private earlySinkWantsSettled = false;
	private unsubscribeCallView: (() => void) | null = null;
	private unsubscribeLiveVideoCap: (() => void) | null = null;
	private readonly speaking = new Map<string, ParticipantKey>();
	private readonly signalledSpeaking = new Set<string>();
	private readonly playoutSpeaking = new Set<string>();
	private readonly playedBack = new Set<string>();
	private readonly spokeAt = new Map<string, number>();
	private speakingSequence = 0;
	private readonly pausedTrackSids = new Set<string>();
	private readonly decodeFailedTrackSids = new Set<string>();
	private readonly frozenTrackSids = new Set<string>();
	private readonly frozenListeners = new Set<(sid: string) => void>();
	private screenEncoderReported: string | null = null;
	private readonly remotePans = new Map<string, number>();
	private readonly remoteVolumes = new Map<string, RemoteVolume>();
	private outputDeviceLabel: string | null = null;
	private outputDeviceRequest = 0;
	private streamsOutput: StreamsOutput | null = null;
	private streamsOutputRequest = 0;
	private readonly prioritySpeakers = new Set<string>();
	private microphoneVadOpen = false;
	private microphoneFailing = false;
	private outboundSilenced = false;
	private captureHeld = false;
	private localTrackSequence = 0;
	private lifecycle: EngineLifecycle = 'new';
	private session: FluxerVoiceEngineSession<Pump> | null = null;
	private binding: PumpBinding<Pump> | null = null;
	private keyedPump: Pump | null = null;
	private readonly links = new Map<string, StreamLink<Pump>>();
	private readonly failedLinks = new Set<string>();
	private readonly relocations = new Map<string, StreamRelocation>();
	private unsubscribeStreams: (() => void) | null = null;
	private room: Room | null = null;
	private reconnecting = false;
	private outcomeValue: FluxerVoiceOutcome | null = null;
	private statsSample: FluxerVoiceStatsSample | null = null;
	private statsBlock: FluxerVoiceStatsBlock | null = null;
	private captureProcessing: FluxerVoiceCapturePath | null = null;
	private playoutContext: AudioContext | null = null;
	private readonly callQoe = new CallQoe(VOICE_AUDIO_SAMPLE_RATE_HZ);
	private readonly connectionQuality: FluxerVoiceConnectionQuality;
	private roomParticipantCount = 0;

	constructor(
		options: InternalRoomOptions,
		private readonly target: FluxerVoiceEngineTarget<Pump>,
		private readonly hooks: FluxerVoiceEngineHooks,
	) {
		super(options);
		this.localKey = {userId: target.userId, sessionId: target.connectionId};
		this.connectionQuality = new FluxerVoiceConnectionQuality(participantKeyId(this.localKey));
		this.signal = new FluxerVoiceSignalClient({
			subscriptionChanged: (trackSids) => {
				for (const sid of trackSids) {
					this.subscriptionDecided.add(sid);
				}
				this.syncAllRemote();
			},
			trackSettingsChanged: (settings) => {
				for (const sid of settings.trackSids) {
					this.trackSettings.set(sid, settings);
				}
				this.syncAllRemote();
			},
		});
		this.client = this.signal;
		this.pcManager = this.createTransportManager();
	}

	override get isClosed(): boolean {
		return this.lifecycle !== 'joined';
	}

	override get isNewlyCreated(): boolean {
		return this.lifecycle === 'new';
	}

	override get pendingReconnect(): boolean {
		return false;
	}

	override get serverVersion(): string | undefined {
		return FLUXER_VOICE_SERVER_VERSION;
	}

	get fluxerVoiceOutcome(): FluxerVoiceOutcome | null {
		return this.outcomeValue;
	}

	showLocalPreviews(video: HTMLMediaElement): () => void {
		return showLocalPreviews(this.localPreviews, video);
	}

	presentRemoteVideo(
		identity: string,
		source: MediaEngineVideoSource,
		ownerDocument: Document,
		listener: FluxerVoiceRemoteVideoPresentationListener,
	): () => void {
		const presentation: RemoteVideoPresentation = {identity, source, ownerDocument, listener, shown: null};
		this.presentations.add(presentation);
		for (const [sid, attachment] of this.remote) {
			this.showPresentation(presentation, sid, attachment);
		}
		return () => {
			if (this.presentations.delete(presentation)) {
				this.hidePresentation(presentation, false);
			}
		};
	}

	get fluxerVoiceScreenCodec(): VoiceVideoCodecInternalName | null {
		return this.ownLink()?.session.videoCodec ?? null;
	}

	get fluxerVoiceStats(): FluxerVoiceStatsBlock | null {
		return this.statsBlock;
	}

	get fluxerVoiceCallQoe(): CallQoeSummary {
		return this.callQoe.summary();
	}

	get fluxerVoiceSessionDiagnostics(): FluxerVoiceSessionDiagnostics | null {
		return this.session?.diagnostics ?? null;
	}

	setReceiveOnly(receiveOnly: boolean): void {
		if (this.lifecycle === 'closed') {
			return;
		}
		this.session?.setReceiveOnly(receiveOnly);
	}

	setRemotePan(identity: string, pan: number): void {
		const value = clampPan(pan);
		if (value === 0) {
			this.remotePans.delete(identity);
		} else {
			this.remotePans.set(identity, value);
		}
		for (const attachment of this.remote.values()) {
			const media = attachment.media;
			if (media != null && 'setPan' in media && this.identityOf(attachment.participant.key) === identity) {
				media.setPan(value);
			}
		}
	}

	setRemoteVolume(identity: string, source: AudioSource, volume: number, muted: boolean): void {
		const id = remoteVolumeId(identity, source);
		if (volume === 1 && !muted) {
			this.remoteVolumes.delete(id);
		} else {
			this.remoteVolumes.set(id, {volume, muted});
		}
		for (const attachment of this.remote.values()) {
			const media = attachment.media;
			if (
				media != null &&
				'setVolume' in media &&
				remoteAudioSource(attachment.source) === source &&
				this.identityOf(attachment.participant.key) === identity
			) {
				media.setVolume(volume, muted);
			}
		}
	}

	requestRejoin(): void {
		if (this.lifecycle !== 'closed') this.session?.requestRejoin();
	}

	get livePump(): Pump | null {
		const binding = this.binding;
		return this.lifecycle === 'joined' && binding != null && binding.live ? binding.pump : null;
	}

	setCaptureHeld(held: boolean): void {
		if (this.captureHeld === held) {
			return;
		}
		this.captureHeld = held;
		this.applyLocal(FluxerVoicePublishSource.MICROPHONE);
		this.syncMicrophoneSpeaking();
	}

	silenceOutbound(): void {
		if (this.lifecycle === 'closed' || this.outboundSilenced) {
			return;
		}
		this.outboundSilenced = true;
		for (const [, source] of PUBLISH_SOURCES) {
			this.applyLocal(source);
		}
		this.syncSelfDeaf();
	}

	async setOutputDevice(deviceId: string): Promise<void> {
		this.outputDeviceRequest += 1;
		const request = this.outputDeviceRequest;
		const label = await outputDeviceLabel(deviceId);
		if (request !== this.outputDeviceRequest) {
			return;
		}
		this.outputDeviceLabel = label;
		this.binding?.pump.setAudioDevice(PumpAudioDeviceDirection.OUTPUT, label, null);
		for (const link of this.links.values()) {
			link.binding?.pump.setAudioDevice(PumpAudioDeviceDirection.OUTPUT, label, null);
		}
	}

	async setStreamsOutputDevice(deviceId: string | null): Promise<void> {
		this.streamsOutputRequest += 1;
		const request = this.streamsOutputRequest;
		const output = await streamsOutput(deviceId);
		if (request !== this.streamsOutputRequest) {
			return;
		}
		this.streamsOutput = output;
		this.binding?.pump.setStreamsOutput(output.mode, output.label);
		for (const link of this.links.values()) {
			link.binding?.pump.setStreamsOutput(output.mode, output.label);
		}
	}

	override async join(
		_url: string,
		_token: string,
		opts: SignalOptions,
		abortSignal?: AbortSignal,
	): ReturnType<RTCEngine['join']> {
		if (this.lifecycle !== 'new') {
			throw new Error(`Fluxer voice engine cannot join while ${this.lifecycle}`);
		}
		this.lifecycle = 'joining';
		const session = this.target.createSession(() => this.deafened());
		this.session = session;
		session.on('participantUpdated', (participant) => this.onParticipantUpdated(this.withStream(participant)));
		session.on('participantLeft', (participant) => this.onParticipantLeft(participant));
		this.unsubscribeCallView = this.hooks.callView.subscribe(() => this.syncSinkWants());
		this.displayInterval.start();
		session.setLiveVideoCap(this.hooks.liveVideoCap.current());
		this.unsubscribeLiveVideoCap = this.hooks.liveVideoCap.subscribe(() => this.onLiveVideoCap());
		session.on('remoteVideoSinks', () => this.syncStreamStates());
		session.on('speaking', (key, active, priority) => this.onSpeaking(key, active, priority));
		session.on('sendMedia', (pump) => this.onMedia(pump));
		session.on('media', (pump) => this.onKeyed(pump));
		session.on('stateChanged', (state) => this.onSessionState(state));
		session.on('ping', (rttMs) => {
			this.signal.rtt = rttMs;
		});
		session.on('localGrantsChanged', () => this.onLocalGrantsChanged());
		session.on('localIdentityUnsaved', () => this.hooks.onLocalIdentityUnsaved());
		session.on('closed', (outcome) => this.onSessionClosed(outcome));
		const abort = (): void => session.close();
		abortSignal?.addEventListener('abort', abort);
		try {
			await session.connect();
		} catch (error) {
			this.outcomeValue = session.outcome;
			this.unsubscribeCallView?.();
			this.unsubscribeCallView = null;
			this.unsubscribeLiveVideoCap?.();
			this.unsubscribeLiveVideoCap = null;
			throw error;
		} finally {
			abortSignal?.removeEventListener('abort', abort);
		}
		if (this.lifecycle !== 'joining') {
			throw new Error('Fluxer voice engine closed while joining');
		}
		this.lifecycle = 'joined';
		this.signal.open(opts);
		this.unsubscribeStreams = this.hooks.streams.subscribe(() => this.syncStreamLinks());
		this.syncStreamLinks();
		this.roomParticipantCount = this.participantCount();
		const joinResponse = new JoinResponse({
			room: fluxerVoiceRoomInfo(this.roomParticipantCount),
			participant: new ParticipantInfo({
				sid: participantSid(this.localKey),
				identity: this.identityOf(this.localKey),
				state: ParticipantInfo_State.ACTIVE,
				permission: new ParticipantPermission({canPublish: true, canSubscribe: true}),
			}),
			otherParticipants: this.remoteParticipants().map((participant) =>
				this.participantInfo(participant, ParticipantInfo_State.ACTIVE),
			),
		});
		this.emit(EngineEvent.SignalConnected, joinResponse);
		return {joinResponse, serverInfo: {version: FLUXER_VOICE_SERVER_VERSION}};
	}

	start(room: Room): void {
		if (this.lifecycle !== 'joined' || this.room != null) {
			return;
		}
		this.room = room;
		this.earlySinkWantsGrace = setTimeout(() => {
			this.earlySinkWantsGrace = null;
			this.earlySinkWantsSettled = true;
			this.syncSinkWants();
		}, FLUXER_VOICE_EARLY_SINK_WANTS_GRACE_MS);
		this.syncAllRemote();
	}

	override async close(): Promise<void> {
		if (this.lifecycle === 'closed') {
			return;
		}
		this.lifecycle = 'closed';
		this.emit(EngineEvent.Closing);
		this.removeAllListeners();
		this.teardown();
		this.session?.close();
		this.session = null;
		await this.signal.close();
	}

	override async createSender(
		track: LocalTrack,
		opts: TrackPublishOptions,
		encodings?: Array<RTCRtpEncodingParameters>,
	): Promise<RTCRtpSender> {
		const source = publishSourceOf(track.source);
		if (track instanceof LocalVideoTrack) {
			track.codec = opts.videoCodec;
		}
		const publication = this.pendingPublication(source, track.mediaStreamTrack.id, (candidate) => candidate.sender);
		const sender = new FluxerVoiceSender(track.mediaStreamTrack, encodings ?? [], {
			kind: track.kind === Track.Kind.Audio ? 'audio' : 'video',
			videoCodec: () => this.sessionFor(source)?.videoCodec ?? null,
			replaced: () => this.applyLocal(source),
			sourceSwapped: () => this.syncInputDevice(source),
			parametersChanged: () => this.reconfigureLocal(publication),
		});
		publication.sender = sender;
		publication.localTrack = track;
		this.applyLocal(source);
		return sender as unknown as RTCRtpSender;
	}

	override async addTrack(req: AddTrackRequest): Promise<TrackInfo> {
		const source = publishSourceOf(Track.sourceFromProto(req.source));
		const publication = this.pendingPublication(source, req.cid, (candidate) => candidate.sid);
		this.localTrackSequence += 1;
		const sid = `${trackSid(this.localKey, source)}_${this.localTrackSequence}`;
		publication.sid = sid;
		publication.muted = req.muted;
		this.applyLocal(source);
		return new TrackInfo({
			sid,
			type: req.type,
			source: req.source,
			name: req.name,
			muted: req.muted,
			width: req.width,
			height: req.height,
			stream: req.stream,
		});
	}

	override removeTrack(sender: RTCRtpSender): boolean {
		const index = this.publications.findIndex((publication) => (publication.sender as unknown) === sender);
		const [removed] = index < 0 ? [] : this.publications.splice(index, 1);
		if (removed != null) {
			this.applyLocal(removed.source);
		}
		return false;
	}

	override updateMuteStatus(sid: string, muted: boolean): void {
		const publication = this.publications.find((candidate) => candidate.sid === sid);
		if (publication != null && publication.muted !== muted) {
			publication.muted = muted;
			this.applyLocal(publication.source);
		}
	}

	override negotiate(): Promise<void> {
		return Promise.resolve();
	}

	override waitForPCInitialConnection(): Promise<void> {
		return Promise.resolve();
	}

	override verifyTransport(): boolean {
		return !this.isClosed;
	}

	override sendDataPacket(): Promise<void> {
		return Promise.resolve();
	}

	private pendingPublication(
		source: FluxerVoicePublishSource,
		cid: string,
		taken: (publication: LocalPublication) => unknown,
	): LocalPublication {
		const pending = this.publications.find(
			(candidate) => candidate.source === source && candidate.cid === cid && taken(candidate) == null,
		);
		if (pending != null) {
			return pending;
		}
		const created: LocalPublication = {source, cid, sid: null, muted: false, sender: null, localTrack: null};
		this.publications.push(created);
		return created;
	}

	private effectivePublication(source: FluxerVoicePublishSource): LocalPublication | null {
		for (let index = this.publications.length - 1; index >= 0; index -= 1) {
			const publication = this.publications[index];
			if (
				publication != null &&
				publication.source === source &&
				publication.sid != null &&
				publication.sender?.track != null &&
				!this.endedTracks.has(publication.sender.track) &&
				(source === FluxerVoicePublishSource.MICROPHONE || !publication.muted)
			) {
				return publication;
			}
		}
		return null;
	}

	private applyLocal(source: FluxerVoicePublishSource): void {
		const binding = this.bindingFor(source);
		if (binding == null || !binding.live) {
			return;
		}
		if (this.outboundSilenced) {
			this.silenceLocal(binding, source);
			return;
		}
		const publication = this.effectivePublication(source);
		const track = publication?.sender?.track;
		if (publication == null || track == null) {
			this.withdrawLocal(source);
			return;
		}
		const {pump} = binding;
		if (source === FluxerVoicePublishSource.MICROPHONE && this.binding != null) {
			this.sendInputDevice(this.binding, publication);
		}
		const current = binding.published.get(source);
		const bitrateBps = microphoneBitrateOf(publication);
		const channels = this.microphoneChannelsOf(source);
		const inputChannels = this.webInputChannelsOf(source);
		if (
			current?.publication !== publication ||
			current.track !== track ||
			current.bitrateBps !== bitrateBps ||
			current.channels !== channels ||
			current.inputChannels !== inputChannels
		) {
			const encoding = this.videoEncodingOf(publication);
			binding.published.set(source, {publication, track, bitrateBps, channels, inputChannels, encoding});
			this.watchPublish(source, this.publishToPump(binding, source, track, bitrateBps, encoding));
		}
		if (source === FluxerVoicePublishSource.MICROPHONE) {
			pump.setMicGate({
				published: true,
				selfMuted: publication.muted || this.captureHeld,
				speakingIntent: true,
				pushToTalk: this.hooks.pushToTalk.current(),
			});
			this.syncMicrophoneSpeaking();
		}
	}

	private silenceLocal(binding: MediaBinding<Pump>, source: FluxerVoicePublishSource): void {
		if (source !== FluxerVoicePublishSource.MICROPHONE) {
			this.withdrawLocal(source);
			return;
		}
		binding.pump.setMicGate({published: binding.published.has(source), selfMuted: true, speakingIntent: false});
		this.syncMicrophoneSpeaking();
	}

	private microphoneChannelsOf(source: FluxerVoicePublishSource): number | null {
		return source === FluxerVoicePublishSource.MICROPHONE
			? fluxerVoiceCaptureChannels(this.target.capture.current())
			: null;
	}

	private webInputChannelsOf(source: FluxerVoicePublishSource): PumpInputChannels | null {
		return source === FluxerVoicePublishSource.MICROPHONE && this.binding?.pump.native === false
			? this.target.capture.current().inputChannels
			: null;
	}

	private syncMicrophoneChannels(): void {
		const source = FluxerVoicePublishSource.MICROPHONE;
		const current = this.binding?.published.get(source);
		if (
			current != null &&
			(current.channels !== this.microphoneChannelsOf(source) ||
				current.inputChannels !== this.webInputChannelsOf(source))
		) {
			this.applyLocal(source);
		}
		this.syncInputDevice(source);
	}

	private syncInputDevice(source: FluxerVoicePublishSource): void {
		const binding = this.binding;
		if (source !== FluxerVoicePublishSource.MICROPHONE || binding == null || !binding.live) {
			return;
		}
		const publication = this.effectivePublication(source);
		if (publication != null) {
			this.sendInputDevice(binding, publication);
		}
	}

	private sendInputDevice(binding: PumpBinding<Pump>, publication: LocalPublication): void {
		const capture = captureTrackOf(publication.localTrack);
		if (capture == null) {
			return;
		}
		const label = nativeDeviceLabel(capture.getSettings().deviceId, capture.label);
		const inputChannels = this.target.capture.current().inputChannels;
		if (binding.inputDevice?.label === label && binding.inputDevice.inputChannels === inputChannels) {
			return;
		}
		binding.inputDevice = {label, inputChannels};
		binding.pump.setAudioDevice(PumpAudioDeviceDirection.INPUT, label, inputChannels);
	}

	private deafened(): boolean {
		return this.outboundSilenced || this.hooks.selfDeaf.current();
	}

	private syncSelfDeaf(): void {
		if (this.lifecycle === 'closed') {
			return;
		}
		for (const binding of [this.binding, ...[...this.links.values()].map((link) => link.binding)]) {
			if (binding == null || !binding.live) {
				continue;
			}
			try {
				binding.pump.setSelfDeaf(this.deafened());
			} catch (error) {
				if (!(error instanceof FluxerVoiceMediaPumpUnavailableError)) {
					throw error;
				}
			}
		}
	}

	private syncMembersExpected(): void {
		const binding = this.binding;
		if (this.lifecycle === 'closed' || binding == null || !binding.live || binding.pump.native) {
			return;
		}
		try {
			binding.pump.setMembersExpected(this.hooks.membersExpected.current());
		} catch (error) {
			if (!(error instanceof FluxerVoiceMediaPumpUnavailableError)) {
				throw error;
			}
		}
	}

	private bindingFor(source: FluxerVoicePublishSource): MediaBinding<Pump> | null {
		return isStreamSource(source) ? (this.ownLink()?.binding ?? null) : this.binding;
	}

	private sessionFor(source: FluxerVoicePublishSource): FluxerVoiceEngineSession<Pump> | null {
		return isStreamSource(source) ? (this.ownLink()?.session ?? null) : this.session;
	}

	private bindingOfPump(pump: Pump): MediaBinding<Pump> | null {
		if (this.binding?.pump === pump) {
			return this.binding;
		}
		for (const link of this.links.values()) {
			if (link.binding?.pump === pump) {
				return link.binding;
			}
		}
		return null;
	}

	private ownLink(): StreamLink<Pump> | null {
		for (const link of this.links.values()) {
			if (link.target.own) {
				return link;
			}
		}
		return null;
	}

	private viewerLink(key: ParticipantKey): StreamLink<Pump> | null {
		for (const link of this.links.values()) {
			if (!link.target.own && sameParticipantKey(link.target.owner, key)) {
				return link;
			}
		}
		return null;
	}

	private withStream(participant: FluxerVoiceParticipant): FluxerVoiceParticipant {
		const streamer = this.viewerLink(participant.key)?.session.participants.find((candidate) =>
			sameParticipantKey(candidate.key, participant.key),
		);
		return {...participant, screen: streamer?.screen ?? null, screenAudioSsrc: streamer?.screenAudioSsrc ?? 0};
	}

	private remoteParticipants(): ReadonlyArray<FluxerVoiceParticipant> {
		return (this.session?.participants ?? []).map((participant) => this.withStream(participant));
	}

	private syncStreamLinks(): void {
		if (this.lifecycle !== 'joined') {
			return;
		}
		const wanted = new Map<string, FluxerVoiceStreamTarget>();
		const offered = new Set<string>();
		for (const target of this.hooks.streams.current()) {
			if (target.connection == null || wanted.has(target.streamKey)) {
				continue;
			}
			const id = streamLinkId(target.streamKey, target.connection);
			offered.add(id);
			if (!this.failedLinks.has(id)) {
				wanted.set(target.streamKey, target);
			}
		}
		for (const id of [...this.failedLinks]) {
			if (!offered.has(id)) {
				this.failedLinks.delete(id);
			}
		}
		const listed = new Set(this.hooks.streams.current().map((target) => target.streamKey));
		const lost = new Set(
			this.hooks.streams
				.current()
				.filter((target) => target.connection == null)
				.map((target) => target.streamKey),
		);
		for (const streamKey of [...this.relocations.keys()]) {
			if (!listed.has(streamKey)) {
				this.settleRelocation(streamKey);
			}
		}
		for (const link of [...this.links.values()]) {
			const next = wanted.get(link.target.streamKey);
			if (next == null && lost.has(link.target.streamKey)) {
				this.closeLink(link);
				this.relocateLink(link.target, FluxerVoiceOutcome.SERVER_SHUTDOWN);
				continue;
			}
			if (
				next?.connection == null ||
				next.own !== link.target.own ||
				!sameParticipantKey(next.owner, link.target.owner)
			) {
				this.closeLink(link);
				continue;
			}
			const grant = streamLinkId(next.streamKey, next.connection);
			if (link.grants.has(grant)) {
				continue;
			}
			if (link.connected && sameStreamServer(link.connection, next.connection)) {
				link.grants.add(grant);
				link.target = next;
				continue;
			}
			this.closeLink(link);
		}
		for (const target of wanted.values()) {
			if (target.connection != null && !this.links.has(target.streamKey)) {
				this.openLink(target, target.connection);
			}
		}
	}

	private openLink(target: FluxerVoiceStreamTarget, connection: FluxerVoiceStreamConnection): void {
		const session = this.target.createStreamSession({streamKey: target.streamKey, own: target.own, connection}, () =>
			this.deafened(),
		);
		const link: StreamLink<Pump> = {
			target,
			connection,
			grants: new Set([streamLinkId(target.streamKey, connection)]),
			connected: false,
			session,
			binding: null,
			unsubscribePlayoutHeld: null,
		};
		this.links.set(target.streamKey, link);
		this.holdRelocationRetry(target.streamKey);
		const live = (): boolean => this.links.get(target.streamKey) === link;
		if (target.own) {
			session.on('sendMedia', (pump) => live() && this.onLinkMedia(link, pump));
			session.on('media', (pump) => live() && this.onOwnLinkKeyed(link, pump != null));
		} else {
			session.on('media', (pump) => live() && this.onLinkMedia(link, pump));
		}
		session.on('participantUpdated', (participant) => live() && this.onLinkParticipant(participant));
		session.on('participantLeft', (participant) => live() && this.onLinkParticipant(participant));
		session.on('remoteVideoSinks', () => live() && this.syncStreamStates());
		session.on('localGrantsChanged', () => live() && this.onLocalGrantsChanged());
		session.on('closed', (outcome) => live() && this.onLinkClosed(link, outcome));
		this.target.logger.info('voice.fluxer_voice_stream_link.opened', {own: target.own});
		this.hooks.streams.linkState(target.streamKey, FluxerVoiceStreamWatchState.SECURING);
		session
			.connect()
			.then(() => {
				if (live()) {
					link.connected = true;
					this.settleRelocation(target.streamKey);
				}
			})
			.catch((error: unknown) => {
				this.target.logger.info('voice.fluxer_voice_stream_link.connect_ended', {
					own: target.own,
					errorType: getErrorDiagnosticType(error),
				});
				if (live()) {
					this.onLinkClosed(link, FluxerVoiceOutcome.TRANSPORT_LOST);
				}
			});
	}

	private onLinkMedia(link: StreamLink<Pump>, pump: Pump | null): void {
		if (this.lifecycle !== 'joined') {
			return;
		}
		if (pump == null) {
			if (link.binding != null) {
				link.binding.live = false;
			}
			if (!link.target.own) {
				this.hooks.streams.linkState(link.target.streamKey, FluxerVoiceStreamWatchState.SECURING);
			}
			return;
		}
		if (link.binding?.pump !== pump) {
			this.releaseLinkBinding(link);
			const remoteMedia = this.target.createRemoteMedia(pump);
			const {playoutHeld} = this.hooks;
			remoteMedia.setPlayoutHeld(playoutHeld.current());
			link.unsubscribePlayoutHeld = playoutHeld.subscribe(() => remoteMedia.setPlayoutHeld(playoutHeld.current()));
			link.binding = {pump, remoteMedia, published: new Map(), publishing: new Map(), live: true};
			pump.on('rateLowered', (source, frameRate) => this.onRateLowered(pump, source, frameRate));
			pump.on('rateReset', (source) => this.onRateReset(pump, source));
			pump.on('localVideoPreview', (capture, preview) => this.onLocalVideoPreview(pump, capture, preview));
			pump.on('publicationEnded', (source) => this.onPublicationEnded(pump, source));
			if (this.outputDeviceLabel !== null) {
				pump.setAudioDevice(PumpAudioDeviceDirection.OUTPUT, this.outputDeviceLabel, null);
			}
			if (this.streamsOutput !== null) {
				pump.setStreamsOutput(this.streamsOutput.mode, this.streamsOutput.label);
			}
		}
		link.binding.live = true;
		this.settleRelocation(link.target.streamKey);
		this.syncSelfDeaf();
		if (link.target.own) {
			this.applyLocal(FluxerVoicePublishSource.SCREEN);
			this.applyLocal(FluxerVoicePublishSource.SCREEN_AUDIO);
		} else {
			this.hooks.streams.linkState(link.target.streamKey, FluxerVoiceStreamWatchState.KEYED);
		}
		this.syncAllRemote();
	}

	private onOwnLinkKeyed(link: StreamLink<Pump>, keyed: boolean): void {
		if (this.lifecycle !== 'joined') {
			return;
		}
		this.hooks.streams.linkState(
			link.target.streamKey,
			keyed ? FluxerVoiceStreamWatchState.KEYED : FluxerVoiceStreamWatchState.SECURING,
		);
	}

	private onLinkParticipant(participant: FluxerVoiceParticipant): void {
		const member = this.session?.participants.find((candidate) => sameParticipantKey(candidate.key, participant.key));
		if (member != null) {
			this.onParticipantUpdated(this.withStream(member));
		}
	}

	private onLinkClosed(link: StreamLink<Pump>, outcome: FluxerVoiceOutcome | null): void {
		this.failLink(link);
		this.target.logger.info('voice.fluxer_voice_stream_link.closed', {own: link.target.own, outcome});
		this.dropLink(link);
		if (relocatesStream(outcome) && this.lifecycle === 'joined') {
			this.relocateLink(link.target, outcome);
			return;
		}
		this.settleRelocation(link.target.streamKey);
		this.endLink(link.target, outcome);
	}

	private endLink(target: FluxerVoiceStreamTarget, outcome: FluxerVoiceOutcome | null): void {
		if (target.own) {
			this.onOwnStreamFailed(ownStreamEndReason(outcome));
			return;
		}
		this.hooks.streams.watchEnded(
			target.streamKey,
			outcome === FluxerVoiceOutcome.DAVE_CONTROL
				? FluxerVoiceStreamWatchEndReason.SECURE_FAILED
				: FluxerVoiceStreamWatchEndReason.STREAM_ENDED,
		);
	}

	private relocateLink(target: FluxerVoiceStreamTarget, outcome: FluxerVoiceOutcome | null): void {
		const streamKey = target.streamKey;
		if (!this.relocations.has(streamKey)) {
			const expiry = setTimeout(() => this.relocationExpired(streamKey), FLUXER_VOICE_STREAM_RELOCATE_WINDOW_MS);
			this.relocations.set(streamKey, {target, outcome, expiry, retry: null});
			this.target.logger.info('voice.fluxer_voice_stream_link.relocating', {own: target.own, outcome});
		}
		this.hooks.streams.linkState(streamKey, FluxerVoiceStreamWatchState.SECURING);
		this.askRelocation(streamKey);
	}

	private askRelocation(streamKey: string): void {
		const relocation = this.relocations.get(streamKey);
		if (relocation == null) {
			return;
		}
		this.holdRelocationRetry(streamKey);
		relocation.retry = setTimeout(() => this.askRelocation(streamKey), FLUXER_VOICE_STREAM_RELOCATE_RETRY_MS);
		this.hooks.streams.relocate(streamKey);
	}

	private holdRelocationRetry(streamKey: string): void {
		const relocation = this.relocations.get(streamKey);
		if (relocation?.retry != null) {
			clearTimeout(relocation.retry);
			relocation.retry = null;
		}
	}

	private settleRelocation(streamKey: string): void {
		const relocation = this.relocations.get(streamKey);
		if (relocation == null) {
			return;
		}
		this.holdRelocationRetry(streamKey);
		clearTimeout(relocation.expiry);
		this.relocations.delete(streamKey);
	}

	private relocationExpired(streamKey: string): void {
		const relocation = this.relocations.get(streamKey);
		if (relocation == null) {
			return;
		}
		this.settleRelocation(streamKey);
		this.target.logger.info('voice.fluxer_voice_stream_link.relocate_failed', {
			own: relocation.target.own,
			outcome: relocation.outcome,
		});
		const link = this.links.get(streamKey);
		if (link != null) {
			this.failLink(link);
			this.closeLink(link);
		}
		this.endLink(relocation.target, relocation.outcome);
	}

	private failLink(link: StreamLink<Pump>): void {
		for (const grant of link.grants) {
			this.failedLinks.add(grant);
		}
	}

	private closeLink(link: StreamLink<Pump>): void {
		this.dropLink(link);
		link.session.close();
	}

	private dropLink(link: StreamLink<Pump>): void {
		if (this.links.get(link.target.streamKey) !== link) {
			return;
		}
		this.links.delete(link.target.streamKey);
		this.releaseLinkBinding(link);
		this.hooks.streams.linkState(link.target.streamKey, FluxerVoiceStreamWatchState.IDLE);
		const member = this.session?.participants.find((candidate) => sameParticipantKey(candidate.key, link.target.owner));
		if (member != null) {
			this.onParticipantUpdated(this.withStream(member));
		}
		this.syncSinkWants();
	}

	private releaseLinkBinding(link: StreamLink<Pump>): void {
		const binding = link.binding;
		link.binding = null;
		link.unsubscribePlayoutHeld?.();
		link.unsubscribePlayoutHeld = null;
		if (binding == null) {
			return;
		}
		for (const [sid, attachment] of [...this.remote]) {
			if (attachment.pump === binding.pump) {
				this.detachRemote(sid);
			}
		}
		try {
			binding.remoteMedia.dispose();
		} catch (error) {
			this.target.logger.warn('voice.fluxer_voice_stream_link_release.failed', {
				errorType: getErrorDiagnosticType(error),
			});
		}
	}

	get localMicrophoneSpeaking(): boolean {
		const binding = this.binding;
		const microphone = binding?.published.get(FluxerVoicePublishSource.MICROPHONE);
		return (
			this.lifecycle === 'joined' &&
			binding != null &&
			binding.live &&
			binding.pump === this.keyedPump &&
			microphone != null &&
			!microphone.publication.muted &&
			!this.captureHeld &&
			this.microphoneVadOpen &&
			!this.outboundSilenced
		);
	}

	private syncMicrophoneSpeaking(): void {
		const speaking = this.localMicrophoneSpeaking;
		this.session?.setMicrophoneSpeaking(speaking, speaking && this.hooks.prioritySpeaker.current());
	}

	private publishToPump(
		binding: MediaBinding<Pump>,
		source: FluxerVoicePublishSource,
		track: MediaStreamTrack,
		bitrateBps: number | null,
		encoding: PumpVideoEncoding | null,
	): Promise<void> {
		const {pump} = binding;
		const video = localVideoSource(source);
		if (video != null) {
			return pump.publishVideo(track, video, encoding ?? DEFAULT_VIDEO_ENCODING);
		}
		if (source === FluxerVoicePublishSource.SCREEN_AUDIO) {
			return pump.publishScreenAudio(track);
		}
		const processing = this.binding?.processing;
		if (processing == null) {
			return Promise.reject(new Error('Fluxer voice microphone publishes only on the voice connection'));
		}
		const options = processing.publishOptions(this.target.capture.current());
		return pump.publishMicrophone(track, bitrateBps == null ? options : {...options, bitrateBps});
	}

	private videoEncodingOf(publication: LocalPublication): PumpVideoEncoding | null {
		const sender = publication.sender;
		if (sender == null || localVideoSource(publication.source) == null) {
			return null;
		}
		return fluxerVoiceVideoEncoding(
			sender.getParameters(),
			sender.track,
			this.sessionFor(publication.source)?.grantedFramerate(publication.source) ?? null,
		);
	}

	private onLocalGrantsChanged(): void {
		for (const publication of this.publications) {
			if (localVideoSource(publication.source) != null) {
				this.reconfigureLocal(publication);
			}
		}
	}

	private reconfigureLocal(publication: LocalPublication): void {
		if (publication.source === FluxerVoicePublishSource.MICROPHONE) {
			this.applyLocal(publication.source);
			return;
		}
		const binding = this.bindingFor(publication.source);
		const video = localVideoSource(publication.source);
		const current = binding?.published.get(publication.source);
		const encoding = this.videoEncodingOf(publication);
		if (
			binding == null ||
			video == null ||
			current?.publication !== publication ||
			encoding == null ||
			(current.encoding != null && sameVideoEncoding(current.encoding, encoding))
		) {
			return;
		}
		current.encoding = encoding;
		try {
			binding.pump.reconfigureVideo(video, encoding);
		} catch (error) {
			if (!(error instanceof FluxerVoiceMediaPumpUnavailableError)) {
				throw error;
			}
		}
	}

	private onRateLowered(pump: Pump, source: MediaEngineVideoSource, frameRate: number): void {
		const binding = this.bindingOfPump(pump);
		if (this.lifecycle !== 'joined' || binding == null) {
			return;
		}
		binding.published.get(source)?.publication.sender?.lowerRate(frameRate);
	}

	private onRateReset(pump: Pump, source: MediaEngineVideoSource): void {
		const binding = this.bindingOfPump(pump);
		if (this.lifecycle !== 'joined' || binding == null) {
			return;
		}
		binding.published.get(source)?.publication.sender?.resetRate();
	}

	private onLocalVideoPreview(pump: Pump, capture: MediaStreamTrack, preview: MediaStreamTrack | null): void {
		if (preview !== null && this.bindingOfPump(pump) == null) {
			return;
		}
		this.localPreviews.set(capture, preview);
	}

	private onPublicationEnded(pump: Pump, source: FluxerVoicePublishSource): void {
		const binding = this.bindingOfPump(pump);
		const ended = binding?.published.get(source);
		if (binding == null || binding !== this.bindingFor(source) || ended == null) {
			return;
		}
		this.endedTracks.add(ended.track);
		binding.published.delete(source);
		binding.publishing.delete(source);
		this.sessionFor(source)?.setLocalPublished(source, false);
		this.applyLocal(source);
		if (!this.session?.receiveOnly) {
			nativeScreenShareOf(ended.track)?.endedByHost();
			nativeScreenShareOfAudio(ended.track)?.audioEndedByHost();
		}
	}

	private onOwnStreamFailed(reason: FluxerVoiceOwnStreamEndReason | null): void {
		const participant = this.room?.localParticipant;
		for (const source of [FluxerVoicePublishSource.SCREEN, FluxerVoicePublishSource.SCREEN_AUDIO]) {
			const withdrawn = this.publications.filter((publication) => publication.source === source);
			for (const publication of withdrawn) {
				this.publications.splice(this.publications.indexOf(publication), 1);
			}
			this.applyLocal(source);
			for (const publication of withdrawn) {
				const track = publication.sid == null ? null : participant?.trackPublications.get(publication.sid)?.track;
				if (participant == null || track == null) {
					continue;
				}
				participant.unpublishTrack(track).catch((error: unknown) => {
					this.target.logger.warn('voice.fluxer_voice_share_withdraw.failed', {
						source,
						errorType: getErrorDiagnosticType(error),
					});
				});
			}
		}
		if (this.lifecycle === 'joined' && reason != null) {
			this.hooks.onOwnStreamEnded(reason);
		}
	}

	private withdrawLocal(source: FluxerVoicePublishSource): void {
		const binding = this.bindingFor(source);
		if (binding == null || !binding.published.delete(source)) {
			return;
		}
		binding.publishing.delete(source);
		this.sessionFor(source)?.setLocalPublished(source, false);
		if (source === FluxerVoicePublishSource.MICROPHONE) {
			this.syncMicrophoneSpeaking();
		}
		try {
			if (source === FluxerVoicePublishSource.MICROPHONE) {
				binding.pump.setMicGate(UNPUBLISHED_MIC_GATE);
			}
			binding.pump.unpublish(source);
		} catch (error) {
			if (!(error instanceof FluxerVoiceMediaPumpUnavailableError)) {
				throw error;
			}
		}
	}

	private watchPublish(source: FluxerVoicePublishSource, published: Promise<void>): void {
		const binding = this.bindingFor(source);
		binding?.publishing.set(source, published);
		const current = (): boolean =>
			binding != null && this.bindingFor(source) === binding && binding.publishing.get(source) === published;
		published.then(
			() => {
				if (current()) {
					this.sessionFor(source)?.setLocalPublished(source, true);
					if (localVideoSource(source) != null) {
						binding?.published.get(source)?.publication.sender?.resetRate();
					}
				}
			},
			(error: unknown) => {
				if (error instanceof FluxerVoicePublicationSupersededError) {
					return;
				}
				if (current()) {
					binding?.publishing.delete(source);
					this.withdrawLocal(source);
				}
				this.target.logger.warn('voice.fluxer_voice_publish.failed', {
					source,
					errorType: getErrorDiagnosticType(error),
				});
			},
		);
	}

	private onKeyed(pump: Pump | null): void {
		this.keyedPump = pump;
		this.syncMicrophoneSpeaking();
	}

	private onMedia(pump: Pump | null): void {
		if (this.lifecycle === 'closed') {
			return;
		}
		if (pump == null) {
			if (this.binding != null) {
				this.binding.live = false;
			}
			this.syncMicrophoneSpeaking();
			return;
		}
		if (this.binding?.pump !== pump) {
			this.releaseBinding();
			this.microphoneVadOpen = false;
			this.binding = this.createBinding(pump);
			pump.on('stats', (stats) => this.onPumpStats(pump, stats));
			pump.on('rateLowered', (source, frameRate) => this.onRateLowered(pump, source, frameRate));
			pump.on('rateReset', (source) => this.onRateReset(pump, source));
			pump.on('localVideoPreview', (capture, preview) => this.onLocalVideoPreview(pump, capture, preview));
			pump.on('publicationEnded', (source) => this.onPublicationEnded(pump, source));
			pump.on('micVadOpen', (open) => this.onMicrophoneVad(pump, open));
			pump.on('remoteSpeaking', (edges) => this.onPlayoutSpeaking(pump, edges));
			pump.on('microphoneError', (failing) => this.onMicrophoneError(pump, failing));
			pump.on('videoDecodeFailed', (failure) => this.onVideoDecodeFailed(pump, failure));
			pump.on('videoDecodeRecovered', (key, track) => this.onVideoDecodeRecovered(pump, key, track));
			pump.on('remoteVideoFrozen', (key, track, frozen) => this.onRemoteVideoFrozen(pump, key, track, frozen));
			pump.on('videoEncodeFailed', (source, detail, codecs) => this.onVideoEncodeFailed(pump, source, detail, codecs));
		}
		const binding = this.binding;
		binding.live = true;
		this.syncSelfDeaf();
		this.syncMembersExpected();
		if (this.outputDeviceLabel !== null) {
			pump.setAudioDevice(PumpAudioDeviceDirection.OUTPUT, this.outputDeviceLabel, null);
		}
		if (this.streamsOutput !== null) {
			pump.setStreamsOutput(this.streamsOutput.mode, this.streamsOutput.label);
		}
		for (const source of new Set([
			...this.publications.map((publication) => publication.source),
			...binding.published.keys(),
		])) {
			this.applyLocal(source);
		}
		this.syncAllRemote();
	}

	private onVideoDecodeFailed(pump: Pump, failure: FluxerVoiceVideoDecodeFailure): void {
		if (this.lifecycle !== 'joined' || this.binding?.pump !== pump) {
			return;
		}
		const withdrawn = this.session?.stopDecodingVideoCodec(failure.codec) ?? false;
		this.target.logger.warn('voice.fluxer_voice_video_decode.failed', {
			codec: failure.codec,
			track: failure.track,
			errorType: failure.errorType,
			withdrawn,
		});
		const sid = this.remoteVideoSid(failure.key, failure.track);
		if (sid !== null) {
			this.decodeFailedTrackSids.add(sid);
			this.syncStreamStates();
		}
	}

	private onVideoDecodeRecovered(pump: Pump, key: ParticipantKey, track: VideoTrack): void {
		if (this.binding?.pump !== pump) {
			return;
		}
		const sid = this.remoteVideoSid(key, track);
		if (sid !== null && this.decodeFailedTrackSids.delete(sid)) {
			this.syncStreamStates();
		}
	}

	private onRemoteVideoFrozen(pump: Pump, key: ParticipantKey, track: VideoTrack, frozen: boolean): void {
		if (this.binding?.pump !== pump) {
			return;
		}
		const sid = this.remoteVideoSid(key, track);
		if (sid !== null) {
			this.setFrozen(sid, frozen);
		}
	}

	private setFrozen(sid: string, frozen: boolean): void {
		if (frozen === this.frozenTrackSids.has(sid)) {
			return;
		}
		if (frozen) {
			this.frozenTrackSids.add(sid);
		} else {
			this.frozenTrackSids.delete(sid);
		}
		for (const listener of Array.from(this.frozenListeners)) {
			listener(sid);
		}
	}

	remoteVideoFrozen(sid: string): boolean {
		return this.frozenTrackSids.has(sid);
	}

	onRemoteVideoFrozenChanged(listener: (sid: string) => void): () => void {
		this.frozenListeners.add(listener);
		return () => {
			this.frozenListeners.delete(listener);
		};
	}

	private onVideoEncodeFailed(
		pump: Pump,
		source: FluxerVoicePublishSource,
		detail: string,
		codecs: ReadonlyArray<VoiceVideoCodecInternalName>,
	): void {
		if (this.binding?.pump !== pump) {
			return;
		}
		const withdrawn = codecs.filter((codec) => this.session?.stopEncodingVideoCodec(codec) ?? false);
		this.target.logger.warn('voice.fluxer_voice_video_encode.failed', {source, detail, codecs, withdrawn});
		if (source === FluxerVoicePublishSource.CAMERA) {
			this.hooks.onLocalVideoEncodeFailed(MediaEngineVideoSource.CAMERA);
		} else if (source === FluxerVoicePublishSource.SCREEN) {
			this.hooks.onLocalVideoEncodeFailed(MediaEngineVideoSource.SCREEN);
		}
	}

	private remoteVideoSid(key: ParticipantKey, track: VideoTrack): string | null {
		const id = participantKeyId(key);
		for (const [sid, attachment] of this.remote) {
			if (participantKeyId(attachment.participant.key) === id && remoteVideoTrack(attachment.source) === track) {
				return sid;
			}
		}
		return null;
	}

	remoteVideoDecodeFailed(sid: string): boolean {
		return this.decodeFailedTrackSids.has(sid);
	}

	private onMicrophoneVad(pump: Pump, open: boolean): void {
		if (this.lifecycle !== 'joined' || this.binding?.pump !== pump || this.microphoneVadOpen === open) {
			return;
		}
		this.microphoneVadOpen = open;
		this.syncMicrophoneSpeaking();
	}

	private onMicrophoneError(pump: Pump, failing: boolean): void {
		if (this.lifecycle === 'closed' || this.binding?.pump !== pump) {
			return;
		}
		this.setMicrophoneFailing(failing);
	}

	private setMicrophoneFailing(failing: boolean): void {
		if (this.microphoneFailing === failing) {
			return;
		}
		this.microphoneFailing = failing;
		this.target.onMicrophoneError(failing);
	}

	private onPumpStats(pump: Pump, stats: PumpEngineStats): void {
		if (this.lifecycle !== 'joined' || this.binding?.pump !== pump) {
			return;
		}
		const sample: FluxerVoiceStatsSample = {
			atMs: performance.now(),
			engine: stats,
			rttMs: this.signal.rtt > 0 ? this.signal.rtt : null,
			videoCodec: this.session?.videoCodec ?? null,
			output: stats.output == null ? playoutContextOutput(this.playoutContext) : null,
		};
		this.statsBlock = formatFluxerVoiceStats(sample, this.statsSample);
		this.noteCaptureProcessing(this.statsBlock.captureProcessing);
		this.recordCallQoe(fluxerVoiceQoeWindow(sample, this.statsSample));
		this.statsSample = sample;
		this.reportScreenEncoder(stats);
		const qualities = this.connectionQuality.observe(
			{atMs: sample.atMs, engine: stats, signallingRttMs: sample.rttMs},
			(this.session?.participants ?? []).map((participant) => participantKeyId(participant.key)),
		);
		if (qualities !== null) {
			this.emitConnectionQuality(qualities);
		}
	}

	private noteCaptureProcessing(processing: FluxerVoiceCapturePath | null): void {
		if (sameFluxerVoiceCaptureProcessing(this.captureProcessing, processing)) {
			return;
		}
		this.captureProcessing = processing;
		this.hooks.onCaptureProcessing(processing);
	}

	private reportScreenEncoder(stats: PumpEngineStats): void {
		const screen = stats.screen;
		const reported = screen == null ? null : `${screen.encoder}:${screen.codec}:${screen.hardware}`;
		if (reported === this.screenEncoderReported) {
			return;
		}
		this.screenEncoderReported = reported;
		if (screen != null) {
			this.hooks.onScreenEncoder({encoder: screen.encoder, codec: screen.codec, hardware: screen.hardware});
		}
	}

	private recordCallQoe(window: FluxerVoiceQoeWindow): void {
		this.callQoe.addAudio(window.audio);
		this.callQoe.addVideo(window.video);
		for (const mouthToEarMicros of window.mouthToEarMicrosBySender) {
			this.callQoe.sample({mouthToEarMicros, avOffsetMs: null});
		}
		for (const avOffsetMs of window.avOffsets) {
			this.callQoe.sample({mouthToEarMicros: null, avOffsetMs});
		}
	}

	private emitConnectionQuality(qualities: ReadonlyArray<ParticipantConnectionQuality>): void {
		if (qualities.length === 0) {
			return;
		}
		const keys = new Map<string, ParticipantKey>([[participantKeyId(this.localKey), this.localKey]]);
		for (const participant of this.session?.participants ?? []) {
			keys.set(participantKeyId(participant.key), participant.key);
		}
		const updates: Array<ConnectionQualityInfo> = [];
		for (const {id, quality, mos} of qualities) {
			const key = keys.get(id);
			if (key !== undefined) {
				updates.push(
					new ConnectionQualityInfo({
						participantSid: participantSid(key),
						quality: PROTO_CONNECTION_QUALITY[quality],
						score: mos,
					}),
				);
			}
		}
		if (updates.length > 0) {
			this.emit(EngineEvent.ConnectionQualityUpdate, new ConnectionQualityUpdate({updates}));
		}
	}

	private onSessionState(state: FluxerVoiceSessionState): void {
		if (this.lifecycle !== 'joined') {
			return;
		}
		if (state === FluxerVoiceSessionState.RESUMING && !this.reconnecting) {
			this.reconnecting = true;
			this.emit(EngineEvent.Offline);
			this.emitConnectionQuality(this.connectionQuality.markOffline());
			return;
		}
		if (state === FluxerVoiceSessionState.CONNECTED && this.reconnecting) {
			this.reconnecting = false;
			this.connectionQuality.markOnline();
			this.emit(EngineEvent.Resumed);
		}
	}

	private onSessionClosed(outcome: FluxerVoiceOutcome | null): void {
		this.outcomeValue = outcome;
		if (this.lifecycle !== 'joined') {
			return;
		}
		this.emit(EngineEvent.Disconnected, fluxerVoiceDisconnectReason(outcome));
		void this.close();
	}

	private onParticipantUpdated(participant: FluxerVoiceParticipant): void {
		if (this.lifecycle === 'joining') {
			this.syncSinkWants();
		}
		if (this.lifecycle !== 'joined') {
			return;
		}
		this.emit(EngineEvent.ParticipantUpdate, [this.participantInfo(participant, ParticipantInfo_State.ACTIVE)]);
		this.syncRoomInfo();
		this.syncRemote(participant);
		this.syncSinkWants();
	}

	private participantCount(): number {
		return 1 + (this.session?.participants.length ?? 0);
	}

	private syncRoomInfo(): void {
		const count = this.participantCount();
		if (count === this.roomParticipantCount) {
			return;
		}
		this.roomParticipantCount = count;
		this.emit(EngineEvent.RoomUpdate, fluxerVoiceRoomInfo(count));
	}

	private onParticipantLeft(participant: FluxerVoiceParticipant): void {
		const id = participantKeyId(participant.key);
		for (const source of Object.values(RemoteSource)) {
			this.detachRemote(trackSid(participant.key, source));
			this.subscriptionDecided.delete(trackSid(participant.key, source));
		}
		this.signalledSpeaking.delete(id);
		this.playoutSpeaking.delete(id);
		this.playedBack.delete(id);
		if (this.speaking.delete(id)) {
			this.emitSpeakers();
		}
		this.spokeAt.delete(id);
		if (this.lifecycle === 'joined') {
			this.emit(EngineEvent.ParticipantUpdate, [
				this.participantInfo(
					{...participant, microphoneSsrc: 0, video: null, screenAudioSsrc: 0, screen: null},
					ParticipantInfo_State.DISCONNECTED,
				),
			]);
			this.syncRoomInfo();
		}
		this.infoVersions.delete(id);
		this.connectionQuality.forget(id);
		if (this.prioritySpeakers.delete(id)) {
			this.applyPrioritySpeakerAttenuation();
		}
		this.syncSinkWants();
	}

	private onSpeaking(key: ParticipantKey, active: boolean, priority: boolean): void {
		if (this.lifecycle !== 'joined' || participantKeyId(key) === participantKeyId(this.localKey)) {
			return;
		}
		const id = participantKeyId(key);
		if (!this.session?.participants.some((participant) => participantKeyId(participant.key) === id)) {
			return;
		}
		const prioritized = active && priority;
		if (prioritized !== this.prioritySpeakers.has(id)) {
			if (prioritized) {
				this.prioritySpeakers.add(id);
			} else {
				this.prioritySpeakers.delete(id);
			}
			this.applyPrioritySpeakerAttenuation();
		}
		if (active) {
			this.signalledSpeaking.add(id);
		} else {
			this.signalledSpeaking.delete(id);
		}
		this.syncSpeaking(id, key);
	}

	private onPlayoutSpeaking(pump: Pump, edges: ReadonlyArray<RemoteSpeakingEdge>): void {
		if (this.binding?.pump !== pump) {
			return;
		}
		this.onRemoteSpeaking(edges);
	}

	private onRemoteSpeaking(edges: ReadonlyArray<RemoteSpeakingEdge>): void {
		if (this.lifecycle !== 'joined') {
			return;
		}
		let changed = false;
		let started = false;
		for (const edge of edges) {
			if (edge.source !== AudioSource.MICROPHONE) {
				continue;
			}
			const id = participantKeyId(edge.key);
			if (edge.speaking) {
				this.playoutSpeaking.add(id);
			} else {
				this.playoutSpeaking.delete(id);
			}
			const change = this.updateSpeaking(id, edge.key);
			changed ||= change !== null;
			started ||= change === true;
		}
		this.publishSpeaking(changed, started);
	}

	private setPlayedBack(key: ParticipantKey, played: boolean): void {
		const id = participantKeyId(key);
		if (played) {
			this.playedBack.add(id);
		} else {
			this.playedBack.delete(id);
			this.playoutSpeaking.delete(id);
		}
		this.syncSpeaking(id, key);
	}

	private syncSpeaking(id: string, key: ParticipantKey): void {
		const change = this.updateSpeaking(id, key);
		this.publishSpeaking(change !== null, change === true);
	}

	private updateSpeaking(id: string, key: ParticipantKey): boolean | null {
		const active = this.playedBack.has(id) ? this.playoutSpeaking.has(id) : this.signalledSpeaking.has(id);
		if (active === this.speaking.has(id)) {
			return null;
		}
		if (active) {
			this.speaking.set(id, key);
			this.speakingSequence += 1;
			this.spokeAt.set(id, this.speakingSequence);
		} else {
			this.speaking.delete(id);
		}
		return active;
	}

	private publishSpeaking(changed: boolean, started: boolean): void {
		if (!changed) {
			return;
		}
		this.emitSpeakers();
		if (started && !this.earlySinkWantsSettled) {
			this.syncSinkWants();
		}
	}

	private remoteMicrophoneGain(key: ParticipantKey): number {
		return this.prioritySpeakers.size > 0 && !this.prioritySpeakers.has(participantKeyId(key))
			? PRIORITY_SPEAKER_ATTENUATION_GAIN
			: 1;
	}

	private applyPrioritySpeakerAttenuation(): void {
		for (const attachment of this.remote.values()) {
			const media = attachment.media;
			if (attachment.source === RemoteSource.MICROPHONE && media != null && 'setGain' in media) {
				media.setGain(this.remoteMicrophoneGain(attachment.participant.key));
			}
		}
	}

	private emitSpeakers(): void {
		const speakers = [...this.speaking.values()].map(
			(key) => new SpeakerInfo({sid: participantSid(key), level: 1, active: true}),
		);
		this.emit(EngineEvent.ActiveSpeakersUpdate, speakers);
	}

	private participantInfo(participant: FluxerVoiceParticipant, state: ParticipantInfo_State): ParticipantInfo {
		const id = participantKeyId(participant.key);
		const version = (this.infoVersions.get(id) ?? 0) + 1;
		this.infoVersions.set(id, version);
		const tracks: Array<TrackInfo> = [];
		if (participant.microphoneSsrc !== 0) {
			tracks.push(
				new TrackInfo({
					sid: trackSid(participant.key, RemoteSource.MICROPHONE),
					type: Track.kindToProto(Track.Kind.Audio),
					source: Track.sourceToProto(Track.Source.Microphone),
					muted: false,
				}),
			);
		}
		if (participant.video != null) {
			tracks.push(
				new TrackInfo({
					sid: trackSid(participant.key, RemoteSource.CAMERA),
					type: Track.kindToProto(Track.Kind.Video),
					source: Track.sourceToProto(Track.Source.Camera),
					muted: videoMuted(participant.video),
				}),
			);
		}
		if (participant.screen != null) {
			tracks.push(
				new TrackInfo({
					sid: trackSid(participant.key, RemoteSource.SCREEN),
					type: Track.kindToProto(Track.Kind.Video),
					source: Track.sourceToProto(Track.Source.ScreenShare),
					muted: videoMuted(participant.screen),
				}),
			);
		}
		if (participant.screenAudioSsrc !== 0) {
			tracks.push(
				new TrackInfo({
					sid: trackSid(participant.key, RemoteSource.SCREEN_AUDIO),
					type: Track.kindToProto(Track.Kind.Audio),
					source: Track.sourceToProto(Track.Source.ScreenShareAudio),
					muted: false,
				}),
			);
		}
		return new ParticipantInfo({
			sid: participantSid(participant.key),
			identity: this.identityOf(participant.key),
			state,
			version,
			permission: new ParticipantPermission({canPublish: true, canSubscribe: true}),
			tracks,
		});
	}

	private identityOf(key: ParticipantKey): string {
		return this.target.buildIdentity(key.userId, key.sessionId);
	}

	private syncAllRemote(): void {
		for (const participant of this.remoteParticipants()) {
			this.syncRemote(participant);
		}
		this.syncSinkWants();
	}

	private syncRemote(participant: FluxerVoiceParticipant): void {
		const remoteParticipant = this.room?.remoteParticipants.get(this.identityOf(participant.key));
		this.syncRemoteSource(participant, RemoteSource.MICROPHONE, participant.microphoneSsrc !== 0, remoteParticipant);
		this.syncRemoteSource(participant, RemoteSource.CAMERA, participant.video != null, remoteParticipant);
		this.syncRemoteSource(participant, RemoteSource.SCREEN, participant.screen != null, remoteParticipant);
		this.syncRemoteSource(participant, RemoteSource.SCREEN_AUDIO, participant.screenAudioSsrc !== 0, remoteParticipant);
	}

	private syncRemoteSource(
		participant: FluxerVoiceParticipant,
		source: RemoteSource,
		published: boolean,
		remoteParticipant: RemoteParticipant | undefined,
	): void {
		const sid = trackSid(participant.key, source);
		const publication = remoteParticipant?.getTrackPublicationBySid(sid);
		const binding = isStreamRemote(source) ? (this.viewerLink(participant.key)?.binding ?? null) : this.binding;
		const wanted =
			this.lifecycle === 'joined' &&
			binding != null &&
			binding.live &&
			published &&
			publication?.isDesired === true &&
			this.trackSettings.get(sid)?.disabled !== true;
		const attached = this.remote.get(sid);
		if (attached != null && (!wanted || attached.pump !== binding?.pump)) {
			this.detachRemote(sid);
		}
		if (!wanted || this.remote.has(sid) || remoteParticipant == null || binding == null) {
			return;
		}
		const attachment: RemoteAttachment = {participant, source, pump: binding.pump, media: null};
		this.remote.set(sid, attachment);
		const video = remoteVideoSource(source);
		if (video != null) {
			this.attachRemoteVideo(attachment, sid, binding, remoteParticipant, video);
			return;
		}
		this.attachRemoteAudio(attachment, sid, binding, remoteParticipant, remoteAudioSource(source));
	}

	private attachRemoteVideo(
		attachment: RemoteAttachment,
		sid: string,
		binding: MediaBinding<Pump>,
		remoteParticipant: RemoteParticipant,
		source: MediaEngineVideoSource,
	): void {
		try {
			const video = binding.remoteMedia.attachRemoteVideoCanvas(attachment.participant.key, source);
			attachment.media = video;
			remoteParticipant.addSubscribedMediaTrack(video.track, sid, new MediaStream([video.track]), FAKE_RECEIVER);
		} catch (error) {
			this.remote.delete(sid);
			attachment.media?.dispose();
			this.target.logger.warn('voice.fluxer_voice_remote_video.failed', {errorType: getErrorDiagnosticType(error)});
			return;
		}
		for (const presentation of this.presentations) {
			this.showPresentation(presentation, sid, attachment);
		}
		this.syncStreamStates();
	}

	private syncStreamStates(): void {
		const session = this.session;
		if (session == null || this.lifecycle !== 'joined') {
			return;
		}
		const streamStates: Array<StreamStateInfo> = [];
		for (const [sid, attachment] of this.remote) {
			const track = remoteVideoTrack(attachment.source);
			if (track == null || attachment.media == null) {
				continue;
			}
			const owner = track === VideoTrack.SCREEN ? this.viewerLink(attachment.participant.key)?.session : session;
			const paused =
				owner?.remoteVideoPaused(attachment.participant.key, track) === true || this.decodeFailedTrackSids.has(sid);
			if (paused === this.pausedTrackSids.has(sid)) {
				continue;
			}
			if (paused) {
				this.pausedTrackSids.add(sid);
			} else {
				this.pausedTrackSids.delete(sid);
			}
			streamStates.push(
				new StreamStateInfo({
					participantSid: participantSid(attachment.participant.key),
					trackSid: sid,
					state: paused ? ProtoStreamState.PAUSED : ProtoStreamState.ACTIVE,
				}),
			);
		}
		if (streamStates.length > 0) {
			this.emit(EngineEvent.StreamStateChanged, new StreamStateUpdate({streamStates}));
		}
	}

	private onLiveVideoCap(): void {
		this.session?.setLiveVideoCap(this.hooks.liveVideoCap.current());
		this.syncSinkWants();
	}

	private showPresentation(presentation: RemoteVideoPresentation, sid: string, attachment: RemoteAttachment): void {
		const binding = this.binding;
		const source = remoteVideoSource(attachment.source);
		if (
			presentation.shown != null ||
			attachment.media == null ||
			source !== presentation.source ||
			binding == null ||
			binding.pump !== attachment.pump ||
			this.identityOf(attachment.participant.key) !== presentation.identity
		) {
			return;
		}
		let video: FluxerVoiceRemoteVideo;
		try {
			video = binding.remoteMedia.attachRemoteVideoCanvas(
				attachment.participant.key,
				source,
				presentation.ownerDocument,
			);
		} catch (error) {
			this.target.logger.warn('voice.fluxer_voice_remote_video_presentation.failed', {
				errorType: getErrorDiagnosticType(error),
			});
			return;
		}
		presentation.shown = {sid, video};
		presentation.listener(video.track);
	}

	private hidePresentation(presentation: RemoteVideoPresentation, notify: boolean): void {
		const shown = presentation.shown;
		if (shown == null) {
			return;
		}
		presentation.shown = null;
		try {
			shown.video.dispose();
		} catch (error) {
			this.target.logger.warn('voice.fluxer_voice_remote_media_dispose.failed', {
				errorType: getErrorDiagnosticType(error),
			});
		}
		if (notify) {
			presentation.listener(null);
		}
	}

	private attachRemoteAudio(
		attachment: RemoteAttachment,
		sid: string,
		binding: MediaBinding<Pump>,
		remoteParticipant: RemoteParticipant,
		source: AudioSource,
	): void {
		const context = this.target.audioContext();
		this.playoutContext = context;
		binding.remoteMedia.createRemoteAudioNode(attachment.participant.key, source, context).then(
			(audio) => {
				if (this.remote.get(sid) !== attachment) {
					audio.dispose();
					return;
				}
				attachment.media = audio;
				const identity = this.identityOf(attachment.participant.key);
				audio.setPan(this.remotePans.get(identity) ?? 0);
				if (attachment.source === RemoteSource.MICROPHONE) {
					audio.setGain(this.remoteMicrophoneGain(attachment.participant.key));
				}
				const volume = this.remoteVolumes.get(remoteVolumeId(identity, source));
				if (volume != null) {
					audio.setVolume(volume.volume, volume.muted);
				}
				if (source === AudioSource.MICROPHONE) {
					this.setPlayedBack(attachment.participant.key, true);
				}
				remoteParticipant.addSubscribedMediaTrack(audio.track, sid, new MediaStream([audio.track]), FAKE_RECEIVER);
			},
			(error: unknown) => {
				if (this.remote.get(sid) === attachment) {
					this.remote.delete(sid);
				}
				this.target.logger.warn('voice.fluxer_voice_remote_audio.failed', {
					errorType: getErrorDiagnosticType(error),
				});
			},
		);
	}

	private detachRemote(sid: string): void {
		const attachment = this.remote.get(sid);
		if (attachment == null) {
			return;
		}
		this.remote.delete(sid);
		this.pausedTrackSids.delete(sid);
		this.decodeFailedTrackSids.delete(sid);
		this.setFrozen(sid, false);
		for (const presentation of this.presentations) {
			if (presentation.shown?.sid === sid) {
				this.hidePresentation(presentation, true);
			}
		}
		const publication = this.room?.remoteParticipants
			.get(this.identityOf(attachment.participant.key))
			?.getTrackPublicationBySid(sid);
		if (publication?.track != null && publication.track.mediaStreamTrack === attachment.media?.track) {
			publication.track.stop();
			publication.setTrack(undefined);
		}
		if (attachment.source === RemoteSource.MICROPHONE && attachment.media != null) {
			this.setPlayedBack(attachment.participant.key, false);
		}
		try {
			attachment.media?.dispose();
		} catch (error) {
			this.target.logger.warn('voice.fluxer_voice_remote_media_dispose.failed', {
				errorType: getErrorDiagnosticType(error),
			});
		}
	}

	private syncSinkWants(): void {
		const session = this.session;
		if (session == null || (this.lifecycle !== 'joining' && this.lifecycle !== 'joined')) {
			return;
		}
		const view = this.hooks.callView.current();
		const early = this.earlyCameraWants(session, view);
		const displayFps = 1_000_000 / this.displayInterval.current();
		const candidates: Array<SinkWantCandidate> = [];
		const streamCandidates = new Map<StreamLink<Pump>, Array<SinkWantCandidate>>();
		for (const [order, participant] of this.remoteParticipants().entries()) {
			const identity = this.identityOf(participant.key);
			const focused = view?.focusedVideo.has(identity) === true;
			for (const [video, source] of [
				[participant.video, RemoteSource.CAMERA],
				[participant.screen, RemoteSource.SCREEN],
			] as const) {
				const sid = trackSid(participant.key, source);
				const link = source === RemoteSource.SCREEN ? this.viewerLink(participant.key) : null;
				if (
					video == null ||
					(source === RemoteSource.SCREEN && link?.binding?.live !== true) ||
					!this.sinkWanted(identity, sid, source, early)
				) {
					continue;
				}
				const settings = this.trackSettings.get(sid);
				const pixelCount =
					settings != null && settings.width > 0 && settings.height > 0 ? settings.width * settings.height : null;
				const maxFps = sinkWantMaxFps(focused, displayFps);
				if (link != null) {
					const layers: Array<VoiceMediaSinkWantLayer> = [
						{ssrc: video.videoSsrc, quality: SINK_WANT_QUALITY_FULL, pixelCount, maxFps},
					];
					if (participant.screenAudioSsrc !== 0) {
						layers.push({ssrc: participant.screenAudioSsrc, quality: SINK_WANT_QUALITY_FULL, pixelCount: null});
					}
					const linkCandidates = streamCandidates.get(link) ?? [];
					streamCandidates.set(link, linkCandidates);
					linkCandidates.push({
						tier: focused ? SinkWantTier.FOCUSED : SinkWantTier.WATCHED,
						pixelCount,
						order,
						layers,
					});
					continue;
				}
				candidates.push({
					tier: focused ? SinkWantTier.FOCUSED : SinkWantTier.CAMERA,
					pixelCount,
					order,
					layers: [
						{ssrc: video.videoSsrc, quality: cameraSinkWantQuality(video, settings, focused), pixelCount, maxFps},
					],
				});
			}
		}
		session.setMediaSinkWants(orderSinkWants(candidates));
		for (const link of this.links.values()) {
			if (!link.target.own) {
				link.session.setMediaSinkWants(orderSinkWants(streamCandidates.get(link) ?? []));
			}
		}
	}

	private earlyCameraWants(
		session: FluxerVoiceEngineSession<Pump>,
		view: FluxerVoiceCallView | null,
	): ReadonlySet<string> {
		if (this.earlySinkWantsSettled || view == null) {
			return EMPTY_SIDS;
		}
		const predictFirstPage = view.onScreenVideo.size === 0;
		const candidates: Array<EarlyCameraCandidate> = [];
		for (const [order, participant] of session.participants.entries()) {
			const video = participant.video;
			const identity = this.identityOf(participant.key);
			const sid = trackSid(participant.key, RemoteSource.CAMERA);
			if (
				video == null ||
				videoMuted(video) ||
				view.hiddenVideoUserIds.has(participant.key.userId) ||
				this.subscriptionDecided.has(sid)
			) {
				continue;
			}
			const onScreen = view.onScreenVideo.has(identity);
			const spokeAt = this.spokeAt.get(participantKeyId(participant.key)) ?? null;
			const focused = view.focusedVideo.has(identity);
			if (!focused && spokeAt == null && !onScreen && !predictFirstPage) {
				continue;
			}
			candidates.push({id: sid, focused, spokeAt, onScreen, order});
		}
		return selectEarlyCameras(candidates, this.liveVideoBudget(session, view));
	}

	private liveVideoBudget(session: FluxerVoiceEngineSession<Pump>, view: FluxerVoiceCallView): number {
		return Math.min(session.receiveLiveVideos ?? Number.POSITIVE_INFINITY, view.pageSize ?? Number.POSITIVE_INFINITY);
	}

	private sinkWanted(identity: string, sid: string, source: RemoteSource, early: ReadonlySet<string>): boolean {
		if (this.remote.has(sid)) {
			return true;
		}
		if (this.trackSettings.get(sid)?.disabled === true) {
			return false;
		}
		const publication = this.room?.remoteParticipants.get(identity)?.getTrackPublicationBySid(sid);
		if (publication?.isDesired === true) {
			return true;
		}
		if (this.earlySinkWantsSettled || this.subscriptionDecided.has(sid)) {
			return false;
		}
		return source === RemoteSource.SCREEN || early.has(sid);
	}

	private createBinding(pump: Pump): PumpBinding<Pump> {
		const {target} = this;
		const remoteMedia = target.createRemoteMedia(pump);
		const processing = new FluxerVoiceCaptureProcessing(pump, {
			onEnhancedNoiseFailed: target.onEnhancedNoiseFailed,
			onEnhancedNoiseAvailability: target.onEnhancedNoiseAvailability,
			onNoiseSuppressionFallback: target.onNoiseSuppressionFallback,
			onDeepFilterPending: target.onDeepFilterPending,
			logger: target.logger,
		});
		const unsubscribeCapture = target.capture.subscribe(() => {
			processing.apply(target.capture.current());
			this.syncMicrophoneChannels();
		});
		const unsubscribePrioritySpeaker = this.hooks.prioritySpeaker.subscribe(() => this.syncMicrophoneSpeaking());
		const unsubscribePushToTalk = this.hooks.pushToTalk.subscribe(() =>
			this.applyLocal(FluxerVoicePublishSource.MICROPHONE),
		);
		const unsubscribeSelfDeaf = this.hooks.selfDeaf.subscribe(() => this.syncSelfDeaf());
		const unsubscribeMembersExpected = this.hooks.membersExpected.subscribe(() => this.syncMembersExpected());
		const unsubscribeRemoteSpeaking = remoteMedia.onRemoteSpeaking((edges) => {
			if (this.binding?.remoteMedia === remoteMedia) {
				this.onRemoteSpeaking(edges);
			}
		});
		const {playoutHeld} = this.hooks;
		remoteMedia.setPlayoutHeld(playoutHeld.current());
		const unsubscribePlayoutHeld = playoutHeld.subscribe(() => remoteMedia.setPlayoutHeld(playoutHeld.current()));
		if (!pump.native) {
			this.attachReferenceTap(remoteMedia);
		}
		return {
			pump,
			remoteMedia,
			processing,
			unsubscribeCapture,
			unsubscribePrioritySpeaker,
			unsubscribePushToTalk,
			unsubscribeSelfDeaf,
			unsubscribeMembersExpected,
			unsubscribePlayoutHeld,
			unsubscribeRemoteSpeaking,
			published: new Map(),
			publishing: new Map(),
			inputDevice: null,
			live: true,
		};
	}

	private attachReferenceTap(remoteMedia: FluxerVoiceEngineRemoteMedia): void {
		const {target} = this;
		const tapFailed = (error: unknown): void => {
			target.logger.warn('voice.fluxer_voice_reference_tap.failed', {errorType: getErrorDiagnosticType(error)});
		};
		try {
			const context = target.audioContext();
			const tapNode = target.referenceTapNode(context);
			if (tapNode != null) {
				remoteMedia.attachReferenceTap(context, tapNode).catch(tapFailed);
			}
		} catch (error) {
			tapFailed(error);
		}
	}

	private releaseBinding(): void {
		const binding = this.binding;
		for (const [sid, attachment] of [...this.remote]) {
			if (binding == null || attachment.pump === binding.pump) {
				this.detachRemote(sid);
			}
		}
		this.binding = null;
		this.setMicrophoneFailing(false);
		this.statsSample = null;
		this.statsBlock = null;
		this.noteCaptureProcessing(null);
		this.connectionQuality.reset();
		if (binding == null) {
			return;
		}
		for (const release of [
			() => binding.unsubscribeCapture(),
			() => binding.unsubscribePrioritySpeaker(),
			() => binding.unsubscribePushToTalk(),
			() => binding.unsubscribeSelfDeaf(),
			() => binding.unsubscribeMembersExpected(),
			() => binding.unsubscribePlayoutHeld(),
			() => binding.unsubscribeRemoteSpeaking(),
			() => binding.processing.dispose(),
			() => binding.remoteMedia.dispose(),
		]) {
			try {
				release();
			} catch (error) {
				this.target.logger.warn('voice.fluxer_voice_capture_release.failed', {
					errorType: getErrorDiagnosticType(error),
				});
			}
		}
	}

	private teardown(): void {
		this.displayInterval.dispose();
		if (this.earlySinkWantsGrace != null) {
			clearTimeout(this.earlySinkWantsGrace);
			this.earlySinkWantsGrace = null;
		}
		this.unsubscribeCallView?.();
		this.unsubscribeCallView = null;
		this.unsubscribeLiveVideoCap?.();
		this.unsubscribeLiveVideoCap = null;
		this.subscriptionDecided.clear();
		this.unsubscribeStreams?.();
		this.unsubscribeStreams = null;
		for (const link of [...this.links.values()]) {
			this.closeLink(link);
		}
		for (const streamKey of [...this.relocations.keys()]) {
			this.settleRelocation(streamKey);
		}
		this.failedLinks.clear();
		this.releaseBinding();
		this.keyedPump = null;
		this.localPreviews.clear();
		this.publications.length = 0;
		this.speaking.clear();
		this.signalledSpeaking.clear();
		this.playoutSpeaking.clear();
		this.playedBack.clear();
		this.spokeAt.clear();
		this.pausedTrackSids.clear();
		this.decodeFailedTrackSids.clear();
		for (const sid of Array.from(this.frozenTrackSids)) {
			this.setFrozen(sid, false);
		}
		this.screenEncoderReported = null;
		this.prioritySpeakers.clear();
		this.microphoneVadOpen = false;
		this.infoVersions.clear();
		this.trackSettings.clear();
		this.remotePans.clear();
		this.remoteVolumes.clear();
		this.outputDeviceRequest += 1;
		this.outputDeviceLabel = null;
		this.streamsOutputRequest += 1;
		this.streamsOutput = null;
		this.room = null;
	}

	private createTransportManager(): PCTransportManager {
		const isClosed = (): boolean => this.isClosed;
		return {
			publisher: {
				getStats: () => Promise.resolve(new Map() as RTCStatsReport),
				getTransceivers: () => [],
				setTrackCodecBitrate: () => undefined,
				removeTrack: () => undefined,
			},
			mode: 'publisher-only',
			get currentState() {
				return isClosed() ? PCTransportState.CLOSED : PCTransportState.CONNECTED;
			},
		} as unknown as PCTransportManager;
	}
}

export interface FluxerVoiceEngineFactory {
	readonly createEngine: (options: InternalRoomOptions) => RTCEngine;
	readonly outcome: () => FluxerVoiceOutcome | null;
}

export function fluxerVoiceEngineFactory<Pump extends FluxerVoiceEnginePump>(
	target: FluxerVoiceEngineTarget<Pump>,
	hooks: FluxerVoiceEngineHooks,
): FluxerVoiceEngineFactory {
	let current: FluxerVoiceEngine<Pump> | null = null;
	let ended: FluxerVoiceOutcome | null = null;
	return {
		createEngine: (options) => {
			ended ??= current?.fluxerVoiceOutcome ?? null;
			current = new FluxerVoiceEngine(options, target, hooks);
			return current;
		},
		outcome: () => ended ?? current?.fluxerVoiceOutcome ?? null,
	};
}

export function attachFluxerVoiceRoom(room: Room): void {
	room.on(RoomEvent.Connected, () => {
		if (room.engine instanceof FluxerVoiceEngine) {
			room.engine.start(room);
		}
	});
}

export function fluxerVoiceRoomVideoPaused(room: Room, track: Track | undefined): boolean {
	return (
		room.engine instanceof FluxerVoiceEngine &&
		track?.streamState === Track.StreamState.Paused &&
		!fluxerVoiceRoomVideoDecodeFailed(room, track)
	);
}

export function fluxerVoiceRoomVideoDecodeFailed(room: Room, track: Track | undefined): boolean {
	const sid = track?.sid;
	return room.engine instanceof FluxerVoiceEngine && sid !== undefined && room.engine.remoteVideoDecodeFailed(sid);
}

export function fluxerVoiceRoomVideoFrozen(room: Room, track: Track | undefined): boolean {
	const sid = track?.sid;
	return room.engine instanceof FluxerVoiceEngine && sid !== undefined && room.engine.remoteVideoFrozen(sid);
}

export function watchFluxerVoiceRoomVideoFrozen(
	room: Room,
	track: Track | undefined,
	listener: () => void,
): () => void {
	const sid = track?.sid;
	if (!(room.engine instanceof FluxerVoiceEngine) || sid === undefined) {
		return () => {};
	}
	return room.engine.onRemoteVideoFrozenChanged((changed) => {
		if (changed === sid) {
			listener();
		}
	});
}

export function fluxerVoiceRoomStats(room: Room): FluxerVoiceStatsBlock | null {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.fluxerVoiceStats : null;
}

export function fluxerVoiceRoomCallQoe(room: Room): CallQoeSummary | null {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.fluxerVoiceCallQoe : null;
}

interface PlaybackStatsSource {
	readonly underrunDuration?: unknown;
	readonly underrunEvents?: unknown;
}

function playoutContextOutput(context: AudioContext | null): FluxerVoiceOutputSample | null {
	if (context === null) {
		return null;
	}
	const seconds = (value: unknown) =>
		typeof value === 'number' && Number.isFinite(value) && value >= 0 ? value : null;
	const output = seconds(context.outputLatency);
	const base = seconds(context.baseLatency);
	const playback = (context as AudioContext & {readonly playbackStats?: PlaybackStatsSource}).playbackStats;
	const underrun = seconds(playback?.underrunDuration);
	const events = seconds(playback?.underrunEvents);
	return {
		latencyMs: output === null && base === null ? null : ((output ?? 0) + (base ?? 0)) * 1000,
		underrunMs: underrun === null ? null : underrun * 1000,
		underrunEvents: events,
	};
}

export function fluxerVoiceRoomSessionDiagnostics(room: Room): FluxerVoiceSessionDiagnostics | null {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.fluxerVoiceSessionDiagnostics : null;
}

export function setFluxerVoiceRoomReceiveOnly(room: Room, receiveOnly: boolean): void {
	if (room.engine instanceof FluxerVoiceEngine) {
		room.engine.setReceiveOnly(receiveOnly);
	}
}

export function fluxerVoiceRoomLocalSpeaking(room: Room): boolean {
	return room.engine instanceof FluxerVoiceEngine && room.engine.localMicrophoneSpeaking;
}

export function showFluxerVoiceRoomLocalPreviews(room: Room, video: HTMLMediaElement): () => void {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.showLocalPreviews(video) : () => {};
}

export function presentFluxerVoiceRoomRemoteVideo(
	room: Room,
	identity: string,
	source: MediaEngineVideoSource,
	ownerDocument: Document,
	listener: FluxerVoiceRemoteVideoPresentationListener,
): () => void {
	return room.engine instanceof FluxerVoiceEngine
		? room.engine.presentRemoteVideo(identity, source, ownerDocument, listener)
		: () => {};
}

export function fluxerVoiceRoomScreenCodec(room: Room): VoiceVideoCodecInternalName | null {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.fluxerVoiceScreenCodec : null;
}

export function setFluxerVoiceRoomPan(room: Room, identity: string, pan: number): void {
	if (room.engine instanceof FluxerVoiceEngine) {
		room.engine.setRemotePan(identity, pan);
	}
}

export function setFluxerVoiceRoomRemoteVolume(
	room: Room,
	identity: string,
	screenAudio: boolean,
	volume: number,
	muted: boolean,
): void {
	if (room.engine instanceof FluxerVoiceEngine) {
		const source = screenAudio ? AudioSource.SCREEN_AUDIO : AudioSource.MICROPHONE;
		room.engine.setRemoteVolume(identity, source, volume, muted);
	}
}

export function holdFluxerVoiceRoomCapture(room: Room, held: boolean): void {
	if (room.engine instanceof FluxerVoiceEngine) {
		room.engine.setCaptureHeld(held);
	}
}

export function fluxerVoiceRoomLivePump(room: Room): FluxerVoiceEnginePump | null {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.livePump : null;
}

export function silenceFluxerVoiceRoomOutbound(room: Room): void {
	if (room.engine instanceof FluxerVoiceEngine) {
		room.engine.silenceOutbound();
	}
}

export function rejoinFluxerVoiceRoom(room: Room): void {
	if (room.engine instanceof FluxerVoiceEngine) room.engine.requestRejoin();
}

export function setFluxerVoiceRoomOutputDevice(room: Room, deviceId: string): Promise<void> {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.setOutputDevice(deviceId) : Promise.resolve();
}

export function setFluxerVoiceRoomStreamsOutputDevice(room: Room, deviceId: string | null): Promise<void> {
	return room.engine instanceof FluxerVoiceEngine ? room.engine.setStreamsOutputDevice(deviceId) : Promise.resolve();
}
