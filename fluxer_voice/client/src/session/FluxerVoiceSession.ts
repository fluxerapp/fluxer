// SPDX-License-Identifier: AGPL-3.0-or-later

import {EventEmitter} from 'eventemitter3';
import {DAVEIdentityPersistence} from '../e2ee/DAVEIdentityStore';
import type {DAVEPersistentPublicKey} from '../e2ee/DAVEWASM';
import {
	DAVEPublicKeyUploader,
	type DaveIdentityTransport,
	davePublicKeyFailureClass,
} from '../e2ee/DaveIdentityTransport';
import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import type {MediaEngineQUICTLSAuthentication} from '../internal/MediaBridgeTypes';
import {ExponentialBackoff} from '../internal/RetryScheduler';
import {
	AudioSource,
	type ClientCoreAssets,
	type DaveInbound,
	type DaveOutbound,
	GroupFailure,
	type LayerGrant,
	MediaProtection,
	RemoteVideoSinkState,
	type SessionDescription,
	type SinkWant,
	type SsrcAssignment,
	VideoTrack,
} from '../media/core/ClientCoreBinding';
import {
	type FluxerVoiceDaveEvent,
	FluxerVoiceMediaConnectError,
	type FluxerVoiceMediaPumpEvents,
	FluxerVoicePublishSource,
	type FluxerVoiceReceiveBudgetWatcher,
} from '../media/FluxerVoiceMediaPump';
import {
	type MediaAddressFamily,
	MediaMilestone,
	type MediaPumpCapabilities,
	MediaPumpEventKind,
	type PumpConnectRequest,
	type PumpEarlyConnectRequest,
	type PumpLimitsAck,
	type PumpMediaLimits,
	type PumpMoveEvent,
	type PumpMoveRequest,
	type PumpMoveTrackSwitch,
	type PumpReadyMove,
	type PumpReceiveBudget,
	type PumpReceiveReport,
	type PumpRemoteVideoGrant,
	type PumpRemoteVideoSink,
	type PumpStandbyRequest,
	type PumpVideoCodecs,
} from '../media/MediaPumpProtocol';
import {
	CAMERA_BACKUP_LAYER,
	cameraSimulcastLadder,
	isCameraBackupRid,
	type SimulcastLadder,
	screenSimulcastLadder,
	simulcastLayerForRid,
} from '../media/ScreenShareCodecNegotiationCore';
import {EngineDisconnectReason, type ParticipantKey, type SSRC} from '../protocol/MediaEngineTypes';
import type {CodecParameters} from '../protocol/VoiceCodecConfig';
import {VoiceCodecAdvertisementValidation, voiceVideoCodecFromName} from '../protocol/VoiceCodecConfig';
import type {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import {decodeVoiceDirectClaim} from '../protocol/VoiceDirect';
import {
	decodeVoiceMigrateClaim,
	isVoiceMoveFailure,
	isVoiceMoveStatusState,
	isVoiceRescueTicket,
	VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS,
	VOICE_MOVE_TRACKS_MAX,
	type VoiceIdentifyMove,
	VoiceIdentifyMoveKind,
	type VoiceMigrateClaim,
	VoiceMigrateClaimKind,
	type VoiceMove,
	VoiceMoveFailure,
	VoiceMovePhase,
	type VoiceMoveReason,
	type VoiceMoveStatus,
	VoiceMoveStatusState,
	type VoiceMoveSwitch,
	VoiceMoveSwitchMode,
	type VoiceMoveTarget,
	voiceEndpointAuthority,
	voiceMoveGatewayEndpoint,
	voiceMoveProof,
	voiceTokenLifetimeMs,
	voiceTokenPlacement,
} from '../protocol/VoiceMigrate';
import {VOICE_DAVE_PROTOCOL_VERSION} from '../protocol/VoiceOpcode.generated';
import {
	createEarlyMediaBinding,
	DAVEInboundKind,
	type DAVEMediaInbound,
	type DAVEOutbound,
	DAVEOutboundKind,
	isPriorityFlagActive,
	isSpeakingFlagActive,
	type ReadyStream,
	SpeakingFlag,
	type StreamParameters,
	type VideoStream,
	VoiceTransportMode,
	VoiceVideoSource,
} from '../protocol/VoiceProtocol';
import {
	decodeVoiceQosClaim,
	VOICE_QOS_ACK_INTERVAL_MS,
	VOICE_QOS_RECEIVE_BUDGET_REPORT_INTERVAL_MS,
	type VoiceMediaLimitAttest,
	type VoiceMediaLimits,
	type VoiceQosClaim,
	voiceQosReceiveBudgetNegotiated,
} from '../protocol/VoiceQos';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {VoiceGatewayDisconnectDecision, VoiceGatewayFailureReason} from '../signalling/VoiceGatewayDisconnectDecision';
import {
	isFatalVoiceCloseCode,
	VOICE_GATEWAY_BACKOFF_FACTOR,
	VOICE_GATEWAY_BACKOFF_JITTER_FACTOR,
	VOICE_GATEWAY_BACKOFF_MAX_MS,
	VOICE_GATEWAY_BACKOFF_MIN_MS,
	type VoiceGatewaySocket,
	VoiceSocketCloseIntent,
} from '../signalling/VoiceGatewaySocket';
import type {
	VoiceClientsConnectEvent,
	VoiceDAVEControlDelivery,
	VoiceDisconnectEvent,
	VoiceGrantDeadline,
	VoiceIdentifyParams,
	VoiceMediaSinkWantLayer,
	VoiceMediaSinkWantsEvent,
	VoiceParticipantKeyEvent,
	VoiceParticipantSpeakingEvent,
	VoiceParticipantVideoEvent,
	VoiceReadyEvent,
	VoiceSessionDescriptionEvent,
	VoiceSessionUpdateEvent,
	VoiceSocketStateChangedEvent,
	VoiceTimers,
	VoiceVideoSend,
} from '../signalling/VoiceGatewaySocketContracts';
import {VoiceDAVEOutboundResult, VoiceSocketState} from '../signalling/VoiceGatewaySocketContracts';
import type {VoiceGatewayFactory} from '../signalling/VoiceGatewaySocketFactory';
import {FluxerVoiceDirect, type FluxerVoiceDirectPump, type FluxerVoiceDirectSnapshot} from './FluxerVoiceDirect';
import {
	FluxerVoiceMoveKind,
	FluxerVoiceMoveOutcome,
	type FluxerVoiceMoveRecord,
	type FluxerVoiceMoveTrackEvent,
	type FluxerVoiceMoveUplinkEvent,
	type FluxerVoiceOwner,
} from './FluxerVoiceMove';
import {FluxerVoiceOutcome} from './FluxerVoiceOutcome';
import {
	applyMediaLimits,
	type FluxerVoiceQualityLimits,
	fluxerVoiceQualityLimits,
	layerGrantKey,
	readyStreamGrantSize,
} from './FluxerVoiceQuality';
import {
	type FluxerVoiceParticipant,
	FluxerVoiceRoster,
	participantKeyId,
	participantSsrcs,
	screenAudioSsrcOf,
} from './FluxerVoiceRoster';

export const FLUXER_VOICE_RECONNECT_WINDOW_MS = 30_000;
export const FLUXER_VOICE_RECONNECT_ATTEMPTS_MAX = 5;
export const FLUXER_VOICE_UNREACHABLE_ATTEMPTS_WITH_MEDIA = 2;
export const FLUXER_VOICE_MAIN_GATEWAY_CONFIRM_MS = 1_500;
export const FLUXER_VOICE_SERVER_CHECK_MS = 1_500;
const FLUXER_VOICE_SIMULTANEOUS_LOSS_CHECK_MS = 100;
const FLUXER_VOICE_JOIN_KEY_SEND_WAIT_MS = 65;

export const FluxerVoiceServerStatus = Object.freeze({
	UP: 'up',
	DOWN: 'down',
	UNKNOWN: 'unknown',
	UNANSWERED: 'unanswered',
} as const);

export type FluxerVoiceServerStatus = (typeof FluxerVoiceServerStatus)[keyof typeof FluxerVoiceServerStatus];
export const FLUXER_VOICE_MEDIA_CLOSE_VERDICT_WAIT_MS = 500;
export const FLUXER_VOICE_SESSION_UPDATE_INTERVAL_MS = 1_000;

const MEDIA_SESSION_ID_PATTERN = /^[0-9]{1,20}$/;
const UINT64_MAX = (1n << 64n) - 1n;

export const FluxerVoiceSessionState = Object.freeze({
	IDLE: 'idle',
	SIGNALLING: 'signalling',
	TRANSPORT: 'transport',
	KEYED: 'keyed',
	CONNECTED: 'connected',
	RESUMING: 'resuming',
	CLOSED: 'closed',
} as const);

export type FluxerVoiceSessionState = (typeof FluxerVoiceSessionState)[keyof typeof FluxerVoiceSessionState];

export const FluxerVoiceConnectMark = Object.freeze({
	SIGNALLING_OPEN: 'signallingOpen',
	READY: 'ready',
	SESSION_DESCRIPTION: 'sessionDescription',
	MEDIA_SESSION_OPENED: 'mediaSessionOpened',
	MEDIA_CONNECTED: 'mediaConnected',
	CONNECTED: 'connected',
	DAVE_FIRST_CONTROL: 'daveFirstControl',
	DAVE_KEY_PACKAGE_SENT: 'daveKeyPackageSent',
	DAVE_PROMPTED: 'davePrompted',
	DAVE_WELCOMED: 'daveWelcomed',
	DAVE_KEYED: 'daveKeyed',
	MEDIA_DIALLED: 'mediaDialled',
	MEDIA_EARLY_STARTED: 'mediaEarlyStarted',
	MEDIA_EARLY_DIALLED: 'mediaEarlyDialled',
	MEDIA_EARLY_ADOPTED: 'mediaEarlyAdopted',
	MEDIA_EARLY_REFUSED: 'mediaEarlyRefused',
	MIC_OPEN: 'micOpen',
	FIRST_AUDIO_SENT: 'firstAudioSent',
	FIRST_AUDIO_PLAYED: 'firstAudioPlayed',
	FIRST_AUDIO_DECODED: 'firstAudioDecoded',
	SINK_WANTS_SENT: 'sinkWantsSent',
	FIRST_VIDEO_KEYFRAME: 'firstVideoKeyframe',
} as const);

export type FluxerVoiceConnectMark = (typeof FluxerVoiceConnectMark)[keyof typeof FluxerVoiceConnectMark];

export interface FluxerVoiceSessionPump extends FluxerVoiceDirectPump {
	connect(request: PumpConnectRequest): Promise<void>;
	earlyConnect(request: PumpEarlyConnectRequest): void;
	sessionOpened(): Promise<void>;
	setSessionDescription(description: SessionDescription): void;
	setVideoCodecs(codecs: PumpVideoCodecs): void;
	daveControl(message: DaveInbound): Promise<void>;
	recognizeParticipants(keys: ReadonlyArray<ParticipantKey>): Promise<void>;
	forgetParticipant(key: ParticipantKey): Promise<void>;
	setParticipantSsrcs(key: ParticipantKey, ssrcs: ReadonlyArray<SsrcAssignment>): Promise<void>;
	sendSinkWants(wants: ReadonlyArray<SinkWant>): void;
	replaceMediaLimits(limits: PumpMediaLimits): void;
	setRemoteVideoGrant(key: ParticipantKey, track: VideoTrack, grant: PumpRemoteVideoGrant | null): void;
	setVideoPaused(ssrc: SSRC, paused: boolean): void;
	requestReceiveReports(ssrcs: ReadonlyArray<number>, intervalMs: number): void;
	setQosVersion(version: number): void;
	applyMediaSinkState(payload: string): void;
	watchReceiveBudget(watcher: FluxerVoiceReceiveBudgetWatcher): void;
	beginMove(request: PumpMoveRequest): void;
	bindMove(moveId: string, ready: PumpReadyMove): void;
	switchMoveSignalling(moveId: string, lastSeq: number): void;
	switchMoveTracks(moveId: string, tracks: ReadonlyArray<PumpMoveTrackSwitch>): void;
	cancelMove(moveId: string): void;
	setStandby(standby: PumpStandbyRequest | null): void;
	setReceiveOnly(receiveOnly: boolean, generation: number): boolean;
	setAudioDtx(enabled: boolean): void;
	destroy(): void;
	on(event: 'disconnected', listener: FluxerVoiceMediaPumpEvents['disconnected']): unknown;
	on(event: 'stats', listener: FluxerVoiceMediaPumpEvents['stats']): unknown;
	on(event: 'limitsAck', listener: FluxerVoiceMediaPumpEvents['limitsAck']): unknown;
	on(event: 'receiveReports', listener: FluxerVoiceMediaPumpEvents['receiveReports']): unknown;
	on(event: 'remoteVideoRefused', listener: FluxerVoiceMediaPumpEvents['remoteVideoRefused']): unknown;
	on(event: 'remoteVideoRestored', listener: FluxerVoiceMediaPumpEvents['remoteVideoRestored']): unknown;
	on(event: 'dave', listener: FluxerVoiceMediaPumpEvents['dave']): unknown;
	on(event: 'cameraBackup', listener: FluxerVoiceMediaPumpEvents['cameraBackup']): unknown;
	on(event: 'mediaMilestone', listener: FluxerVoiceMediaPumpEvents['mediaMilestone']): unknown;
	on(event: 'move', listener: FluxerVoiceMediaPumpEvents['move']): unknown;
	on(event: 'direct', listener: FluxerVoiceMediaPumpEvents['direct']): unknown;
}

export interface FluxerVoiceSessionOptions<Pump extends FluxerVoiceSessionPump> {
	readonly endpoint: string;
	readonly token: string;
	readonly connectionId: string;
	readonly userId: string;
	readonly serverId: string;
	readonly channelId: string;
	readonly daveGroupId: string;
	readonly videoSource: VoiceVideoSource;
	readonly identityOwnerKey: string;
	readonly identityPersistence: DAVEIdentityPersistence;
	readonly staticClientSessionId: string | null;
	readonly identityTransport: DaveIdentityTransport;
	readonly streams: ReadonlyArray<StreamParameters>;
	readonly screenStreams?: ReadonlyArray<StreamParameters>;
	readonly codecs: ReadonlyArray<CodecParameters>;
	readonly assets: ClientCoreAssets;
	readonly logger: VoiceClientLogger;
	readonly timers: VoiceTimers;
	readonly gatewayFactory: VoiceGatewayFactory;
	readonly createMediaPump: () => Pump;
	readonly pumpCapabilities: MediaPumpCapabilities;
	readonly onRejoinRequested: () => void;
	readonly confirmMainGateway?: (timeoutMs: number) => Promise<boolean>;
	readonly watchMainGatewayRecovery?: (onRecovered: () => void) => () => void;
	readonly checkVoiceServer?: (endpoint: string, timeoutMs: number) => Promise<FluxerVoiceServerStatus>;
	readonly earlyMedia?: FluxerVoiceEarlyMedia | null;
	readonly migrate?: boolean;
	readonly direct?: boolean;
	readonly mediaProtection: MediaProtection;
	readonly receiveOnly: boolean;
	readonly hasRemoteMembers?: () => boolean;
	readonly packetPriority: boolean;
	readonly selfDeaf?: () => boolean;
	readonly grantReceivedAt?: number | null;
	readonly jitterSource?: () => number;
}

export interface FluxerVoiceSessionDiagnostics {
	readonly mediaProtection: MediaProtection;
	readonly endToEndEncrypted: boolean;
	readonly receiveOnly: boolean;
	readonly publishGeneration: number;
	readonly undecodableVideoCodecs: ReadonlyArray<VoiceVideoCodecInternalName>;
	readonly unencodableVideoCodecs: ReadonlyArray<VoiceVideoCodecInternalName>;
}

export interface FluxerVoiceEarlyMedia {
	readonly quicUrl: string;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication;
}

interface EarlyMediaPump<Pump extends FluxerVoiceSessionPump> {
	readonly pump: Pump;
	readonly binding: string;
	identified: boolean;
}

export interface FluxerVoiceSessionEvents<Pump extends FluxerVoiceSessionPump> {
	stateChanged: (state: FluxerVoiceSessionState) => void;
	handshake: () => void;
	connectMark: (mark: FluxerVoiceConnectMark) => void;
	mediaFamily: (family: MediaAddressFamily) => void;
	media: (pump: Pump | null) => void;
	sendMedia: (pump: Pump | null) => void;
	epochAuthenticator: (bytes: Uint8Array) => void;
	streamPreviewSecret: (epoch: bigint, secret: Uint8Array, membersAdded: boolean) => void;
	localIdentity: (publicKey: Uint8Array) => void;
	localIdentityUnsaved: () => void;
	peerIdentity: (key: ParticipantKey, publicKey: Uint8Array) => void;
	participantUpdated: (participant: FluxerVoiceParticipant) => void;
	participantLeft: (participant: FluxerVoiceParticipant) => void;
	speaking: (key: ParticipantKey, speaking: boolean, priority: boolean) => void;
	ping: (rttMs: number) => void;
	videoCodec: (codec: VoiceVideoCodecInternalName) => void;
	localGrantsChanged: () => void;
	mainScreenRefused: (reason: FluxerVoiceOwnStreamEndReason) => void;
	qualityLimits: (limits: FluxerVoiceQualityLimits) => void;
	qualityOverLimit: () => void;
	remoteVideoSinks: (sinks: ReadonlyArray<FluxerVoiceRemoteVideoSink>) => void;
	qosNegotiationRefused: (refusals: number) => void;
	migrateNegotiated: (negotiated: boolean) => void;
	ownerChanged: (owner: FluxerVoiceOwner) => void;
	moveRecorded: (record: FluxerVoiceMoveRecord) => void;
	receiveOnlyChanged: (receiveOnly: boolean, generation: number) => void;
	direct: (snapshot: FluxerVoiceDirectSnapshot) => void;
	closed: (outcome: FluxerVoiceOutcome | null) => void;
}

export interface FluxerVoiceRemoteVideoSink {
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly paused: boolean;
}

export const FluxerVoiceOwnStreamEndReason = Object.freeze({
	INGRESS_FULL: 'ingress_full',
	SECURE_FAILED: 'secure_failed',
	RESTART_FAILED: 'restart_failed',
	QOS_LIMIT: 'qos_limit',
} as const);

export type FluxerVoiceOwnStreamEndReason =
	(typeof FluxerVoiceOwnStreamEndReason)[keyof typeof FluxerVoiceOwnStreamEndReason];

export class FluxerVoiceSessionClosedError extends Error {
	constructor(readonly outcome: FluxerVoiceOutcome | null) {
		super(`Fluxer voice session closed before it connected: ${outcome ?? 'closed'}`);
		this.name = 'FluxerVoiceSessionClosedError';
	}
}

export class FluxerVoiceSessionStateError extends Error {
	constructor(readonly state: FluxerVoiceSessionState) {
		super(`Fluxer voice session cannot connect while ${state}`);
		this.name = 'FluxerVoiceSessionStateError';
	}
}

interface PendingConnect {
	readonly resolve: () => void;
	readonly reject: (error: Error) => void;
}

function voiceGrantDeadline(token: string, timers: VoiceTimers, receivedAt: number | null): VoiceGrantDeadline | null {
	const lifetimeMs = voiceTokenLifetimeMs(token);
	if (lifetimeMs == null) {
		return null;
	}
	const wallNow = timers.wallNow();
	const remainingMs = lifetimeMs - (receivedAt == null ? 0 : Math.max(0, wallNow - receivedAt));
	return {monotonicAt: timers.now() + remainingMs, wallAt: wallNow + remainingMs};
}

function parseMediaSessionId(value: string): bigint | null {
	if (!MEDIA_SESSION_ID_PATTERN.test(value)) {
		return null;
	}
	const id = BigInt(value);
	return id <= UINT64_MAX ? id : null;
}

interface DaveInboxEntry<Pump extends FluxerVoiceSessionPump> {
	readonly socket: VoiceGatewaySocket;
	readonly message: DAVEMediaInbound;
	readonly delivery: VoiceDAVEControlDelivery;
	readonly pump: Pump;
	readonly ready: Promise<void>;
	readonly generation: number;
	readonly forgetsAfter: Array<ParticipantKey>;
}

interface DaveInFlight {
	readonly generation: number;
	pending: number;
}

function joinsCallGroup(entry: DaveInboxEntry<FluxerVoiceSessionPump>): boolean {
	return entry.message.kind === DAVEInboundKind.WELCOME || entry.message.kind === DAVEInboundKind.PREPARE_EPOCH;
}

function coreDaveInbound(message: DAVEMediaInbound): DaveInbound {
	switch (message.kind) {
		case DAVEInboundKind.EXECUTE_TRANSITION:
			return {kind: 'executeTransition', transitionId: message.transitionId};
		case DAVEInboundKind.PREPARE_EPOCH:
			return {
				kind: 'prepareEpoch',
				transitionId: message.transitionId,
				epochId: BigInt(message.epochId),
				protocolVersion: message.protocolVersion,
			};
		case DAVEInboundKind.EXTERNAL_SENDER_PACKAGE:
			return {kind: 'externalSenderPackage', bytes: message.package};
		case DAVEInboundKind.PROPOSALS:
			return {kind: 'proposals', bytes: message.proposals};
		case DAVEInboundKind.ANNOUNCE_COMMIT:
			return {kind: 'announceCommit', transitionId: message.transitionId, commit: message.commit};
		case DAVEInboundKind.WELCOME:
			return {kind: 'welcome', transitionId: message.transitionId, welcome: message.welcome};
	}
}

function wireDaveOutbound(message: DaveOutbound): DAVEOutbound {
	switch (message.kind) {
		case 'keyPackage':
			return {kind: DAVEOutboundKind.KEY_PACKAGE, keyPackage: message.bytes};
		case 'commitWelcome':
			return {kind: DAVEOutboundKind.COMMIT_WELCOME, commitWelcome: message.bytes};
		case 'transitionReady':
			return {kind: DAVEOutboundKind.TRANSITION_READY, transitionId: message.transitionId};
		case 'invalidCommitWelcome':
			return {kind: DAVEOutboundKind.INVALID_COMMIT_WELCOME, transitionId: message.transitionId};
	}
}

function sameSinkWants(
	left: ReadonlyArray<VoiceMediaSinkWantLayer>,
	right: ReadonlyArray<VoiceMediaSinkWantLayer>,
): boolean {
	return (
		left.length === right.length &&
		left.every(
			(layer, index) =>
				layer.ssrc === right[index]?.ssrc &&
				layer.quality === right[index]?.quality &&
				layer.pixelCount === right[index]?.pixelCount &&
				(layer.maxFps ?? null) === (right[index]?.maxFps ?? null),
		)
	);
}

interface LocalMediaAssignment {
	readonly ssrc: SSRC;
	readonly screenAudioSsrc: SSRC;
	readonly camera: ReadonlyArray<VideoStream>;
	readonly screen: ReadonlyArray<VideoStream>;
	readonly ssrcs: ReadonlyArray<SsrcAssignment>;
	readonly grants: ReadonlyArray<LayerGrant>;
	readonly inactive: ReadonlySet<string>;
}

function sourceLadder(source: VoiceVideoSource): SimulcastLadder {
	return source === VoiceVideoSource.SCREEN ? screenSimulcastLadder() : cameraSimulcastLadder();
}

function sourceTrack(source: VoiceVideoSource): VideoTrack {
	return source === VoiceVideoSource.SCREEN ? VideoTrack.SCREEN : VideoTrack.CAMERA;
}

function sentStream(stream: ReadyStream): VideoStream {
	return {
		type: stream.type,
		rid: stream.rid,
		ssrc: stream.ssrc,
		rtxSsrc: stream.rtx_ssrc,
		active: stream.active,
		quality: stream.quality,
	};
}

function sameSsrcs(left: ReadonlyArray<SSRC>, right: ReadonlyArray<SSRC>): boolean {
	return left.length === right.length && left.every((ssrc, index) => ssrc === right[index]);
}

function sameFramerates(left: ReadonlyArray<number | null>, right: ReadonlyArray<number | null>): boolean {
	return left.length === right.length && left.every((rate, index) => rate === right[index]);
}

function readyStreamLayer(stream: ReadyStream): number | null {
	if (stream.source === VoiceVideoSource.CAMERA && isCameraBackupRid(stream.rid)) {
		return CAMERA_BACKUP_LAYER;
	}
	return simulcastLayerForRid(sourceLadder(stream.source), stream.rid);
}

function localMediaAssignment(ready: VoiceReadyEvent, source: VoiceVideoSource): LocalMediaAssignment | null {
	const audio = source === VoiceVideoSource.SCREEN ? AudioSource.SCREEN_AUDIO : AudioSource.MICROPHONE;
	const ssrcs: Array<SsrcAssignment> = [{ssrc: ready.ssrc, kind: {kind: 'audio', source: audio}}];
	const screenOnMain =
		source === VoiceVideoSource.CAMERA && ready.streams.some((stream) => stream.source === VoiceVideoSource.SCREEN);
	const screenAudioSsrc =
		source === VoiceVideoSource.SCREEN ? ready.ssrc : screenOnMain ? screenAudioSsrcOf(ready.ssrc) : 0;
	if (screenOnMain) {
		ssrcs.push({ssrc: screenAudioSsrc, kind: {kind: 'audio', source: AudioSource.SCREEN_AUDIO}});
	}
	const grants: Array<LayerGrant> = [];
	const inactive = new Set<string>();
	const streams: Array<ReadyStream> = [];
	for (const stream of ready.streams) {
		const layer = readyStreamLayer(stream);
		if (layer == null) {
			return null;
		}
		const track = sourceTrack(stream.source);
		const held = !stream.active && layer !== CAMERA_BACKUP_LAYER;
		if (held && !ready.qosLimits) {
			continue;
		}
		if (held) {
			inactive.add(layerGrantKey(track, layer));
		}
		streams.push(stream);
		ssrcs.push({ssrc: stream.ssrc, kind: {kind: 'video', track, layer}});
		ssrcs.push({ssrc: stream.rtx_ssrc, kind: {kind: 'rtx', track, layer}});
		grants.push({
			track,
			layer,
			maxBitrateBps: stream.max_bitrate,
			maxFramerate: stream.max_framerate,
			...readyStreamGrantSize(stream),
		});
	}
	const streamsOf = (source: VoiceVideoSource): ReadonlyArray<VideoStream> =>
		streams.filter((stream) => stream.source === source).map(sentStream);
	return {
		ssrc: ready.ssrc,
		screenAudioSsrc,
		camera: streamsOf(VoiceVideoSource.CAMERA),
		screen: streamsOf(VoiceVideoSource.SCREEN),
		ssrcs,
		grants,
		inactive,
	};
}

function mergeSinkWants(
	current: ReadonlyMap<SSRC, SinkWant>,
	event: VoiceMediaSinkWantsEvent,
	own: ReadonlyMap<SSRC, VideoTrack>,
): Map<SSRC, SinkWant> {
	const named = event.ssrcWants.filter((want) => own.has(want.ssrc));
	const tracks = new Set(named.map((want) => own.get(want.ssrc)));
	const merged = new Map([...current].filter(([ssrc]) => !tracks.has(own.get(ssrc))));
	for (const want of named) {
		merged.set(want.ssrc, {ssrc: want.ssrc, quality: want.quality, pixelCount: want.pixelCount});
	}
	return merged;
}

function remoteVideoGrant(streams: ReadonlyArray<VideoStream>): PumpRemoteVideoGrant | null {
	const granted = streams.flatMap((stream) => {
		const resolution = stream.grant?.maxResolution ?? null;
		return resolution == null ? [] : [{resolution, framerate: stream.grant?.maxFramerate ?? null}];
	});
	if (granted.length === 0) {
		return null;
	}
	const largest = granted.reduce((best, entry) =>
		entry.resolution.width * entry.resolution.height > best.resolution.width * best.resolution.height ? entry : best,
	);
	const framerates = granted.flatMap((entry) => (entry.framerate == null ? [] : [entry.framerate]));
	return {
		maxWidth: largest.resolution.width,
		maxHeight: largest.resolution.height,
		maxFramerate: framerates.length === 0 ? null : Math.max(...framerates),
	};
}

function limitsAckKey(ack: PumpLimitsAck): string {
	return JSON.stringify([
		ack.revision,
		ack.applied,
		ack.layers.map((layer) => [layer.ssrc, layer.width, layer.height, layer.framerate, layer.bitrateBps]),
	]);
}

function remoteVideoGrantKey(grant: PumpRemoteVideoGrant | null): string {
	return grant == null ? '' : `${grant.maxWidth}x${grant.maxHeight}@${grant.maxFramerate ?? 0}`;
}

function remoteTrackKey(key: ParticipantKey, track: VideoTrack): string {
	return `${participantKeyId(key)}:${track}`;
}

function bestStream(streams: ReadonlyArray<VideoStream>): VideoStream | null {
	return streams.reduce<VideoStream | null>(
		(best, stream) => (best != null && best.quality >= stream.quality ? best : stream),
		null,
	);
}

function primaryStream(streams: ReadonlyArray<VideoStream>): VideoStream | null {
	return bestStream(streams.filter((stream) => !isCameraBackupRid(stream.rid)));
}

function sendingStreams(
	streams: ReadonlyArray<VideoStream>,
	source: VoiceVideoSource,
	backupActive: boolean,
	inactive: ReadonlySet<string>,
): ReadonlyArray<VideoStream> {
	const track = sourceTrack(source);
	return streams.map((stream) => {
		const backup = isCameraBackupRid(stream.rid);
		const layer = backup ? CAMERA_BACKUP_LAYER : simulcastLayerForRid(sourceLadder(source), stream.rid);
		const granted = layer == null || !inactive.has(layerGrantKey(track, layer));
		const active = granted && (!backup || backupActive);
		return stream.active === active ? stream : {...stream, active};
	});
}

function videoState(
	assignment: LocalMediaAssignment,
	source: VoiceVideoSource,
	published: ReadonlySet<FluxerVoicePublishSource>,
	backupActive: boolean,
	inactive: ReadonlySet<string>,
): VoiceVideoSend {
	const camera = source === VoiceVideoSource.CAMERA;
	const audioSsrc = camera
		? assignment.ssrc
		: published.has(FluxerVoicePublishSource.SCREEN_AUDIO)
			? assignment.screenAudioSsrc
			: 0;
	const videoPublished = published.has(camera ? FluxerVoicePublishSource.CAMERA : FluxerVoicePublishSource.SCREEN);
	const streams = videoPublished
		? sendingStreams(camera ? assignment.camera : assignment.screen, source, backupActive, inactive)
		: [];
	const primary = primaryStream(streams);
	if (primary == null) {
		return {source, audioSsrc, videoSsrc: 0, rtxSsrc: null, streams: null};
	}
	return {source, audioSsrc, videoSsrc: primary.ssrc, rtxSsrc: primary.rtxSsrc, streams};
}

function videoStateKey(state: VoiceVideoSend): string {
	const active = (state.streams ?? []).filter((stream) => stream.active).map((stream) => stream.ssrc);
	return `${state.audioSsrc}:${state.videoSsrc}:${active.join(',')}`;
}

const UNKNOWN_VIDEO_STATE_KEY = 'unknown';

function clearedVideoStateKey(assignment: LocalMediaAssignment, source: VoiceVideoSource): string {
	return videoStateKey(videoState(assignment, source, new Set(), false, new Set()));
}

const MovePhase = Object.freeze({
	CONNECTING: 'connecting',
	BEGUN: 'begun',
	SWITCHED: 'switched',
} as const);

type MovePhase = (typeof MovePhase)[keyof typeof MovePhase];

interface ActiveMove {
	readonly moveId: string;
	readonly kind: typeof VoiceIdentifyMoveKind.MOVE;
	readonly target: VoiceMoveTarget;
	readonly reason: VoiceMoveReason;
	readonly from: FluxerVoiceOwner;
	readonly source: VoiceGatewaySocket;
	readonly socket: VoiceGatewaySocket;
	readonly binding: string;
	readonly startedAt: number;
	readonly deadlineAt: number;
	phase: MovePhase;
	deadlineTimer: number | null;
	ready: VoiceReadyEvent | null;
	limits: VoiceMediaLimits | null;
	lastStatus: VoiceMoveStatus | null;
	payloadMismatches: number;
	keyframeTracks: number;
	readonly tracksAsked: Array<number>;
	readonly tracksSwitched: Array<FluxerVoiceMoveTrackEvent>;
	readonly tracksDelivered: Array<FluxerVoiceMoveTrackEvent>;
	readonly uplinkSwitched: Array<FluxerVoiceMoveUplinkEvent>;
	sourceOpen: boolean;
}

interface HeldStandby {
	readonly moveId: string;
	readonly target: VoiceMoveTarget;
	readonly reason: VoiceMoveReason;
	readonly binding: string;
	readonly timer: number;
}

interface PendingMoveRecord {
	readonly move: ActiveMove;
	readonly outcome: FluxerVoiceMoveOutcome;
	readonly failure: VoiceMoveFailure | null;
	readonly finished: number;
	readonly timer: number;
}

function failedMoveStatus(moveId: string, reason: VoiceMoveFailure): VoiceMoveStatus {
	return {
		moveId,
		state: VoiceMoveStatusState.FAILED,
		reason,
		rttMs: null,
		gapAudioMs: null,
		gapVideoMs: null,
		overlapMs: null,
	};
}

interface ActiveRescue {
	readonly standby: HeldStandby;
	readonly from: FluxerVoiceOwner;
	readonly socket: VoiceGatewaySocket;
	readonly startedAt: number;
	attached: boolean;
}

function moveStatusOf(
	event: Extract<PumpMoveEvent, {readonly kind: typeof MediaPumpEventKind.MOVE_STATUS}>,
): VoiceMoveStatus | null {
	if (!isVoiceMoveStatusState(event.state)) {
		return null;
	}
	const reason = event.reason == null ? null : isVoiceMoveFailure(event.reason) ? event.reason : null;
	if ((event.state === VoiceMoveStatusState.FAILED) !== (reason != null)) {
		return null;
	}
	return {
		moveId: event.moveId,
		state: event.state,
		reason,
		rttMs: event.rttMs,
		gapAudioMs: event.gapAudioMs,
		gapVideoMs: event.gapVideoMs,
		overlapMs: event.overlapMs,
	};
}

interface TransportDrop {
	readonly at: number;
	readonly attemptEnd: boolean;
}

function sameAssignment(ready: VoiceReadyEvent, assignment: LocalMediaAssignment, source: VoiceVideoSource): boolean {
	return (
		ready.ssrc === assignment.ssrc &&
		sameSsrcs(
			assignment.ssrcs.map((entry) => entry.ssrc).sort((left, right) => left - right),
			localMediaAssignment(ready, source)
				?.ssrcs.map((entry) => entry.ssrc)
				.sort((left, right) => left - right) ?? [],
		)
	);
}

export class FluxerVoiceSession<Pump extends FluxerVoiceSessionPump> extends EventEmitter<
	FluxerVoiceSessionEvents<Pump>
> {
	private stateValue: FluxerVoiceSessionState = FluxerVoiceSessionState.IDLE;
	private outcomeValue: FluxerVoiceOutcome | null = null;
	private generation = 0;
	private socket: VoiceGatewaySocket | null = null;
	private pump: Pump | null = null;
	private earlyPump: EarlyMediaPump<Pump> | null = null;
	private pumpSession: Promise<void> | null = null;
	private mediaConnected = false;
	private mainGatewayConfirming = false;
	private mainGatewayConfirmedAt: number | null = null;
	private resumeCycle = 0;
	private voiceServerCheckCycle: number | null = null;
	private lastRefusalAt: number | null = null;
	private voiceServerAnswered = false;
	private sessionDescribed = false;
	private daveKeyed = false;
	private daveKeyedAt: number | null = null;
	private daveGroupLosses = 0;
	private daveTimer: number | null = null;
	private mediaCloseVerdictTimer: number | null = null;
	private publishedMedia: Pump | null = null;
	private publishedSendMedia: Pump | null = null;
	private pendingConnect: PendingConnect | null = null;
	private rejoinRequested = false;
	private drops: Array<TransportDrop> = [];
	private unrecoveredSince: number | null = null;
	private readonly resumeBackoff: ExponentialBackoff;
	private resumeTimer: number | null = null;
	private stopRecoveryWatch: (() => void) | null = null;
	private mediaReached = false;
	private readonly roster: FluxerVoiceRoster;
	private readonly uploader: DAVEPublicKeyUploader;
	private sinkWants: ReadonlyArray<VoiceMediaSinkWantLayer> = [];
	private sentSinkWants: ReadonlyArray<VoiceMediaSinkWantLayer> | null = [];
	private videoCodecValue: VoiceVideoCodecInternalName | null = null;
	private readonly undecodableVideoCodecs = new Set<VoiceVideoCodecInternalName>();
	private readonly unencodableVideoCodecs = new Set<VoiceVideoCodecInternalName>();
	private advertisedCodecs: ReadonlyArray<CodecParameters>;
	private sessionUpdatePending = false;
	private sessionUpdateTimer: number | null = null;
	private sessionUpdateSentAt: number | null = null;
	private videoCodecGeneration = 0;
	private localBackupActive = false;
	private localMedia: LocalMediaAssignment | null = null;
	private screenOnMainValue = false;
	private readonly localPublished = new Set<FluxerVoicePublishSource>();
	private readonly sentVideo = new Map<VoiceVideoSource, string>();
	private readonly daveInbox: Array<DaveInboxEntry<Pump>> = [];
	private daveInFlight: DaveInFlight | null = null;
	private daveCallGroupJoining: number | null = null;
	private joinKeySent = false;
	private joinKeyTimer: number | null = null;
	private daveStaleProposalsValue = 0;
	private mediaPublishedOnce = false;
	private identityUnsaved = false;
	private localSpeaking = false;
	private localPriority = false;
	private sentSpeakingFlags: number | null = 0;
	private sentSoundshareFlags: number | null = 0;
	private readonly qosClaim: VoiceQosClaim | null;
	private qosNegotiated = false;
	private pumpQosVersion = 0;
	private receiveBudget: PumpReceiveBudget | null = null;
	private liveVideoCap: number | null = null;
	private receiveBudgetPending = false;
	private receiveBudgetTimer: number | null = null;
	private receiveReportSentAt: number | null = null;
	private remoteVideoSinkStates: ReadonlyMap<string, FluxerVoiceRemoteVideoSink> = new Map();
	private qosRefusals = 0;
	private mediaLimits: VoiceMediaLimits | null = null;
	private inactiveLayers: ReadonlySet<string> = new Set();
	private limitsAck: PumpLimitsAck | null = null;
	private sentAckKey: string | null = null;
	private pendingAck: PumpLimitsAck | null = null;
	private ackTimer: number | null = null;
	private attest: VoiceMediaLimitAttest | null = null;
	private publisherWants: ReadonlyMap<SSRC, SinkWant> = new Map();
	private readonly sentRemoteGrants = new Map<string, string>();
	private readonly remoteVideoCaps = new Map<string, number>();
	private readonly pausedVideos = new Set<SSRC>();
	private ownerValue: FluxerVoiceOwner;
	private ownerToken: string;
	private ownerGrantDeadline: VoiceGrantDeadline | null;
	private readonly migrateClaim: VoiceMigrateClaim | null;
	private migrateNegotiatedValue = false;
	private migrateRefusals = 0;
	private move: ActiveMove | null = null;
	private standby: HeldStandby | null = null;
	private rescue: ActiveRescue | null = null;
	private recording: PendingMoveRecord | null = null;
	private receiveOnlyValue: boolean;
	private publishGenerationValue = 0;
	private readonly direct: FluxerVoiceDirect;

	constructor(private readonly options: FluxerVoiceSessionOptions<Pump>) {
		super();
		this.direct = new FluxerVoiceDirect({
			claim: options.direct === true ? decodeVoiceDirectClaim(options.token) : null,
			native: options.pumpCapabilities.native && options.pumpCapabilities.direct,
			logger: options.logger,
			timers: options.timers,
			socket: () => this.socket,
			screenOnLink: () => this.screenOnMain,
			onChange: (snapshot) => this.emit('direct', snapshot),
		});
		this.receiveOnlyValue = options.receiveOnly;
		this.advertisedCodecs = options.codecs;
		this.roster = new FluxerVoiceRoster({userId: options.userId, sessionId: options.connectionId});
		this.uploader = new DAVEPublicKeyUploader(options.identityTransport);
		this.qosClaim = decodeVoiceQosClaim(options.token);
		this.migrateClaim = decodeVoiceMigrateClaim(options.token);
		const placement = voiceTokenPlacement(options.token);
		this.ownerValue = {endpoint: options.endpoint, serverId: placement.serverId, regionId: placement.regionId};
		this.ownerToken = options.token;
		this.ownerGrantDeadline = voiceGrantDeadline(options.token, options.timers, options.grantReceivedAt ?? null);
		this.resumeBackoff = new ExponentialBackoff({
			minDelay: VOICE_GATEWAY_BACKOFF_MIN_MS,
			maxDelay: VOICE_GATEWAY_BACKOFF_MAX_MS,
			factor: VOICE_GATEWAY_BACKOFF_FACTOR,
			jitter: true,
			jitterFactor: VOICE_GATEWAY_BACKOFF_JITTER_FACTOR,
			random: options.jitterSource,
		});
	}

	get mediaProtection(): MediaProtection {
		return this.options.mediaProtection;
	}

	get receiveOnly(): boolean {
		return this.receiveOnlyValue;
	}

	get publishGeneration(): number {
		return this.publishGenerationValue;
	}

	get directSnapshot(): FluxerVoiceDirectSnapshot {
		return this.direct.snapshot;
	}

	setDirectConsent(consent: boolean, relayOnly: boolean, seq: number): void {
		this.direct.setConsent(consent, relayOnly, seq);
	}

	get diagnostics(): FluxerVoiceSessionDiagnostics {
		return {
			mediaProtection: this.options.mediaProtection,
			endToEndEncrypted: this.options.mediaProtection === MediaProtection.DAVE,
			receiveOnly: this.receiveOnlyValue,
			publishGeneration: this.publishGenerationValue,
			undecodableVideoCodecs: [...this.undecodableVideoCodecs],
			unencodableVideoCodecs: [...this.unencodableVideoCodecs],
		};
	}

	stopDecodingVideoCodec(codec: VoiceVideoCodecInternalName): boolean {
		if (!this.withdrawVideoCodec(codec, 'decode')) {
			return false;
		}
		this.undecodableVideoCodecs.add(codec);
		this.options.logger.warn('voice.fluxer_voice_video_decode.withdrawn', {
			codec,
			sent: !this.sessionUpdatePending,
		});
		return true;
	}

	stopEncodingVideoCodec(codec: VoiceVideoCodecInternalName): boolean {
		if (!this.withdrawVideoCodec(codec, 'encode')) {
			return false;
		}
		this.unencodableVideoCodecs.add(codec);
		this.options.logger.warn('voice.fluxer_voice_video_encode.withdrawn', {
			codec,
			sent: !this.sessionUpdatePending,
		});
		return true;
	}

	private withdrawVideoCodec(codec: VoiceVideoCodecInternalName, direction: 'encode' | 'decode'): boolean {
		if (this.stateValue === FluxerVoiceSessionState.CLOSED) {
			return false;
		}
		if (!this.advertisedCodecs.some((entry) => entry[direction] && voiceVideoCodecFromName(entry.name) === codec)) {
			return false;
		}
		const codecs = Object.freeze(
			this.advertisedCodecs.flatMap((entry) => {
				if (voiceVideoCodecFromName(entry.name) !== codec) return [entry];
				const withdrawn = {...entry, [direction]: false};
				return withdrawn.encode || withdrawn.decode ? [Object.freeze(withdrawn)] : [];
			}),
		);
		VoiceCodecAdvertisementValidation.markRustValidated(codecs);
		this.advertisedCodecs = codecs;
		this.sessionUpdatePending = true;
		this.flushSessionUpdate();
		return true;
	}

	private flushSessionUpdate(): void {
		if (
			!this.sessionUpdatePending ||
			this.sessionUpdateTimer != null ||
			this.stateValue !== FluxerVoiceSessionState.CONNECTED
		) {
			return;
		}
		const now = this.options.timers.now();
		const wait =
			this.sessionUpdateSentAt == null ? 0 : this.sessionUpdateSentAt + FLUXER_VOICE_SESSION_UPDATE_INTERVAL_MS - now;
		if (wait > 0) {
			this.sessionUpdateTimer = this.options.timers.setTimeout(() => {
				this.sessionUpdateTimer = null;
				this.flushSessionUpdate();
			}, wait);
			return;
		}
		if (this.socket?.sendSessionUpdate(this.advertisedCodecs) === true) {
			this.sessionUpdatePending = false;
			this.sessionUpdateSentAt = now;
		}
	}

	setReceiveOnly(receiveOnly: boolean): number {
		if (this.stateValue === FluxerVoiceSessionState.CLOSED || receiveOnly === this.receiveOnlyValue) {
			return this.publishGenerationValue;
		}
		this.publishGenerationValue += 1;
		const generation = this.publishGenerationValue;
		this.receiveOnlyValue = receiveOnly;
		if (receiveOnly) {
			this.stopPublishing();
		}
		const pump = this.pump;
		if (pump != null && !pump.setReceiveOnly(receiveOnly, generation)) {
			this.options.logger.warn('voice.fluxer_voice_receive_only.refused', {receiveOnly, generation});
		}
		this.options.logger.info('voice.fluxer_voice_receive_only.changed', {receiveOnly, generation});
		this.emit('receiveOnlyChanged', receiveOnly, generation);
		return generation;
	}

	private stopPublishing(): void {
		this.localPublished.clear();
		this.localSpeaking = false;
		this.localPriority = false;
		this.flushVideoState();
		this.flushSpeaking();
	}

	private get transportProtected(): boolean {
		return this.options.mediaProtection === MediaProtection.TRANSPORT;
	}

	get migrateOffered(): boolean {
		return (
			this.options.migrate === true &&
			this.migrateClaim?.kind === VoiceMigrateClaimKind.JOIN &&
			this.migrateClaim.conn === this.options.connectionId
		);
	}

	get migrateNegotiated(): boolean {
		return this.migrateNegotiatedValue;
	}

	get owner(): FluxerVoiceOwner {
		return this.ownerValue;
	}

	servesEndpoint(endpoint: string): boolean {
		const authority = voiceEndpointAuthority(endpoint);
		if (authority == null) {
			return false;
		}
		if (authority === voiceEndpointAuthority(this.ownerValue.endpoint)) {
			return true;
		}
		const move = this.move;
		if (move != null && move.phase !== MovePhase.CONNECTING) {
			return (
				authority === voiceEndpointAuthority(voiceMoveGatewayEndpoint(move.target.endpoint)) ||
				authority === voiceEndpointAuthority(move.from.endpoint)
			);
		}
		const rescue = this.rescue;
		return (
			rescue != null && authority === voiceEndpointAuthority(voiceMoveGatewayEndpoint(rescue.standby.target.endpoint))
		);
	}

	get qosOffered(): boolean {
		return this.qosClaim != null;
	}

	get qosLimitsNegotiated(): boolean {
		return this.qosNegotiated;
	}

	get qosNegotiationRefused(): number {
		return this.qosRefusals;
	}

	get qualityLimits(): FluxerVoiceQualityLimits | null {
		const assignment = this.localMedia;
		if (assignment == null) {
			return null;
		}
		return fluxerVoiceQualityLimits({
			negotiated: this.qosNegotiated,
			claim: this.qosClaim,
			grants: assignment.grants,
			inactive: this.inactiveLayers,
			limits: this.mediaLimits,
			ack: this.limitsAck,
		});
	}

	get state(): FluxerVoiceSessionState {
		return this.stateValue;
	}

	get outcome(): FluxerVoiceOutcome | null {
		return this.outcomeValue;
	}

	get media(): Pump | null {
		return this.publishedMedia;
	}

	get participants(): ReadonlyArray<FluxerVoiceParticipant> {
		return this.roster.all;
	}

	get videoCodec(): VoiceVideoCodecInternalName | null {
		return this.videoCodecValue;
	}

	get daveStaleProposals(): number {
		return this.daveStaleProposalsValue;
	}

	get screenPublished(): boolean {
		return this.localPublished.has(FluxerVoicePublishSource.SCREEN);
	}

	get videoSource(): VoiceVideoSource {
		return this.options.videoSource;
	}

	get screenOnMain(): boolean {
		return this.screenOnMainValue;
	}

	private identifyStreams(): ReadonlyArray<StreamParameters> {
		const screen = this.options.screenStreams ?? [];
		return this.direct.enabled && screen.length > 0 ? [...this.options.streams, ...screen] : this.options.streams;
	}

	grantedFramerate(source: FluxerVoicePublishSource): number | null {
		const track =
			source === FluxerVoicePublishSource.SCREEN
				? VideoTrack.SCREEN
				: source === FluxerVoicePublishSource.CAMERA
					? VideoTrack.CAMERA
					: null;
		const rates = (this.localMedia?.grants ?? [])
			.filter((grant) => grant.track === track && !this.inactiveLayers.has(layerGrantKey(grant.track, grant.layer)))
			.map((grant) => grant.maxFramerate);
		return rates.length === 0 ? null : Math.max(...rates);
	}

	connect(): Promise<void> {
		if (this.stateValue !== FluxerVoiceSessionState.IDLE) {
			return Promise.reject(new FluxerVoiceSessionStateError(this.stateValue));
		}
		const connected = new Promise<void>((resolve, reject) => {
			this.pendingConnect = {resolve, reject};
		});
		this.stopRecoveryWatch = this.options.watchMainGatewayRecovery?.(() => this.socket?.reopenStalledNow()) ?? null;
		this.startEarlyMedia();
		this.openGateway(FluxerVoiceSessionState.SIGNALLING);
		return connected;
	}

	private startEarlyMedia(): void {
		const early = this.options.earlyMedia;
		if (early == null) {
			return;
		}
		const pump = this.options.createMediaPump();
		const entry: EarlyMediaPump<Pump> = {pump, binding: createEarlyMediaBinding(), identified: false};
		this.earlyPump = entry;
		pump.on('mediaMilestone', (milestone) => {
			if (this.earlyPump === entry && milestone === MediaMilestone.EARLY_DIALLED) {
				this.emit('connectMark', FluxerVoiceConnectMark.MEDIA_EARLY_DIALLED);
			}
		});
		pump.earlyConnect({
			quicUrl: early.quicUrl,
			quicTlsAuthentication: early.quicTlsAuthentication,
			voiceToken: this.options.token,
			binding: entry.binding,
			assets: this.options.assets,
			packetPriority: this.options.packetPriority,
		});
		this.emit('connectMark', FluxerVoiceConnectMark.MEDIA_EARLY_STARTED);
	}

	private takeEarlyPump(): Pump | null {
		const early = this.earlyPump;
		this.earlyPump = null;
		if (early == null) {
			return null;
		}
		if (early.identified) {
			return early.pump;
		}
		early.pump.destroy();
		return null;
	}

	private releaseEarlyPump(): void {
		const early = this.earlyPump;
		this.earlyPump = null;
		early?.pump.destroy();
	}

	close(): void {
		this.finish(null);
	}

	requestRejoin(): void {
		if (this.stateValue === FluxerVoiceSessionState.CLOSED) return;
		this.options.logger.warn('voice.fluxer_voice_media.stall_rejoin', {});
		this.rejoinAndFinish(FluxerVoiceOutcome.MEDIA_STALLED);
	}

	setMediaSinkWants(layers: ReadonlyArray<VoiceMediaSinkWantLayer>): void {
		this.sinkWants = layers;
		this.direct.setWants(layers, this.options.selfDeaf?.() ?? false);
		this.flushSinkWants();
	}

	setLocalPublished(source: FluxerVoicePublishSource, published: boolean): void {
		if (source === FluxerVoicePublishSource.MICROPHONE || this.stateValue === FluxerVoiceSessionState.CLOSED) {
			return;
		}
		if (published && this.receiveOnlyValue) {
			this.options.logger.warn('voice.fluxer_voice_publish.receive_only', {source});
			return;
		}
		if (published) {
			this.localPublished.add(source);
		} else {
			this.localPublished.delete(source);
		}
		this.flushVideoState();
		if (source === FluxerVoicePublishSource.SCREEN_AUDIO) {
			this.flushSpeaking();
		}
	}

	setMicrophoneSpeaking(speaking: boolean, priority: boolean): void {
		if (this.stateValue === FluxerVoiceSessionState.CLOSED) {
			return;
		}
		if (speaking && this.receiveOnlyValue) {
			return;
		}
		this.localSpeaking = speaking;
		this.localPriority = priority;
		this.flushSpeaking();
	}

	private openGateway(state: FluxerVoiceSessionState, measuredOpenMs: number | null = null): void {
		this.generation += 1;
		this.resumeCycle += 1;
		const generation = this.generation;
		const socket = this.options.gatewayFactory(this.ownerValue.endpoint);
		this.socket = socket;
		this.roster.abandonListing();
		this.setState(state);
		this.wireOwnerEvents(socket, generation);
		const current = (): boolean => generation === this.generation && this.socket === socket;
		socket.on('hello', (_intervalMs, earlyMedia) => current() && this.onHello(earlyMedia));
		socket.on('ready', (event) => current() && this.onReady(socket, event));
		socket.on('sessionDescription', (event) => current() && this.onSessionDescription(event));
		socket.on('qosNegotiationRefused', () => current() && this.onQosNegotiationRefused());
		socket.on('migrateNegotiationRefused', () => current() && this.onMigrateNegotiationRefused());
		const options = this.options;
		const early = this.earlyPump;
		const earlyMediaBinding =
			early != null && !early.identified && this.stateValue === FluxerVoiceSessionState.SIGNALLING
				? early.binding
				: null;
		if (early != null && earlyMediaBinding == null) {
			this.releaseEarlyPump();
		}
		socket.connect({
			serverId: options.serverId,
			channelId: options.channelId,
			daveGroupId: options.daveGroupId,
			videoSource: options.videoSource,
			userId: options.userId,
			sessionId: options.connectionId,
			token: this.ownerToken,
			video: options.streams.length > 0,
			streams: this.identifyStreams(),
			daveProtocolVersion: VOICE_DAVE_PROTOCOL_VERSION,
			mediaProtection: options.mediaProtection,
			nativeEngine: options.pumpCapabilities.native,
			earlyMediaBinding,
			qosLimits: decodeVoiceQosClaim(this.ownerToken) != null && this.qosRefusals === 0,
			migrate: this.ownerOffersMigrate(),
			direct: this.direct.enabled,
			grantDeadline: this.ownerGrantDeadline,
			measuredOpenMs,
			mediaRecoveryDeadlineMs:
				this.unrecoveredSince == null ? null : this.unrecoveredSince + FLUXER_VOICE_RECONNECT_WINDOW_MS,
		});
		if (early != null && earlyMediaBinding != null) {
			early.identified = true;
		}
	}

	private wireOwnerEvents(socket: VoiceGatewaySocket, generation: number): void {
		const owned = (): boolean => generation === this.generation && this.socket === socket;
		socket.on('sessionUpdate', (event) => owned() && this.onSessionUpdate(event));
		socket.on('daveControl', (message, delivery) => owned() && this.onDaveControl(socket, message, delivery));
		socket.on('ready', () => owned() && this.roster.beginListing());
		socket.on('clientsConnect', (event) => owned() && this.onClientsConnect(event));
		socket.on('clientDisconnect', (event) => owned() && this.onClientDisconnect(event));
		socket.on('clientFlags', () => owned() && this.settleListing());
		socket.on('clientPlatform', () => owned() && this.settleListing());
		socket.on('video', (event) => owned() && this.onVideo(event));
		socket.on('speaking', (event) => owned() && this.onSpeaking(event));
		socket.on('mediaSinkWants', (event) => owned() && this.onPublisherSinkWants(event));
		socket.on('mediaLimits', (limits) => owned() && this.onMediaLimits(limits));
		socket.on('mediaSinkState', (payload) => owned() && this.pump?.applyMediaSinkState(payload));
		socket.on('audioDtx', (enabled) => owned() && this.pump?.setAudioDtx(enabled));
		socket.on('resumed', () => owned() && this.onResumed());
		socket.on(
			'connectFailed',
			(attempts, conclusive, timedOut) => owned() && this.onConnectFailed(attempts, conclusive, timedOut),
		);
		socket.on('openStalled', (attempt) => owned() && this.checkVoiceServer(attempt));
		socket.on('ping', (rttMs) => owned() && this.emit('ping', rttMs));
		socket.on('stateChanged', (event) => owned() && this.onSocketStateChanged(event));
		socket.on('disconnect', (event) => owned() && this.onSocketDisconnect(event));
		socket.on('move', (move) => owned() && this.onMove(socket, move));
		socket.on('moveSwitch', (moveSwitch) => generation === this.generation && this.onMoveSwitch(socket, moveSwitch));
		socket.on('moved', () => generation === this.generation && this.onPathMoved(socket));
		socket.on('directPrepare', (prepare) => owned() && this.direct.onPrepare(prepare));
		socket.on('directOffer', (offer) => owned() && this.direct.onRemoteOffer(offer));
		socket.on('directCandidate', (candidate) => owned() && this.direct.onRemoteCandidate(candidate));
		socket.on('directSwitch', (directSwitch) => owned() && this.direct.onSwitch(directSwitch));
		socket.on('directEnd', (end) => owned() && this.direct.onEnd(end));
		socket.on('directIceServers', (servers) => owned() && this.direct.onIceServers(servers));
		socket.on('directGrant', (grant) => owned() && this.direct.onGrant(grant));
		socket.on('directAvailability', (availability) => owned() && this.direct.onAvailability(availability));
	}

	private ownerOffersMigrate(): boolean {
		if (this.migrateRefusals > 0) {
			return false;
		}
		if (this.ownerToken === this.options.token) {
			return this.migrateOffered;
		}
		const claim = decodeVoiceMigrateClaim(this.ownerToken);
		return claim?.kind === VoiceMigrateClaimKind.MOVE && claim.conn === this.options.connectionId;
	}

	private adoptOwnerToken(token: string): void {
		this.ownerToken = token;
		this.ownerGrantDeadline = voiceGrantDeadline(token, this.options.timers, null);
	}

	private moveIdentify(token: string, binding: string, move: VoiceIdentifyMove): VoiceIdentifyParams {
		const options = this.options;
		return {
			serverId: options.serverId,
			channelId: options.channelId,
			daveGroupId: options.daveGroupId,
			videoSource: options.videoSource,
			userId: options.userId,
			sessionId: options.connectionId,
			token,
			video: options.streams.length > 0,
			streams: this.identifyStreams(),
			daveProtocolVersion: VOICE_DAVE_PROTOCOL_VERSION,
			mediaProtection: options.mediaProtection,
			nativeEngine: options.pumpCapabilities.native,
			earlyMediaBinding: binding,
			qosLimits: decodeVoiceQosClaim(token) != null && this.qosRefusals === 0,
			migrate: true,
			direct: this.direct.enabled,
			grantDeadline: voiceGrantDeadline(token, options.timers, null),
			move,
		};
	}

	private moveTargetAdmitted(
		target: VoiceMoveTarget,
		moveId: string,
		...kinds: ReadonlyArray<VoiceMigrateClaimKind>
	): boolean {
		const claim = decodeVoiceMigrateClaim(target.token);
		return (
			target.nativeDesktop === this.options.pumpCapabilities.native &&
			claim != null &&
			kinds.includes(claim.kind) &&
			claim.moveId === moveId &&
			claim.conn === this.options.connectionId
		);
	}

	private onMove(socket: VoiceGatewaySocket, move: VoiceMove): void {
		switch (move.phase) {
			case VoiceMovePhase.PREPARE:
				this.startMove(socket, move.moveId, move.target, move.deadlineMs, move.reason);
				return;
			case VoiceMovePhase.STANDBY:
				this.holdStandby(move.moveId, move.target, move.deadlineMs, move.reason);
				return;
			case VoiceMovePhase.CANCEL:
				this.cancelActiveMove(move.moveId);
				return;
			case VoiceMovePhase.REDIRECT:
				this.followRedirect(socket, move.moveId, move.target, move.reason);
				return;
		}
	}

	private startMove(
		socket: VoiceGatewaySocket,
		moveId: string,
		target: VoiceMoveTarget,
		deadlineMs: number,
		reason: VoiceMoveReason,
	): void {
		if (this.move?.moveId === moveId) {
			return;
		}
		const from = this.ownerValue;
		const sourceServerId = from.serverId;
		if (
			this.move != null ||
			this.rescue != null ||
			this.pump == null ||
			this.localMedia == null ||
			this.stateValue !== FluxerVoiceSessionState.CONNECTED ||
			(!this.daveKeyed && this.roster.all.length > 0) ||
			sourceServerId == null ||
			!this.moveTargetAdmitted(target, moveId, VoiceMigrateClaimKind.MOVE)
		) {
			this.options.logger.warn('voice.fluxer_voice_move.refused', {reason, busy: this.move != null});
			socket.sendMoveStatus(failedMoveStatus(moveId, VoiceMoveFailure.REFUSED));
			return;
		}
		const now = this.options.timers.now();
		const generation = this.generation;
		const path = this.options.gatewayFactory(voiceMoveGatewayEndpoint(target.endpoint));
		const move: ActiveMove = {
			moveId,
			kind: VoiceIdentifyMoveKind.MOVE,
			target,
			reason,
			from,
			source: socket,
			socket: path,
			binding: createEarlyMediaBinding(),
			startedAt: now,
			deadlineAt: now + deadlineMs,
			phase: MovePhase.CONNECTING,
			deadlineTimer: null,
			ready: null,
			limits: null,
			lastStatus: null,
			payloadMismatches: 0,
			keyframeTracks: 0,
			tracksAsked: [],
			tracksSwitched: [],
			tracksDelivered: [],
			uplinkSwitched: [],
			sourceOpen: true,
		};
		this.move = move;
		this.options.logger.info('voice.fluxer_voice_move.started', {reason, deadlineMs});
		move.deadlineTimer = this.options.timers.setTimeout(() => {
			move.deadlineTimer = null;
			if (this.move === move && move.phase === MovePhase.CONNECTING) {
				this.abandonMove(move, VoiceMoveFailure.DEADLINE, false);
			}
		}, deadlineMs);
		this.wireOwnerEvents(path, generation);
		path.on('ready', (event) => this.move === move && this.onMoveReady(move, event));
		path.on('mediaLimits', (limits) => this.move === move && this.keepMoveLimits(move, limits));
		path.on('disconnect', (event) => this.move === move && this.onMovePathLost(move, event.code));
		path.on('stateChanged', (event) => {
			if (this.move === move && move.phase !== MovePhase.SWITCHED && event.next === VoiceSocketState.RECONNECTING) {
				this.abandonMove(move, VoiceMoveFailure.TRANSPORT, move.phase === MovePhase.BEGUN);
			}
		});
		voiceMoveProof(this.ownerToken, moveId).then(
			(proof) => {
				if (this.move !== move || generation !== this.generation) {
					return;
				}
				path.connect(
					this.moveIdentify(target.token, move.binding, {
						move_id: moveId,
						kind: VoiceIdentifyMoveKind.MOVE,
						source_server_id: sourceServerId,
						proof,
					}),
				);
			},
			() => {
				if (this.move === move) {
					this.abandonMove(move, VoiceMoveFailure.REFUSED, false);
				}
			},
		);
	}

	private onMoveReady(move: ActiveMove, ready: VoiceReadyEvent): void {
		const pump = this.pump;
		const assignment = this.localMedia;
		const remainingMs = Math.round(move.deadlineAt - this.options.timers.now());
		if (remainingMs <= 0) {
			this.abandonMove(move, VoiceMoveFailure.DEADLINE, false);
			return;
		}
		if (
			move.phase !== MovePhase.CONNECTING ||
			pump == null ||
			assignment == null ||
			ready.move == null ||
			!ready.migrate ||
			ready.transport.modes[0] !== VoiceTransportMode.QUIC_TLS_1_3 ||
			!sameAssignment(ready, assignment, this.options.videoSource)
		) {
			this.abandonMove(move, VoiceMoveFailure.REFUSED, false);
			return;
		}
		if (move.deadlineTimer != null) {
			this.options.timers.clearTimeout(move.deadlineTimer);
			move.deadlineTimer = null;
		}
		move.ready = ready;
		move.phase = MovePhase.BEGUN;
		move.socket.selectProtocolQuic({
			address: ready.transport.ip,
			port: ready.transport.quicPort,
			mode: VoiceTransportMode.QUIC_TLS_1_3,
			codecs: this.advertisedCodecs,
		});
		pump.beginMove({
			moveId: move.moveId,
			deadlineMs: remainingMs,
			quicUrl: ready.transport.url,
			quicTlsAuthentication: ready.transport.quicTlsAuthentication,
			voiceToken: move.target.token,
			binding: move.binding,
			nativeDesktop: move.target.nativeDesktop,
		});
		pump.bindMove(move.moveId, ready.move);
	}

	private keepMoveLimits(move: ActiveMove, limits: VoiceMediaLimits): void {
		if (move.phase !== MovePhase.CONNECTING && move.phase !== MovePhase.BEGUN) {
			return;
		}
		if (move.limits == null || limits.revision > move.limits.revision) {
			move.limits = limits;
		}
	}

	private onMovePathLost(move: ActiveMove, code: number): void {
		if (move.phase === MovePhase.SWITCHED) {
			return;
		}
		if (move.phase === MovePhase.BEGUN) {
			this.abandonMove(move, VoiceMoveFailure.TRANSPORT, true);
			return;
		}
		this.abandonMove(move, isFatalVoiceCloseCode(code) ? VoiceMoveFailure.REFUSED : VoiceMoveFailure.CONNECT, false);
	}

	private abandonMove(move: ActiveMove, failure: VoiceMoveFailure, coreHolds: boolean): void {
		if (this.move !== move || move.phase === MovePhase.SWITCHED) {
			return;
		}
		this.options.logger.warn('voice.fluxer_voice_move.abandoned', {failure, phase: move.phase});
		if (move.phase === MovePhase.BEGUN) {
			this.pump?.cancelMove(move.moveId);
		}
		if (!coreHolds) {
			const status = failedMoveStatus(move.moveId, failure);
			move.lastStatus = status;
			if (move.sourceOpen) {
				move.source.sendMoveStatus(status);
			}
			if (move.ready != null) {
				move.socket.sendMoveStatus(status);
			}
		}
		this.finishMove(move, FluxerVoiceMoveOutcome.FAILED, failure);
	}

	private cancelActiveMove(moveId: string): void {
		const move = this.move;
		if (move == null || move.moveId !== moveId) {
			return;
		}
		if (move.phase === MovePhase.BEGUN) {
			this.pump?.cancelMove(moveId);
			return;
		}
		if (move.phase === MovePhase.CONNECTING) {
			this.abandonMove(move, VoiceMoveFailure.CANCELLED, false);
		}
	}

	private onMoveSwitch(socket: VoiceGatewaySocket, moveSwitch: VoiceMoveSwitch): void {
		const move = this.move;
		if (move == null || move.moveId !== moveSwitch.moveId) {
			this.options.logger.info('voice.fluxer_voice_move_switch.ignored', {kind: moveSwitch.kind});
			return;
		}
		if (moveSwitch.kind === 'signalling') {
			if (socket !== move.source || move.phase !== MovePhase.BEGUN) {
				return;
			}
			this.switchToTarget(move, moveSwitch.lastSeq);
			return;
		}
		if (socket !== move.socket || move.phase !== MovePhase.SWITCHED) {
			return;
		}
		move.keyframeTracks += moveSwitch.tracks.filter((track) => track.mode === VoiceMoveSwitchMode.KEYFRAME).length;
		const atMs = this.moveElapsedMs(move);
		for (const track of moveSwitch.tracks) {
			move.tracksSwitched.push({ssrc: track.ssrc, atMs});
		}
		this.pump?.switchMoveTracks(
			move.moveId,
			moveSwitch.tracks.map((track) => ({
				ssrc: track.ssrc,
				firstSeq: track.firstSeq,
				keyframe: track.mode === VoiceMoveSwitchMode.KEYFRAME,
			})),
		);
	}

	private switchToTarget(move: ActiveMove, lastSeq: number | null): void {
		move.phase = MovePhase.SWITCHED;
		this.pump?.switchMoveSignalling(move.moveId, lastSeq ?? Math.max(0, move.source.lastSequence));
		this.promoteMove(move, lastSeq);
	}

	private promoteMove(move: ActiveMove, lastSeq: number | null): void {
		const target = move.target;
		this.socket = move.socket;
		this.ownerValue = {
			endpoint: voiceMoveGatewayEndpoint(target.endpoint),
			serverId: target.serverId,
			regionId: target.regionId,
		};
		this.adoptOwnerToken(target.token);
		this.releaseStandbyOnOwner();
		if (move.ready != null) {
			this.qosNegotiated = move.ready.qosLimits;
			this.adoptQosVersion(move.ready.qosVersion);
		}
		move.socket.adoptMovedSession();
		move.socket.continueSequenceAfter(lastSeq);
		this.sentAckKey = null;
		this.limitsAck = null;
		this.pendingAck = null;
		const limits = move.limits;
		move.limits = null;
		if (limits != null) {
			this.mediaLimits = null;
			this.onMediaLimits(limits);
		} else {
			this.emitQualityLimits();
		}
		this.sentSpeakingFlags = null;
		this.sentSoundshareFlags = null;
		this.flushSpeaking();
		this.sentSinkWants = null;
		this.flushSinkWants();
		this.flushAck();
		this.flushReceiveBudget();
		this.direct.resend(true);
	}

	private onPumpMove(event: PumpMoveEvent): void {
		switch (event.kind) {
			case MediaPumpEventKind.MOVE_STATUS:
				this.onMoveStatus(event);
				return;
			case MediaPumpEventKind.MOVE_REQUEST_TRACKS: {
				const move = this.pumpMove(event.moveId);
				if (move == null) {
					return;
				}
				move.tracksAsked.push(...event.ssrcs);
				for (let start = 0; start < event.ssrcs.length; start += VOICE_MOVE_TRACKS_MAX) {
					move.socket.sendMoveTracks(move.moveId, event.ssrcs.slice(start, start + VOICE_MOVE_TRACKS_MAX));
				}
				return;
			}
			case MediaPumpEventKind.MOVE_PAYLOAD_MISMATCH:
				if (this.move != null) {
					this.move.payloadMismatches += 1;
				}
				this.options.logger.warn('voice.fluxer_voice_move.payload_mismatch', {video: event.video});
				return;
			case MediaPumpEventKind.MOVE_SOURCE_SWITCHED: {
				const move = this.activeMove();
				if (move != null) {
					move.tracksDelivered.push({ssrc: event.ssrc, atMs: this.moveElapsedMs(move)});
				}
				return;
			}
			case MediaPumpEventKind.MOVE_UPLINK_SWITCHED: {
				const move = this.activeMove();
				if (move != null) {
					move.uplinkSwitched.push({track: event.track, atMs: this.moveElapsedMs(move)});
				}
				return;
			}
			case MediaPumpEventKind.MOVE_COMPLETED: {
				const move = this.pumpMove(event.moveId);
				if (move != null) {
					this.completeMove(move);
				}
				return;
			}
			case MediaPumpEventKind.MOVE_ABORTED: {
				const move = this.pumpMove(event.moveId);
				if (move != null && move.phase === MovePhase.BEGUN) {
					this.finishMove(
						move,
						FluxerVoiceMoveOutcome.FAILED,
						isVoiceMoveFailure(event.reason) ? event.reason : VoiceMoveFailure.TRANSPORT,
					);
				}
				return;
			}
			case MediaPumpEventKind.MOVE_DETACHED:
				this.startRescue();
				return;
			case MediaPumpEventKind.MOVE_REATTACHED:
				this.completeRescue();
				return;
			case MediaPumpEventKind.MOVE_REFUSED: {
				this.options.logger.warn('voice.fluxer_voice_move.pump_refused', {error: event.error});
				const move = this.pumpMove(event.moveId);
				if (move != null && move.phase === MovePhase.BEGUN) {
					this.abandonMove(move, VoiceMoveFailure.REFUSED, false);
				}
				return;
			}
		}
	}

	private onMoveStatus(event: Extract<PumpMoveEvent, {readonly kind: typeof MediaPumpEventKind.MOVE_STATUS}>): void {
		const status = moveStatusOf(event);
		if (status == null) {
			this.options.logger.warn('voice.fluxer_voice_move_status.invalid', {state: event.state});
			return;
		}
		const move = this.move;
		if (move != null && move.moveId === status.moveId) {
			move.lastStatus = status;
			if (move.sourceOpen) {
				move.source.sendMoveStatus(status);
			}
			if (move.ready != null && move.socket !== move.source) {
				move.socket.sendMoveStatus(status);
			}
			return;
		}
		this.socket?.sendMoveStatus(status);
		const recording = this.recording;
		if (recording != null && recording.move.moveId === status.moveId) {
			recording.move.lastStatus = status;
			if (status.state === VoiceMoveStatusState.CUT || status.state === VoiceMoveStatusState.FAILED) {
				this.flushRecording();
			}
		}
	}

	private activeMove(): ActiveMove | null {
		const move = this.move;
		return move != null && (move.phase === MovePhase.BEGUN || move.phase === MovePhase.SWITCHED) ? move : null;
	}

	private pumpMove(moveId: string): ActiveMove | null {
		const move = this.activeMove();
		return move?.moveId === moveId ? move : null;
	}

	private moveElapsedMs(move: ActiveMove): number {
		return Math.max(0, Math.round(this.options.timers.now() - move.startedAt));
	}

	private completeMove(move: ActiveMove): void {
		if (move.phase !== MovePhase.SWITCHED) {
			move.phase = MovePhase.SWITCHED;
			this.promoteMove(move, null);
		}
		this.finishMove(move, FluxerVoiceMoveOutcome.CUT, null);
		this.emit('ownerChanged', this.ownerValue);
	}

	private finishMove(move: ActiveMove, outcome: FluxerVoiceMoveOutcome, failure: VoiceMoveFailure | null): void {
		if (this.move === move) {
			this.move = null;
		}
		if (move.deadlineTimer != null) {
			this.options.timers.clearTimeout(move.deadlineTimer);
			move.deadlineTimer = null;
		}
		const cut = outcome === FluxerVoiceMoveOutcome.CUT;
		const retired = cut ? move.source : move.socket;
		move.sourceOpen = false;
		if (retired !== this.socket) {
			retired.destroy(cut ? VoiceSocketCloseIntent.MOVED : VoiceSocketCloseIntent.LEAVE);
		}
		this.options.logger.info('voice.fluxer_voice_move.finished', {outcome, failure});
		this.flushRecording();
		const terminal =
			move.lastStatus?.state === VoiceMoveStatusState.CUT || move.lastStatus?.state === VoiceMoveStatusState.FAILED;
		const finished = this.options.timers.now();
		if (terminal) {
			this.emitMoveRecord(move, outcome, failure, finished);
			return;
		}
		const timer = this.options.timers.setTimeout(() => {
			if (this.recording?.timer === timer) {
				this.flushRecording();
			}
		}, VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS);
		this.recording = {move, outcome, failure, finished, timer};
	}

	private flushRecording(): void {
		const recording = this.recording;
		if (recording == null) {
			return;
		}
		this.recording = null;
		this.options.timers.clearTimeout(recording.timer);
		this.emitMoveRecord(recording.move, recording.outcome, recording.failure, recording.finished);
	}

	private emitMoveRecord(
		move: ActiveMove,
		outcome: FluxerVoiceMoveOutcome,
		failure: VoiceMoveFailure | null,
		finished: number,
	): void {
		const status = move.lastStatus;
		this.emit('moveRecorded', {
			moveId: move.moveId,
			kind: FluxerVoiceMoveKind.MOVE,
			reason: move.reason,
			fromServerId: move.from.serverId,
			toServerId: move.target.serverId,
			fromRegionId: move.from.regionId,
			toRegionId: move.target.regionId,
			startedAt: move.startedAt,
			durationMs: Math.max(0, Math.round(finished - move.startedAt)),
			outcome,
			failure: outcome === FluxerVoiceMoveOutcome.CUT ? null : (failure ?? status?.reason ?? null),
			gapAudioMs: status?.gapAudioMs ?? null,
			gapVideoMs: status?.gapVideoMs ?? null,
			overlapMs: status?.overlapMs ?? null,
			rttMs: status?.rttMs ?? null,
			payloadMismatches: move.payloadMismatches,
			keyframeTracks: move.keyframeTracks,
			tracksAsked: move.tracksAsked,
			tracksSwitched: move.tracksSwitched,
			tracksDelivered: move.tracksDelivered,
			uplinkSwitched: move.uplinkSwitched,
		});
	}

	private holdStandby(moveId: string, target: VoiceMoveTarget, deadlineMs: number, reason: VoiceMoveReason): void {
		const pump = this.pump;
		if (
			pump == null ||
			target.serverId === this.ownerValue.serverId ||
			!this.moveTargetAdmitted(target, moveId, VoiceMigrateClaimKind.RESCUE)
		) {
			this.options.logger.warn('voice.fluxer_voice_standby.refused', {reason});
			return;
		}
		this.clearStandby(false);
		const binding = createEarlyMediaBinding();
		const timer = this.options.timers.setTimeout(() => {
			if (this.standby?.timer === timer) {
				this.clearStandby(true);
			}
		}, deadlineMs);
		this.standby = {moveId, target, reason, binding, timer};
		pump.setStandby({quicUrl: null, quicTlsAuthentication: null, voiceToken: target.token, binding});
	}

	private releaseStandbyOnOwner(): void {
		if (this.standby != null && this.standby.target.serverId === this.ownerValue.serverId) {
			this.clearStandby(true);
		}
	}

	private clearStandby(release: boolean): void {
		const standby = this.standby;
		if (standby == null) {
			return;
		}
		this.standby = null;
		this.options.timers.clearTimeout(standby.timer);
		if (release && this.rescue == null) {
			this.pump?.setStandby(null);
		}
	}

	private startRescue(): void {
		const standby = this.standby;
		const from = this.ownerValue;
		const sourceServerId = from.serverId;
		if (standby == null || this.rescue != null || sourceServerId == null) {
			return;
		}
		const move = this.move;
		if (move != null && move.phase !== MovePhase.SWITCHED) {
			this.abandonMove(move, VoiceMoveFailure.TRANSPORT, move.phase === MovePhase.BEGUN);
		}
		const generation = this.generation;
		const socket = this.options.gatewayFactory(voiceMoveGatewayEndpoint(standby.target.endpoint));
		const rescue: ActiveRescue = {standby, from, socket, startedAt: this.options.timers.now(), attached: false};
		this.rescue = rescue;
		this.options.logger.info('voice.fluxer_voice_rescue.started', {reason: standby.reason});
		this.wireOwnerEvents(socket, generation);
		socket.on('ready', (event) => this.rescue === rescue && this.onRescueReady(rescue, event));
		socket.on('disconnect', () => this.rescue === rescue && !rescue.attached && this.failRescue(rescue));
		voiceMoveProof(this.ownerToken, standby.moveId).then(
			(proof) => {
				if (this.rescue !== rescue || generation !== this.generation) {
					return;
				}
				socket.connect(
					this.moveIdentify(standby.target.token, standby.binding, {
						move_id: standby.moveId,
						kind: VoiceIdentifyMoveKind.RESCUE,
						source_server_id: sourceServerId,
						proof,
					}),
				);
			},
			() => {
				if (this.rescue === rescue) {
					this.failRescue(rescue);
				}
			},
		);
	}

	private onRescueReady(rescue: ActiveRescue, ready: VoiceReadyEvent): void {
		const pump = this.pump;
		const assignment = this.localMedia;
		if (
			pump == null ||
			assignment == null ||
			ready.move?.bound !== true ||
			!ready.migrate ||
			ready.transport.modes[0] !== VoiceTransportMode.QUIC_TLS_1_3 ||
			!sameAssignment(ready, assignment, this.options.videoSource)
		) {
			this.failRescue(rescue);
			return;
		}
		const {standby, socket} = rescue;
		socket.selectProtocolQuic({
			address: ready.transport.ip,
			port: ready.transport.quicPort,
			mode: VoiceTransportMode.QUIC_TLS_1_3,
			codecs: this.advertisedCodecs,
		});
		pump.setStandby({
			quicUrl: ready.transport.url,
			quicTlsAuthentication: ready.transport.quicTlsAuthentication,
			voiceToken: standby.target.token,
			binding: standby.binding,
		});
		rescue.attached = true;
		const previous = this.socket;
		this.socket = socket;
		socket.adoptMovedSession();
		this.ownerValue = {
			endpoint: voiceMoveGatewayEndpoint(standby.target.endpoint),
			serverId: standby.target.serverId,
			regionId: standby.target.regionId,
		};
		this.adoptOwnerToken(standby.target.token);
		this.qosNegotiated = ready.qosLimits;
		this.adoptQosVersion(ready.qosVersion);
		this.clearStandby(false);
		if (previous != null && previous !== socket) {
			previous.destroy(VoiceSocketCloseIntent.MOVED);
		}
		this.sentAckKey = null;
		this.limitsAck = null;
		this.pendingAck = null;
		this.mediaLimits = null;
		this.emitQualityLimits();
		this.sentSinkWants = null;
		this.sentSpeakingFlags = null;
		this.sentSoundshareFlags = null;
		this.flushSinkWants();
		this.flushSpeaking();
		this.flushAck();
		this.flushReceiveBudget();
		this.direct.resend(true);
	}

	private completeRescue(): void {
		const rescue = this.rescue;
		if (rescue == null || !rescue.attached) {
			return;
		}
		this.rescue = null;
		this.emitRescueRecord(rescue, FluxerVoiceMoveOutcome.RESCUED, null);
		this.emit('ownerChanged', this.ownerValue);
	}

	private failRescue(rescue: ActiveRescue): void {
		if (this.rescue !== rescue) {
			return;
		}
		this.rescue = null;
		this.options.logger.warn('voice.fluxer_voice_rescue.failed', {attached: rescue.attached});
		if (rescue.socket !== this.socket) {
			rescue.socket.destroy(VoiceSocketCloseIntent.LEAVE);
		}
		this.emitRescueRecord(rescue, FluxerVoiceMoveOutcome.FAILED, VoiceMoveFailure.CONNECT);
	}

	private emitRescueRecord(
		rescue: ActiveRescue,
		outcome: FluxerVoiceMoveOutcome,
		failure: VoiceMoveFailure | null,
	): void {
		const {standby, from} = rescue;
		this.emit('moveRecorded', {
			moveId: standby.moveId,
			kind: FluxerVoiceMoveKind.RESCUE,
			reason: standby.reason,
			fromServerId: from.serverId,
			toServerId: standby.target.serverId,
			fromRegionId: from.regionId,
			toRegionId: standby.target.regionId,
			startedAt: rescue.startedAt,
			durationMs: Math.max(0, Math.round(this.options.timers.now() - rescue.startedAt)),
			outcome,
			failure,
			gapAudioMs: null,
			gapVideoMs: null,
			overlapMs: null,
			rttMs: null,
			payloadMismatches: 0,
			keyframeTracks: 0,
			tracksAsked: [],
			tracksSwitched: [],
			tracksDelivered: [],
			uplinkSwitched: [],
		});
	}

	private followRedirect(
		socket: VoiceGatewaySocket,
		moveId: string,
		target: VoiceMoveTarget,
		reason: VoiceMoveReason,
	): void {
		const move = this.move;
		if (move != null && move.target.serverId === target.serverId && move.phase === MovePhase.BEGUN) {
			this.switchToTarget(move, null);
			return;
		}
		if (move != null && move.phase === MovePhase.SWITCHED) {
			return;
		}
		if (!this.moveTargetAdmitted(target, moveId, VoiceMigrateClaimKind.MOVE, VoiceMigrateClaimKind.RESCUE)) {
			this.options.logger.warn('voice.fluxer_voice_redirect.refused', {reason});
			return;
		}
		if (move != null) {
			this.abandonMove(move, VoiceMoveFailure.TRANSPORT, move.phase === MovePhase.BEGUN);
		}
		const from = this.ownerValue;
		const now = this.options.timers.now();
		this.ownerValue = {
			endpoint: voiceMoveGatewayEndpoint(target.endpoint),
			serverId: target.serverId,
			regionId: target.regionId,
		};
		this.adoptOwnerToken(target.token);
		this.releaseStandbyOnOwner();
		this.options.logger.info('voice.fluxer_voice_move.redirected', {reason});
		socket.redirect(this.ownerValue.endpoint, target.token, this.ownerGrantDeadline);
		this.emit('moveRecorded', {
			moveId,
			kind: FluxerVoiceMoveKind.REDIRECT,
			reason,
			fromServerId: from.serverId,
			toServerId: target.serverId,
			fromRegionId: from.regionId,
			toRegionId: target.regionId,
			startedAt: now,
			durationMs: 0,
			outcome: FluxerVoiceMoveOutcome.REDIRECTED,
			failure: null,
			gapAudioMs: null,
			gapVideoMs: null,
			overlapMs: null,
			rttMs: null,
			payloadMismatches: 0,
			keyframeTracks: 0,
			tracksAsked: [],
			tracksSwitched: [],
			tracksDelivered: [],
			uplinkSwitched: [],
		});
		this.emit('ownerChanged', this.ownerValue);
	}

	private onPathMoved(socket: VoiceGatewaySocket): void {
		const move = this.move;
		if (move != null && socket === move.source) {
			move.sourceOpen = false;
			if (move.phase === MovePhase.BEGUN) {
				this.switchToTarget(move, null);
			}
			if (this.socket !== socket) {
				socket.destroy(VoiceSocketCloseIntent.MOVED);
			}
			return;
		}
		if (socket !== this.socket) {
			socket.destroy(VoiceSocketCloseIntent.MOVED);
			return;
		}
		this.options.logger.warn('voice.fluxer_voice_owner_path.moved');
		this.transportDropped();
	}

	private endMoves(): void {
		const move = this.move;
		this.move = null;
		if (move != null) {
			if (move.deadlineTimer != null) {
				this.options.timers.clearTimeout(move.deadlineTimer);
			}
			if (move.source !== this.socket) {
				move.source.destroy(VoiceSocketCloseIntent.MOVED);
			}
			if (move.socket !== this.socket) {
				move.socket.destroy(VoiceSocketCloseIntent.LEAVE);
			}
		}
		const rescue = this.rescue;
		this.rescue = null;
		if (rescue != null && rescue.socket !== this.socket) {
			rescue.socket.destroy(VoiceSocketCloseIntent.LEAVE);
		}
		this.flushRecording();
		this.clearStandby(false);
	}

	private onHello(earlyMedia: boolean): void {
		if (!earlyMedia) {
			this.releaseEarlyPump();
		}
		this.emit('handshake');
		this.emit('connectMark', FluxerVoiceConnectMark.SIGNALLING_OPEN);
	}

	private onReady(socket: VoiceGatewaySocket, ready: VoiceReadyEvent): void {
		this.emit('connectMark', FluxerVoiceConnectMark.READY);
		const transport = ready.transport;
		const mode = transport.modes[0];
		if (mode !== VoiceTransportMode.QUIC_TLS_1_3) {
			this.options.logger.warn('voice.fluxer_voice_ready_mode.rejected', {mode});
			this.finish(FluxerVoiceOutcome.TRANSPORT_LOST);
			return;
		}
		const localMedia = localMediaAssignment(ready, this.options.videoSource);
		if (localMedia == null) {
			this.options.logger.warn('voice.fluxer_voice_ready_streams.rejected', {streams: ready.streams.length});
			this.finish(FluxerVoiceOutcome.TRANSPORT_LOST);
			return;
		}
		this.releasePump();
		this.sentSpeakingFlags = 0;
		this.sentSoundshareFlags = 0;
		this.sentSinkWants = [];
		this.localMedia = localMedia;
		this.screenOnMainValue = this.options.videoSource === VoiceVideoSource.CAMERA && localMedia.screen.length > 0;
		this.inactiveLayers = localMedia.inactive;
		this.qosNegotiated = ready.qosLimits;
		this.setMigrateNegotiated(ready.migrate);
		this.setState(FluxerVoiceSessionState.TRANSPORT);
		const generation = this.generation;
		const pump = this.takeEarlyPump() ?? this.options.createMediaPump();
		this.pump = pump;
		this.pumpQosVersion = 0;
		this.adoptQosVersion(ready.qosVersion);
		pump.on('disconnected', (reason) => {
			if (generation === this.generation && pump === this.pump) {
				this.onMediaEnded(reason);
			}
		});
		pump.on('dave', (event) => {
			if (generation === this.generation && pump === this.pump) {
				this.onPumpDave(event);
			}
		});
		pump.on('move', (event) => {
			if (generation === this.generation && pump === this.pump) {
				this.onPumpMove(event);
			}
		});
		pump.on('direct', (event) => {
			if (generation === this.generation && pump === this.pump) {
				this.direct.onPumpEvent(pump, event);
			}
		});
		pump.on('cameraBackup', (codecGeneration, active) => {
			if (generation === this.generation && pump === this.pump) {
				this.onCameraBackup(codecGeneration, active);
			}
		});
		pump.on('mediaMilestone', (milestone, family) => {
			if (generation === this.generation && pump === this.pump) {
				this.onMediaMilestone(milestone, family);
			}
		});
		pump.on('stats', (stats) => {
			if (
				generation === this.generation &&
				pump === this.pump &&
				this.move == null &&
				this.rescue == null &&
				this.stateValue === FluxerVoiceSessionState.CONNECTED
			) {
				this.socket?.observeMediaRtt(stats.session.pathRttMs);
			}
		});
		pump.on('limitsAck', (ack) => {
			if (generation === this.generation && pump === this.pump) {
				this.onLimitsAck(ack);
			}
		});
		pump.on('receiveReports', (reports) => {
			if (generation === this.generation && pump === this.pump) {
				this.onReceiveReports(reports);
			}
		});
		pump.watchReceiveBudget({
			budget: (budget) => {
				if (generation === this.generation && pump === this.pump) {
					this.onReceiveBudget(budget);
				}
			},
			sinks: (_revision, sinks) => {
				if (generation === this.generation && pump === this.pump) {
					this.onRemoteVideoSinks(sinks);
				}
			},
		});
		pump.on('remoteVideoRefused', (key, track, maxPixelCount) => {
			if (generation === this.generation && pump === this.pump) {
				this.onRemoteVideoRefused(key, track, maxPixelCount);
			}
		});
		pump.on('remoteVideoRestored', (key, track) => {
			if (generation === this.generation && pump === this.pump) {
				this.onRemoteVideoRestored(key, track);
			}
		});
		const options = this.options;
		const connected = pump.connect({
			quicUrl: transport.url,
			connectToken: transport.connectToken,
			localKey: {userId: options.userId, sessionId: options.connectionId},
			identityOwnerKey: options.identityOwnerKey,
			identityPersistence: this.transportProtected ? DAVEIdentityPersistence.EPHEMERAL : options.identityPersistence,
			staticClientSessionId: this.transportProtected ? null : options.staticClientSessionId,
			quicTlsAuthentication: transport.quicTlsAuthentication,
			mediaCapabilities: ready.mediaCapabilities,
			localSsrcs: localMedia.ssrcs,
			localGrants: localMedia.grants,
			assets: options.assets,
			mediaProtection: options.mediaProtection,
			receiveOnly: this.receiveOnlyValue,
			publishGeneration: this.publishGenerationValue,
			packetPriority: options.packetPriority,
			selfDeaf: options.selfDeaf?.() ?? false,
		});
		pump.setAudioDtx(this.socket?.audioDtxEnabled === true);
		const opened = pump.sessionOpened();
		this.pumpSession = opened;
		opened.then(
			() => {
				if (generation === this.generation && pump === this.pump) {
					this.emit('connectMark', FluxerVoiceConnectMark.MEDIA_SESSION_OPENED);
				}
			},
			() => {},
		);
		const known = this.roster.all;
		if (known.length > 0) {
			this.applyToPump((ready) => ready.recognizeParticipants(known.map((participant) => participant.key)));
		}
		for (const participant of known) {
			this.applyToPump((ready) => ready.setParticipantSsrcs(participant.key, participantSsrcs(participant)));
		}
		connected.then(
			() => {
				if (generation === this.generation && pump === this.pump) {
					this.emit('connectMark', FluxerVoiceConnectMark.MEDIA_CONNECTED);
					this.mediaConnected = true;
					this.mediaReached = true;
					this.completeConnection();
				}
			},
			(error: unknown) => {
				if (generation !== this.generation || pump !== this.pump) {
					return;
				}
				this.options.logger.warn('voice.fluxer_voice_media_connect.failed', {
					errorType: getErrorDiagnosticType(error),
				});
				this.onMediaEnded(error instanceof FluxerVoiceMediaConnectError ? error.reason : EngineDisconnectReason.ERROR);
			},
		);
		socket.selectProtocolQuic({
			address: transport.ip,
			port: transport.quicPort,
			mode,
			codecs: this.advertisedCodecs,
		});
		this.flushSinkWants();
		this.flushRemoteVideoGrants();
		this.emitQualityLimits();
	}

	private onMigrateNegotiationRefused(): void {
		this.migrateRefusals += 1;
		this.options.logger.warn('voice.fluxer_voice_migrate_negotiation.refused', {refusals: this.migrateRefusals});
	}

	private setMigrateNegotiated(negotiated: boolean): void {
		if (negotiated === this.migrateNegotiatedValue) {
			return;
		}
		this.migrateNegotiatedValue = negotiated;
		this.emit('migrateNegotiated', negotiated);
	}

	private onQosNegotiationRefused(): void {
		this.qosRefusals += 1;
		this.emit('qosNegotiationRefused', this.qosRefusals);
	}

	private onMediaLimits(limits: VoiceMediaLimits): void {
		const assignment = this.localMedia;
		const pump = this.pump;
		if (!this.qosNegotiated || assignment == null || pump == null) {
			return;
		}
		if (this.mediaLimits != null && limits.revision <= this.mediaLimits.revision) {
			this.options.logger.info('voice.fluxer_voice_media_limits.stale', {revision: limits.revision});
			return;
		}
		const applied = applyMediaLimits(assignment.ssrcs, assignment.grants, limits);
		const framerates = this.grantedFramerates();
		this.mediaLimits = limits;
		this.inactiveLayers = applied.inactive;
		this.localMedia = {...assignment, grants: applied.grants};
		this.pendingAck = null;
		pump.replaceMediaLimits(applied.pump);
		this.syncAttest(pump, limits.attest);
		if (!sameFramerates(framerates, this.grantedFramerates())) {
			this.emit('localGrantsChanged');
		}
		this.emitQualityLimits();
		this.flushAck();
		this.flushVideoState();
	}

	private grantedFramerates(): ReadonlyArray<number | null> {
		return [
			this.grantedFramerate(FluxerVoicePublishSource.CAMERA),
			this.grantedFramerate(FluxerVoicePublishSource.SCREEN),
		];
	}

	private syncAttest(pump: FluxerVoiceSessionPump, attest: VoiceMediaLimitAttest | null): void {
		const previous = this.attest;
		this.attest = attest;
		if (previous?.intervalMs === attest?.intervalMs && sameSsrcs(previous?.ssrcs ?? [], attest?.ssrcs ?? [])) {
			return;
		}
		pump.requestReceiveReports(attest?.ssrcs ?? [], attest?.intervalMs ?? 0);
	}

	private onLimitsAck(ack: PumpLimitsAck): void {
		const revision = this.mediaLimits?.revision ?? null;
		if (revision == null || ack.revision !== revision) {
			return;
		}
		this.limitsAck = ack;
		this.emitQualityLimits();
		if (limitsAckKey(ack) !== this.sentAckKey) {
			this.pendingAck = ack;
			this.flushAck();
		} else {
			this.pendingAck = null;
		}
	}

	private flushAck(): void {
		const ack = this.pendingAck;
		const socket = this.socket;
		if (ack == null || socket == null || this.ackTimer != null) {
			return;
		}
		if (
			socket.sendMediaLimitsAck({
				revision: ack.revision,
				applied: ack.applied,
				layers: ack.layers.map((layer) => ({
					ssrc: layer.ssrc,
					width: layer.width,
					height: layer.height,
					framerate: layer.framerate,
					bitrate: layer.bitrateBps,
				})),
			})
		) {
			this.sentAckKey = limitsAckKey(ack);
			this.pendingAck = null;
			return;
		}
		const generation = this.generation;
		this.ackTimer = this.options.timers.setTimeout(() => {
			this.ackTimer = null;
			if (generation === this.generation) {
				this.flushAck();
			}
		}, VOICE_QOS_ACK_INTERVAL_MS);
	}

	private clearAckTimer(): void {
		if (this.ackTimer != null) {
			this.options.timers.clearTimeout(this.ackTimer);
			this.ackTimer = null;
		}
	}

	private onReceiveReports(reports: ReadonlyArray<PumpReceiveReport>): void {
		const attest = this.attest;
		const socket = this.socket;
		if (attest == null || socket == null) {
			return;
		}
		const requested = new Set(attest.ssrcs);
		const wanted = reports.filter((report) => requested.has(report.ssrc));
		if (wanted.length > 0 && socket.sendMediaReceiveReport(wanted, this.cappedReceiveBudget())) {
			this.receiveReportSent();
		}
	}

	private adoptQosVersion(version: number): void {
		this.receiveReportSentAt = null;
		this.clearReceiveBudgetTimer();
		this.setRemoteVideoSinks([]);
		const pump = this.pump;
		if (pump == null || (version === this.pumpQosVersion && !voiceQosReceiveBudgetNegotiated(version))) {
			return;
		}
		this.pumpQosVersion = version;
		pump.setQosVersion(version);
	}

	private onReceiveBudget(budget: PumpReceiveBudget): void {
		this.receiveBudget = budget;
		this.receiveBudgetPending = true;
		this.flushReceiveBudget();
	}

	setLiveVideoCap(cap: number | null): void {
		const next = cap == null || !Number.isFinite(cap) ? null : Math.max(1, Math.floor(cap));
		if (next === this.liveVideoCap) {
			return;
		}
		this.liveVideoCap = next;
		if (this.receiveBudget != null) {
			this.receiveBudgetPending = true;
			this.flushReceiveBudget();
		}
	}

	get receiveLiveVideos(): number | null {
		return this.cappedReceiveBudget()?.maxLiveVideos ?? this.liveVideoCap;
	}

	private cappedReceiveBudget(): PumpReceiveBudget | null {
		const budget = this.receiveBudget;
		const cap = this.liveVideoCap;
		if (budget == null || cap == null || budget.maxLiveVideos <= cap) {
			return budget;
		}
		return {...budget, maxLiveVideos: cap};
	}

	private flushReceiveBudget(): void {
		const budget = this.cappedReceiveBudget();
		const socket = this.socket;
		if (!this.receiveBudgetPending || budget == null || socket == null || this.receiveBudgetTimer != null) {
			return;
		}
		const sentAt = this.receiveReportSentAt;
		const wait = sentAt == null ? 0 : sentAt + VOICE_QOS_RECEIVE_BUDGET_REPORT_INTERVAL_MS - this.options.timers.now();
		if (wait > 0) {
			const generation = this.generation;
			this.receiveBudgetTimer = this.options.timers.setTimeout(() => {
				this.receiveBudgetTimer = null;
				if (generation === this.generation) {
					this.flushReceiveBudget();
				}
			}, wait);
			return;
		}
		if (socket.sendMediaReceiveReport([], budget)) {
			this.receiveReportSent();
		}
	}

	private receiveReportSent(): void {
		this.receiveReportSentAt = this.options.timers.now();
		this.receiveBudgetPending = false;
		this.clearReceiveBudgetTimer();
	}

	private clearReceiveBudgetTimer(): void {
		if (this.receiveBudgetTimer != null) {
			this.options.timers.clearTimeout(this.receiveBudgetTimer);
			this.receiveBudgetTimer = null;
		}
	}

	private onRemoteVideoSinks(sinks: ReadonlyArray<PumpRemoteVideoSink>): void {
		this.setRemoteVideoSinks(
			sinks.map((sink) => ({
				key: sink.key,
				track: sink.track,
				paused: sink.state === RemoteVideoSinkState.PAUSED,
			})),
		);
	}

	private setRemoteVideoSinks(sinks: ReadonlyArray<FluxerVoiceRemoteVideoSink>): void {
		if (sinks.length === 0 && this.remoteVideoSinkStates.size === 0) {
			return;
		}
		this.remoteVideoSinkStates = new Map(sinks.map((sink) => [remoteTrackKey(sink.key, sink.track), sink]));
		this.emit('remoteVideoSinks', sinks);
	}

	remoteVideoPaused(key: ParticipantKey, track: VideoTrack): boolean {
		return this.remoteVideoSinkStates.get(remoteTrackKey(key, track))?.paused === true;
	}

	private onRemoteVideoRefused(key: ParticipantKey, track: VideoTrack, maxPixelCount: number): void {
		const id = remoteTrackKey(key, track);
		if (this.remoteVideoCaps.get(id) === maxPixelCount) {
			return;
		}
		this.options.logger.warn('voice.fluxer_voice_remote_video.over_grant', {track});
		this.remoteVideoCaps.set(id, maxPixelCount);
		this.flushSinkWants();
	}

	private onRemoteVideoRestored(key: ParticipantKey, track: VideoTrack): void {
		if (this.remoteVideoCaps.delete(remoteTrackKey(key, track))) {
			this.flushSinkWants();
		}
	}

	private onPublisherSinkWants(event: VoiceMediaSinkWantsEvent): void {
		const assignment = this.localMedia;
		const pump = this.pump;
		if (assignment == null || pump == null) {
			return;
		}
		const own = new Map(
			assignment.ssrcs.flatMap((entry) =>
				entry.kind.kind === 'video' ? [[entry.ssrc, entry.kind.track] as const] : [],
			),
		);
		const merged = mergeSinkWants(this.publisherWants, event, own);
		this.publisherWants = merged;
		const wants = [...merged.values()];
		this.applyToPump(async (ready) => ready.sendSinkWants(wants));
	}

	private flushRemoteVideoGrants(): void {
		const pump = this.pump;
		if (!this.qosNegotiated || pump == null) {
			return;
		}
		const current = new Map<
			string,
			{readonly key: ParticipantKey; readonly track: VideoTrack; readonly grant: PumpRemoteVideoGrant}
		>();
		for (const participant of this.roster.all) {
			for (const [video, track] of [
				[participant.video, VideoTrack.CAMERA],
				[participant.screen, VideoTrack.SCREEN],
			] as const) {
				const grant = video == null ? null : remoteVideoGrant(video.streams);
				if (grant != null) {
					current.set(remoteTrackKey(participant.key, track), {key: participant.key, track, grant});
				}
			}
		}
		for (const [id, entry] of current) {
			const key = remoteVideoGrantKey(entry.grant);
			if (this.sentRemoteGrants.get(id) !== key) {
				this.sentRemoteGrants.set(id, key);
				this.applyToPump(async (ready) => ready.setRemoteVideoGrant(entry.key, entry.track, entry.grant));
			}
		}
		for (const id of [...this.sentRemoteGrants.keys()]) {
			if (!current.has(id)) {
				this.sentRemoteGrants.delete(id);
				const target = this.remoteTargetOf(id);
				if (target != null) {
					this.applyToPump(async (ready) => ready.setRemoteVideoGrant(target.key, target.track, null));
				}
			}
		}
	}

	private remoteTargetOf(id: string): {readonly key: ParticipantKey; readonly track: VideoTrack} | null {
		for (const participant of this.roster.all) {
			for (const track of [VideoTrack.CAMERA, VideoTrack.SCREEN]) {
				if (remoteTrackKey(participant.key, track) === id) {
					return {key: participant.key, track};
				}
			}
		}
		return null;
	}

	private remoteTrackOf(ssrc: SSRC): string | null {
		for (const participant of this.roster.all) {
			for (const [video, track] of [
				[participant.video, VideoTrack.CAMERA],
				[participant.screen, VideoTrack.SCREEN],
			] as const) {
				if (video?.streams.some((stream) => stream.ssrc === ssrc) === true) {
					return remoteTrackKey(participant.key, track);
				}
			}
		}
		return null;
	}

	private cappedSinkWants(): ReadonlyArray<VoiceMediaSinkWantLayer> {
		if (this.remoteVideoCaps.size === 0) {
			return this.sinkWants;
		}
		return this.sinkWants.map((layer) => {
			const owner = this.remoteTrackOf(layer.ssrc);
			const cap = owner == null ? undefined : this.remoteVideoCaps.get(owner);
			if (cap == null || layer.quality === 0) {
				return layer;
			}
			return {...layer, pixelCount: Math.min(layer.pixelCount ?? cap, cap)};
		});
	}

	private emitQualityLimits(): void {
		const limits = this.qualityLimits;
		if (limits != null) {
			this.emit('qualityLimits', limits);
		}
	}

	private onMediaMilestone(milestone: MediaMilestone, family: MediaAddressFamily | null): void {
		switch (milestone) {
			case MediaMilestone.DIALLED:
				this.emit('connectMark', FluxerVoiceConnectMark.MEDIA_DIALLED);
				if (family != null) this.emit('mediaFamily', family);
				return;
			case MediaMilestone.EARLY_DIALLED:
				return;
			case MediaMilestone.EARLY_ADOPTED:
				this.emit('connectMark', FluxerVoiceConnectMark.MEDIA_EARLY_ADOPTED);
				return;
			case MediaMilestone.EARLY_REFUSED:
				this.emit('connectMark', FluxerVoiceConnectMark.MEDIA_EARLY_REFUSED);
				return;
			case MediaMilestone.MIC_LIVE:
				this.emit('connectMark', FluxerVoiceConnectMark.MIC_OPEN);
				return;
			case MediaMilestone.FIRST_AUDIO_SENT:
				this.emit('connectMark', FluxerVoiceConnectMark.FIRST_AUDIO_SENT);
				return;
			case MediaMilestone.FIRST_AUDIO_PLAYED:
				this.emit('connectMark', FluxerVoiceConnectMark.FIRST_AUDIO_PLAYED);
				return;
			case MediaMilestone.FIRST_AUDIO_DECODED:
				this.emit('connectMark', FluxerVoiceConnectMark.FIRST_AUDIO_DECODED);
				return;
			case MediaMilestone.FIRST_VIDEO_KEYFRAME:
				this.emit('connectMark', FluxerVoiceConnectMark.FIRST_VIDEO_KEYFRAME);
				return;
		}
	}

	private onSessionDescription(event: VoiceSessionDescriptionEvent): void {
		const pump = this.pump;
		if (pump == null) {
			return;
		}
		const mediaSessionId = parseMediaSessionId(event.mediaSessionId);
		if (mediaSessionId == null) {
			this.options.logger.warn('voice.fluxer_voice_media_session_id.rejected', {});
			this.finish(FluxerVoiceOutcome.DAVE_CONTROL);
			return;
		}
		this.emit('connectMark', FluxerVoiceConnectMark.SESSION_DESCRIPTION);
		pump.setSessionDescription({mediaSessionId, daveProtocolVersion: event.daveProtocolVersion});
		this.applyVideoCodecs(event.videoCodec, null, null);
		this.sessionDescribed = true;
		this.armDaveWindow();
		if (!this.mediaConnected) {
			this.setState(FluxerVoiceSessionState.KEYED);
			return;
		}
		this.completeConnection();
	}

	private onSessionUpdate(event: VoiceSessionUpdateEvent): void {
		if (event.videoCodec != null) {
			this.applyVideoCodecs(event.videoCodec, event.backupVideoCodec, event.backupVideoQuality);
		}
	}

	private applyVideoCodecs(videoName: string, backupName: string | null, backupQuality: number | null): void {
		const pump = this.pump;
		const codec = voiceVideoCodecFromName(videoName);
		if (codec == null || pump == null) return;
		const backup = backupName == null ? null : voiceVideoCodecFromName(backupName);
		if ((backupName != null && backup == null) || (backup == null) !== (backupQuality == null)) {
			return;
		}
		const changed = codec !== this.videoCodecValue;
		this.videoCodecValue = codec;
		const camera = codec;
		const screen = codec;
		this.videoCodecGeneration += 1;
		const generation = this.videoCodecGeneration;
		pump.setVideoCodecs(
			backup != null && backupQuality != null
				? {generation, camera, screen, backup, backupQuality}
				: {generation, camera, screen, backup: null, backupQuality: null},
		);
		if (changed) this.emit('videoCodec', codec);
	}

	private onCameraBackup(codecGeneration: number, active: boolean): void {
		if (codecGeneration !== this.videoCodecGeneration || active === this.localBackupActive) {
			return;
		}
		this.localBackupActive = active;
		this.flushVideoState();
	}

	private clearJoinKeyTimer(): void {
		if (this.joinKeyTimer != null) {
			this.options.timers.clearTimeout(this.joinKeyTimer);
			this.joinKeyTimer = null;
		}
	}

	private resolveJoin(): void {
		this.clearJoinKeyTimer();
		const pending = this.pendingConnect;
		this.pendingConnect = null;
		pending?.resolve();
	}

	private completeConnection(): void {
		if (!this.mediaConnected || !this.sessionDescribed) {
			return;
		}
		this.setState(FluxerVoiceSessionState.CONNECTED);
		this.unrecoveredSince = null;
		if (this.pump != null) {
			this.direct.attachPump(this.pump);
		}
		this.direct.established();
		this.emit('connectMark', FluxerVoiceConnectMark.CONNECTED);
		if (this.pendingConnect != null && this.joinKeyTimer == null) {
			if (
				!this.joinKeySent &&
				!this.daveKeyed &&
				!this.transportProtected &&
				(this.daveCallGroupJoining === this.generation || this.options.hasRemoteMembers?.())
			) {
				this.joinKeyTimer = this.options.timers.setTimeout(
					() => this.resolveJoin(),
					FLUXER_VOICE_JOIN_KEY_SEND_WAIT_MS,
				);
			} else {
				this.resolveJoin();
			}
		}
		this.publishMedia();
		this.flushSinkWants();
		this.flushVideoState();
		this.flushSpeaking();
		this.flushSessionUpdate();
	}

	private onResumed(): void {
		this.sentSinkWants = null;
		this.sentSpeakingFlags = null;
		this.sentSoundshareFlags = null;
		for (const source of this.sentVideo.keys()) {
			this.sentVideo.set(source, UNKNOWN_VIDEO_STATE_KEY);
		}
		if (this.stateValue === FluxerVoiceSessionState.RESUMING) {
			this.completeConnection();
			return;
		}
		this.flushSinkWants();
		this.flushSpeaking();
		this.flushSessionUpdate();
		this.direct.resend(false);
	}

	private onClientsConnect(event: VoiceClientsConnectEvent): void {
		const joined: Array<FluxerVoiceParticipant> = [];
		for (const connection of event.connections) {
			const participant = this.roster.join(connection);
			if (participant != null) {
				joined.push(participant);
			}
		}
		if (joined.length > 0) {
			this.applyToPump((pump) => pump.recognizeParticipants(joined.map((participant) => participant.key)));
		}
		for (const participant of joined) {
			if (participant.microphoneSsrc !== 0) {
				this.participantChanged(participant);
			} else {
				this.emit('participantUpdated', participant);
			}
		}
		if (event.connections.length === 0) {
			this.settleListing();
		}
		this.armDaveWindow();
	}

	private settleListing(): void {
		for (const participant of this.roster.completeListing()) {
			this.participantGone(participant);
		}
	}

	private onClientDisconnect(event: VoiceParticipantKeyEvent): void {
		this.settleListing();
		const participant = this.roster.leave(event);
		if (participant != null) {
			this.participantGone(participant);
		}
	}

	private participantGone(participant: FluxerVoiceParticipant): void {
		if (this.roster.all.length === 0) {
			this.clearDaveWindow();
		}
		const queued = this.daveInbox.at(-1);
		if (queued != null && queued.generation === this.generation) {
			queued.forgetsAfter.push(participant.key);
		} else {
			this.forgetLeftParticipant(participant.key);
		}
		this.flushPausedVideos();
		this.direct.peerLeft(participant.key.sessionId);
		this.emit('participantLeft', participant);
	}

	private onVideo(event: VoiceParticipantVideoEvent): void {
		if (event.userId === this.options.userId && event.sessionId === this.options.connectionId) {
			this.onOwnVideo(event);
			return;
		}
		this.settleListing();
		const change = this.roster.video(event);
		if (change == null) {
			return;
		}
		const {participant, joined, microphoneReplaced} = change;
		if (joined) {
			this.applyToPump((pump) => pump.recognizeParticipants([participant.key]));
		}
		this.participantChanged(participant);
		if (microphoneReplaced) {
			this.emit('speaking', participant.key, false, false);
		}
		if (this.qosNegotiated) {
			const track = event.source === VoiceVideoSource.SCREEN ? VideoTrack.SCREEN : VideoTrack.CAMERA;
			if (this.remoteVideoCaps.delete(remoteTrackKey(participant.key, track))) {
				this.flushSinkWants();
			}
			this.flushRemoteVideoGrants();
		}
	}

	private onOwnVideo(event: VoiceParticipantVideoEvent): void {
		if (
			event.source !== VoiceVideoSource.SCREEN ||
			event.refused == null ||
			!this.screenOnMain ||
			!this.localPublished.has(FluxerVoicePublishSource.SCREEN)
		) {
			return;
		}
		this.options.logger.info('voice.fluxer_voice_main_screen.refused', {refused: event.refused});
		this.emit(
			'mainScreenRefused',
			event.refused === FluxerVoiceOwnStreamEndReason.QOS_LIMIT
				? FluxerVoiceOwnStreamEndReason.QOS_LIMIT
				: FluxerVoiceOwnStreamEndReason.INGRESS_FULL,
		);
	}

	private onSpeaking(event: VoiceParticipantSpeakingEvent): void {
		this.settleListing();
		const silentMicrophoneMoves = this.options.videoSource === VoiceVideoSource.CAMERA;
		if (!this.roster.isMicrophoneReport(event, silentMicrophoneMoves)) {
			return;
		}
		const key: ParticipantKey = {userId: event.userId, sessionId: event.sessionId};
		const speaking = isSpeakingFlagActive(event.speaking);
		const participant = speaking
			? this.roster.speakingSsrc(key, event.ssrc)
			: silentMicrophoneMoves
				? this.roster.silentSsrc(key, event.ssrc)
				: null;
		if (participant != null) {
			this.participantChanged(participant);
		}
		this.emit('speaking', key, speaking, speaking && isPriorityFlagActive(event.speaking));
	}

	private participantChanged(participant: FluxerVoiceParticipant): void {
		this.applyToPump((pump) => pump.setParticipantSsrcs(participant.key, participantSsrcs(participant)));
		this.flushPausedVideos();
		this.emit('participantUpdated', participant);
	}

	private applyToPump(apply: (pump: Pump) => Promise<void>): void {
		const pump = this.pump;
		const ready = this.pumpSession;
		if (pump == null || ready == null) {
			return;
		}
		const generation = this.generation;
		ready
			.then(() => (generation === this.generation && pump === this.pump ? apply(pump) : undefined))
			.catch((error: unknown) => {
				if (generation === this.generation && pump === this.pump) {
					this.options.logger.warn('voice.fluxer_voice_roster.rejected', {errorType: getErrorDiagnosticType(error)});
				}
			});
	}

	private flushSinkWants(): void {
		const socket = this.socket;
		const wants = this.cappedSinkWants();
		if (
			socket != null &&
			this.stateValue !== FluxerVoiceSessionState.CLOSED &&
			(this.sentSinkWants == null || !sameSinkWants(this.sentSinkWants, wants)) &&
			socket.sendMediaSinkWants({layers: wants, anyQuality: 0})
		) {
			this.sentSinkWants = wants;
			this.emit('connectMark', FluxerVoiceConnectMark.SINK_WANTS_SENT);
		}
		this.flushPausedVideos();
	}

	private flushPausedVideos(): void {
		const sent = this.sentSinkWants;
		if (this.pumpSession == null || sent == null) {
			return;
		}
		const wanted = new Set(sent.flatMap((layer) => (layer.quality > 0 ? [layer.ssrc] : [])));
		const paused = new Set<SSRC>();
		for (const participant of this.roster.all) {
			for (const video of [participant.video, participant.screen]) {
				if (video == null) {
					continue;
				}
				const ssrcs = [video.videoSsrc, ...video.streams.map((stream) => stream.ssrc)];
				if (!ssrcs.some((ssrc) => wanted.has(ssrc))) {
					for (const ssrc of ssrcs) {
						paused.add(ssrc);
					}
				}
			}
		}
		for (const ssrc of [...this.pausedVideos]) {
			if (!paused.has(ssrc)) {
				this.pausedVideos.delete(ssrc);
				this.applyToPump(async (ready) => ready.setVideoPaused(ssrc, false));
			}
		}
		for (const ssrc of paused) {
			if (!this.pausedVideos.has(ssrc)) {
				this.pausedVideos.add(ssrc);
				this.applyToPump(async (ready) => ready.setVideoPaused(ssrc, true));
			}
		}
	}

	private flushVideoState(): void {
		const socket = this.socket;
		const assignment = this.localMedia;
		if (socket == null || assignment == null || this.stateValue !== FluxerVoiceSessionState.CONNECTED) {
			return;
		}
		const sources = this.screenOnMain ? [VoiceVideoSource.CAMERA, VoiceVideoSource.SCREEN] : [this.options.videoSource];
		for (const source of sources) {
			const state = videoState(assignment, source, this.localPublished, this.localBackupActive, this.inactiveLayers);
			const key = videoStateKey(state);
			if (key === (this.sentVideo.get(source) ?? clearedVideoStateKey(assignment, source))) {
				continue;
			}
			if (!socket.sendVideo(state)) {
				this.options.logger.warn('voice.fluxer_voice_video_state.send_failed', {source});
				continue;
			}
			this.sentVideo.set(source, key);
		}
	}

	private flushSpeaking(): void {
		const socket = this.socket;
		const assignment = this.localMedia;
		if (socket == null || assignment == null || this.stateValue !== FluxerVoiceSessionState.CONNECTED) {
			return;
		}
		this.flushSoundshare(socket, assignment);
		const flags = this.localSpeakingFlags();
		if (flags === this.sentSpeakingFlags) {
			return;
		}
		if (socket.sendSpeaking(flags, assignment.ssrc)) {
			this.sentSpeakingFlags = flags;
			return;
		}
		this.options.logger.warn('voice.fluxer_voice_speaking.send_failed', {flags});
	}

	private flushSoundshare(socket: VoiceGatewaySocket, assignment: LocalMediaAssignment): void {
		if (!this.screenOnMain) {
			return;
		}
		const flags = this.localPublished.has(FluxerVoicePublishSource.SCREEN_AUDIO) ? SpeakingFlag.SOUNDSHARE : 0;
		if (flags === this.sentSoundshareFlags) {
			return;
		}
		if (socket.sendSpeaking(flags, assignment.screenAudioSsrc)) {
			this.sentSoundshareFlags = flags;
			return;
		}
		this.options.logger.warn('voice.fluxer_voice_soundshare.send_failed', {flags});
	}

	private localSpeakingFlags(): number {
		if (this.options.videoSource === VoiceVideoSource.SCREEN) {
			return this.localPublished.has(FluxerVoicePublishSource.SCREEN_AUDIO) ? SpeakingFlag.SOUNDSHARE : 0;
		}
		return this.localSpeaking ? SpeakingFlag.VOICE | (this.localPriority ? SpeakingFlag.PRIORITY : 0) : 0;
	}

	private onSocketStateChanged(event: VoiceSocketStateChangedEvent): void {
		if (event.next === VoiceSocketState.CONNECTED) {
			this.resumeCycle += 1;
			this.lastRefusalAt = null;
			this.mainGatewayConfirmedAt = null;
			this.voiceServerAnswered = false;
			this.flushReceiveBudget();
			return;
		}
		if (event.next === VoiceSocketState.RECONNECTING && this.stateValue === FluxerVoiceSessionState.CONNECTED) {
			this.setState(FluxerVoiceSessionState.RESUMING);
			this.publishMedia();
		}
	}

	private onDaveControl(
		socket: VoiceGatewaySocket,
		message: DAVEMediaInbound,
		delivery: VoiceDAVEControlDelivery,
	): void {
		const pump = this.pump;
		const ready = this.pumpSession;
		const generation = this.generation;
		if (this.transportProtected) {
			this.options.logger.warn('voice.fluxer_voice_dave.transport_refused', {kind: message.kind});
			this.finish(FluxerVoiceOutcome.DAVE_CONTROL);
			return;
		}
		if (pump == null || ready == null) {
			socket.failDAVEControl(delivery, new Error('DAVE control arrived without a media worker'));
			return;
		}
		this.emit('connectMark', FluxerVoiceConnectMark.DAVE_FIRST_CONTROL);
		if (message.kind === DAVEInboundKind.PREPARE_EPOCH) {
			this.emit('connectMark', FluxerVoiceConnectMark.DAVE_PROMPTED);
		} else if (message.kind === DAVEInboundKind.WELCOME) {
			this.emit('connectMark', FluxerVoiceConnectMark.DAVE_WELCOMED);
		}
		this.daveInbox.push({socket, message, delivery, pump, ready, generation, forgetsAfter: []});
		this.daveProgressed();
		this.dispatchDaveControl();
	}

	private dispatchDaveControl(): void {
		if (this.daveInFlight?.generation === this.generation) {
			return;
		}
		this.daveInFlight = null;
		while (this.daveInbox[0] != null && this.daveInbox[0].generation !== this.generation) {
			this.daveInbox.shift();
		}
		const head = this.daveInbox[0];
		if (head == null) {
			return;
		}
		const flight: DaveInFlight = {generation: this.generation, pending: 0};
		this.daveInFlight = flight;
		const post = (): void => {
			if (this.daveInFlight === flight) {
				this.postDaveBatch(flight);
			}
		};
		head.ready.then(post, post);
	}

	private postDaveBatch(flight: DaveInFlight): void {
		const taken: Array<{readonly entry: DaveInboxEntry<Pump>; readonly apply: boolean}> = [];
		for (let entry = this.daveInbox.shift(); entry != null; entry = this.daveInbox.shift()) {
			if (entry.generation !== flight.generation) {
				continue;
			}
			if (this.staleCallGroupProposals(entry)) {
				this.daveStaleProposalsValue += 1;
				this.options.logger.debug('voice.fluxer_voice_dave.stale_proposals_skipped', {
					sequence: entry.delivery.sequence,
					skipped: this.daveStaleProposalsValue,
				});
				entry.socket.completeDAVEControl(entry.delivery);
				taken.push({entry, apply: false});
				continue;
			}
			this.trackCallGroupJoin(entry);
			taken.push({entry, apply: true});
		}
		flight.pending = taken.filter((step) => step.apply).length;
		for (const {entry, apply} of taken) {
			if (apply) {
				this.applyDaveControl(entry, flight);
			}
			for (const key of entry.forgetsAfter) {
				this.forgetLeftParticipant(key);
			}
		}
		if (flight.pending === 0) {
			this.daveInFlight = null;
			this.dispatchDaveControl();
		}
	}

	private forgetLeftParticipant(key: ParticipantKey): void {
		this.applyToPump((pump) => pump.forgetParticipant(key));
		const rejoined = this.roster.find(key);
		if (rejoined != null) {
			this.applyToPump((pump) => pump.recognizeParticipants([rejoined.key]));
			this.applyToPump((pump) => pump.setParticipantSsrcs(rejoined.key, participantSsrcs(rejoined)));
		}
	}

	private applyDaveControl(entry: DaveInboxEntry<Pump>, flight: DaveInFlight): void {
		const {socket, message, delivery, pump, ready, generation} = entry;
		const settled = (): void => {
			flight.pending -= 1;
			if (generation === this.generation) {
				this.daveProgressed();
			}
			if (flight.pending === 0 && this.daveInFlight === flight) {
				this.daveInFlight = null;
				this.dispatchDaveControl();
			}
		};
		ready
			.then(() => pump.daveControl(coreDaveInbound(message)))
			.then(
				() => {
					if (generation === this.generation && pump === this.pump) {
						socket.completeDAVEControl(delivery);
					}
					settled();
				},
				(error: unknown) => {
					if (generation === this.generation && pump === this.pump) {
						socket.failDAVEControl(delivery, error);
					}
					settled();
				},
			);
	}

	private staleCallGroupProposals(entry: DaveInboxEntry<Pump>): boolean {
		return (
			this.daveCallGroupJoining === entry.generation &&
			entry.message.kind === DAVEInboundKind.PROPOSALS &&
			this.daveInbox.some(
				(later) =>
					later.generation === entry.generation &&
					later.delivery.generation === entry.delivery.generation &&
					joinsCallGroup(later),
			)
		);
	}

	private trackCallGroupJoin(entry: DaveInboxEntry<Pump>): void {
		const message = entry.message;
		if (message.kind === DAVEInboundKind.PREPARE_EPOCH && BigInt(message.epochId) === 1n) {
			this.daveCallGroupJoining = entry.generation;
		} else if (message.kind === DAVEInboundKind.WELCOME || message.kind === DAVEInboundKind.ANNOUNCE_COMMIT) {
			this.daveCallGroupJoining = null;
		}
	}

	private onPumpDave(event: FluxerVoiceDaveEvent): void {
		const socket = this.socket;
		if (socket == null) {
			return;
		}
		switch (event.kind) {
			case MediaPumpEventKind.DAVE_OUTBOUND: {
				const result = socket.sendDAVEOutbound(wireDaveOutbound(event.message));
				if (result === VoiceDAVEOutboundResult.SENT) {
					if (event.message.kind === 'keyPackage') {
						this.emit('connectMark', FluxerVoiceConnectMark.DAVE_KEY_PACKAGE_SENT);
						this.joinKeySent = true;
						if (this.joinKeyTimer != null) this.resolveJoin();
					}
					return;
				}
				if (result === VoiceDAVEOutboundResult.NOT_ESTABLISHED) {
					this.options.logger.info('voice.dave_control.dropped_before_session', {kind: event.message.kind});
					return;
				}
				this.options.logger.warn('voice.dave_control.send_failed', {kind: event.message.kind, result});
				socket.reconnectAfterDAVEFailure('DAVE outbound control could not be sent');
				return;
			}
			case MediaPumpEventKind.DAVE_EPOCH_AUTHENTICATOR:
				this.emit('epochAuthenticator', event.bytes);
				return;
			case MediaPumpEventKind.DAVE_STREAM_PREVIEW_SECRET:
				this.emit('streamPreviewSecret', event.epoch, event.secret, event.membersAdded);
				return;
			case MediaPumpEventKind.DAVE_PEER_IDENTITY:
				this.emit('peerIdentity', event.key, event.publicKey);
				return;
			case MediaPumpEventKind.DAVE_LOCAL_IDENTITY:
				this.emit('localIdentity', event.publicKey);
				this.publishIdentity(event.persistentPublicKey);
				return;
			case MediaPumpEventKind.DAVE_GROUP_KEYED:
				this.emit('connectMark', FluxerVoiceConnectMark.DAVE_KEYED);
				if (!this.daveKeyed) {
					this.daveKeyedAt = this.options.timers.now();
				}
				this.daveKeyed = true;
				if (this.joinKeyTimer != null) this.resolveJoin();
				this.clearDaveWindow();
				this.publishMedia();
				return;
			case MediaPumpEventKind.DAVE_GROUP_FAILED:
				if (event.reason === GroupFailure.BACKEND_UNAVAILABLE) {
					this.daveGroupLost(event.detail);
					return;
				}
				if (event.reason === GroupFailure.RESET) {
					this.options.logger.info('voice.fluxer_voice_call_group.reset');
				} else {
					this.options.logger.warn('voice.fluxer_voice_call_group.failed', {reason: event.reason});
				}
				this.daveKeyed = false;
				this.daveKeyedAt = null;
				this.armDaveWindow();
				this.publishMedia();
				return;
		}
	}

	private daveGroupLost(detail: string | null): void {
		const now = this.options.timers.now();
		if (this.daveKeyedAt != null && now - this.daveKeyedAt >= FLUXER_VOICE_RECONNECT_WINDOW_MS) {
			this.daveGroupLosses = 0;
		}
		this.daveGroupLosses += 1;
		this.options.logger.warn('voice.fluxer_voice_call_group.lost', {losses: this.daveGroupLosses, detail});
		if (this.daveGroupLosses > FLUXER_VOICE_RECONNECT_ATTEMPTS_MAX) {
			this.finish(FluxerVoiceOutcome.DAVE_CONTROL);
			return;
		}
		this.transportDropped(false, FluxerVoiceOutcome.DAVE_CONTROL);
	}

	private publishIdentity(identity: DAVEPersistentPublicKey | null): void {
		if (
			identity == null ||
			this.identityUnsaved ||
			this.options.identityPersistence !== DAVEIdentityPersistence.DEVICE
		) {
			return;
		}
		const generation = this.generation;
		this.uploader.upload(identity).catch((error: unknown) => {
			if (generation !== this.generation) {
				return;
			}
			const failureClass = davePublicKeyFailureClass(error);
			const keyed = this.mediaPublishedOnce;
			this.options.logger.warn('voice.fluxer_voice_identity_upload.failed', {
				errorType: getErrorDiagnosticType(error),
				failureClass,
				keyed,
			});
			if (!keyed) {
				this.finish(FluxerVoiceOutcome.DAVE_CONTROL);
				return;
			}
			if (!this.identityUnsaved) {
				this.identityUnsaved = true;
				this.emit('localIdentityUnsaved');
			}
		});
	}

	private armDaveWindow(): void {
		if (
			this.transportProtected ||
			this.daveKeyed ||
			this.daveTimer != null ||
			!this.sessionDescribed ||
			this.roster.all.length === 0
		) {
			return;
		}
		const generation = this.generation;
		this.daveTimer = this.options.timers.setTimeout(() => {
			this.daveTimer = null;
			if (generation === this.generation && !this.daveKeyed) {
				this.finish(FluxerVoiceOutcome.DAVE_CONTROL);
			}
		}, FLUXER_VOICE_RECONNECT_WINDOW_MS);
	}

	private daveProgressed(): void {
		this.clearDaveWindow();
		this.armDaveWindow();
	}

	private clearDaveWindow(): void {
		if (this.daveTimer != null) {
			this.options.timers.clearTimeout(this.daveTimer);
			this.daveTimer = null;
		}
	}

	private onMediaEnded(reason: EngineDisconnectReason): void {
		switch (reason) {
			case EngineDisconnectReason.MEDIA_UNREACHABLE:
				this.mediaUnreachable();
				return;
			case EngineDisconnectReason.CSP_BLOCKED:
				this.finish(FluxerVoiceOutcome.CSP_BLOCKED);
				return;
			case EngineDisconnectReason.REJOIN_VIA_MAIN_GATEWAY:
				this.rejoinAndFinish(FluxerVoiceOutcome.SERVER_SHUTDOWN);
				return;
			case EngineDisconnectReason.ENGINE_STOPPED:
				this.finish(FluxerVoiceOutcome.VOICE_ENGINE_STOPPED);
				return;
			case EngineDisconnectReason.CLOSED:
				this.awaitSignallingVerdict();
				return;
			case EngineDisconnectReason.TRANSPORT:
			case EngineDisconnectReason.ERROR:
				this.transportDropped();
				return;
		}
	}

	private awaitSignallingVerdict(): void {
		if (this.socket?.stateName !== VoiceSocketState.CONNECTED) {
			this.transportDropped();
			return;
		}
		this.options.logger.info('voice.fluxer_voice_media.closed_by_server', {
			waitMs: FLUXER_VOICE_MEDIA_CLOSE_VERDICT_WAIT_MS,
		});
		const generation = this.generation;
		this.mediaCloseVerdictTimer = this.options.timers.setTimeout(() => {
			this.mediaCloseVerdictTimer = null;
			if (generation === this.generation) {
				this.transportDropped();
			}
		}, FLUXER_VOICE_MEDIA_CLOSE_VERDICT_WAIT_MS);
	}

	private clearMediaCloseVerdict(): void {
		if (this.mediaCloseVerdictTimer != null) {
			this.options.timers.clearTimeout(this.mediaCloseVerdictTimer);
			this.mediaCloseVerdictTimer = null;
		}
	}

	private onSocketDisconnect(event: VoiceDisconnectEvent): void {
		const decision = VoiceGatewayDisconnectDecision.resolve(event.code, event.reason);
		const move = this.move;
		if (move != null && move.source === this.socket) {
			move.sourceOpen = false;
			this.abandonMove(move, VoiceMoveFailure.TRANSPORT, false);
		}
		this.options.logger.warn('voice.fluxer_voice_signalling.closed', {
			code: event.code,
			failureReason: decision.failureReason,
			engineDisconnectReason: decision.engineDisconnectReason,
		});
		switch (decision.failureReason) {
			case VoiceGatewayFailureReason.MEDIA_UNREACHABLE:
				this.mediaUnreachable();
				return;
			case VoiceGatewayFailureReason.TOKEN_REJECTED:
			case VoiceGatewayFailureReason.DESTINATION_MISSING:
				this.rejoinAndFinish(FluxerVoiceOutcome.TOKEN_REJECTED);
				return;
			case VoiceGatewayFailureReason.SESSION_EXPIRED:
				this.rejoinAndFinish(FluxerVoiceOutcome.SESSION_EXPIRED);
				return;
			case VoiceGatewayFailureReason.REMOVED_FROM_CHANNEL:
			case VoiceGatewayFailureReason.CALL_ENDED:
				this.finish(FluxerVoiceOutcome.REMOVED);
				return;
			case VoiceGatewayFailureReason.OVER_LIMIT:
				this.finish(FluxerVoiceOutcome.OVER_LIMIT);
				return;
			case VoiceGatewayFailureReason.DAVE_UNSUPPORTED:
				this.finish(FluxerVoiceOutcome.DAVE_CONTROL);
				return;
			case VoiceGatewayFailureReason.STREAM_INGRESS_FULL:
				this.finish(FluxerVoiceOutcome.STREAM_INGRESS_FULL);
				return;
			case VoiceGatewayFailureReason.STREAM_QOS_LIMIT:
				this.emit('qualityOverLimit');
				this.finish(FluxerVoiceOutcome.STREAM_QOS_LIMIT);
				return;
			case VoiceGatewayFailureReason.DIRECT_UNAVAILABLE:
				this.finish(FluxerVoiceOutcome.DIRECT_UNAVAILABLE);
				return;
			case VoiceGatewayFailureReason.DIRECT_REQUIRED:
				this.finish(FluxerVoiceOutcome.DIRECT_REQUIRED);
				return;
			case VoiceGatewayFailureReason.SERVER_REJECTED:
			case VoiceGatewayFailureReason.PROTOCOL_REJECTED:
			case VoiceGatewayFailureReason.BAD_REQUEST:
			case VoiceGatewayFailureReason.RATE_LIMITED:
				this.finish(FluxerVoiceOutcome.TRANSPORT_LOST);
				return;
			case null:
				break;
		}
		switch (decision.engineDisconnectReason) {
			case EngineDisconnectReason.REJOIN_VIA_MAIN_GATEWAY:
				this.rejoinAndFinish(FluxerVoiceOutcome.SERVER_SHUTDOWN);
				return;
			case EngineDisconnectReason.CLOSED:
				this.finish(FluxerVoiceOutcome.REMOVED);
				return;
			default:
				this.transportDropped();
		}
	}

	private onConnectFailed(attempts: number, conclusive: boolean, timedOut: boolean): void {
		const mediaLost = this.pump == null || !this.mediaConnected;
		const confirmedAt = this.mainGatewayConfirmedAt;
		const previousRefusalAt = this.lastRefusalAt;
		this.lastRefusalAt = this.options.timers.now();
		if (
			conclusive &&
			(!timedOut || this.voiceServerAnswered) &&
			(mediaLost || attempts >= FLUXER_VOICE_UNREACHABLE_ATTEMPTS_WITH_MEDIA) &&
			confirmedAt != null &&
			previousRefusalAt != null &&
			confirmedAt >= previousRefusalAt
		) {
			this.options.logger.warn('voice.fluxer_voice_server.unreachable', {attempts, mediaLost});
			this.rejoinAndFinish(FluxerVoiceOutcome.SERVER_SHUTDOWN);
			return;
		}
		if (
			attempts === 1 &&
			conclusive &&
			!timedOut &&
			!this.voiceServerAnswered &&
			this.stateValue === FluxerVoiceSessionState.RESUMING
		) {
			this.checkVoiceServer(attempts);
		}
		this.confirmMainGateway();
	}

	private confirmMainGateway(): void {
		const confirm = this.options.confirmMainGateway;
		if (confirm == null || this.mainGatewayConfirming) {
			return;
		}
		this.mainGatewayConfirming = true;
		const socket = this.socket;
		void confirm(FLUXER_VOICE_MAIN_GATEWAY_CONFIRM_MS).then(
			(live) => this.onMainGatewayConfirmed(live, socket),
			() => this.onMainGatewayConfirmed(false, socket),
		);
	}

	private onMainGatewayConfirmed(live: boolean, socket: VoiceGatewaySocket | null): void {
		this.mainGatewayConfirming = false;
		if (live) {
			this.mainGatewayConfirmedAt = this.options.timers.now();
			if (socket != null && socket === this.socket) {
				socket.retryReconnectNow();
			}
		}
	}

	private checkVoiceServer(attempt: number, done?: () => void): void {
		const check = this.options.checkVoiceServer;
		const cycle = this.resumeCycle;
		if (check == null || this.voiceServerCheckCycle === cycle) {
			return;
		}
		this.voiceServerCheckCycle = cycle;
		const endpoint = this.ownerValue.endpoint;
		this.options.logger.info('voice.fluxer_voice_server.check', {attempt});
		const checked = (status: FluxerVoiceServerStatus): void => {
			this.onVoiceServerChecked(status, endpoint, cycle);
			done?.();
		};
		void check(endpoint, FLUXER_VOICE_SERVER_CHECK_MS).then(checked, () => checked(FluxerVoiceServerStatus.UNANSWERED));
	}

	private onVoiceServerChecked(status: FluxerVoiceServerStatus, endpoint: string, cycle: number): void {
		if (this.voiceServerCheckCycle === cycle) {
			this.voiceServerCheckCycle = null;
		}
		const current = this.resumeCycle === cycle && this.ownerValue.endpoint === endpoint;
		if (current) {
			this.voiceServerAnswered = status !== FluxerVoiceServerStatus.UNANSWERED;
		}
		const stalled = current && this.stateValue === FluxerVoiceSessionState.RESUMING && this.socket?.opened !== true;
		this.options.logger.info('voice.fluxer_voice_server.checked', {status, stalled});
		if (stalled && status === FluxerVoiceServerStatus.DOWN) {
			this.options.logger.warn('voice.fluxer_voice_server.down', {});
			this.rejoinAndFinish(FluxerVoiceOutcome.SERVER_SHUTDOWN);
		}
	}

	private mediaUnreachable(): void {
		if (!this.mediaReached) {
			this.finishUnreachable();
			return;
		}
		this.transportDropped(true);
	}

	private finishUnreachable(): void {
		this.socket?.sendNoRoute();
		this.finish(FluxerVoiceOutcome.MEDIA_UNREACHABLE);
	}

	private transportDropped(
		unreachable = false,
		exhausted: FluxerVoiceOutcome = FluxerVoiceOutcome.TRANSPORT_LOST,
	): void {
		this.clearMediaCloseVerdict();
		if (isVoiceRescueTicket(this.ownerToken)) {
			this.options.logger.warn('voice.fluxer_voice_moved_session.rejoin');
			this.rejoinAndFinish(FluxerVoiceOutcome.SERVER_SHUTDOWN);
			return;
		}
		const now = this.options.timers.now();
		if (this.unrecoveredSince != null && now - this.unrecoveredSince >= FLUXER_VOICE_RECONNECT_WINDOW_MS) {
			this.options.logger.warn('voice.fluxer_voice_transport.unrecovered', {
				unrecoveredMs: now - this.unrecoveredSince,
			});
			if (exhausted === FluxerVoiceOutcome.DAVE_CONTROL) {
				this.finish(exhausted);
			} else {
				this.rejoinAndFinish(FluxerVoiceOutcome.SERVER_SHUTDOWN);
			}
			return;
		}
		const drop: TransportDrop = {at: now, attemptEnd: this.unrecoveredSince != null};
		this.unrecoveredSince ??= now;
		this.drops = this.drops.filter((entry) => now - entry.at < FLUXER_VOICE_RECONNECT_WINDOW_MS);
		if (!drop.attemptEnd && this.recoveredDrops() >= FLUXER_VOICE_RECONNECT_ATTEMPTS_MAX) {
			this.finish(exhausted);
			return;
		}
		this.drops.push(drop);
		if (!drop.attemptEnd) {
			this.resumeBackoff.reset();
		}
		const checking =
			!drop.attemptEnd &&
			this.mediaConnected &&
			this.stateValue === FluxerVoiceSessionState.RESUMING &&
			this.socket?.opened === false &&
			this.lastRefusalAt == null &&
			!this.voiceServerAnswered &&
			this.options.checkVoiceServer != null &&
			this.voiceServerCheckCycle !== this.resumeCycle &&
			exhausted === FluxerVoiceOutcome.TRANSPORT_LOST;
		const delayMs = checking
			? FLUXER_VOICE_SIMULTANEOUS_LOSS_CHECK_MS
			: drop.attemptEnd
				? this.resumeBackoff.next()
				: 0;
		this.options.logger.info('voice.fluxer_voice_transport.resuming', {
			attempt: this.drops.length,
			unreachable,
			delayMs,
		});
		this.clearDaveWindow();
		const measuredOpenMs = this.socket?.measuredOpenMs ?? null;
		this.releaseSocket(VoiceSocketCloseIntent.RESUME);
		this.releasePump();
		if (delayMs === 0) {
			this.openGateway(FluxerVoiceSessionState.RESUMING, measuredOpenMs);
			return;
		}
		this.generation += 1;
		const generation = this.generation;
		this.setState(FluxerVoiceSessionState.RESUMING);
		const retry = (): void => {
			if (generation === this.generation) {
				this.clearResumeTimer();
				this.openGateway(FluxerVoiceSessionState.RESUMING, measuredOpenMs);
			}
		};
		this.resumeTimer = this.options.timers.setTimeout(retry, delayMs);
		if (checking) {
			this.checkVoiceServer(1, retry);
		}
	}

	private clearResumeTimer(): void {
		if (this.resumeTimer != null) {
			this.options.timers.clearTimeout(this.resumeTimer);
			this.resumeTimer = null;
		}
	}

	private recoveredDrops(): number {
		return this.drops.filter((entry) => !entry.attemptEnd).length;
	}

	private rejoinAndFinish(outcome: FluxerVoiceOutcome): void {
		if (!this.rejoinRequested) {
			this.rejoinRequested = true;
			this.options.onRejoinRequested();
		}
		this.finish(outcome);
	}

	private finish(outcome: FluxerVoiceOutcome | null): void {
		if (this.stateValue === FluxerVoiceSessionState.CLOSED) {
			return;
		}
		this.generation += 1;
		this.stopRecoveryWatch?.();
		this.stopRecoveryWatch = null;
		this.clearDaveWindow();
		this.clearMediaCloseVerdict();
		this.clearResumeTimer();
		if (this.sessionUpdateTimer != null) {
			this.options.timers.clearTimeout(this.sessionUpdateTimer);
			this.sessionUpdateTimer = null;
		}
		this.direct.dispose();
		this.releaseSocket(VoiceSocketCloseIntent.LEAVE);
		this.releaseEarlyPump();
		this.releasePump();
		this.screenOnMainValue = false;
		this.roster.clear();
		this.outcomeValue = outcome;
		this.setState(FluxerVoiceSessionState.CLOSED);
		const pending = this.pendingConnect;
		this.pendingConnect = null;
		pending?.reject(new FluxerVoiceSessionClosedError(outcome));
		this.emit('closed', outcome);
		this.removeAllListeners();
	}

	private releasePump(): void {
		this.clearJoinKeyTimer();
		this.joinKeySent = false;
		this.daveCallGroupJoining = null;
		const pump = this.pump;
		this.direct.detachPump();
		this.pump = null;
		this.pumpSession = null;
		this.mediaConnected = false;
		this.sessionDescribed = false;
		this.daveKeyed = false;
		this.daveKeyedAt = null;
		this.localMedia = null;
		this.localPublished.clear();
		this.sentVideo.clear();
		this.localBackupActive = false;
		this.localSpeaking = false;
		this.qosNegotiated = false;
		this.receiveBudget = null;
		this.receiveBudgetPending = false;
		this.receiveReportSentAt = null;
		this.clearReceiveBudgetTimer();
		this.setRemoteVideoSinks([]);
		this.mediaLimits = null;
		this.inactiveLayers = new Set();
		this.limitsAck = null;
		this.sentAckKey = null;
		this.pendingAck = null;
		this.clearAckTimer();
		this.attest = null;
		this.publisherWants = new Map();
		this.sentRemoteGrants.clear();
		this.remoteVideoCaps.clear();
		this.pausedVideos.clear();
		this.endMoves();
		this.setMigrateNegotiated(false);
		this.publishMedia();
		pump?.destroy();
	}

	private releaseSocket(intent: VoiceSocketCloseIntent): void {
		this.endMoves();
		const socket = this.socket;
		this.socket = null;
		socket?.destroy(intent);
	}

	private publishMedia(): void {
		const connected = this.stateValue === FluxerVoiceSessionState.CONNECTED ? (this.pump ?? null) : null;
		const keyed = this.daveKeyed || this.transportProtected;
		const media = keyed ? connected : null;
		if (connected !== this.publishedSendMedia) {
			this.publishedSendMedia = connected;
			this.emit('sendMedia', connected);
		}
		if (media === this.publishedMedia) {
			return;
		}
		this.publishedMedia = media;
		if (media != null) {
			this.mediaPublishedOnce = true;
		}
		this.emit('media', media);
	}

	private setState(state: FluxerVoiceSessionState): void {
		if (this.stateValue === state) {
			return;
		}
		this.stateValue = state;
		this.emit('stateChanged', state);
	}
}
