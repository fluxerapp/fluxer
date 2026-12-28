// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MediaEngineSinkSource} from '../internal/MediaBridgeProtocolTypes';
import type {MediaEngineQUICTLSAuthentication} from '../internal/MediaBridgeTypes';
import type {MediaProtection} from '../media/core/ClientCoreBinding';
import type {SessionId, SSRC, UserId} from '../protocol/MediaEngineTypes';
import type {CodecParameters} from '../protocol/VoiceCodecConfig';
import type {
	VoiceDirectAvailability,
	VoiceDirectEnd,
	VoiceDirectGrant,
	VoiceDirectIceMessage,
	VoiceDirectIceServers,
	VoiceDirectPrepare,
	VoiceDirectSwitch,
} from '../protocol/VoiceDirect';
import type {VoiceIdentifyMove, VoiceMove, VoiceMoveSwitch, VoiceReadyMove} from '../protocol/VoiceMigrate';
import type {VoiceMediaTransportMode} from '../protocol/VoiceOpcode.generated';
import type {
	DAVEInboundKind,
	DAVEMediaInbound,
	ReadyStream,
	StreamParameters,
	VideoStream,
	VoiceTransportMode,
	VoiceVideoSource,
} from '../protocol/VoiceProtocol';
import type {VoiceMediaLimits} from '../protocol/VoiceQos';
import type {VoiceClientLogger} from './VoiceClientLogger';

export interface MutableVoiceSocket {
	readonly readyState: number;
	send(data: string | ArrayBuffer): void;
	close(code: number, reason: string): void;
	onopen: (() => void) | null;
	onmessage: ((event: {data: unknown}) => void) | null;
	onerror: (() => void) | null;
	onclose: ((event: {wasClean: boolean; code: number; reason: string}) => void) | null;
}

export type VoiceSocketFactory = (URL: string) => MutableVoiceSocket;

export interface VoiceTimers {
	now(): number;
	wallNow(): number;
	setTimeout(handler: () => void, delayMs: number): number;
	clearTimeout(handle: number): void;
	setInterval(handler: () => void, intervalMs: number): number;
	clearInterval(handle: number): void;
}

export interface VoiceGrantDeadline {
	readonly monotonicAt: number;
	readonly wallAt: number;
}

export type VoiceJitterSource = () => number;

export interface VoiceGatewaySocketOptions {
	readonly url: string;
	readonly socketFactory: VoiceSocketFactory;
	readonly timers: VoiceTimers;
	readonly logger: VoiceClientLogger;
	readonly jitterSource: VoiceJitterSource;
	readonly helloTimeoutMs: number;
	readonly backoffMinMs: number;
	readonly backoffMaxMs: number;
	readonly heartbeatMaxResumeMs: number;
	readonly missedHeartbeatLimit: number;
}

export interface VoiceIdentifyParams {
	readonly serverId: string;
	readonly channelId: string;
	readonly daveGroupId: string;
	readonly videoSource: VoiceVideoSource;
	readonly userId: UserId;
	readonly sessionId: string;
	readonly token: string;
	readonly video: boolean;
	readonly streams: ReadonlyArray<StreamParameters>;
	readonly daveProtocolVersion: number;
	readonly mediaProtection: MediaProtection;
	readonly nativeEngine: boolean;
	readonly earlyMediaBinding: string | null;
	readonly qosLimits: boolean;
	readonly direct?: boolean;
	readonly migrate?: boolean;
	readonly move?: VoiceIdentifyMove | null;
	readonly grantDeadline?: VoiceGrantDeadline | null;
	readonly measuredOpenMs?: number | null;
	readonly mediaRecoveryDeadlineMs?: number | null;
}

export interface VoiceSelectProtocolQUIC {
	readonly address: string;
	readonly port: number;
	readonly mode: VoiceTransportMode;
	readonly codecs: ReadonlyArray<CodecParameters>;
}

export interface VoiceVideoSend {
	readonly source: VoiceVideoSource;
	readonly audioSsrc: SSRC;
	readonly videoSsrc: SSRC;
	readonly rtxSsrc: SSRC | null;
	readonly streams: ReadonlyArray<VideoStream> | null;
}

export interface VoiceReadyHostedTransport {
	readonly mode: typeof VoiceMediaTransportMode.HOSTED;
	readonly ip: string;
	readonly hostname: string;
	readonly quicPort: number;
	readonly url: string;
	readonly connectToken: string;
	readonly quicTlsAuthentication: MediaEngineQUICTLSAuthentication;
	readonly modes: ReadonlyArray<VoiceTransportMode>;
}

export interface VoiceReadyEvent {
	readonly ssrc: SSRC;
	readonly mediaCapabilities: number;
	readonly streams: ReadonlyArray<ReadyStream>;
	readonly transport: VoiceReadyHostedTransport;
	readonly qosLimits: boolean;
	readonly qosVersion: number;
	readonly migrate: boolean;
	readonly move: VoiceReadyMove | null;
}

export interface VoiceSessionDescriptionEvent {
	readonly mode: VoiceTransportMode;
	readonly mediaSessionId: string;
	readonly audioCodec: string;
	readonly videoCodec: string;
	readonly keyframeIntervalMs: number | null;
	readonly daveProtocolVersion: number;
}

export interface VoiceSessionUpdateEvent {
	readonly audioCodec: string | null;
	readonly videoCodec: string | null;
	readonly backupVideoCodec: string | null;
	readonly backupVideoQuality: number | null;
	readonly mediaSessionId: string | null;
	readonly keyframeIntervalMs: number | null;
}

export interface VoiceParticipantSpeakingEvent {
	readonly userId: UserId;
	readonly sessionId: SessionId;
	readonly ssrc: SSRC;
	readonly speaking: number;
}

export interface VoiceParticipantVideoEvent {
	readonly userId: UserId;
	readonly sessionId: SessionId;
	readonly source: VoiceVideoSource;
	readonly audioSsrc: SSRC;
	readonly videoSsrc: SSRC;
	readonly rtxSsrc: SSRC | null;
	readonly streams: ReadonlyArray<VideoStream>;
	readonly refused?: string;
}

export interface VoiceParticipantKeyEvent {
	readonly userId: UserId;
	readonly sessionId: SessionId;
}

export interface VoiceMediaSinkWantsSSRC {
	readonly ssrc: SSRC;
	readonly quality: number;
	readonly pixelCount: number | null;
}

export interface VoiceMediaSinkWantsEvent {
	readonly any: boolean;
	readonly anyQuality: number;
	readonly ssrcWants: ReadonlyArray<VoiceMediaSinkWantsSSRC>;
}

export interface VoiceMediaSinkWant {
	readonly userId: UserId;
	readonly sessionId: SessionId;
	readonly sources: ReadonlyArray<MediaEngineSinkSource>;
}

export interface VoiceMediaSinkWantLayer {
	readonly ssrc: SSRC;
	readonly quality: number;
	readonly pixelCount: number | null;
	readonly maxFps?: number | null;
}

export interface VoiceMediaSinkWantsRequest {
	readonly layers: ReadonlyArray<VoiceMediaSinkWantLayer>;
	readonly anyQuality: number;
}

export interface VoiceDisconnectEvent {
	readonly wasClean: boolean;
	readonly code: number;
	readonly reason: string;
}

export interface VoiceSocketStateChangedEvent {
	readonly previous: VoiceSocketState;
	readonly next: VoiceSocketState;
	readonly reason: string;
	readonly lastSeq: number;
	readonly resumable: boolean;
}

export interface VoiceDAVEControlDelivery {
	readonly controlKind: DAVEInboundKind;
	readonly generation: number;
	readonly sequence: number;
}

export interface VoiceClientsConnectEvent {
	readonly connections: ReadonlyArray<VoiceParticipantKeyEvent>;
}

export interface VoiceClientFlagsEvent extends VoiceParticipantKeyEvent {
	readonly flags: number | null;
}

export interface VoiceClientPlatformEvent extends VoiceParticipantKeyEvent {
	readonly platform: number | null;
}

export type VoiceGatewaySocketEvents = {
	hello: (intervalMs: number, earlyMedia: boolean) => void;
	ready: (event: VoiceReadyEvent) => void;
	sessionDescription: (event: VoiceSessionDescriptionEvent) => void;
	sessionUpdate: (event: VoiceSessionUpdateEvent) => void;
	speaking: (event: VoiceParticipantSpeakingEvent) => void;
	video: (event: VoiceParticipantVideoEvent) => void;
	clientsConnect: (event: VoiceClientsConnectEvent) => void;
	clientDisconnect: (connection: VoiceParticipantKeyEvent) => void;
	clientFlags: (event: VoiceClientFlagsEvent) => void;
	clientPlatform: (event: VoiceClientPlatformEvent) => void;
	mediaSinkWants: (event: VoiceMediaSinkWantsEvent) => void;
	mediaLimits: (limits: VoiceMediaLimits) => void;
	mediaSinkState: (payload: string) => void;
	audioDtx: (enabled: boolean) => void;
	qosNegotiationRefused: () => void;
	move: (move: VoiceMove) => void;
	moveSwitch: (moveSwitch: VoiceMoveSwitch) => void;
	moved: () => void;
	directPrepare: (prepare: VoiceDirectPrepare) => void;
	directOffer: (offer: VoiceDirectIceMessage) => void;
	directCandidate: (candidate: VoiceDirectIceMessage) => void;
	directSwitch: (directSwitch: VoiceDirectSwitch) => void;
	directEnd: (end: VoiceDirectEnd) => void;
	directIceServers: (servers: VoiceDirectIceServers) => void;
	directGrant: (grant: VoiceDirectGrant) => void;
	directAvailability: (availability: VoiceDirectAvailability) => void;
	migrateNegotiationRefused: () => void;
	connectFailed: (attempts: number, conclusive: boolean, timedOut: boolean) => void;
	openStalled: (attempt: number) => void;
	daveControl: (message: DAVEMediaInbound, delivery: VoiceDAVEControlDelivery) => void;
	resumed: () => void;
	disconnect: (event: VoiceDisconnectEvent) => void;
	ping: (RTTMs: number) => void;
	stateChanged: (event: VoiceSocketStateChangedEvent) => void;
};

export const VoiceSocketState = Object.freeze({
	DISCONNECTED: 'DISCONNECTED',
	CONNECTING: 'CONNECTING',
	IDENTIFYING: 'IDENTIFYING',
	RESUMING: 'RESUMING',
	CONNECTED: 'CONNECTED',
	RECONNECTING: 'RECONNECTING',
} as const);

export type VoiceSocketState = (typeof VoiceSocketState)[keyof typeof VoiceSocketState];

export const VoiceHandshakePhase = Object.freeze({
	DISCONNECTED: 'DISCONNECTED',
	AWAITING_FRESH_HELLO: 'AWAITING_FRESH_HELLO',
	AWAITING_RESUME_HELLO: 'AWAITING_RESUME_HELLO',
	AWAITING_READY: 'AWAITING_READY',
	AWAITING_PROTOCOL_SELECTION: 'AWAITING_PROTOCOL_SELECTION',
	AWAITING_SESSION_DESCRIPTION: 'AWAITING_SESSION_DESCRIPTION',
	ESTABLISHED: 'ESTABLISHED',
	AWAITING_RESUMED: 'AWAITING_RESUMED',
} as const);

export type VoiceHandshakePhase = (typeof VoiceHandshakePhase)[keyof typeof VoiceHandshakePhase];

export const VoiceGatewayFrameType = Object.freeze({
	BINARY: 'binary',
	TEXT: 'text',
} as const);

export type VoiceGatewayFrameType = (typeof VoiceGatewayFrameType)[keyof typeof VoiceGatewayFrameType];

export const VoiceSequenceDisposition = Object.freeze({
	ABSENT: 'absent',
	IGNORED_OUT_OF_ORDER: 'ignored-out-of-order',
	APPLIED: 'applied',
	REJECTED: 'rejected',
} as const);

export type VoiceSequenceDisposition = (typeof VoiceSequenceDisposition)[keyof typeof VoiceSequenceDisposition];

export const VoiceDAVEOutboundResult = Object.freeze({
	SENT: 'sent',
	NOT_OPEN: 'notOpen',
	NOT_ESTABLISHED: 'notEstablished',
	TOO_LARGE: 'tooLarge',
	SEND_FAILED: 'sendFailed',
} as const);

export type VoiceDAVEOutboundResult = (typeof VoiceDAVEOutboundResult)[keyof typeof VoiceDAVEOutboundResult];

export const VoiceSocketCloseInitiator = Object.freeze({
	CLIENT: 'client',
} as const);

export type VoiceSocketCloseInitiator = (typeof VoiceSocketCloseInitiator)[keyof typeof VoiceSocketCloseInitiator];
