// SPDX-License-Identifier: AGPL-3.0-or-later

import {EventEmitter} from 'eventemitter3';
import invariant from 'tiny-invariant';
import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import {ExponentialBackoff} from '../internal/RetryScheduler';
import {SocketReadyState} from '../internal/SocketReadyState';
import {MediaProtection, STAGE_DAVE_PROTOCOL_VERSION} from '../media/core/ClientCoreBinding';
import {type SSRC, VOICE_MEDIA_SINK_WANTS_LAYERS_MAX} from '../protocol/MediaEngineTypes';
import {WebSocketCloseCode} from '../protocol/VoiceCloseCodes';
import {type CodecParameters, VoiceCodecAdvertisementValidation} from '../protocol/VoiceCodecConfig';
import {
	decodeVoiceDirectAvailability,
	decodeVoiceDirectEnd,
	decodeVoiceDirectGrant,
	decodeVoiceDirectIceMessage,
	decodeVoiceDirectIceServers,
	decodeVoiceDirectPrepare,
	decodeVoiceDirectSwitch,
	VOICE_DIRECT_CONSENT_PER_SECOND_MAX,
	type VoiceDirectConsent,
} from '../protocol/VoiceDirect';
import {requireVoiceGatewayHeartbeatIntervalMs} from '../protocol/VoiceGatewayHeartbeatContract';
import {
	decodeVoiceMove,
	decodeVoiceMoveSwitch,
	isVoiceRescueTicket,
	VOICE_MIGRATE_VERSION,
	VOICE_MOVE_HELD_FRAMES_MAX,
	VoiceIdentifyMoveKind,
	VoiceMovePhase,
	type VoiceMoveStatus,
	voiceMoveStatusPayload,
	voiceMoveTracksPayload,
} from '../protocol/VoiceMigrate';
import {
	type ClientVoiceOpcode,
	isServerBinaryVoiceOpcode,
	isServerVoiceOpcode,
	isVoiceOpcode,
	type ServerVoiceOpcode,
	VOICE_DAVE_PROTOCOL_VERSION,
	VOICE_FEATURE_NAME_BYTES_MAX,
	VOICE_FEATURES_MAX,
	VOICE_GATEWAY_ENCODING,
	VOICE_GATEWAY_PATH,
	VOICE_GATEWAY_VERSION,
	VOICE_SESSION_FEATURES,
	VOICE_SINK_WANTS_MAX_FPS_FIELD,
	VoiceCloseCode,
	VoiceFeature,
	VoiceMediaTransportContract,
	VoiceOpcode,
	voiceOpcodeName,
} from '../protocol/VoiceOpcode.generated';
import type {
	DAVEMediaInbound,
	DAVEOutbound,
	IdentifyPayload,
	MediaSinkWantsSendPayload,
	ResumePayload,
	SelectProtocolQUICPayload,
	SpeakingSendPayload,
	StreamParameters,
	VoiceFrame,
} from '../protocol/VoiceProtocol';
import {
	DAVEInboundKind,
	DAVEOutboundKind,
	decodeDAVEBinaryInbound,
	deriveDAVEGroupIdBytes,
	encodeClientBinaryVoiceFrame,
	encodeCommitWelcomeFrames,
	encodeDAVEOutbound,
	isDAVEBinaryInboundOpcode,
	isPriorityFlagActive,
	isSoundshareFlagActive,
	isSpeakingFlagActive,
	parseBinaryVoiceFrame,
	type RawBinaryVoiceFrame,
	VoiceGatewayFrameBytesMax,
	VoiceProtocolTransport,
	VoiceTransportMode,
	VoiceVideoSource,
	voiceGatewayBinaryFrameBytesMax,
} from '../protocol/VoiceProtocol';
import {
	decodeVoiceMediaLimits,
	VOICE_QOS_ACK_INTERVAL_MS,
	VOICE_QOS_LIMITS_VERSION,
	type VoiceMediaLimitsAck,
	type VoiceMediaReceiveBudget,
	type VoiceMediaReceiveReport,
	voiceMediaLimitsAckPayload,
	voiceMediaReceiveReportPayload,
	voiceQosReceiveBudgetNegotiated,
} from '../protocol/VoiceQos';
import type {VoiceClientLogger} from './VoiceClientLogger';
import {VoiceGatewayHeartbeat, VoiceHeartbeatAckDisposition} from './VoiceGatewayHeartbeat';
import {
	assertOfferedVoiceStream,
	assertOutboundMediaSinkLayer,
	normalizeOutboundVoiceVideoStreams,
	requireAudioCodec,
	requireMediaSinkWantsQuality,
	requireVideoCodec,
	VOICE_GATEWAY_STREAMS_MAX,
	VoiceGatewayPayloadDecoder,
} from './VoiceGatewayPayloadDecoder';
import {VoiceGatewaySequenceJournal} from './VoiceGatewaySequenceJournal';
import {
	type MutableVoiceSocket,
	type VoiceDAVEControlDelivery,
	VoiceDAVEOutboundResult,
	VoiceGatewayFrameType,
	type VoiceGatewaySocketEvents,
	type VoiceGatewaySocketOptions,
	type VoiceGrantDeadline,
	VoiceHandshakePhase,
	type VoiceIdentifyParams,
	type VoiceMediaSinkWantsRequest,
	type VoiceSelectProtocolQUIC,
	VoiceSequenceDisposition,
	VoiceSocketCloseInitiator,
	type VoiceSocketFactory,
	VoiceSocketState,
	type VoiceTimers,
	type VoiceVideoSend,
} from './VoiceGatewaySocketContracts';
import {requireVoiceSessionId, requireVoiceUserId} from './VoiceIdentityInvariants';
import {buildVoiceVideoSendPayload} from './VoiceVideoPayload';
import {
	isRecord,
	requireNonEmptyString,
	requireSafeUnsignedInteger,
	requireSSRC,
	requireSSRCOrZero,
} from './VoiceWireValidation';

export const VoiceSocketCloseIntent = Object.freeze({
	LEAVE: 'leave',
	RESUME: 'resume',
	MOVED: 'moved',
} as const);

export type VoiceSocketCloseIntent = (typeof VoiceSocketCloseIntent)[keyof typeof VoiceSocketCloseIntent];

function voiceSocketCloseCode(intent: VoiceSocketCloseIntent): number {
	switch (intent) {
		case VoiceSocketCloseIntent.LEAVE:
			return WebSocketCloseCode.NORMAL_CLOSURE;
		case VoiceSocketCloseIntent.RESUME:
			return WebSocketCloseCode.CLIENT_RESUMABLE;
		case VoiceSocketCloseIntent.MOVED:
			return VoiceCloseCode.VOICE_SESSION_MOVED;
	}
}

const SERVER_BINARY_OPCODE_OFFSET = 2;
const TEXT_FRAME_BYTES_MAX = VoiceGatewayFrameBytesMax.DEFAULT;

export function voiceGatewayUrl(endpoint: string): string {
	const url = new URL(endpoint);
	url.pathname = `${url.pathname.replace(/\/+$/, '')}${VOICE_GATEWAY_PATH}`;
	url.search = `v=${VOICE_GATEWAY_VERSION}&encoding=${VOICE_GATEWAY_ENCODING}`;
	url.hash = '';
	return url.toString();
}

function decodeDAVEBinaryFrame(frame: RawBinaryVoiceFrame): DAVEMediaInbound | null {
	return isDAVEBinaryInboundOpcode(frame.op) ? decodeDAVEBinaryInbound(frame.op, frame.payload) : null;
}

export const VOICE_GATEWAY_HELLO_TIMEOUT_MS = 20_000;
export const VOICE_GATEWAY_BACKOFF_MIN_MS = 1_000;
export const VOICE_GATEWAY_BACKOFF_MAX_MS = 5_000;
export const VOICE_GATEWAY_HEARTBEAT_MAX_RESUME_MS = 60_000;
export const VOICE_GATEWAY_MISSED_HEARTBEAT_LIMIT = 2;
export const VOICE_GATEWAY_BACKOFF_FACTOR = 2;
export const VOICE_GATEWAY_BACKOFF_JITTER_FACTOR = 0.25;
export const VOICE_GATEWAY_REOPEN_BOUND_MIN_MS = 300;
export const VOICE_GATEWAY_REOPEN_BOUND_OPEN_FACTOR = 3;
export const VOICE_GATEWAY_REOPEN_BOUND_RTO_FLOOR_MS = 1_250;
export const VOICE_GATEWAY_RETRY_NOW_JITTER_MS = 250;
export const VOICE_GATEWAY_OPEN_STALL_MIN_MS = 250;
export const VOICE_GATEWAY_OPEN_STALL_OPEN_FACTOR = 2;
const RECONNECT_ATTEMPTS_BEFORE_DISCONNECT = 4;
const ESTABLISHED_SESSION_STABLE_MS = 30_000;
const UINT16_MAX = 0xffff;
const DIRECT_CONSENT_WINDOW_MS = 1_250;
const VOICE_GATEWAY_DAVE_CONTROL_PENDING_MAX = 256;
const MEDIA_SINK_WANTS_SSRC_MAX = VOICE_MEDIA_SINK_WANTS_LAYERS_MAX;

const VoiceFreshHandshakeReason = Object.freeze({
	CONNECTION_NOT_RESUMABLE: 'connection_not_resumable',
	DAVE_CONTROL_UNACKNOWLEDGED: 'dave_control_unacknowledged',
	DAVE_OUTBOUND_UNACKNOWLEDGED: 'dave_outbound_unacknowledged',
	QOS_NEGOTIATION_REFUSED: 'qos_negotiation_refused',
	MIGRATE_NEGOTIATION_REFUSED: 'migrate_negotiation_refused',
} as const);

type VoiceFreshHandshakeReason = (typeof VoiceFreshHandshakeReason)[keyof typeof VoiceFreshHandshakeReason];

function helloFeatures(value: unknown): ReadonlySet<string> {
	if (!Array.isArray(value) || value.length > VOICE_FEATURES_MAX) {
		return new Set();
	}
	const features = new Set<string>();
	for (const feature of value) {
		if (typeof feature === 'string' && feature.length > 0 && feature.length <= VOICE_FEATURE_NAME_BYTES_MAX) {
			features.add(feature);
		}
	}
	return features;
}

type VoiceDAVEControlResolver = () => DAVEMediaInbound | Promise<DAVEMediaInbound | null> | null;

interface VoiceOpcodeSnapshot {
	readonly op: number;
	readonly name: string;
	readonly seq: number | null;
}

interface VoiceHandshakeMilestoneTiming {
	readonly elapsedMs: number | null;
	readonly deltaMs: number | null;
}

interface VoiceSocketCloseInitiated {
	readonly initiator: typeof VoiceSocketCloseInitiator.CLIENT;
	readonly code: number;
	readonly reason: string;
}

interface VoiceInboundFailure {
	readonly code: VoiceCloseCode;
	readonly closeReason: string;
	readonly reasonCode: string;
	readonly details: Record<string, unknown>;
}

const VoiceInboundSequenceKind = Object.freeze({
	ABSENT: 'absent',
	PRESENT: 'present',
} as const);

type InboundVoiceTextFrame =
	| {
			readonly sequenceKind: typeof VoiceInboundSequenceKind.ABSENT;
			readonly sequence: null;
			readonly op: number;
			readonly data: unknown;
	  }
	| {
			readonly sequenceKind: typeof VoiceInboundSequenceKind.PRESENT;
			readonly sequence: unknown;
			readonly op: number;
			readonly data: unknown;
	  };

interface UnknownInboundVoiceOpcodeContext {
	readonly frameType: VoiceGatewayFrameType;
	readonly opcode: number;
	readonly sequence: number | null;
	readonly sequenceAlreadyApplied: boolean;
	readonly payloadByteLength: number | null;
}

type VoiceFrameDecodeResult = {ok: true; frame: InboundVoiceTextFrame} | {ok: false; failure: VoiceInboundFailure};

export function isFatalVoiceCloseCode(code: number): boolean {
	switch (code) {
		case VoiceCloseCode.UNKNOWN_OPCODE:
		case VoiceCloseCode.DECODE_ERROR:
		case VoiceCloseCode.NOT_AUTHENTICATED:
		case VoiceCloseCode.AUTHENTICATION_FAILED:
		case VoiceCloseCode.ALREADY_AUTHENTICATED:
		case VoiceCloseCode.SERVER_NOT_FOUND:
		case VoiceCloseCode.UNKNOWN_PROTOCOL:
		case VoiceCloseCode.DISCONNECTED:
		case VoiceCloseCode.UNKNOWN_ENCRYPTION_MODE:
		case VoiceCloseCode.DAVE_REQUIRED:
		case VoiceCloseCode.BAD_REQUEST:
		case VoiceCloseCode.RATE_LIMITED:
		case VoiceCloseCode.DISCONNECTED_ALL:
		case VoiceCloseCode.SESSION_NO_LONGER_VALID:
		case VoiceCloseCode.VOICE_SESSION_MOVED:
		case VoiceCloseCode.ROOM_KIND_MISMATCH:
			return true;
		default:
			return false;
	}
}

export function isResumeVoiceCloseCode(code: number): boolean {
	return code === VoiceCloseCode.WEBRTC_CRASHED || code === VoiceCloseCode.VOICE_SERVER_CRASHED;
}

const VOICE_SERVER_GONE_CLOSE_REASONS: ReadonlySet<string> = new Set([
	'node_full',
	'voice_server_draining',
	'voice_server_unavailable',
	'voice_ssrc_clash',
	'outbound_encoding_failed',
]);

export function voiceCloseResumes(code: number, reason: string): boolean {
	return isResumeVoiceCloseCode(code) && !VOICE_SERVER_GONE_CLOSE_REASONS.has(reason);
}

function voiceOpcodeSnapshot(op: number, seq: number | null): VoiceOpcodeSnapshot {
	return {op, name: voiceOpcodeName(op), seq};
}

function inboundDecodeFailure(
	reasonCode: string,
	details: Record<string, unknown>,
	closeReason: string,
): VoiceInboundFailure {
	return {
		code: VoiceCloseCode.DECODE_ERROR,
		closeReason,
		reasonCode,
		details,
	};
}

function malformedVoiceGatewayFrameFailure(reasonCode: string, details: Record<string, unknown>): VoiceInboundFailure {
	return inboundDecodeFailure(reasonCode, details, 'Malformed voice gateway frame');
}

function inboundHandshakeOrderFailure(
	opcode: ServerVoiceOpcode,
	phase: VoiceHandshakePhase,
	expectedPhases: ReadonlyArray<VoiceHandshakePhase>,
): VoiceInboundFailure {
	const opcodeName = voiceOpcodeName(opcode);
	return {
		code: VoiceCloseCode.BAD_REQUEST,
		closeReason: `Voice ${opcodeName} is out of order`,
		reasonCode: 'handshake_opcode_out_of_order',
		details: {
			op: opcode,
			name: opcodeName,
			handshakePhase: phase,
			expectedHandshakePhases: expectedPhases,
		},
	};
}

function inboundErrorDiagnostics(error: unknown): Record<string, unknown> {
	return {errorType: getErrorDiagnosticType(error)};
}

function voicePayloadTypeName(value: unknown): string {
	if (value == null) {
		return 'null';
	}
	return typeof value;
}

function voiceStringLength(value: unknown): number | null {
	if (typeof value !== 'string') {
		return null;
	}
	return value.length;
}

function voiceWirePayloadRecord(data: unknown): Record<string, unknown> | null {
	if (!isRecord(data)) {
		return null;
	}
	return data;
}

function voiceWireArrayLength(payload: Record<string, unknown> | null, key: string): number {
	if (payload == null) {
		return 0;
	}
	const value = payload[key];
	if (!Array.isArray(value)) {
		return 0;
	}
	return value.length;
}

function voiceWireBoolean(payload: Record<string, unknown> | null, key: string): boolean | null {
	if (payload == null) {
		return null;
	}
	const value = payload[key];
	if (typeof value !== 'boolean') {
		return null;
	}
	return value;
}

function voiceWireHasNumber(payload: Record<string, unknown> | null, key: string): boolean {
	if (payload == null) {
		return false;
	}
	return typeof payload[key] === 'number';
}

function voiceWireOpcodeSummary(opcode: VoiceOpcode, data: unknown): Record<string, unknown> {
	const payload = voiceWirePayloadRecord(data);
	switch (opcode) {
		case VoiceOpcode.IDENTIFY:
			return {
				kind: 'identify',
				streamCount: voiceWireArrayLength(payload, 'streams'),
				video: voiceWireBoolean(payload, 'video'),
			};
		case VoiceOpcode.RESUME:
			return {
				kind: 'resume',
				hasSequenceAck: voiceWireHasNumber(payload, 'seq_ack'),
			};
		case VoiceOpcode.READY:
			return {
				kind: 'ready',
				modeCount: voiceWireArrayLength(payload, 'modes'),
				streamCount: voiceWireArrayLength(payload, 'streams'),
			};
		default:
			return voiceWireValueSummary(data);
	}
}

function voiceWireLogAttributes(opcode: VoiceOpcode, data: unknown, sequence: number | null): Record<string, unknown> {
	const summary = voiceWireOpcodeSummary(opcode, data);
	if (sequence == null) {
		return summary;
	}
	return {...summary, sequence};
}

function voiceWireValueSummary(value: unknown): Record<string, unknown> {
	if (value == null) {
		return {payloadType: 'null'};
	}
	if (Array.isArray(value)) {
		return {payloadType: 'array', itemCount: value.length};
	}
	if (isRecord(value)) {
		return {payloadType: 'object', fieldCount: Object.keys(value).length};
	}
	if (typeof value === 'string') {
		return {payloadType: 'string', codeUnitLength: value.length};
	}
	return {payloadType: typeof value};
}

function UTF8LengthWithinLimit(value: string, maximum: number): boolean {
	let byteLength = 0;
	for (let index = 0; index < value.length; index += 1) {
		const codeUnitLength = UTF8CodeUnitLength(value, index);
		byteLength += codeUnitLength;
		if (codeUnitLength === 4) {
			index += 1;
		}
		if (byteLength > maximum) {
			return false;
		}
	}
	return true;
}

function UTF8CodeUnitLength(value: string, index: number): 1 | 2 | 3 | 4 {
	const codeUnit = value.charCodeAt(index);
	if (codeUnit <= 0x7f) {
		return 1;
	}
	if (codeUnit <= 0x7ff) {
		return 2;
	}
	if (codeUnit < 0xd800) {
		return 3;
	}
	if (codeUnit > 0xdbff) {
		return 3;
	}
	return UTF8HighSurrogateLength(value, index);
}

function UTF8HighSurrogateLength(value: string, index: number): 3 | 4 {
	if (index + 1 >= value.length) {
		return 3;
	}
	const next = value.charCodeAt(index + 1);
	if (next >= 0xdc00 && next <= 0xdfff) {
		return 4;
	}
	return 3;
}

function DAVEInboundSummary(message: DAVEMediaInbound): Record<string, unknown> {
	switch (message.kind) {
		case DAVEInboundKind.EXECUTE_TRANSITION:
			return {kind: message.kind};
		case DAVEInboundKind.PREPARE_EPOCH:
			return {
				kind: message.kind,
				protocolVersion: message.protocolVersion,
				groupIdByteLength: message.groupId.byteLength,
			};
		case DAVEInboundKind.EXTERNAL_SENDER_PACKAGE:
			return {kind: message.kind, packageByteLength: message.package.byteLength};
		case DAVEInboundKind.PROPOSALS:
			return {kind: message.kind, proposalsByteLength: message.proposals.byteLength};
		case DAVEInboundKind.ANNOUNCE_COMMIT:
			return {kind: message.kind, commitByteLength: message.commit.byteLength};
		case DAVEInboundKind.WELCOME:
			return {kind: message.kind, welcomeByteLength: message.welcome.byteLength};
	}
}

export interface VoiceDAVEPrepareTransition {
	readonly transitionId: number;
	readonly protocolVersion: number;
}

export function decodeDAVEPrepareTransition(data: unknown): VoiceDAVEPrepareTransition | null {
	if (!isRecord(data) || !isUint16(data.transition_id) || !isUint16(data.protocol_version)) {
		return null;
	}
	return {transitionId: data.transition_id, protocolVersion: data.protocol_version};
}

function isUint16(value: unknown): value is number {
	return typeof value === 'number' && Number.isInteger(value) && value >= 0 && value <= UINT16_MAX;
}

function isDAVEProtocolVersion(value: unknown): value is number {
	return value === VOICE_DAVE_PROTOCOL_VERSION;
}

function protectedDAVEProtocolVersion(protection: MediaProtection): number {
	return protection === MediaProtection.TRANSPORT ? STAGE_DAVE_PROTOCOL_VERSION : VOICE_DAVE_PROTOCOL_VERSION;
}

function isDAVETextOpcode(op: ServerVoiceOpcode): boolean {
	return op === VoiceOpcode.DAVE_EXECUTE_TRANSITION || op === VoiceOpcode.DAVE_PREPARE_EPOCH;
}

function isSafeUnsignedInteger(value: unknown): value is number {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= 0;
}

interface VoiceGatewayPendingReconnect {
	readonly wasClean: boolean;
	readonly code: number;
	readonly reason: string;
	readonly dueAt: number;
}

export class VoiceGatewaySocket extends EventEmitter<VoiceGatewaySocketEvents> {
	private url: string;
	private readonly socketFactory: VoiceSocketFactory;
	private readonly timers: VoiceTimers;
	private readonly logger: VoiceClientLogger;
	private readonly helloTimeoutMs: number;
	private readonly reconnectBackoff: ExponentialBackoff;
	private readonly jitterSource: () => number;
	private heldBackoffDelay: number | null = null;
	private readonly heartbeat: VoiceGatewayHeartbeat;
	private readonly sequenceJournal: VoiceGatewaySequenceJournal;
	private readonly payloadDecoder = new VoiceGatewayPayloadDecoder();

	private socket: MutableVoiceSocket | null = null;
	private connectionState: VoiceSocketState = VoiceSocketState.DISCONNECTED;
	private serverId: string | null = null;
	private channelId: string | null = null;
	private daveGroupId: string | null = null;
	private videoSource: VoiceVideoSource = VoiceVideoSource.CAMERA;
	private mediaProtection: MediaProtection = MediaProtection.DAVE;
	private sessionId: string | null = null;
	private userId: string | null = null;
	private token: string | null = null;
	private identifyStreams: ReadonlyArray<StreamParameters> = [];
	private identifyPayload: IdentifyPayload | null = null;
	private resumable = false;
	private identifyEarlyMedia = false;
	private socketOpened = false;
	private unopenedAttempts = 0;
	private qosNegotiatedValue = false;
	private qosVersionValue = 0;
	private nodeFeaturesValue: ReadonlySet<string> = new Set();
	private audioDtxValue = false;
	private directDropped = 0;
	private directConsentSentAt: Array<number> = [];
	private qosAckSentAt: number | null = null;
	private migrateNegotiatedValue = false;
	private heldFrames: Array<unknown> | null = null;
	private adoptFirstSequence = false;
	private movedSessionAdopted = false;
	private moveTicketSpent = false;
	private grantDeadline: VoiceGrantDeadline | null = null;

	private helloTimeoutHandle: number | null = null;
	private reconnectTimeoutHandle: number | null = null;
	private socketOpenStartedAt: number | null = null;
	private openReferenceMs: number | null = null;
	private mediaRecoveryDeadlineMs: number | null = null;
	private openBoundHandle: number | null = null;
	private openStallHandle: number | null = null;
	private openBoundElapsedMs: number | null = null;
	private pendingReconnect: VoiceGatewayPendingReconnect | null = null;
	private handshakeStartedAt: number | null = null;
	private handshakeLastMilestoneAt: number | null = null;
	private mediaPathImpaired = false;
	private signalProbeHandle: number | null = null;
	private lastInboundOp: VoiceOpcodeSnapshot | null = null;
	private lastOutboundOp: VoiceOpcodeSnapshot | null = null;
	private forceFreshHandshake = false;
	private unresolvedResumes = 0;
	private sessionEstablishedAt: number | null = null;
	private disposed = false;
	private daveControlTail: Promise<void> | null = null;
	private daveControlGeneration = 0;
	private daveControlPending = 0;
	private heldParticipantEvents = 0;
	private handshakePhase: VoiceHandshakePhase = VoiceHandshakePhase.DISCONNECTED;

	constructor(options: VoiceGatewaySocketOptions) {
		super();
		this.url = options.url;
		this.socketFactory = options.socketFactory;
		this.timers = options.timers;
		this.logger = options.logger;
		this.helloTimeoutMs = options.helloTimeoutMs;
		this.jitterSource = options.jitterSource;
		this.reconnectBackoff = new ExponentialBackoff({
			minDelay: options.backoffMinMs,
			maxDelay: options.backoffMaxMs,
			factor: VOICE_GATEWAY_BACKOFF_FACTOR,
			jitter: true,
			jitterFactor: VOICE_GATEWAY_BACKOFF_JITTER_FACTOR,
			random: options.jitterSource,
		});
		this.sequenceJournal = new VoiceGatewaySequenceJournal({
			onFailure: (failure) =>
				this.closeForInboundFailure(malformedVoiceGatewayFrameFailure(failure.reason, {...failure})),
		});
		this.heartbeat = new VoiceGatewayHeartbeat({
			timers: this.timers,
			logger: this.logger,
			maximumResumeAgeMs: options.heartbeatMaxResumeMs,
			missedHeartbeatLimit: Math.max(1, options.missedHeartbeatLimit),
			readSequence: () => this.lastSeq,
			sendHeartbeat: (payload) => this.send(VoiceOpcode.HEARTBEAT, payload),
			onTimeout: () => this.handleHeartbeatTimeout(),
			onPing: (RTTMs) => this.emit('ping', RTTMs),
		});
	}

	observeMediaRtt(rttMs: number | null): void {
		if (
			this.connectionState !== VoiceSocketState.CONNECTED ||
			this.handshakePhase !== VoiceHandshakePhase.ESTABLISHED
		) {
			this.clearSignalProbe();
			return;
		}
		if (rttMs == null || !Number.isFinite(rttMs) || rttMs <= 0) {
			return;
		}
		if (rttMs > VOICE_GATEWAY_REOPEN_BOUND_RTO_FLOOR_MS) {
			this.clearSignalProbeTimer();
			this.mediaPathImpaired = true;
			return;
		}
		if (!this.mediaPathImpaired) {
			return;
		}
		this.mediaPathImpaired = false;
		if (!this.mayResumeEarly() || !this.heartbeat.requestNow()) {
			return;
		}
		const boundMs = Math.max(VOICE_GATEWAY_REOPEN_BOUND_RTO_FLOOR_MS, rttMs * VOICE_GATEWAY_REOPEN_BOUND_OPEN_FACTOR);
		this.logger.info('voice.signaling_probe.sent', {mediaRttMs: rttMs, boundMs});
		this.armSignalProbe(boundMs, boundMs);
	}

	private mayResumeEarly(): boolean {
		return (
			this.handshakePhase === VoiceHandshakePhase.ESTABLISHED &&
			this.resumeStillFresh() &&
			this.pendingDAVEHandshakeReason() == null
		);
	}

	private armSignalProbe(delayMs: number, boundMs: number): void {
		this.signalProbeHandle = this.timers.setTimeout(() => {
			this.signalProbeHandle = null;
			const waitedMs = this.heartbeat.unansweredMs(this.timers.now());
			if (waitedMs == null || !this.mayResumeEarly()) {
				return;
			}
			if (waitedMs < boundMs) {
				this.armSignalProbe(boundMs - waitedMs, boundMs);
				return;
			}
			this.logger.warn('voice.signaling_probe.unanswered', {boundMs, waitedMs});
			this.handleHeartbeatTimeout();
		}, delayMs);
	}

	private clearSignalProbeTimer(): void {
		if (this.signalProbeHandle != null) {
			this.timers.clearTimeout(this.signalProbeHandle);
			this.signalProbeHandle = null;
		}
	}

	private clearSignalProbe(): void {
		this.clearSignalProbeTimer();
		this.mediaPathImpaired = false;
	}

	get stateName(): string {
		return this.connectionState;
	}

	get qosNegotiated(): boolean {
		return this.qosNegotiatedValue;
	}

	get nodeFeatures(): ReadonlySet<string> {
		return this.nodeFeaturesValue;
	}

	get audioDtxEnabled(): boolean {
		return this.audioDtxValue;
	}

	get directNegotiated(): boolean {
		return (
			this.identifyPayload?.features?.includes(VoiceFeature.DIRECT) === true &&
			this.nodeFeaturesValue.has(VoiceFeature.DIRECT)
		);
	}

	get directFramesDropped(): number {
		return this.directDropped;
	}

	get qosVersion(): number {
		return this.qosVersionValue;
	}

	get migrateNegotiated(): boolean {
		return this.migrateNegotiatedValue;
	}

	get lastSequence(): number {
		return this.lastSeq;
	}

	get measuredOpenMs(): number | null {
		return this.openReferenceMs;
	}

	get opened(): boolean {
		return this.socketOpened;
	}

	retryReconnectNow(): boolean {
		const pending = this.pendingReconnect;
		if (pending == null || this.reconnectTimeoutHandle == null || this.disposed) {
			return false;
		}
		this.clearReconnectTimeout();
		const doublings = Math.min(Math.max(this.unopenedAttempts - 1, 0), 16);
		const windowMs = VOICE_GATEWAY_RETRY_NOW_JITTER_MS * 2 ** doublings;
		const remainingMs = Math.max(0, pending.dueAt - this.timers.now());
		const delay = Math.min(remainingMs, Math.floor(this.jitterSource() * windowMs));
		this.logger.info('voice.reconnect.retried_now', {code: pending.code, delay, windowMs});
		this.reconnectAfter(delay, pending.wasClean, pending.code, pending.reason);
		return true;
	}

	reopenStalledNow(): boolean {
		const startedAt = this.socketOpenStartedAt;
		if (this.disposed || this.socket == null || this.socketOpened || startedAt == null) {
			return false;
		}
		const pendingMs = this.timers.now() - startedAt;
		if (pendingMs < this.openStallMs()) {
			return false;
		}
		this.logger.info('voice.signaling_socket.stalled_open_replaced', {pendingMs, attempt: this.unopenedAttempts + 1});
		this.openSocket();
		return true;
	}

	private get lastSeq(): number {
		return this.sequenceJournal.lastSequence;
	}

	connect(params: VoiceIdentifyParams): boolean {
		if (this.connectionState !== VoiceSocketState.DISCONNECTED) {
			return false;
		}
		const userId = requireVoiceUserId(params.userId, 'voice identify');
		const sessionId = requireVoiceSessionId(params.sessionId, userId, 'voice identify');
		invariant(params.streams.length <= VOICE_GATEWAY_STREAMS_MAX, 'voice identify streams exceeds its bounded maximum');
		params.streams.forEach(assertOfferedVoiceStream);
		this.serverId = params.serverId;
		this.channelId = params.channelId;
		this.daveGroupId = params.daveGroupId;
		this.videoSource = params.videoSource;
		this.sessionId = sessionId;
		this.userId = userId;
		this.token = params.token;
		this.identifyStreams = params.streams;
		this.identifyPayload = {
			server_id: params.serverId,
			channel_id: params.channelId,
			user_id: userId,
			session_id: sessionId,
			token: params.token,
			video: params.video,
			streams: params.streams,
			max_dave_protocol_version: params.daveProtocolVersion,
			...(params.nativeEngine ? {engine: 'native' as const} : {}),
			...(params.earlyMediaBinding == null
				? {}
				: {
						early_media: {
							v: VoiceMediaTransportContract.EARLY_MEDIA_VERSION,
							binding: params.earlyMediaBinding,
						},
					}),
			...(params.qosLimits ? {qos_limits: VOICE_QOS_LIMITS_VERSION} : {}),
			features: params.direct === true ? [...VOICE_SESSION_FEATURES, VoiceFeature.DIRECT] : VOICE_SESSION_FEATURES,
			...(params.migrate === true || params.move != null ? {migrate: VOICE_MIGRATE_VERSION} : {}),
			...(params.move == null ? {} : {move: params.move}),
		};
		this.moveTicketSpent = false;
		this.openReferenceMs = params.measuredOpenMs ?? null;
		this.mediaRecoveryDeadlineMs = params.mediaRecoveryDeadlineMs ?? null;
		this.grantDeadline = params.grantDeadline ?? null;
		this.heldFrames = params.move?.kind === VoiceIdentifyMoveKind.MOVE ? [] : null;
		this.adoptFirstSequence = params.move?.kind === VoiceIdentifyMoveKind.RESCUE;
		this.mediaProtection = params.mediaProtection;
		this.setConnectionState(VoiceSocketState.CONNECTING, 'connect requested');
		this.openSocket();
		return true;
	}

	selectProtocolQuic(data: VoiceSelectProtocolQUIC): void {
		this.requireProtocolSelectionPhase();
		const address = requireNonEmptyString(data.address, 'voice select protocol address');
		invariant(address.length <= 253, 'voice select protocol address is too long');
		const port = requireSafeUnsignedInteger(data.port, 'voice select protocol port');
		invariant(port >= 1 && port <= 65_535, 'voice select protocol port must fit a QUIC UDP port');
		invariant(data.mode === VoiceTransportMode.QUIC_TLS_1_3, 'voice select protocol mode must use QUIC TLS 1.3');
		VoiceCodecAdvertisementValidation.assertRustValidated(data.codecs);
		const payload: SelectProtocolQUICPayload = {
			protocol: VoiceProtocolTransport.QUIC,
			data: {address, port, mode: VoiceTransportMode.QUIC_TLS_1_3},
			codecs: data.codecs,
		};
		this.sendProtocolSelection(payload);
	}

	private requireProtocolSelectionPhase(): void {
		invariant(
			this.handshakePhase === VoiceHandshakePhase.AWAITING_PROTOCOL_SELECTION,
			`voice select protocol requires Ready, received ${this.handshakePhase}`,
		);
	}

	private sendProtocolSelection(payload: SelectProtocolQUICPayload): void {
		this.handshakePhase = VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION;
		if (!this.send(VoiceOpcode.SELECT_PROTOCOL, payload)) {
			this.reconnectFresh('select protocol payload could not be sent', 'Voice Select Protocol send failed');
		}
	}

	sendSessionUpdate(codecs: ReadonlyArray<CodecParameters>): boolean {
		VoiceCodecAdvertisementValidation.assertRustValidated(codecs);
		return this.send(VoiceOpcode.SESSION_UPDATE, {codecs});
	}

	sendSpeaking(flags: number, SSRC: SSRC): boolean {
		if (!this.serverAcceptsSessionOps()) {
			return false;
		}
		const payload: SpeakingSendPayload = {speaking: flags, ssrc: SSRC};
		return this.send(VoiceOpcode.SPEAKING, payload);
	}

	sendVideo(data: VoiceVideoSend): boolean {
		if (!this.serverAcceptsSessionOps()) {
			return false;
		}
		const marked = data.source === VoiceVideoSource.SCREEN && this.videoSource === VoiceVideoSource.CAMERA;
		invariant(!marked || this.directNegotiated, 'voice video screen source needs a direct session');
		const source = marked ? {source: data.source} : {};
		if (data.source === VoiceVideoSource.CAMERA) {
			requireSSRC(data.audioSsrc, 'voice video audio');
		} else {
			requireSSRCOrZero(data.audioSsrc, 'voice video screen audio');
		}
		const videoSSRC = requireSSRCOrZero(data.videoSsrc, 'voice video video');
		const streams = normalizeOutboundVoiceVideoStreams(data.streams);
		if (videoSSRC === 0) {
			invariant(data.rtxSsrc == null, 'voice video clear state must not include an RTX SSRC');
			invariant(streams == null || streams.length === 0, 'voice video clear state must not include streams');
			return this.send(VoiceOpcode.VIDEO, {
				...buildVoiceVideoSendPayload({
					audioSsrc: data.audioSsrc,
					videoSsrc: videoSSRC,
					rtxSsrc: null,
					streams: null,
				}),
				...source,
			});
		}
		invariant(data.rtxSsrc != null, 'published voice video state must include an RTX SSRC');
		const RTXSSRC = requireSSRC(data.rtxSsrc, 'voice video rtx');
		invariant(streams != null && streams.length > 0, 'voice video state with published video must include streams');
		const primary = streams.find((stream) => stream.ssrc === videoSSRC);
		invariant(primary != null, 'voice video state must include its primary video stream');
		invariant(primary.rtxSsrc != null, 'voice video primary stream must include an RTX SSRC');
		const primaryRTXSSRC = requireSSRC(primary.rtxSsrc, 'voice video primary stream rtx');
		invariant(primaryRTXSSRC === RTXSSRC, 'voice video RTX SSRC must match its primary video stream');
		return this.send(VoiceOpcode.VIDEO, {
			...buildVoiceVideoSendPayload({
				audioSsrc: data.audioSsrc,
				videoSsrc: videoSSRC,
				rtxSsrc: RTXSSRC,
				streams,
			}),
			...source,
		});
	}

	sendMediaSinkWants(request: VoiceMediaSinkWantsRequest): boolean {
		if (
			this.handshakePhase !== VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION &&
			this.handshakePhase !== VoiceHandshakePhase.ESTABLISHED
		) {
			return false;
		}
		requireMediaSinkWantsQuality(request.anyQuality, 'media sink wants anyQuality');
		invariant(
			request.layers.length <= MEDIA_SINK_WANTS_SSRC_MAX,
			'media sink wants layers exceeds its bounded maximum',
		);
		const pixelCounts: Record<string, number> = {};
		const maxFps: Record<string, number> = {};
		const qualityBySSRC: Record<string, number> = {};
		const seenSSRCs = new Set<SSRC>();
		const sendsMaxFps = this.nodeFeaturesValue.has(VoiceFeature.VIDEO_MAX_FPS);
		for (const [index, layer] of request.layers.entries()) {
			assertOutboundMediaSinkLayer(layer, index);
			invariant(!seenSSRCs.has(layer.ssrc), `media sink wants layers contains duplicate SSRC ${layer.ssrc}`);
			seenSSRCs.add(layer.ssrc);
			qualityBySSRC[String(layer.ssrc)] = layer.quality;
			if (layer.pixelCount != null) {
				pixelCounts[String(layer.ssrc)] = layer.pixelCount;
			}
			if (sendsMaxFps && layer.maxFps != null) {
				maxFps[String(layer.ssrc)] = layer.maxFps;
			}
		}
		const payload: MediaSinkWantsSendPayload = {
			any: request.anyQuality,
			pixelCounts,
			...(Object.keys(maxFps).length === 0 ? {} : {[VOICE_SINK_WANTS_MAX_FPS_FIELD]: maxFps}),
			...qualityBySSRC,
		};
		return this.send(VoiceOpcode.MEDIA_SINK_WANTS, payload);
	}

	sendDirectOffer(payload: Readonly<Record<string, unknown>>): boolean {
		return this.sendDirect(VoiceOpcode.DIRECT_OFFER, payload);
	}

	sendDirectCandidate(payload: Readonly<Record<string, unknown>>): boolean {
		return this.sendDirect(VoiceOpcode.DIRECT_CANDIDATE, payload);
	}

	sendDirectStatus(payload: Readonly<Record<string, unknown>>): boolean {
		return this.sendDirect(VoiceOpcode.DIRECT_STATUS, payload);
	}

	sendDirectConsent(consent: VoiceDirectConsent): boolean {
		if (!this.directNegotiated || this.handshakePhase !== VoiceHandshakePhase.ESTABLISHED) {
			return false;
		}
		const now = this.timers.now();
		this.directConsentSentAt = this.directConsentSentAt.filter((at) => now - at < DIRECT_CONSENT_WINDOW_MS);
		if (this.directConsentSentAt.length >= VOICE_DIRECT_CONSENT_PER_SECOND_MAX) {
			return false;
		}
		if (
			!this.send(VoiceOpcode.DIRECT_CONSENT, {
				consent: consent.consent,
				relay_only: consent.relayOnly,
				seq: consent.seq,
			})
		) {
			return false;
		}
		this.directConsentSentAt.push(now);
		return true;
	}

	private sendDirect(
		opcode: typeof VoiceOpcode.DIRECT_OFFER | typeof VoiceOpcode.DIRECT_CANDIDATE | typeof VoiceOpcode.DIRECT_STATUS,
		payload: Readonly<Record<string, unknown>>,
	): boolean {
		if (!this.directNegotiated || this.handshakePhase !== VoiceHandshakePhase.ESTABLISHED) {
			return false;
		}
		return this.send(opcode, payload);
	}

	sendNoRoute(): void {
		if (!this.serverAcceptsSessionOps()) {
			return;
		}
		this.send(VoiceOpcode.NO_ROUTE, {});
	}

	sendMediaLimitsAck(ack: VoiceMediaLimitsAck): boolean {
		if (!this.qosNegotiatedValue || this.handshakePhase !== VoiceHandshakePhase.ESTABLISHED) {
			return false;
		}
		const now = this.timers.now();
		if (this.qosAckSentAt != null && now - this.qosAckSentAt < VOICE_QOS_ACK_INTERVAL_MS) {
			return false;
		}
		if (!this.send(VoiceOpcode.MEDIA_LIMITS_ACK, voiceMediaLimitsAckPayload(ack))) {
			return false;
		}
		this.qosAckSentAt = now;
		return true;
	}

	sendMoveStatus(status: VoiceMoveStatus): boolean {
		if (!this.migrateNegotiatedValue || !this.serverEstablishedOrSelecting()) {
			return false;
		}
		return this.send(VoiceOpcode.MOVE_STATUS, voiceMoveStatusPayload(status));
	}

	sendMoveTracks(moveId: string, ssrcs: ReadonlyArray<SSRC>): boolean {
		if (
			!this.migrateNegotiatedValue ||
			ssrcs.length === 0 ||
			(this.handshakePhase !== VoiceHandshakePhase.ESTABLISHED &&
				this.handshakePhase !== VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION)
		) {
			return false;
		}
		return this.send(VoiceOpcode.MOVE_TRACKS, voiceMoveTracksPayload(moveId, ssrcs));
	}

	adoptMovedSession(): void {
		if (
			this.handshakePhase === VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION ||
			this.handshakePhase === VoiceHandshakePhase.AWAITING_PROTOCOL_SELECTION
		) {
			this.movedSessionAdopted = true;
			this.enterEstablishedSession('moved session adopted');
		}
	}

	continueSequenceAfter(lastSequence: number | null): void {
		const held = this.heldFrames;
		this.heldFrames = null;
		if (held == null) {
			return;
		}
		if (lastSequence != null) {
			this.sequenceJournal.continueAfter(lastSequence);
		} else {
			this.adoptFirstSequence = true;
		}
		for (const raw of held) {
			if (this.socket == null) {
				return;
			}
			this.handleMessage(raw);
		}
	}

	redirect(endpoint: string, token: string, grantDeadline: VoiceGrantDeadline | null): void {
		if (this.disposed || this.identifyPayload == null) {
			return;
		}
		this.url = endpoint;
		this.openReferenceMs = null;
		this.mediaRecoveryDeadlineMs = null;
		this.token = token;
		const {move: _replaced, ...identify} = this.identifyPayload;
		this.identifyPayload = {...identify, token};
		this.moveTicketSpent = isVoiceRescueTicket(token);
		this.grantDeadline = grantDeadline;
		this.logger.info('voice.signaling_socket.redirected', {resumable: this.resumable});
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: WebSocketCloseCode.CLIENT_RESUMABLE,
			reason: 'redirected',
		});
		this.setConnectionState(VoiceSocketState.DISCONNECTED, 'redirected');
		this.reconnectAfter(0, true, WebSocketCloseCode.NORMAL_CLOSURE, 'redirected');
	}

	private serverAcceptsSessionOps(): boolean {
		return (
			this.handshakePhase === VoiceHandshakePhase.ESTABLISHED ||
			this.handshakePhase === VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION ||
			this.handshakePhase === VoiceHandshakePhase.AWAITING_RESUMED
		);
	}

	private freshHandshakePending(): boolean {
		return (
			this.handshakePhase === VoiceHandshakePhase.AWAITING_FRESH_HELLO ||
			this.handshakePhase === VoiceHandshakePhase.AWAITING_READY ||
			this.handshakePhase === VoiceHandshakePhase.AWAITING_PROTOCOL_SELECTION
		);
	}

	private serverEstablishedOrSelecting(): boolean {
		return (
			this.handshakePhase === VoiceHandshakePhase.ESTABLISHED ||
			this.handshakePhase === VoiceHandshakePhase.AWAITING_PROTOCOL_SELECTION ||
			this.handshakePhase === VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION
		);
	}

	private afterReady(): boolean {
		return (
			this.serverEstablishedOrSelecting() ||
			(this.handshakePhase === VoiceHandshakePhase.AWAITING_RESUMED && this.migrateNegotiatedValue)
		);
	}

	private holdsFrame(raw: unknown, sequence: number | null): boolean {
		if (sequence == null) {
			return false;
		}
		const held = this.heldFrames;
		if (held != null) {
			if (held.length >= VOICE_MOVE_HELD_FRAMES_MAX) {
				this.closeForInboundFailure(
					malformedVoiceGatewayFrameFailure('sequence-application-overflow', {
						sequence,
						limit: VOICE_MOVE_HELD_FRAMES_MAX,
					}),
				);
				return true;
			}
			held.push(raw);
			return true;
		}
		if (this.adoptFirstSequence && !this.sequenceJournal.received) {
			this.adoptFirstSequence = false;
			this.sequenceJournal.continueAfter(sequence - 1);
		}
		return false;
	}

	sendMediaReceiveReport(
		reports: ReadonlyArray<VoiceMediaReceiveReport>,
		budget: VoiceMediaReceiveBudget | null = null,
	): boolean {
		const sentBudget = voiceQosReceiveBudgetNegotiated(this.qosVersionValue) ? budget : null;
		if (
			!this.qosNegotiatedValue ||
			this.handshakePhase !== VoiceHandshakePhase.ESTABLISHED ||
			(reports.length === 0 && sentBudget == null)
		) {
			return false;
		}
		return this.send(VoiceOpcode.MEDIA_RECEIVE_REPORT, voiceMediaReceiveReportPayload(reports, sentBudget));
	}

	reconnectAfterMediaTransportFailure(): void {
		this.reconnectFresh('media transport reconnect requested', 'Media transport disconnected');
	}

	reconnectAfterDAVEFailure(reason: string): void {
		this.reconnectFresh(`DAVE recovery requested: ${reason}`, 'DAVE signaling recovery');
	}

	private reconnectFresh(reason: string, closeReason: string): void {
		if (this.disposed) {
			return;
		}
		if (
			this.connectionState === VoiceSocketState.DISCONNECTED &&
			this.forceFreshHandshake &&
			this.reconnectTimeoutHandle != null
		) {
			return;
		}
		this.resumable = false;
		this.forceFreshHandshake = true;
		this.resetDAVEDeliveryAndSequencing();
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: WebSocketCloseCode.CLIENT_RESUMABLE,
			reason,
		});
		this.setConnectionState(VoiceSocketState.DISCONNECTED, reason);
		const resumeAtOnce = this.settleReconnectBudgetOnSessionLoss();
		if (this.hasExhaustedReconnectBudget()) {
			this.fullDisconnect(false, VoiceCloseCode.SESSION_TIMEOUT, closeReason);
			return;
		}
		this.scheduleReconnect(resumeAtOnce, false, VoiceCloseCode.SESSION_TIMEOUT, closeReason);
	}

	destroy(intent: VoiceSocketCloseIntent): void {
		this.disposed = true;
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: voiceSocketCloseCode(intent),
			reason: intent,
		});
		this.cleanupState();
		this.setConnectionState(VoiceSocketState.DISCONNECTED, 'destroy');
		this.removeAllListeners();
	}

	sendDAVEOutbound(message: DAVEOutbound): VoiceDAVEOutboundResult {
		const socket = this.socket;
		if (socket == null || socket.readyState !== SocketReadyState.OPEN) {
			return VoiceDAVEOutboundResult.NOT_OPEN;
		}
		if (!this.serverAcceptsSessionOps()) {
			return this.freshHandshakePending() ? VoiceDAVEOutboundResult.NOT_ESTABLISHED : VoiceDAVEOutboundResult.NOT_OPEN;
		}
		let sent = false;
		if (message.kind === DAVEOutboundKind.TRANSITION_READY) {
			sent = this.send(VoiceOpcode.DAVE_TRANSITION_READY, {transition_id: message.transitionId});
		} else if (message.kind === DAVEOutboundKind.INVALID_COMMIT_WELCOME) {
			sent = this.send(VoiceOpcode.MLS_INVALID_COMMIT_WELCOME, {transition_id: message.transitionId});
		} else {
			const encoded = encodeDAVEOutbound(message);
			const frames =
				message.kind === DAVEOutboundKind.COMMIT_WELCOME
					? encodeCommitWelcomeFrames(encoded.payload)
					: [encodeClientBinaryVoiceFrame(encoded.op, encoded.payload)];
			const maximumFrameByteLength = VoiceGatewayFrameBytesMax.DEFAULT;
			if (frames == null || frames.some((frame) => frame.byteLength > maximumFrameByteLength)) {
				this.logger.warn('voice.dave_outbound_frame.capacity_exhausted', {
					kind: message.kind,
					payloadByteLength: encoded.payload.byteLength,
					maximumFrameByteLength,
				});
				return VoiceDAVEOutboundResult.TOO_LARGE;
			}
			const op = frames[0]?.[0] ?? encoded.op;
			this.lastOutboundOp = voiceOpcodeSnapshot(op, null);
			this.logger.debug('voice.signaling_frame.sent', {
				direction: 'outbound',
				opcode: op,
				opcodeName: voiceOpcodeName(op),
				kind: message.kind,
				payloadByteLength: encoded.payload.byteLength,
				frameCount: frames.length,
			});
			try {
				for (const frame of frames) {
					socket.send(frame.buffer as ArrayBuffer);
				}
				sent = true;
			} catch (error) {
				this.logger.warn('voice.dave_outbound_socket_send.failed', {
					kind: message.kind,
					errorType: getErrorDiagnosticType(error),
				});
			}
		}
		if (!sent) {
			return VoiceDAVEOutboundResult.SEND_FAILED;
		}
		if (this.sequenceJournal.recordDAVEOutbound(message.kind)) {
			return VoiceDAVEOutboundResult.SENT;
		}
		this.reconnectAfterDAVEFailure('DAVE outbound journal overflow');
		return VoiceDAVEOutboundResult.NOT_OPEN;
	}

	completeDAVEControl(delivery: VoiceDAVEControlDelivery): void {
		if (delivery.generation !== this.daveControlGeneration) {
			return;
		}
		if (!this.sequenceJournal.complete(delivery.sequence)) {
			this.reconnectAfterDAVEFailure('DAVE control completion did not match pending sequence state');
			return;
		}
		this.sequenceJournal.acknowledgeDAVEOutbound(delivery.controlKind);
	}

	failDAVEControl(delivery: VoiceDAVEControlDelivery, error: unknown): void {
		if (delivery.generation !== this.daveControlGeneration) {
			return;
		}
		this.logger.warn('voice.dave_control_application.failed', {
			sequence: delivery.sequence,
			generation: delivery.generation,
			errorType: getErrorDiagnosticType(error),
		});
		this.reconnectAfterDAVEFailure('DAVE control application failed');
	}

	private expectedInboundSequence(): number {
		return this.sequenceJournal.expectedInboundSequence();
	}

	private beginSequenceApplication(sequence: number, applied: boolean): boolean {
		return this.sequenceJournal.begin(sequence, applied);
	}

	private resetDAVEDeliveryAndSequencing(): void {
		this.daveControlGeneration += 1;
		this.daveControlTail = null;
		this.daveControlPending = 0;
		this.heldParticipantEvents = 0;
		this.sequenceJournal.reset();
	}

	private send(opcode: ClientVoiceOpcode, data: unknown): boolean {
		const socket = this.socket;
		if (socket == null || socket.readyState !== SocketReadyState.OPEN) {
			return false;
		}
		const frame: VoiceFrame = {op: opcode, d: data};
		try {
			const serialized = JSON.stringify(frame);
			if (!UTF8LengthWithinLimit(serialized, TEXT_FRAME_BYTES_MAX)) {
				this.logger.warn('voice.voice_outbound_frame.capacity_exhausted', {
					opcode,
					maximumFrameByteLength: TEXT_FRAME_BYTES_MAX,
				});
				return false;
			}
			this.lastOutboundOp = voiceOpcodeSnapshot(opcode, null);
			this.logger.debug('voice.signaling_frame.sent', {
				direction: 'outbound',
				opcode,
				opcodeName: voiceOpcodeName(opcode),
				...voiceWireLogAttributes(opcode, data, null),
			});
			socket.send(serialized);
			return true;
		} catch (error) {
			this.logger.warn('voice.voice_outbound_socket_send.failed', {
				opcode,
				errorType: getErrorDiagnosticType(error),
			});
			return false;
		}
	}

	private grantExpiredForMs(): number | null {
		const deadline = this.grantDeadline;
		if (deadline == null) {
			return null;
		}
		const expiredForMs = Math.max(this.timers.now() - deadline.monotonicAt, this.timers.wallNow() - deadline.wallAt);
		return expiredForMs >= 0 ? expiredForMs : null;
	}

	private openSocket(): void {
		if (this.socket != null) {
			this.cleanupSocket({
				initiator: VoiceSocketCloseInitiator.CLIENT,
				code: WebSocketCloseCode.CLIENT_RESUMABLE,
				reason: 'replace existing socket',
			});
		}
		const resumeAfterHello = this.connectionState === VoiceSocketState.RECONNECTING && !this.forceFreshHandshake;
		if (!resumeAfterHello && this.moveTicketSpent) {
			this.logger.warn('voice.signaling_move_ticket.spent');
			this.fullDisconnect(false, VoiceCloseCode.SESSION_NO_LONGER_VALID, 'move ticket spent');
			return;
		}
		const grantExpiredForMs = this.grantExpiredForMs();
		if (!resumeAfterHello && grantExpiredForMs != null) {
			this.logger.warn('voice.signaling_grant.expired', {expiredForMs: grantExpiredForMs});
			this.fullDisconnect(false, VoiceCloseCode.SESSION_NO_LONGER_VALID, 'voice grant expired');
			return;
		}
		if (resumeAfterHello) {
			invariant(this.resumable, 'voice resume handshake requires a resumable session');
			this.handshakePhase = VoiceHandshakePhase.AWAITING_RESUME_HELLO;
		} else {
			this.handshakePhase = VoiceHandshakePhase.AWAITING_FRESH_HELLO;
		}
		this.helloTimeoutHandle = this.timers.setTimeout(() => {
			this.handleClose(false, 0, 'Did not receive Hello in time');
		}, this.helloTimeoutMs);
		this.armOpenBound();
		const startedAt = this.timers.now();
		this.socketOpenStartedAt = startedAt;
		this.handshakeStartedAt = startedAt;
		this.handshakeLastMilestoneAt = startedAt;
		const url = voiceGatewayUrl(this.url);
		this.identifyEarlyMedia = false;
		this.socketOpened = false;
		this.logger.info('voice.signaling_socket.opening', {resume: resumeAfterHello});
		const socket = this.socketFactory(url);
		this.socket = socket;
		socket.onopen = () => this.handleOpen();
		socket.onmessage = (event) => this.handleMessage(event.data);
		socket.onerror = () => this.handleClose(false, 0, 'WebSocket error');
		socket.onclose = (event) => this.handleClose(event.wasClean, event.code, event.reason);
	}

	private armOpenBound(): void {
		this.openBoundElapsedMs = null;
		const reference = this.openReferenceMs;
		if (reference == null) {
			return;
		}
		const scaledMs = reference * VOICE_GATEWAY_REOPEN_BOUND_OPEN_FACTOR;
		const firstAttempt = this.unopenedAttempts === 0;
		const floorMs = firstAttempt ? VOICE_GATEWAY_REOPEN_BOUND_MIN_MS : VOICE_GATEWAY_REOPEN_BOUND_RTO_FLOOR_MS;
		const doublings = firstAttempt ? 0 : Math.min(this.unopenedAttempts - 1, 16);
		const retryMs = Math.max(this.reconnectBackoff.getMaxDelay(), floorMs, scaledMs);
		const now = this.timers.now();
		const retryBudgetMs = retryMs + this.reconnectBackoff.getMaxDelay();
		const canRetry =
			this.handshakePhase === VoiceHandshakePhase.AWAITING_RESUME_HELLO
				? this.heartbeat.isResumeFresh(now + retryMs + this.helloTimeoutMs)
				: this.handshakePhase === VoiceHandshakePhase.AWAITING_FRESH_HELLO &&
					this.mediaRecoveryDeadlineMs != null &&
					now + retryBudgetMs < this.mediaRecoveryDeadlineMs &&
					(this.grantDeadline == null ||
						(now + retryBudgetMs + this.helloTimeoutMs < this.grantDeadline.monotonicAt &&
							this.timers.wallNow() + retryBudgetMs + this.helloTimeoutMs < this.grantDeadline.wallAt));
		const boundMs = Math.min(
			this.helloTimeoutMs,
			Math.max(floorMs, scaledMs) * 2 ** doublings,
			canRetry ? retryMs : this.helloTimeoutMs,
		);
		const stallMs = this.openStallMs();
		const attempt = this.unopenedAttempts + 1;
		this.openStallHandle = this.timers.setTimeout(() => {
			this.openStallHandle = null;
			this.logger.info('voice.signaling_socket.open_stalled', {stallMs, referenceMs: reference, attempt});
			this.emit('openStalled', attempt);
		}, stallMs);
		this.openBoundHandle = this.timers.setTimeout(() => {
			this.openBoundHandle = null;
			this.openBoundElapsedMs = boundMs;
			this.logger.warn('voice.signaling_socket.open_bound_elapsed', {boundMs, referenceMs: reference});
			this.handleClose(false, 0, 'Did not open in time');
		}, boundMs);
	}

	private openStallMs(): number {
		const reference = this.openReferenceMs;
		return reference == null
			? VOICE_GATEWAY_OPEN_STALL_MIN_MS
			: Math.max(VOICE_GATEWAY_OPEN_STALL_MIN_MS, reference * VOICE_GATEWAY_OPEN_STALL_OPEN_FACTOR);
	}

	private clearOpenBound(): void {
		if (this.openBoundHandle != null) {
			this.timers.clearTimeout(this.openBoundHandle);
			this.openBoundHandle = null;
		}
		if (this.openStallHandle != null) {
			this.timers.clearTimeout(this.openStallHandle);
			this.openStallHandle = null;
		}
	}

	private handleOpen(): void {
		this.clearOpenBound();
		this.socketOpened = true;
		const now = this.timers.now();
		const elapsedMs = this.resolveElapsedMs(this.socketOpenStartedAt, now);
		const retriedMediaOpen = this.mediaRecoveryDeadlineMs != null && this.unopenedAttempts > 0;
		if (
			elapsedMs != null &&
			(!retriedMediaOpen ||
				this.openReferenceMs == null ||
				elapsedMs <=
					Math.max(
						VOICE_GATEWAY_REOPEN_BOUND_RTO_FLOOR_MS,
						this.openReferenceMs * VOICE_GATEWAY_REOPEN_BOUND_OPEN_FACTOR,
					))
		) {
			this.openReferenceMs = elapsedMs;
		}
		this.unopenedAttempts = 0;
		this.mediaRecoveryDeadlineMs = null;
		const timing = this.markHandshakeMilestone(now);
		this.socketOpenStartedAt = null;
		this.logger.info('voice.signaling_socket.opened', {
			socketOpenElapsedMs: elapsedMs,
			handshakeElapsedMs: timing.elapsedMs,
			milestoneDeltaMs: timing.deltaMs,
		});
		this.forceFreshHandshake = false;
		this.setConnectionState(VoiceSocketState.CONNECTED, 'socket opened');
		if (this.handshakePhase === VoiceHandshakePhase.AWAITING_FRESH_HELLO) {
			this.sendIdentify();
		}
	}

	private sendIdentify(): void {
		const payload = this.identifyPayload;
		invariant(payload != null, 'a fresh voice handshake requires identify parameters');
		this.identifyEarlyMedia = this.takeEarlyMedia();
		if (!this.send(VoiceOpcode.IDENTIFY, payload)) {
			this.reconnectFresh('identify payload could not be sent', 'Voice identify send failed');
		}
	}

	private setConnectionState(nextState: VoiceSocketState, reason: string): void {
		const previous = this.connectionState;
		if (previous === nextState) {
			return;
		}
		this.connectionState = nextState;
		this.logger.info('voice.signaling_socket.state_changed', {
			previousState: previous,
			nextState,
			lastSeq: this.lastSeq,
			resumable: this.resumable,
		});
		this.emit('stateChanged', {
			previous,
			next: nextState,
			reason,
			lastSeq: this.lastSeq,
			resumable: this.resumable,
		});
	}

	private applyUnknownOpcodeSequence(sequence: number, expectedSequence: number): VoiceSequenceDisposition {
		if (sequence !== expectedSequence) {
			return VoiceSequenceDisposition.IGNORED_OUT_OF_ORDER;
		}
		if (this.beginSequenceApplication(sequence, true)) {
			return VoiceSequenceDisposition.APPLIED;
		}
		return VoiceSequenceDisposition.REJECTED;
	}

	private ignoreUnknownInboundOpcode(context: UnknownInboundVoiceOpcodeContext): void {
		const expectedSequence = this.expectedInboundSequence();
		let sequenceDisposition: VoiceSequenceDisposition = VoiceSequenceDisposition.ABSENT;
		if (context.sequence != null) {
			if (context.sequenceAlreadyApplied) {
				sequenceDisposition = VoiceSequenceDisposition.APPLIED;
			} else {
				sequenceDisposition = this.applyUnknownOpcodeSequence(context.sequence, expectedSequence);
			}
		}
		this.lastInboundOp = voiceOpcodeSnapshot(context.opcode, context.sequence);
		this.logger.warn('voice.unknown_inbound_voice_opcode.ignored', {
			protocol: 'voice-gateway',
			...context,
			expectedSequence,
			sequenceDisposition,
			connectionState: this.connectionState,
			handshakePhase: this.handshakePhase,
		});
	}

	private handleMessage(raw: unknown): void {
		if (raw instanceof ArrayBuffer) {
			const maximumFrameByteLength = voiceGatewayBinaryFrameBytesMax(new Uint8Array(raw), SERVER_BINARY_OPCODE_OFFSET);
			if (raw.byteLength > maximumFrameByteLength) {
				this.closeForInboundFailure(
					inboundDecodeFailure(
						'frame-too-large',
						{
							frameType: VoiceGatewayFrameType.BINARY,
							byteLength: raw.byteLength,
							maximumFrameByteLength,
						},
						'Voice gateway frame exceeds the maximum size',
					),
				);
				return;
			}
			this.handleBinaryMessage(raw);
			return;
		}
		const decoded = this.parseFrame(raw);
		if (!decoded.ok) {
			this.closeForInboundFailure(decoded.failure);
			return;
		}
		const frame = decoded.frame;
		if (!isVoiceOpcode(frame.op)) {
			let sequence: number | null = null;
			if (frame.sequenceKind === VoiceInboundSequenceKind.PRESENT && isUint16(frame.sequence)) {
				sequence = frame.sequence;
			}
			this.ignoreUnknownInboundOpcode({
				frameType: VoiceGatewayFrameType.TEXT,
				opcode: frame.op,
				sequence,
				sequenceAlreadyApplied: false,
				payloadByteLength: null,
			});
			return;
		}
		let sequence: number | null = null;
		if (frame.sequenceKind === VoiceInboundSequenceKind.PRESENT) {
			if (!isUint16(frame.sequence)) {
				this.closeForInboundFailure(
					malformedVoiceGatewayFrameFailure('invalid-seq-field', {
						opcode: frame.op,
						sequenceType: voicePayloadTypeName(frame.sequence),
					}),
				);
				return;
			}
			sequence = frame.sequence;
		}
		if (!isServerVoiceOpcode(frame.op)) {
			this.ignoreUnknownInboundOpcode({
				frameType: VoiceGatewayFrameType.TEXT,
				opcode: frame.op,
				sequence,
				sequenceAlreadyApplied: false,
				payloadByteLength: null,
			});
			return;
		}
		const opcode = frame.op;
		if (this.holdsFrame(raw, sequence)) {
			return;
		}
		if (sequence != null && !this.beginSequenceApplication(sequence, !isDAVETextOpcode(opcode))) {
			return;
		}
		this.lastInboundOp = voiceOpcodeSnapshot(opcode, sequence);
		this.logger.debug('voice.signaling_frame.received', {
			direction: 'inbound',
			opcode,
			opcodeName: voiceOpcodeName(opcode),
			...voiceWireLogAttributes(opcode, frame.data, sequence),
		});
		try {
			this.dispatch(opcode, frame.data, sequence);
		} catch (error) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'payload-validation-failed',
					{
						op: opcode,
						name: voiceOpcodeName(opcode),
						seq: sequence,
						...inboundErrorDiagnostics(error),
					},
					'Malformed voice gateway payload',
				),
			);
		}
	}

	private handleBinaryMessage(buffer: ArrayBuffer): void {
		const frame = parseBinaryVoiceFrame(buffer);
		if (frame == null) {
			this.closeForInboundFailure(
				malformedVoiceGatewayFrameFailure('invalid-binary-frame', {
					byteLength: buffer.byteLength,
				}),
			);
			return;
		}
		if (this.holdsFrame(buffer, frame.seq)) {
			return;
		}
		if (!isVoiceOpcode(frame.op)) {
			this.ignoreUnknownInboundOpcode({
				frameType: VoiceGatewayFrameType.BINARY,
				opcode: frame.op,
				sequence: frame.seq,
				sequenceAlreadyApplied: false,
				payloadByteLength: frame.payload.byteLength,
			});
			return;
		}
		this.lastInboundOp = voiceOpcodeSnapshot(frame.op, frame.seq);
		if (!isServerVoiceOpcode(frame.op)) {
			this.ignoreUnknownInboundOpcode({
				frameType: VoiceGatewayFrameType.BINARY,
				opcode: frame.op,
				sequence: frame.seq,
				sequenceAlreadyApplied: false,
				payloadByteLength: frame.payload.byteLength,
			});
			return;
		}
		if (!isServerBinaryVoiceOpcode(frame.op)) {
			this.ignoreUnknownInboundOpcode({
				frameType: VoiceGatewayFrameType.BINARY,
				opcode: frame.op,
				sequence: frame.seq,
				sequenceAlreadyApplied: false,
				payloadByteLength: frame.payload.byteLength,
			});
			return;
		}
		if (!this.requireEstablishedInbound(frame.op)) {
			return;
		}
		if (this.refusesDAVEOpcode(frame.op)) {
			return;
		}
		const message = decodeDAVEBinaryFrame(frame);
		if (message == null) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'dave-binary-decode-failed',
					{
						op: frame.op,
						name: voiceOpcodeName(frame.op),
						seq: frame.seq,
						payloadByteLength: frame.payload.byteLength,
					},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		if (!this.beginSequenceApplication(frame.seq, false)) {
			return;
		}
		this.logger.debug('voice.signaling_frame.received', {
			direction: 'inbound',
			opcode: frame.op,
			opcodeName: voiceOpcodeName(frame.op),
			...DAVEInboundSummary(message),
			payloadByteLength: frame.payload.byteLength,
		});
		this.enqueueDAVEControl(frame.seq, () => message);
	}

	private dispatch(op: ServerVoiceOpcode, data: unknown, sequence: number | null): void {
		switch (op) {
			case VoiceOpcode.HELLO:
				this.handleHello(data);
				return;
			case VoiceOpcode.READY:
				this.handleReady(data);
				return;
			case VoiceOpcode.SESSION_DESCRIPTION:
				this.handleSessionDescription(data);
				return;
			case VoiceOpcode.SESSION_UPDATE:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleSessionUpdate(data);
				return;
			case VoiceOpcode.MEDIA_SINK_WANTS:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleMediaSinkWants(data);
				return;
			case VoiceOpcode.HEARTBEAT_ACK:
				this.handleHeartbeatAck(data);
				return;
			case VoiceOpcode.HEARTBEAT:
				this.heartbeat.requestNow();
				return;
			case VoiceOpcode.SPEAKING:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleSpeaking(data);
				return;
			case VoiceOpcode.VIDEO:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleVideo(data);
				return;
			case VoiceOpcode.CLIENTS_CONNECT:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleClientsConnect(data);
				return;
			case VoiceOpcode.CLIENT_DISCONNECT:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleClientDisconnect(data);
				return;
			case VoiceOpcode.CLIENT_FLAGS:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleClientFlags(data);
				return;
			case VoiceOpcode.CLIENT_PLATFORM:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleClientPlatform(data);
				return;
			case VoiceOpcode.VOICE_BACKEND_VERSION:
				if (!this.requireEstablishedInbound(op)) return;
				this.handleVoiceBackendVersion(data);
				return;
			case VoiceOpcode.DAVE_EXECUTE_TRANSITION:
				if (!this.requireEstablishedInbound(op)) return;
				if (this.refusesDAVEOpcode(op)) return;
				this.handleDAVEExecuteTransition(data, sequence);
				return;
			case VoiceOpcode.DAVE_PREPARE_TRANSITION:
				if (!this.requireEstablishedInbound(op)) return;
				if (this.refusesDAVEOpcode(op)) return;
				this.handleDAVEPrepareTransition(data);
				return;
			case VoiceOpcode.DAVE_PREPARE_EPOCH:
				if (!this.requireEstablishedInbound(op)) return;
				if (this.refusesDAVEOpcode(op)) return;
				this.handleDAVEPrepareEpoch(data, sequence);
				return;
			case VoiceOpcode.RESUMED:
				this.handleResumed(data);
				return;
			case VoiceOpcode.MEDIA_LIMITS:
				if (!this.qosNegotiatedValue) {
					this.ignoreUnknownTextOpcode(op, sequence);
					return;
				}
				if (!this.requireAfterReadyInbound(op)) return;
				this.handleMediaLimits(data);
				return;
			case VoiceOpcode.MEDIA_SINK_STATE:
				if (!voiceQosReceiveBudgetNegotiated(this.qosVersionValue)) {
					this.ignoreUnknownTextOpcode(op, sequence);
					return;
				}
				if (!this.requireAfterReadyInbound(op)) return;
				this.emit('mediaSinkState', JSON.stringify(data));
				return;
			case VoiceOpcode.AUDIO_DTX:
				if (this.identifyPayload?.features?.includes(VoiceFeature.AUDIO_DTX) !== true) {
					this.ignoreUnknownTextOpcode(op, sequence);
					return;
				}
				if (!this.requireAfterReadyInbound(op)) return;
				this.handleAudioDtx(data);
				return;
			case VoiceOpcode.MOVE:
				if (!this.migrateNegotiatedValue || !this.afterReady()) {
					this.ignoreUnknownTextOpcode(op, sequence);
					return;
				}
				this.handleMove(data);
				return;
			case VoiceOpcode.MOVE_SWITCH:
				if (!this.migrateNegotiatedValue || !this.serverEstablishedOrSelecting()) {
					this.ignoreUnknownTextOpcode(op, sequence);
					return;
				}
				this.handleMoveSwitch(data);
				return;
			case VoiceOpcode.DIRECT_PREPARE:
			case VoiceOpcode.DIRECT_OFFER:
			case VoiceOpcode.DIRECT_CANDIDATE:
			case VoiceOpcode.DIRECT_SWITCH:
			case VoiceOpcode.DIRECT_END:
			case VoiceOpcode.DIRECT_ICE_SERVERS:
			case VoiceOpcode.DIRECT_AVAILABILITY:
			case VoiceOpcode.DIRECT_GRANT:
				if (!this.directNegotiated) {
					this.ignoreUnknownTextOpcode(op, sequence);
					return;
				}
				if (!this.requireEstablishedInbound(op)) return;
				this.handleDirect(op, data);
				return;
			default:
				this.ignoreUnknownTextOpcode(op, sequence);
		}
	}

	private handleDirect(op: ServerVoiceOpcode, data: unknown): void {
		const emitted = this.emitDirect(op, data);
		if (!emitted) {
			this.directDropped += 1;
			this.logger.warn('voice.direct_frame.dropped', {
				opcode: op,
				opcodeName: voiceOpcodeName(op),
				dropped: this.directDropped,
			});
		}
	}

	private emitDirect(op: ServerVoiceOpcode, data: unknown): boolean {
		switch (op) {
			case VoiceOpcode.DIRECT_PREPARE: {
				const prepare = decodeVoiceDirectPrepare(data);
				if (prepare === null) return false;
				this.emit('directPrepare', prepare);
				return true;
			}
			case VoiceOpcode.DIRECT_OFFER: {
				const offer = decodeVoiceDirectIceMessage(data);
				if (offer === null) return false;
				this.emit('directOffer', offer);
				return true;
			}
			case VoiceOpcode.DIRECT_CANDIDATE: {
				const candidate = decodeVoiceDirectIceMessage(data);
				if (candidate === null) return false;
				this.emit('directCandidate', candidate);
				return true;
			}
			case VoiceOpcode.DIRECT_SWITCH: {
				const directSwitch = decodeVoiceDirectSwitch(data);
				if (directSwitch === null) return false;
				this.emit('directSwitch', directSwitch);
				return true;
			}
			case VoiceOpcode.DIRECT_END: {
				const end = decodeVoiceDirectEnd(data);
				if (end === null) return false;
				this.emit('directEnd', end);
				return true;
			}
			case VoiceOpcode.DIRECT_ICE_SERVERS: {
				const servers = decodeVoiceDirectIceServers(data);
				if (servers === null) return false;
				this.emit('directIceServers', servers);
				return true;
			}
			case VoiceOpcode.DIRECT_AVAILABILITY: {
				const availability = decodeVoiceDirectAvailability(data);
				if (availability === null) return false;
				this.emit('directAvailability', availability);
				return true;
			}
			case VoiceOpcode.DIRECT_GRANT: {
				const grant = decodeVoiceDirectGrant(data);
				if (grant === null) return false;
				this.emit('directGrant', grant);
				return true;
			}
			default:
				return false;
		}
	}

	private ignoreUnknownTextOpcode(op: number, sequence: number | null): void {
		this.ignoreUnknownInboundOpcode({
			frameType: VoiceGatewayFrameType.TEXT,
			opcode: op,
			sequence,
			sequenceAlreadyApplied: sequence != null,
			payloadByteLength: null,
		});
	}

	private requireAfterReadyInbound(opcode: ServerVoiceOpcode): boolean {
		if (this.serverEstablishedOrSelecting()) {
			return true;
		}
		this.closeForInboundFailure(
			inboundHandshakeOrderFailure(opcode, this.handshakePhase, [
				VoiceHandshakePhase.AWAITING_PROTOCOL_SELECTION,
				VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION,
				VoiceHandshakePhase.ESTABLISHED,
			]),
		);
		return false;
	}

	private requireEstablishedInbound(opcode: ServerVoiceOpcode): boolean {
		if (this.handshakePhase === VoiceHandshakePhase.ESTABLISHED) {
			return true;
		}
		this.closeForInboundFailure(
			inboundHandshakeOrderFailure(opcode, this.handshakePhase, [VoiceHandshakePhase.ESTABLISHED]),
		);
		return false;
	}

	private handleDAVEExecuteTransition(data: unknown, sequence: number | null): void {
		if (sequence == null) {
			this.closeForInboundFailure(malformedVoiceGatewayFrameFailure('dave-execute-transition-missing-sequence', {}));
			return;
		}
		if (!isRecord(data)) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'dave-execute-transition-payload-not-object',
					{kind: DAVEInboundKind.EXECUTE_TRANSITION, dataType: voicePayloadTypeName(data)},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		const transitionId = data.transition_id;
		if (!isUint16(transitionId)) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'dave-execute-transition-invalid-transition-id',
					{
						kind: DAVEInboundKind.EXECUTE_TRANSITION,
						transitionIdType: voicePayloadTypeName(transitionId),
					},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		this.enqueueDAVEControl(sequence, () => ({kind: DAVEInboundKind.EXECUTE_TRANSITION, transitionId}));
	}

	private handleDAVEPrepareTransition(data: unknown): void {
		const transition = decodeDAVEPrepareTransition(data);
		if (transition == null) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'dave-prepare-transition-invalid-payload',
					{kind: 'prepareTransition', dataType: voicePayloadTypeName(data)},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		this.logger.warn('voice.dave_control.rejected', {
			kind: 'prepareTransition',
			reasonCode: 'downgrade_refused',
			transitionId: transition.transitionId,
			protocolVersion: transition.protocolVersion,
		});
		this.closeForDAVERequired();
	}

	private handleDAVEPrepareEpoch(data: unknown, sequence: number | null): void {
		if (sequence == null) {
			this.closeForInboundFailure(malformedVoiceGatewayFrameFailure('dave-prepare-epoch-missing-sequence', {}));
			return;
		}
		if (!isRecord(data)) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'dave-prepare-epoch-payload-not-object',
					{kind: DAVEInboundKind.PREPARE_EPOCH, dataType: voicePayloadTypeName(data)},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		const transitionId = data.transition_id;
		const epochId = data.epoch;
		const protocolVersion = data.protocol_version;
		if (!isUint16(transitionId)) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'dave-prepare-epoch-invalid-transition-id',
					{
						kind: DAVEInboundKind.PREPARE_EPOCH,
						transitionIdType: voicePayloadTypeName(transitionId),
					},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		if (!isSafeUnsignedInteger(epochId)) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'dave-prepare-epoch-invalid-epoch',
					{kind: DAVEInboundKind.PREPARE_EPOCH, epochIdType: voicePayloadTypeName(epochId)},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		if (!isDAVEProtocolVersion(protocolVersion)) {
			this.logger.warn('voice.dave_control.rejected', {
				kind: DAVEInboundKind.PREPARE_EPOCH,
				reasonCode: 'unsupported_protocol_version',
				protocolVersion,
			});
			this.closeForDAVERequired();
			return;
		}
		if (this.daveGroupId == null) {
			this.logger.warn('voice.dave_control.rejected', {
				kind: DAVEInboundKind.PREPARE_EPOCH,
				reasonCode: 'missing_group_id',
				protocolVersion,
			});
			this.closeForDAVERequired();
			return;
		}
		const DAVEGroupId = this.daveGroupId;
		this.enqueueDAVEControl(sequence, async () => {
			const groupId = await deriveDAVEGroupIdBytes(DAVEGroupId);
			return {
				kind: DAVEInboundKind.PREPARE_EPOCH,
				transitionId,
				epochId,
				protocolVersion,
				groupId,
			};
		});
	}

	private enqueueDAVEControl(sequence: number, resolve: VoiceDAVEControlResolver): void {
		if (this.daveControlPending >= VOICE_GATEWAY_DAVE_CONTROL_PENDING_MAX) {
			this.closeForDAVEControlOverflow();
			return;
		}
		const generation = this.daveControlGeneration;
		this.daveControlPending += 1;
		const release = (): void => {
			if (generation === this.daveControlGeneration) {
				this.daveControlPending -= 1;
			}
		};
		const emitResolved = (message: DAVEMediaInbound | null): void => {
			if (message != null && generation === this.daveControlGeneration) {
				this.logger.debug('voice.dave_control.queued', DAVEInboundSummary(message));
				this.emit('daveControl', message, {controlKind: message.kind, generation, sequence});
			} else if (message != null) {
				this.logger.debug('voice.dave_control.skipped', {
					reasonCode: 'stale_generation',
					generation,
					currentGeneration: this.daveControlGeneration,
					messageKind: message.kind,
				});
			}
		};
		const runAsync = async (): Promise<void> => {
			try {
				emitResolved(await resolve());
			} catch (error) {
				this.handleDAVEControlDerivationFailure(generation, error);
			} finally {
				release();
			}
		};
		if (this.daveControlTail != null) {
			const next = this.daveControlTail.then(runAsync, runAsync);
			this.setDAVEControlTail(next);
			return;
		}
		try {
			const message = resolve();
			if (message instanceof Promise) {
				const next = message
					.then(emitResolved)
					.catch((error) => {
						this.handleDAVEControlDerivationFailure(generation, error);
					})
					.finally(release);
				this.setDAVEControlTail(next);
				return;
			}
			emitResolved(message);
			release();
		} catch (error) {
			this.handleDAVEControlDerivationFailure(generation, error);
			release();
			return;
		}
	}

	private handleDAVEControlDerivationFailure(generation: number, error: unknown): void {
		this.logger.warn('voice.dave_control_derivation.failed', {generation, errorType: getErrorDiagnosticType(error)});
		if (this.disposed || generation !== this.daveControlGeneration) {
			return;
		}
		this.closeForDAVERequired();
	}

	private setDAVEControlTail(next: Promise<void>): void {
		const tail = next.finally(() => {
			if (this.daveControlTail === tail) {
				this.daveControlTail = null;
			}
		});
		this.daveControlTail = tail;
	}

	private handleHello(data: unknown): void {
		const phase = this.handshakePhase;
		if (phase !== VoiceHandshakePhase.AWAITING_FRESH_HELLO && phase !== VoiceHandshakePhase.AWAITING_RESUME_HELLO) {
			this.closeForInboundFailure(
				inboundHandshakeOrderFailure(VoiceOpcode.HELLO, phase, [
					VoiceHandshakePhase.AWAITING_FRESH_HELLO,
					VoiceHandshakePhase.AWAITING_RESUME_HELLO,
				]),
			);
			return;
		}
		invariant(isRecord(data), 'voice hello payload must be an object');
		invariant(data.v === VOICE_GATEWAY_VERSION, `voice hello must advertise gateway version ${VOICE_GATEWAY_VERSION}`);
		this.nodeFeaturesValue = helloFeatures(data.features);
		this.clearHelloTimeout();
		const heartbeatIntervalMs = requireVoiceGatewayHeartbeatIntervalMs(data.heartbeat_interval);
		const timing = this.markHandshakeMilestone(this.timers.now());
		this.logger.info('voice.signaling_hello.received', {
			heartbeatIntervalMs,
			handshakeElapsedMs: timing.elapsedMs,
			milestoneDeltaMs: timing.deltaMs,
		});
		if (this.socket == null) {
			return;
		}
		this.heartbeat.start(heartbeatIntervalMs);
		if (phase === VoiceHandshakePhase.AWAITING_RESUME_HELLO) {
			this.doResumeOrClose();
			return;
		}
		this.handshakePhase = VoiceHandshakePhase.AWAITING_READY;
		this.setConnectionState(VoiceSocketState.IDENTIFYING, 'identify sent on open');
		this.emit('hello', heartbeatIntervalMs, this.identifyEarlyMedia);
	}

	private landIdentifyMove(answered: boolean): void {
		const payload = this.identifyPayload;
		this.movedSessionAdopted = false;
		this.moveTicketSpent = answered && payload?.move?.kind === VoiceIdentifyMoveKind.RESCUE;
		if (!answered || payload?.move == null || this.moveTicketSpent) {
			return;
		}
		const {move: _landed, ...rest} = payload;
		this.identifyPayload = rest;
	}

	private takeEarlyMedia(): boolean {
		const payload = this.identifyPayload;
		if (payload?.early_media == null) {
			return false;
		}
		const {early_media: _sent, ...rest} = payload;
		this.identifyPayload = rest;
		return true;
	}

	private handleReady(data: unknown): void {
		const phase = this.handshakePhase;
		if (phase !== VoiceHandshakePhase.AWAITING_READY) {
			this.closeForInboundFailure(
				inboundHandshakeOrderFailure(VoiceOpcode.READY, phase, [VoiceHandshakePhase.AWAITING_READY]),
			);
			return;
		}
		this.resumable = false;
		const event = this.payloadDecoder.decodeReady(
			data,
			this.identifyStreams.length,
			this.identifyPayload?.qos_limits != null,
			this.identifyPayload?.migrate != null,
			this.identifyPayload?.move != null,
		);
		invariant(event.move == null || event.migrate, 'voice ready answered a move without echoing migrate');
		this.landIdentifyMove(event.move != null);
		this.qosNegotiatedValue = event.qosLimits;
		this.qosVersionValue = event.qosVersion;
		this.migrateNegotiatedValue = event.migrate;
		this.qosAckSentAt = null;
		this.handshakePhase = VoiceHandshakePhase.AWAITING_PROTOCOL_SELECTION;
		const timing = this.markHandshakeMilestone(this.timers.now());
		this.logger.info('voice.signaling_ready.received', {
			handshakeElapsedMs: timing.elapsedMs,
			milestoneDeltaMs: timing.deltaMs,
			transportMode: event.transport.mode,
			mediaCapabilities: event.mediaCapabilities,
			streamCount: event.streams.length,
			qosLimits: event.qosLimits,
			qosVersion: event.qosVersion,
			migrate: event.migrate,
			move: event.move != null,
		});
		this.emit('ready', event);
	}

	private handleSessionDescription(data: unknown): void {
		const phase = this.handshakePhase;
		if (phase === VoiceHandshakePhase.ESTABLISHED && this.movedSessionAdopted) {
			this.logger.info('voice.session_description.after_move_ignored');
			return;
		}
		if (phase !== VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION) {
			this.closeForInboundFailure(
				inboundHandshakeOrderFailure(VoiceOpcode.SESSION_DESCRIPTION, phase, [
					VoiceHandshakePhase.AWAITING_SESSION_DESCRIPTION,
				]),
			);
			return;
		}
		if (!isRecord(data)) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'session-description-payload-not-object',
					{dataType: voicePayloadTypeName(data)},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		if (data.dave_protocol_version !== protectedDAVEProtocolVersion(this.mediaProtection)) {
			this.refuseDAVEProtection('session_description', data.dave_protocol_version);
			return;
		}
		const modeSupported = data.mode === VoiceTransportMode.QUIC_TLS_1_3;
		if (!modeSupported) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'session-description-invalid-quic-mode',
					{
						modeType: voicePayloadTypeName(data.mode),
						modeSupported,
					},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		if (typeof data.media_session_id !== 'string' || data.media_session_id.length === 0) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'session-description-invalid-media-session-id',
					{
						mediaSessionIdType: voicePayloadTypeName(data.media_session_id),
						mediaSessionIdLength: voiceStringLength(data.media_session_id),
					},
					'Malformed voice gateway payload',
				),
			);
			return;
		}
		const mediaSessionId = data.media_session_id;
		const mode = VoiceTransportMode.QUIC_TLS_1_3;
		const audioCodec = requireAudioCodec(data.audio_codec, 'voice session description audio_codec');
		const videoCodec = requireVideoCodec(data.video_codec, 'voice session description video_codec');
		const keyframeIntervalMs = null;
		this.enterEstablishedSession('session description accepted');
		const timing = this.markHandshakeMilestone(this.timers.now());
		this.logger.info('voice.session_description.received', {
			handshakeElapsedMs: timing.elapsedMs,
			milestoneDeltaMs: timing.deltaMs,
			mode,
			audioCodec,
			videoCodec,
			keyframeIntervalMs,
			daveProtocolVersion: data.dave_protocol_version,
		});
		this.emit('sessionDescription', {
			mode,
			mediaSessionId,
			audioCodec,
			videoCodec,
			keyframeIntervalMs,
			daveProtocolVersion: data.dave_protocol_version,
		});
	}

	private markHandshakeMilestone(now: number): VoiceHandshakeMilestoneTiming {
		const startedAt = this.handshakeStartedAt;
		const lastAt = this.handshakeLastMilestoneAt;
		this.handshakeLastMilestoneAt = now;
		return {
			elapsedMs: this.resolveElapsedMs(startedAt, now),
			deltaMs: this.resolveElapsedMs(lastAt, now),
		};
	}

	private resolveElapsedMs(startedAt: number | null, now: number): number | null {
		if (startedAt == null) {
			return null;
		}
		if (now < startedAt) {
			return null;
		}
		return now - startedAt;
	}

	private handleSessionUpdate(data: unknown): void {
		const event = this.payloadDecoder.decodeSessionUpdate(data);
		this.logger.info('voice.voice_session_media_parameters.changed', {
			audioCodec: event.audioCodec,
			videoCodec: event.videoCodec,
			backupVideoCodec: event.backupVideoCodec,
			backupVideoQuality: event.backupVideoQuality,
			hasMediaSessionId: event.mediaSessionId != null,
			keyframeIntervalMs: event.keyframeIntervalMs,
		});
		this.emit('sessionUpdate', event);
	}

	private handleMediaSinkWants(data: unknown): void {
		const event = this.payloadDecoder.decodeMediaSinkWants(data);
		this.logger.info('voice.remote_media_demand.changed', {
			any: event.any,
			anyQuality: event.anyQuality,
			ssrcWantCount: event.ssrcWants.length,
		});
		this.emit('mediaSinkWants', event);
	}

	private handleSpeaking(data: unknown): void {
		const event = this.payloadDecoder.decodeSpeaking(data);
		this.logger.debug('voice.participant_flags.changed', {
			speaking: event.speaking,
			isSpeaking: isSpeakingFlagActive(event.speaking),
			hasPriority: isPriorityFlagActive(event.speaking),
			hasSoundshare: isSoundshareFlagActive(event.speaking),
		});
		this.emitParticipantEvent(() => this.emit('speaking', event), false);
	}

	private handleVideo(data: unknown): void {
		const event = this.payloadDecoder.decodeVideo(data, this.videoSource, this.qosNegotiatedValue);
		this.logger.info('voice.participant_media.changed', {
			hasAudio: event.audioSsrc !== 0,
			hasVideo: event.videoSsrc !== 0,
			hasRTX: event.rtxSsrc != null && event.rtxSsrc !== 0,
			streamCount: event.streams.length,
		});
		this.emitParticipantEvent(() => this.emit('video', event), false);
	}

	private handleClientsConnect(data: unknown): void {
		const event = this.payloadDecoder.decodeClientsConnect(data);
		this.logger.info('voice.participants.joined', {connectionCount: event.connections.length});
		this.emitParticipantEvent(() => this.emit('clientsConnect', event), false);
	}

	private handleClientDisconnect(data: unknown): void {
		const connection = this.payloadDecoder.decodeClientDisconnect(data);
		this.logger.info('voice.participant.left');
		this.emitParticipantEvent(() => this.emit('clientDisconnect', connection), true);
	}

	private handleClientFlags(data: unknown): void {
		const event = this.payloadDecoder.decodeClientFlags(data);
		this.emitParticipantEvent(() => this.emit('clientFlags', event), false);
	}

	private handleClientPlatform(data: unknown): void {
		const event = this.payloadDecoder.decodeClientPlatform(data);
		this.emitParticipantEvent(() => this.emit('clientPlatform', event), false);
	}

	private emitParticipantEvent(emit: () => void, behindDAVEControls: boolean): void {
		const tail = this.daveControlTail;
		if (tail == null || (!behindDAVEControls && this.heldParticipantEvents === 0)) {
			emit();
			return;
		}
		const generation = this.daveControlGeneration;
		this.heldParticipantEvents += 1;
		const release = (): void => {
			if (generation !== this.daveControlGeneration) {
				return;
			}
			this.heldParticipantEvents -= 1;
			if (!this.disposed) {
				emit();
			}
		};
		this.setDAVEControlTail(tail.then(release, release));
	}

	private handleVoiceBackendVersion(data: unknown): void {
		invariant(isRecord(data), 'voice backend version payload must be an object');
		const voice = requireNonEmptyString(data.voice, 'voice backend version voice');
		const RTCWorker = requireNonEmptyString(data.rtc_worker, 'voice backend version rtc_worker');
		this.logger.info('voice.voice_backend_version.received', {
			voiceCodeUnitLength: voice.length,
			rtcWorkerCodeUnitLength: RTCWorker.length,
		});
	}

	private handleMediaLimits(data: unknown): void {
		const limits = decodeVoiceMediaLimits(data);
		this.logger.info('voice.media_limits.received', {
			revision: limits.revision,
			reason: limits.reason,
			mode: limits.mode,
			sourceCount: limits.sources.length,
			attest: limits.attest != null,
		});
		this.emit('mediaLimits', limits);
	}

	private handleMove(data: unknown): void {
		const move = decodeVoiceMove(data);
		if (move.phase !== VoiceMovePhase.REDIRECT && this.handshakePhase === VoiceHandshakePhase.AWAITING_RESUMED) {
			this.ignoreUnknownTextOpcode(VoiceOpcode.MOVE, null);
			return;
		}
		this.logger.info('voice.move.received', {phase: move.phase, reason: move.reason});
		this.emit('move', move);
	}

	private handleMoveSwitch(data: unknown): void {
		const moveSwitch = decodeVoiceMoveSwitch(data);
		this.logger.info('voice.move_switch.received', {
			kind: moveSwitch.kind,
			tracks: moveSwitch.kind === 'tracks' ? moveSwitch.tracks.length : 0,
		});
		this.emit('moveSwitch', moveSwitch);
	}

	private handleResumed(data: unknown): void {
		const phase = this.handshakePhase;
		if (phase !== VoiceHandshakePhase.AWAITING_RESUMED) {
			this.closeForInboundFailure(
				inboundHandshakeOrderFailure(VoiceOpcode.RESUMED, phase, [VoiceHandshakePhase.AWAITING_RESUMED]),
			);
			return;
		}
		invariant(data == null, 'voice resumed payload must be null');
		this.enterEstablishedSession('resume acknowledged');
		this.logger.info('voice.session.resumed', {lastSeq: this.lastSeq});
		this.emit('resumed');
	}

	private handleHeartbeatAck(data: unknown): void {
		const result = this.heartbeat.acknowledge(data);
		if (result.disposition === VoiceHeartbeatAckDisposition.ACCEPTED) {
			this.clearSignalProbeTimer();
		}
		if (result.disposition === VoiceHeartbeatAckDisposition.INVALID) {
			this.closeForInboundFailure(
				inboundDecodeFailure(
					'heartbeat-ack-invalid-nonce',
					{
						dataType: voicePayloadTypeName(data),
						nonceType: voicePayloadTypeName(result.nonceValue),
					},
					'Malformed voice gateway payload',
				),
			);
		}
	}

	private handleHeartbeatTimeout(): void {
		this.noteUnresolvedResume();
		this.setConnectionState(VoiceSocketState.DISCONNECTED, 'heartbeat timeout');
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: WebSocketCloseCode.CLIENT_RESUMABLE,
			reason: 'heartbeat timeout',
		});
		const resumeAtOnce = this.settleReconnectBudgetOnSessionLoss();
		this.prepareReconnectHandshake(VoiceCloseCode.SESSION_TIMEOUT);
		if (this.hasExhaustedReconnectBudget()) {
			this.fullDisconnect(false, VoiceCloseCode.SESSION_TIMEOUT, 'Heartbeat timeout');
			return;
		}
		this.scheduleReconnect(resumeAtOnce, false, VoiceCloseCode.SESSION_TIMEOUT, 'Heartbeat timeout');
	}

	private doResumeOrClose(): void {
		const now = this.timers.now();
		const ACKAgeMs = this.heartbeat.ackAgeMs(now);
		const ACKFresh = this.heartbeat.isResumeFresh(now);
		const canResume =
			this.channelId != null &&
			this.userId != null &&
			this.token != null &&
			this.sessionId != null &&
			this.resumable &&
			ACKFresh;
		this.logger.info('voice.resume.decision_resolved', {
			canResume,
			ackFresh: ACKFresh,
			resumable: this.resumable,
			hasChannelId: this.channelId != null,
			hasUserId: this.userId != null,
			hasSessionId: this.sessionId != null,
			hasToken: this.token != null,
			lastSeq: this.lastSeq,
			lastHeartbeatAckAgeMs: ACKAgeMs,
		});
		if (canResume) {
			this.doResume();
			this.heartbeat.markResume(now);
			return;
		}
		this.reconnectFresh('resume eligibility expired', 'Starting a fresh voice handshake');
	}

	private doResume(): void {
		invariant(
			this.handshakePhase === VoiceHandshakePhase.AWAITING_RESUME_HELLO,
			`voice resume requires AWAITING_RESUME_HELLO, received ${this.handshakePhase}`,
		);
		const channelId = this.channelId;
		const userId = this.userId;
		const sessionId = this.sessionId;
		const token = this.token;
		const serverId = this.serverId;
		invariant(channelId != null, 'voice resume channel ID must be present');
		invariant(userId != null, 'voice resume user ID must be present');
		invariant(sessionId != null, 'voice resume session ID must be present');
		invariant(token != null, 'voice resume token must be present');
		invariant(serverId != null, 'voice resume server ID must be present');
		this.handshakePhase = VoiceHandshakePhase.AWAITING_RESUMED;
		this.setConnectionState(VoiceSocketState.RESUMING, 'resume payload queued');
		this.logger.info('voice.resume_payload.sending', {
			lastSeq: this.lastSeq,
		});
		const payload: ResumePayload = {
			server_id: serverId,
			channel_id: channelId,
			session_id: sessionId,
			token,
			seq_ack: this.lastSeq,
		};
		const sent = this.send(VoiceOpcode.RESUME, payload);
		if (!sent) {
			this.reconnectFresh('resume payload could not be sent', 'Voice resume send failed');
		}
	}

	private handleClose(wasClean: boolean, code: number, reason: string): void {
		if (this.disposed) {
			return;
		}
		this.logger.warn('voice.voice_signaling_socket.closed', {
			initiator: 'remote',
			wasClean,
			code,
			reasonPresent: reason.length > 0,
			state: this.connectionState,
			backoffFailures: this.reconnectBackoff.getCurrentAttempts(),
			resumable: this.resumable,
			lastInboundOp: this.lastInboundOp,
			lastOutboundOp: this.lastOutboundOp,
		});
		this.noteUnresolvedResume();
		const boundElapsedMs = this.openBoundElapsedMs;
		this.openBoundElapsedMs = null;
		if (!this.socketOpened) {
			this.unopenedAttempts += 1;
			this.emit(
				'connectFailed',
				this.unopenedAttempts,
				boundElapsedMs == null || boundElapsedMs >= VOICE_GATEWAY_REOPEN_BOUND_RTO_FLOOR_MS,
				boundElapsedMs != null,
			);
			if (this.disposed) {
				return;
			}
		}
		const migrateOptInRefused = this.migrateOptInRefused(code);
		const qosOptInRefused = !migrateOptInRefused && this.qosOptInRefused(code);
		const moved = code === VoiceCloseCode.VOICE_SESSION_MOVED && this.migrateNegotiatedValue;
		this.setConnectionState(VoiceSocketState.DISCONNECTED, 'socket closed');
		this.cleanupSocket(null);
		if (moved) {
			this.cleanupState();
			this.logger.info('voice.signaling_path.moved');
			this.emit('moved');
			return;
		}
		if (migrateOptInRefused) {
			this.retryWithoutMigrateOptIn(wasClean, code, reason);
			return;
		}
		if (qosOptInRefused) {
			this.retryWithoutQosOptIn(wasClean, code, reason);
			return;
		}
		if (
			isFatalVoiceCloseCode(code) ||
			(isResumeVoiceCloseCode(code) && !(this.resumable && voiceCloseResumes(code, reason)))
		) {
			this.fullDisconnect(wasClean, code, reason);
			return;
		}
		const resumeAtOnce = this.settleReconnectBudgetOnSessionLoss();
		this.prepareReconnectHandshake(code);
		if (this.hasExhaustedReconnectBudget()) {
			this.fullDisconnect(wasClean, code, reason);
			return;
		}
		this.scheduleReconnect(resumeAtOnce, wasClean, code, reason, boundElapsedMs ?? 0);
	}

	private handleAudioDtx(data: unknown): void {
		invariant(isRecord(data) && typeof data.enabled === 'boolean', 'voice audio dtx payload must have enabled');
		if (this.audioDtxValue === data.enabled) {
			return;
		}
		this.audioDtxValue = data.enabled;
		this.emit('audioDtx', data.enabled);
	}

	private migrateOptInRefused(code: number): boolean {
		return (
			code === VoiceCloseCode.DECODE_ERROR &&
			this.identifyPayload?.migrate != null &&
			this.identifyPayload.move == null &&
			(this.handshakePhase === VoiceHandshakePhase.AWAITING_READY ||
				this.handshakePhase === VoiceHandshakePhase.AWAITING_FRESH_HELLO)
		);
	}

	private retryWithoutMigrateOptIn(wasClean: boolean, code: number, reason: string): void {
		const payload = this.identifyPayload;
		if (payload == null) {
			return;
		}
		const {migrate: _refused, ...rest} = payload;
		this.identifyPayload = rest;
		this.logger.warn('voice.migrate_negotiation.refused', {code});
		this.emit('migrateNegotiationRefused');
		this.requireFreshHandshake(VoiceFreshHandshakeReason.MIGRATE_NEGOTIATION_REFUSED);
		this.reconnectAfter(0, wasClean, code, reason);
	}

	private qosOptInRefused(code: number): boolean {
		return (
			code === VoiceCloseCode.DECODE_ERROR &&
			this.identifyPayload?.qos_limits != null &&
			(this.handshakePhase === VoiceHandshakePhase.AWAITING_READY ||
				this.handshakePhase === VoiceHandshakePhase.AWAITING_FRESH_HELLO)
		);
	}

	private retryWithoutQosOptIn(wasClean: boolean, code: number, reason: string): void {
		const payload = this.identifyPayload;
		if (payload == null) {
			return;
		}
		const {qos_limits: _refused, ...rest} = payload;
		this.identifyPayload = rest;
		this.logger.warn('voice.qos_negotiation.refused', {code});
		this.emit('qosNegotiationRefused');
		this.requireFreshHandshake(VoiceFreshHandshakeReason.QOS_NEGOTIATION_REFUSED);
		this.reconnectAfter(0, wasClean, code, reason);
	}

	private pendingDAVEHandshakeReason(): VoiceFreshHandshakeReason | null {
		if (this.sequenceJournal.hasPendingApplication || this.daveControlPending > 0) {
			return VoiceFreshHandshakeReason.DAVE_CONTROL_UNACKNOWLEDGED;
		}
		return this.sequenceJournal.hasUnacknowledgedDAVEOutbound
			? VoiceFreshHandshakeReason.DAVE_OUTBOUND_UNACKNOWLEDGED
			: null;
	}

	private prepareReconnectHandshake(code: number): void {
		const pending = this.pendingDAVEHandshakeReason();
		if (pending != null) {
			this.requireFreshHandshake(pending);
			return;
		}
		if (this.resumable) {
			this.logger.info('voice.resumable_reconnect_handshake.retained', {code, lastSeq: this.lastSeq});
			return;
		}
		this.requireFreshHandshake(VoiceFreshHandshakeReason.CONNECTION_NOT_RESUMABLE);
	}

	private requireFreshHandshake(reasonCode: VoiceFreshHandshakeReason): void {
		this.resumable = false;
		this.forceFreshHandshake = true;
		this.resetDAVEDeliveryAndSequencing();
		this.logger.info('voice.fresh_handshake.required', {reasonCode});
	}

	private enterEstablishedSession(reason: string): void {
		const now = this.timers.now();
		this.handshakePhase = VoiceHandshakePhase.ESTABLISHED;
		this.resumable = true;
		this.unresolvedResumes = 0;
		this.sessionEstablishedAt = now;
		this.heartbeat.markResume(now);
		this.setConnectionState(VoiceSocketState.CONNECTED, reason);
	}

	private noteUnresolvedResume(): void {
		if (this.handshakePhase === VoiceHandshakePhase.AWAITING_RESUMED) {
			this.unresolvedResumes += 1;
		}
	}

	private resumeStillFresh(): boolean {
		return this.resumable && !this.forceFreshHandshake && this.heartbeat.isResumeFresh(this.timers.now());
	}

	private hasExhaustedReconnectBudget(): boolean {
		if (this.resumeStillFresh()) {
			return this.unresolvedResumes >= RECONNECT_ATTEMPTS_BEFORE_DISCONNECT;
		}
		return this.reconnectBackoff.getCurrentAttempts() >= RECONNECT_ATTEMPTS_BEFORE_DISCONNECT;
	}

	private settleReconnectBudgetOnSessionLoss(): boolean {
		const establishedAt = this.sessionEstablishedAt;
		this.sessionEstablishedAt = null;
		if (establishedAt == null) {
			return false;
		}
		if (this.timers.now() - establishedAt >= ESTABLISHED_SESSION_STABLE_MS) {
			this.resetReconnectBackoff();
		}
		return this.reconnectBackoff.getCurrentAttempts() === 0;
	}

	private scheduleReconnect(
		resumeAtOnce: boolean,
		wasClean: boolean,
		code: number,
		reason: string,
		waitedMs = 0,
	): void {
		const held = this.heldBackoffDelay;
		this.heldBackoffDelay = null;
		if (resumeAtOnce) {
			this.heldBackoffDelay = this.reconnectBackoff.next();
			this.reconnectAfter(0, wasClean, code, reason);
			return;
		}
		const delay = held ?? this.reconnectBackoff.next();
		this.reconnectAfter(Math.max(0, delay - waitedMs), wasClean, code, reason);
	}

	private resetReconnectBackoff(): void {
		this.reconnectBackoff.reset();
		this.heldBackoffDelay = null;
	}

	private reconnectAfter(delay: number, wasClean: boolean, code: number, reason: string): void {
		this.logger.info('voice.reconnect.scheduled', {wasClean, code, reasonPresent: reason.length > 0, delay});
		this.pendingReconnect = {wasClean, code, reason, dueAt: this.timers.now() + delay};
		this.reconnectTimeoutHandle = this.timers.setTimeout(() => {
			this.reconnectTimeoutHandle = null;
			this.reconnect(wasClean, code, reason);
		}, delay);
	}

	private reconnect(wasClean: boolean, code: number, reason: string): void {
		this.logger.info('voice.socket.reconnecting', {
			wasClean,
			code,
			reasonPresent: reason.length > 0,
		});
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: WebSocketCloseCode.CLIENT_RESUMABLE,
			reason: 'reconnect cleanup',
		});
		this.setConnectionState(VoiceSocketState.RECONNECTING, 'reconnect timer fired');
		if (this.disposed) {
			return;
		}
		this.openSocket();
	}

	private fullDisconnect(wasClean: boolean, code: number, reason: string): void {
		this.logger.warn('voice.connection.fully_disconnected', {wasClean, code, reasonPresent: reason.length > 0});
		this.cleanupSocket(null);
		this.cleanupState();
		this.setConnectionState(VoiceSocketState.DISCONNECTED, 'full disconnect');
		this.emit('disconnect', {wasClean, code, reason});
	}

	private refusesDAVEOpcode(op: number): boolean {
		if (this.mediaProtection === MediaProtection.DAVE) {
			return false;
		}
		this.logger.warn('voice.dave_control.rejected', {
			reasonCode: 'transport_protection',
			opcode: op,
			opcodeName: voiceOpcodeName(op),
		});
		this.closeForDAVERequired();
		return true;
	}

	private refuseDAVEProtection(payload: string, version: unknown): void {
		this.logger.warn('voice.dave_protection.mismatch', {
			payload,
			mediaProtection: this.mediaProtection,
			daveProtocolVersion: typeof version === 'number' ? version : null,
		});
		this.closeForDAVERequired();
	}

	private closeForDAVERequired(): void {
		this.logger.warn('voice.dave_required.connection_closed');
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: VoiceCloseCode.DAVE_REQUIRED,
			reason: 'DAVE required',
		});
		this.cleanupState();
		this.setConnectionState(VoiceSocketState.DISCONNECTED, 'DAVE required');
		this.emit('disconnect', {wasClean: false, code: VoiceCloseCode.DAVE_REQUIRED, reason: 'DAVE required'});
	}

	private closeForDAVEControlOverflow(): void {
		const reason = 'DAVE control queue overflow';
		this.logger.warn('voice.dave_control_queue.capacity_exhausted', {
			pendingCount: this.daveControlPending,
			limit: VOICE_GATEWAY_DAVE_CONTROL_PENDING_MAX,
		});
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: WebSocketCloseCode.CLIENT_RESUMABLE,
			reason,
		});
		this.cleanupState();
		this.setConnectionState(VoiceSocketState.DISCONNECTED, reason);
		this.emit('disconnect', {wasClean: false, code: WebSocketCloseCode.CLIENT_RESUMABLE, reason});
	}

	private closeForInboundFailure(failure: VoiceInboundFailure): void {
		if (this.disposed) {
			return;
		}
		this.logger.warn('voice.voice_inbound_gateway_frame.rejected', {
			reasonCode: failure.reasonCode,
			closeCode: failure.code,
			state: this.connectionState,
			lastInboundOp: this.lastInboundOp,
			lastOutboundOp: this.lastOutboundOp,
			...failure.details,
		});
		this.cleanupSocket({
			initiator: VoiceSocketCloseInitiator.CLIENT,
			code: failure.code,
			reason: failure.closeReason,
		});
		this.cleanupState();
		this.setConnectionState(VoiceSocketState.DISCONNECTED, failure.closeReason);
		this.emit('disconnect', {wasClean: false, code: failure.code, reason: failure.closeReason});
	}

	private cleanupSocket(closeInitiated: VoiceSocketCloseInitiated | null): void {
		this.clearSignalProbe();
		this.heartbeat.stop();
		this.clearHelloTimeout();
		this.clearOpenBound();
		this.clearReconnectTimeout();
		this.handshakePhase = VoiceHandshakePhase.DISCONNECTED;
		const socket = this.socket;
		this.socket = null;
		if (socket == null) {
			return;
		}
		socket.onopen = null;
		socket.onmessage = null;
		socket.onerror = null;
		socket.onclose = null;
		if (closeInitiated != null) {
			const fields = {
				initiator: closeInitiated.initiator,
				code: closeInitiated.code,
				reasonPresent: closeInitiated.reason.length > 0,
				state: this.connectionState,
				lastInboundOp: this.lastInboundOp,
				lastOutboundOp: this.lastOutboundOp,
			};
			if (
				closeInitiated.code === WebSocketCloseCode.NORMAL_CLOSURE ||
				closeInitiated.code === VoiceCloseCode.VOICE_SESSION_MOVED
			) {
				this.logger.info('voice.signaling_socket.closed', fields);
			} else {
				this.logger.warn('voice.signaling_socket.close_requested', fields);
			}
			socket.close(closeInitiated.code, closeInitiated.reason);
			return;
		}
		if (socket.readyState === SocketReadyState.CLOSED) {
			return;
		}
		socket.close(WebSocketCloseCode.CLIENT_RESUMABLE, 'Voice gateway socket abandoned');
	}

	private cleanupState(): void {
		this.serverId = null;
		this.channelId = null;
		this.daveGroupId = null;
		this.mediaProtection = MediaProtection.DAVE;
		this.sessionId = null;
		this.userId = null;
		this.token = null;
		this.grantDeadline = null;
		this.mediaRecoveryDeadlineMs = null;
		this.identifyPayload = null;
		this.resumable = false;
		this.identifyEarlyMedia = false;
		this.socketOpened = false;
		this.qosNegotiatedValue = false;
		this.qosVersionValue = 0;
		this.qosAckSentAt = null;
		this.nodeFeaturesValue = new Set();
		this.audioDtxValue = false;
		this.migrateNegotiatedValue = false;
		this.heldFrames = null;
		this.adoptFirstSequence = false;
		this.movedSessionAdopted = false;
		this.resetReconnectBackoff();
		this.sessionEstablishedAt = null;
		this.lastInboundOp = null;
		this.lastOutboundOp = null;
		this.forceFreshHandshake = false;
		this.unresolvedResumes = 0;
		this.heartbeat.reset();
		this.socketOpenStartedAt = null;
		this.handshakeStartedAt = null;
		this.handshakeLastMilestoneAt = null;
		this.handshakePhase = VoiceHandshakePhase.DISCONNECTED;
		this.resetDAVEDeliveryAndSequencing();
	}

	private clearHelloTimeout(): void {
		if (this.helloTimeoutHandle != null) {
			this.timers.clearTimeout(this.helloTimeoutHandle);
			this.helloTimeoutHandle = null;
		}
	}

	private clearReconnectTimeout(): void {
		this.pendingReconnect = null;
		if (this.reconnectTimeoutHandle != null) {
			this.timers.clearTimeout(this.reconnectTimeoutHandle);
			this.reconnectTimeoutHandle = null;
		}
	}

	private parseFrame(raw: unknown): VoiceFrameDecodeResult {
		if (typeof raw !== 'string') {
			return {
				ok: false,
				failure: malformedVoiceGatewayFrameFailure('frame-not-string', {rawType: voicePayloadTypeName(raw)}),
			};
		}
		if (raw.length > TEXT_FRAME_BYTES_MAX || !UTF8LengthWithinLimit(raw, TEXT_FRAME_BYTES_MAX)) {
			return {
				ok: false,
				failure: inboundDecodeFailure(
					'frame-too-large',
					{
						frameType: VoiceGatewayFrameType.TEXT,
						codeUnitLength: raw.length,
						maximumFrameByteLength: TEXT_FRAME_BYTES_MAX,
					},
					'Voice gateway frame exceeds the maximum size',
				),
			};
		}
		try {
			const parsed = JSON.parse(raw) as unknown;
			if (!isRecord(parsed)) {
				return {
					ok: false,
					failure: malformedVoiceGatewayFrameFailure('frame-not-object', {
						rawLength: raw.length,
						parsedType: voicePayloadTypeName(parsed),
					}),
				};
			}
			const op = parsed.op;
			if (typeof op !== 'number') {
				return {
					ok: false,
					failure: malformedVoiceGatewayFrameFailure('invalid-opcode-field', {
						rawLength: raw.length,
						opcodeType: voicePayloadTypeName(op),
					}),
				};
			}
			if (!Number.isSafeInteger(op)) {
				return {
					ok: false,
					failure: malformedVoiceGatewayFrameFailure('invalid-opcode-field', {
						rawLength: raw.length,
						opcodeType: 'number',
						opcodeSafeInteger: false,
					}),
				};
			}
			if (op < 0) {
				return {
					ok: false,
					failure: malformedVoiceGatewayFrameFailure('invalid-opcode-field', {
						rawLength: raw.length,
						opcodeType: 'number',
						opcodeNonNegative: false,
					}),
				};
			}
			if (!Object.hasOwn(parsed, 'd')) {
				return {
					ok: false,
					failure: malformedVoiceGatewayFrameFailure('missing-data-field', {rawLength: raw.length, opcode: op}),
				};
			}
			const sequencePresent = Object.hasOwn(parsed, 'seq');
			if (!sequencePresent) {
				return {
					ok: true,
					frame: {
						sequenceKind: VoiceInboundSequenceKind.ABSENT,
						sequence: null,
						op,
						data: parsed.d,
					},
				};
			}
			return {
				ok: true,
				frame: {
					sequenceKind: VoiceInboundSequenceKind.PRESENT,
					sequence: parsed.seq,
					op,
					data: parsed.d,
				},
			};
		} catch (error) {
			return {
				ok: false,
				failure: malformedVoiceGatewayFrameFailure('json-parse-failed', {
					rawLength: raw.length,
					...inboundErrorDiagnostics(error),
				}),
			};
		}
	}
}
