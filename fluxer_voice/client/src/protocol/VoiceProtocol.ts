// SPDX-License-Identifier: AGPL-3.0-or-later

import type {LocalSendStreamType} from '../internal/MediaBridgeProtocolTypes';
import {UINT64_MAX} from '../internal/UnsignedIntegerBounds';
import type {SSRC, UserId} from './MediaEngineTypes';
import {readUint16Be} from './VoiceBinaryNumbers';
import type {CodecParameters} from './VoiceCodecConfig';
import type {VoiceIdentifyMove} from './VoiceMigrate';
import {
	type ClientBinaryVoiceOpcode,
	type ServerBinaryVoiceOpcode,
	VoiceCommitWelcomeContract,
	VoiceMediaTransportContract,
	VoiceOpcode,
} from './VoiceOpcode.generated';
import type {VoiceStreamGrant} from './VoiceQos';

const OPCODE_LEN = 1;

export const VoiceGatewayFrameBytesMax = Object.freeze({
	DEFAULT: 262_144,
	MLS: 4_194_304,
	MLS_INPUT: 1_048_576,
} as const);

const MLS_FRAME_OPCODES: ReadonlySet<number> = new Set([
	VoiceOpcode.MLS_PROPOSALS,
	VoiceOpcode.MLS_COMMIT_WELCOME,
	VoiceOpcode.MLS_ANNOUNCE_COMMIT,
	VoiceOpcode.MLS_WELCOME,
]);

export function voiceGatewayFrameBytesMax(op: number): number {
	return MLS_FRAME_OPCODES.has(op) ? VoiceGatewayFrameBytesMax.MLS : VoiceGatewayFrameBytesMax.DEFAULT;
}

export function voiceClientDAVEPayloadBytesMax(op: number): number {
	return voiceGatewayFrameBytesMax(op) - OPCODE_LEN;
}

export function voiceGatewayBinaryFrameBytesMax(frame: Uint8Array, opcodeOffset: number): number {
	const op = frame[opcodeOffset];
	return op == null ? VoiceGatewayFrameBytesMax.DEFAULT : voiceGatewayFrameBytesMax(op);
}

export const VoiceProtocolTransport = Object.freeze({
	QUIC: 'quic',
} as const);

export type VoiceProtocolTransport = (typeof VoiceProtocolTransport)[keyof typeof VoiceProtocolTransport];

export const VoiceTransportMode = Object.freeze({
	QUIC_TLS_1_3: 'aead_quic_tls13',
} as const);

export type VoiceTransportMode = (typeof VoiceTransportMode)[keyof typeof VoiceTransportMode];

export interface VoiceFrame {
	readonly op: VoiceOpcode;
	readonly d: unknown;
}

export interface IdentifyPayload {
	readonly server_id: string;
	readonly channel_id: string;
	readonly user_id: UserId;
	readonly session_id: string;
	readonly token: string;
	readonly video: boolean;
	readonly streams: ReadonlyArray<StreamParameters>;
	readonly max_dave_protocol_version: number;
	readonly engine?: 'native';
	readonly early_media?: EarlyMediaIdentify;
	readonly qos_limits?: number;
	readonly features?: ReadonlyArray<string>;
	readonly migrate?: number;
	readonly move?: VoiceIdentifyMove;
}

export interface EarlyMediaIdentify {
	readonly v: typeof VoiceMediaTransportContract.EARLY_MEDIA_VERSION;
	readonly binding: string;
}

export interface ResumePayload {
	readonly server_id: string;
	readonly channel_id: string;
	readonly session_id: string;
	readonly token: string;
	readonly seq_ack: number;
}

export interface HeartbeatPayload {
	readonly t: number;
	readonly seq_ack: number;
}

export interface SelectProtocolQUICData {
	readonly address: string;
	readonly port: number;
	readonly mode: typeof VoiceTransportMode.QUIC_TLS_1_3;
}

export interface SelectProtocolQUICPayload {
	readonly protocol: typeof VoiceProtocolTransport.QUIC;
	readonly data: SelectProtocolQUICData;
	readonly codecs: ReadonlyArray<CodecParameters>;
}

export interface SpeakingSendPayload {
	readonly speaking: number;
	readonly ssrc: SSRC;
}

export type StreamMediaType = typeof LocalSendStreamType.VIDEO;

export const VoiceVideoSource = Object.freeze({
	CAMERA: 'camera',
	SCREEN: 'screen',
} as const);

export type VoiceVideoSource = (typeof VoiceVideoSource)[keyof typeof VoiceVideoSource];

export type OfferedStreamType = LocalSendStreamType;

export interface VideoStream {
	readonly type: StreamMediaType;
	readonly rid: string;
	readonly ssrc: SSRC;
	readonly rtxSsrc: SSRC | null;
	readonly active: boolean;
	readonly quality: number;
	readonly grant?: VoiceStreamGrant | null;
}

export interface VideoStreamPayload {
	readonly type: StreamMediaType;
	readonly rid: string;
	readonly ssrc: SSRC;
	readonly rtx_ssrc: SSRC;
	readonly active: boolean;
	readonly quality: number;
}

export interface VideoSendPayload {
	readonly audio_ssrc: SSRC;
	readonly video_ssrc: SSRC;
	readonly rtx_ssrc: SSRC;
	readonly streams: ReadonlyArray<VideoStreamPayload>;
	readonly source?: VoiceVideoSource;
}

export interface StreamParameters {
	readonly type: OfferedStreamType;
	readonly rid: string;
	readonly quality: number;
	readonly active: boolean;
	readonly max_bitrate: number;
	readonly max_framerate: number;
}

export interface ReadyStream {
	readonly type: StreamMediaType;
	readonly source: VoiceVideoSource;
	readonly rid: string;
	readonly ssrc: SSRC;
	readonly rtx_ssrc: SSRC;
	readonly quality: number;
	readonly active: boolean;
	readonly max_bitrate: number;
	readonly max_framerate: number;
	readonly max_height?: number | null;
	readonly max_pixels?: number | null;
	readonly max_long_edge?: number | null;
}

export interface MediaSinkWantsSendPayload {
	readonly any: number;
	readonly pixelCounts: Record<string, number>;
	[SSRC: string]: unknown;
}

export const SpeakingFlag = Object.freeze({
	VOICE: 1,
	SOUNDSHARE: 2,
	PRIORITY: 4,
} as const);

export type SpeakingFlag = (typeof SpeakingFlag)[keyof typeof SpeakingFlag];

export function isSpeakingFlagActive(flags: number): boolean {
	return (flags & SpeakingFlag.VOICE) !== 0;
}

export function isPriorityFlagActive(flags: number): boolean {
	return (flags & SpeakingFlag.PRIORITY) !== 0;
}

export function isSoundshareFlagActive(flags: number): boolean {
	return (flags & SpeakingFlag.SOUNDSHARE) !== 0;
}

export type TransitionId = number;
export type EpochId = number;

export interface RawBinaryVoiceFrame {
	readonly seq: number;
	readonly op: number;
	readonly payload: Uint8Array;
}

export const DAVEInboundKind = Object.freeze({
	EXECUTE_TRANSITION: 'executeTransition',
	PREPARE_EPOCH: 'prepareEpoch',
	EXTERNAL_SENDER_PACKAGE: 'externalSenderPackage',
	PROPOSALS: 'proposals',
	ANNOUNCE_COMMIT: 'announceCommit',
	WELCOME: 'welcome',
} as const);

export type DAVEInboundKind = (typeof DAVEInboundKind)[keyof typeof DAVEInboundKind];

export const DAVEOutboundKind = Object.freeze({
	KEY_PACKAGE: 'keyPackage',
	COMMIT_WELCOME: 'commitWelcome',
	TRANSITION_READY: 'transitionReady',
	INVALID_COMMIT_WELCOME: 'invalidCommitWelcome',
} as const);

export type DAVEOutboundKind = (typeof DAVEOutboundKind)[keyof typeof DAVEOutboundKind];

export type DAVEMediaInbound =
	| {readonly kind: typeof DAVEInboundKind.EXECUTE_TRANSITION; readonly transitionId: TransitionId}
	| {
			readonly kind: typeof DAVEInboundKind.PREPARE_EPOCH;
			readonly transitionId: TransitionId;
			readonly epochId: EpochId;
			readonly protocolVersion: number;
			readonly groupId: Uint8Array;
	  }
	| {readonly kind: typeof DAVEInboundKind.EXTERNAL_SENDER_PACKAGE; readonly package: Uint8Array}
	| {readonly kind: typeof DAVEInboundKind.PROPOSALS; readonly proposals: Uint8Array}
	| {
			readonly kind: typeof DAVEInboundKind.ANNOUNCE_COMMIT;
			readonly transitionId: TransitionId;
			readonly commit: Uint8Array;
	  }
	| {readonly kind: typeof DAVEInboundKind.WELCOME; readonly transitionId: TransitionId; readonly welcome: Uint8Array};

export interface DAVECommitWelcome {
	readonly commitWelcome: Uint8Array;
}

export type DAVEOutbound =
	| {readonly kind: typeof DAVEOutboundKind.KEY_PACKAGE; readonly keyPackage: Uint8Array}
	| ({readonly kind: typeof DAVEOutboundKind.COMMIT_WELCOME} & DAVECommitWelcome)
	| {readonly kind: typeof DAVEOutboundKind.TRANSITION_READY; readonly transitionId: TransitionId}
	| {readonly kind: typeof DAVEOutboundKind.INVALID_COMMIT_WELCOME; readonly transitionId: TransitionId};

export type DAVEBinaryOutbound =
	| {readonly kind: typeof DAVEOutboundKind.KEY_PACKAGE; readonly keyPackage: Uint8Array}
	| ({readonly kind: typeof DAVEOutboundKind.COMMIT_WELCOME} & DAVECommitWelcome);

const TRANSITION_ID_LEN = 2;
const SEQ_LEN = 2;
const EPOCH_LEN = 8;
export function requireVoiceConnectToken(value: unknown): string {
	if (typeof value !== 'string' || !/^[A-Za-z0-9+/]{43}=$/.test(value)) {
		throw new Error('Voice connect token must be standard base64');
	}
	if (atob(value).length !== VoiceMediaTransportContract.CONNECT_TOKEN_BYTES) {
		throw new Error(`Voice connect token must decode to ${VoiceMediaTransportContract.CONNECT_TOKEN_BYTES} bytes`);
	}
	return value;
}

export function decodeVoiceConnectToken(value: string): Uint8Array {
	const binary = atob(requireVoiceConnectToken(value));
	const bytes = new Uint8Array(binary.length);
	for (let index = 0; index < binary.length; index += 1) {
		bytes[index] = binary.charCodeAt(index);
	}
	return bytes;
}

export async function deriveDAVEGroupIdBytes(groupId: string): Promise<Uint8Array> {
	let remaining = parseDAVEGroupId(groupId);
	const bytes = new Uint8Array(EPOCH_LEN);
	for (let index = EPOCH_LEN - 1; index >= 0; index -= 1) {
		bytes[index] = Number(remaining & 0xffn);
		remaining >>= 8n;
	}
	return bytes;
}

function parseDAVEGroupId(groupId: string): bigint {
	if (!/^[1-9][0-9]*$/.test(groupId)) {
		throw new Error(`Invalid DAVE group ID: ${groupId}`);
	}
	const value = BigInt(groupId);
	if (value > UINT64_MAX) {
		throw new Error(`DAVE group ID exceeds uint64: ${groupId}`);
	}
	return value;
}

export function parseBinaryVoiceFrame(buffer: ArrayBuffer): RawBinaryVoiceFrame | null {
	const bytes = new Uint8Array(buffer);
	if (bytes.length < SEQ_LEN + OPCODE_LEN) {
		return null;
	}
	const seq = readUint16Be(bytes, 0);
	const op = bytes[SEQ_LEN];
	const payload = bytes.subarray(SEQ_LEN + OPCODE_LEN);
	return {seq, op, payload};
}

export function encodeClientBinaryVoiceFrame(op: ClientBinaryVoiceOpcode, payload: Uint8Array): Uint8Array {
	const frame = new Uint8Array(OPCODE_LEN + payload.length);
	frame[0] = op & 0xff;
	frame.set(payload, OPCODE_LEN);
	return frame;
}

export function encodeCommitWelcomeFrames(commitWelcome: Uint8Array): Array<Uint8Array> | null {
	const total = commitWelcome.byteLength;
	if (total > VoiceCommitWelcomeContract.BYTES_MAX) {
		return null;
	}
	if (total <= VoiceCommitWelcomeContract.FRAME_BYTES_MAX) {
		return [encodeClientBinaryVoiceFrame(VoiceOpcode.MLS_COMMIT_WELCOME, commitWelcome)];
	}
	const headerLength = OPCODE_LEN + VoiceCommitWelcomeContract.CHUNK_HEADER_BYTES;
	const frames: Array<Uint8Array> = [];
	for (let offset = 0; offset < total; offset += VoiceCommitWelcomeContract.CHUNK_BYTES_MAX) {
		const part = commitWelcome.subarray(offset, Math.min(total, offset + VoiceCommitWelcomeContract.CHUNK_BYTES_MAX));
		const frame = new Uint8Array(headerLength + part.byteLength);
		frame[0] = VoiceOpcode.MLS_COMMIT_WELCOME_CHUNK;
		frame[1] = frames.length;
		new DataView(frame.buffer).setUint32(OPCODE_LEN + 1, total, false);
		frame.set(part, headerLength);
		frames.push(frame);
	}
	return frames;
}

export type DAVEBinaryInboundOpcode = ServerBinaryVoiceOpcode;

export function isDAVEBinaryInboundOpcode(op: number): op is DAVEBinaryInboundOpcode {
	return (
		op === VoiceOpcode.MLS_EXTERNAL_SENDER_PACKAGE ||
		op === VoiceOpcode.MLS_PROPOSALS ||
		op === VoiceOpcode.MLS_ANNOUNCE_COMMIT ||
		op === VoiceOpcode.MLS_WELCOME
	);
}

export function decodeDAVEBinaryInbound(op: DAVEBinaryInboundOpcode, payload: Uint8Array): DAVEMediaInbound | null {
	switch (op) {
		case VoiceOpcode.MLS_EXTERNAL_SENDER_PACKAGE:
			return {kind: DAVEInboundKind.EXTERNAL_SENDER_PACKAGE, package: payload.slice()};
		case VoiceOpcode.MLS_PROPOSALS:
			return {kind: DAVEInboundKind.PROPOSALS, proposals: payload.slice()};
		case VoiceOpcode.MLS_ANNOUNCE_COMMIT: {
			if (payload.length < TRANSITION_ID_LEN) {
				return null;
			}
			return {
				kind: DAVEInboundKind.ANNOUNCE_COMMIT,
				transitionId: readUint16Be(payload, 0),
				commit: payload.slice(TRANSITION_ID_LEN),
			};
		}
		case VoiceOpcode.MLS_WELCOME: {
			if (payload.length < TRANSITION_ID_LEN) {
				return null;
			}
			return {
				kind: DAVEInboundKind.WELCOME,
				transitionId: readUint16Be(payload, 0),
				welcome: payload.slice(TRANSITION_ID_LEN),
			};
		}
	}
}

export interface ClientDAVEBinaryControl {
	readonly op: ClientBinaryVoiceOpcode;
	readonly payload: Uint8Array;
}

export function encodeDAVEOutbound(message: DAVEBinaryOutbound): ClientDAVEBinaryControl {
	switch (message.kind) {
		case DAVEOutboundKind.KEY_PACKAGE:
			return {op: VoiceOpcode.MLS_KEY_PACKAGE, payload: message.keyPackage.slice()};
		case DAVEOutboundKind.COMMIT_WELCOME:
			return {op: VoiceOpcode.MLS_COMMIT_WELCOME, payload: message.commitWelcome.slice()};
	}
}

function encodeStandardBase64(bytes: Uint8Array): string {
	let binary = '';
	for (const byte of bytes) {
		binary += String.fromCharCode(byte);
	}
	return btoa(binary);
}

export function createEarlyMediaBinding(): string {
	const bytes = new Uint8Array(VoiceMediaTransportContract.EARLY_MEDIA_BINDING_BYTES);
	crypto.getRandomValues(bytes);
	return encodeStandardBase64(bytes);
}

export function decodeEarlyMediaBinding(value: string): Uint8Array {
	if (!/^[A-Za-z0-9+/]{43}=$/.test(value)) {
		throw new Error('Early media binding must be standard base64');
	}
	const binary = atob(value);
	if (binary.length !== VoiceMediaTransportContract.EARLY_MEDIA_BINDING_BYTES) {
		throw new Error(
			`Early media binding must decode to ${VoiceMediaTransportContract.EARLY_MEDIA_BINDING_BYTES} bytes`,
		);
	}
	const bytes = new Uint8Array(binary.length);
	for (let index = 0; index < binary.length; index += 1) {
		bytes[index] = binary.charCodeAt(index);
	}
	return bytes;
}
