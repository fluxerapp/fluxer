// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import type {SSRC} from './MediaEngineTypes';

export const VOICE_MIGRATE_VERSION = 1;
const VOICE_MIGRATE_IDENTIFY_FIELD = 'migrate';
const VOICE_MOVE_IDENTIFY_FIELD = 'move';
const VOICE_MOVE_DEADLINE_MS_MAX = 120_000;
export const VOICE_MOVE_TRACKS_MAX = 64;
export const VOICE_MOVE_PATH_CLOSE_AFTER_SWITCH_MS = 2_000;
export const VOICE_MOVE_HELD_FRAMES_MAX = 256;
const VOICE_MIGRATE_CLAIM_VERSION = 1;
const VOICE_MIGRATE_ID_BYTES_MAX = 64;
const VOICE_MIGRATE_SERVER_ID_BYTES_MAX = 128;
const VOICE_MIGRATE_REGION_ID_BYTES_MAX = 64;
const VOICE_MIGRATE_CONN_BYTES_MAX = 32;
const VOICE_MIGRATE_ENDPOINT_BYTES_MAX = 253 + ':65535'.length;
const VOICE_MIGRATE_GATEWAY_ENDPOINT_BYTES_MAX = 512;
const VOICE_MIGRATE_TOKEN_BYTES_MAX = 4_096;
const VOICE_CERTIFICATE_SHA256S_MAX = 2;
const VOICE_MOVE_PROOF_INFO = 'fluxer-voice-move';
const VOICE_MOVE_PROOF_SEED_BYTES = 32;
const UINT16_MAX = 0xffff;
const UINT32_MAX = 0xffff_ffff;
const JWT_SEGMENTS = 3;
const DEFAULT_SECURE_PORT = '443';

export const VoiceMovePhase = Object.freeze({
	PREPARE: 'prepare',
	STANDBY: 'standby',
	CANCEL: 'cancel',
	REDIRECT: 'redirect',
} as const);

export type VoiceMovePhase = (typeof VoiceMovePhase)[keyof typeof VoiceMovePhase];

export const VoiceMoveReason = Object.freeze({
	MAINTENANCE: 'maintenance',
	BALANCE: 'balance',
	OPERATOR: 'operator',
	REGION: 'region',
} as const);

export type VoiceMoveReason = (typeof VoiceMoveReason)[keyof typeof VoiceMoveReason];

export const VoiceMoveStatusState = Object.freeze({
	CONNECTING: 'connecting',
	BOUND: 'bound',
	ALIGNED: 'aligned',
	SWITCHED: 'switched',
	CUT: 'cut',
	FAILED: 'failed',
} as const);

export type VoiceMoveStatusState = (typeof VoiceMoveStatusState)[keyof typeof VoiceMoveStatusState];

export const VoiceMoveFailure = Object.freeze({
	CONNECT: 'connect',
	REFUSED: 'refused',
	DAVE_BEHIND: 'dave_behind',
	DEADLINE: 'deadline',
	TRANSPORT: 'transport',
	CANCELLED: 'cancelled',
} as const);

export type VoiceMoveFailure = (typeof VoiceMoveFailure)[keyof typeof VoiceMoveFailure];

export const VoiceMoveSwitchMode = Object.freeze({
	CONTINUOUS: 'continuous',
	KEYFRAME: 'keyframe',
} as const);

export type VoiceMoveSwitchMode = (typeof VoiceMoveSwitchMode)[keyof typeof VoiceMoveSwitchMode];

export const VoiceIdentifyMoveKind = Object.freeze({
	MOVE: 'move',
	RESCUE: 'rescue',
} as const);

export type VoiceIdentifyMoveKind = (typeof VoiceIdentifyMoveKind)[keyof typeof VoiceIdentifyMoveKind];

export const VoiceMigrateClaimKind = Object.freeze({
	JOIN: 'join',
	MOVE: 'move',
	RESCUE: 'rescue',
} as const);

export type VoiceMigrateClaimKind = (typeof VoiceMigrateClaimKind)[keyof typeof VoiceMigrateClaimKind];

export interface VoiceMigrateClaim {
	readonly kind: VoiceMigrateClaimKind;
	readonly conn: string;
	readonly ownerEpoch: number | null;
	readonly moveId: string | null;
}

export interface VoiceMoveTarget {
	readonly endpoint: string;
	readonly token: string;
	readonly certificateHashes: ReadonlyArray<string>;
	readonly regionId: string;
	readonly serverId: string;
	readonly nativeDesktop: boolean;
}

export type VoiceMove =
	| {
			readonly moveId: string;
			readonly phase: typeof VoiceMovePhase.CANCEL;
			readonly reason: VoiceMoveReason;
	  }
	| {
			readonly moveId: string;
			readonly phase: typeof VoiceMovePhase.PREPARE | typeof VoiceMovePhase.STANDBY | typeof VoiceMovePhase.REDIRECT;
			readonly target: VoiceMoveTarget;
			readonly deadlineMs: number;
			readonly reason: VoiceMoveReason;
	  };

interface VoiceMoveSwitchTrack {
	readonly ssrc: SSRC;
	readonly firstSeq: number;
	readonly mode: VoiceMoveSwitchMode;
}

export type VoiceMoveSwitch =
	| {readonly kind: 'signalling'; readonly moveId: string; readonly lastSeq: number}
	| {readonly kind: 'tracks'; readonly moveId: string; readonly tracks: ReadonlyArray<VoiceMoveSwitchTrack>};

export interface VoiceMoveStatus {
	readonly moveId: string;
	readonly state: VoiceMoveStatusState;
	readonly reason: VoiceMoveFailure | null;
	readonly rttMs: number | null;
	readonly gapAudioMs: number | null;
	readonly gapVideoMs: number | null;
	readonly overlapMs: number | null;
}

export interface VoiceIdentifyMove {
	readonly move_id: string;
	readonly kind: VoiceIdentifyMoveKind;
	readonly source_server_id: string;
	readonly proof: string;
}

export interface VoiceReadyMove {
	readonly bound: boolean;
	readonly leafIndex: number;
	readonly epoch: bigint;
	readonly transitionId: number;
}

interface VoiceTokenPlacement {
	readonly serverId: string | null;
	readonly regionId: string | null;
}

const MOVE_PHASES: ReadonlySet<string> = new Set(Object.values(VoiceMovePhase));
const MOVE_REASONS: ReadonlySet<string> = new Set(Object.values(VoiceMoveReason));
const MOVE_STATUS_STATES: ReadonlySet<string> = new Set(Object.values(VoiceMoveStatusState));
const MOVE_FAILURES: ReadonlySet<string> = new Set(Object.values(VoiceMoveFailure));
const MOVE_SWITCH_MODES: ReadonlySet<string> = new Set(Object.values(VoiceMoveSwitchMode));
const CLAIM_KINDS: ReadonlySet<string> = new Set(Object.values(VoiceMigrateClaimKind));

function isRecord(value: unknown): value is Record<string, unknown> {
	return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function exactKeys(data: Record<string, unknown>, required: ReadonlyArray<string>, optional: ReadonlyArray<string>) {
	const allowed = new Set([...required, ...optional]);
	for (const key of Object.keys(data)) {
		invariant(allowed.has(key), `voice move payload has an unknown field ${key}`);
	}
	for (const key of required) {
		invariant(Object.hasOwn(data, key), `voice move payload is missing ${key}`);
	}
}

function asciiWithin(value: unknown, max: number, allowed: (code: number) => boolean): value is string {
	if (typeof value !== 'string' || value.length === 0 || value.length > max) {
		return false;
	}
	for (let index = 0; index < value.length; index += 1) {
		if (!allowed(value.charCodeAt(index))) {
			return false;
		}
	}
	return true;
}

function isAlphanumeric(code: number): boolean {
	return (code >= 0x30 && code <= 0x39) || (code >= 0x41 && code <= 0x5a) || (code >= 0x61 && code <= 0x7a);
}

function voiceMigrateIdValid(value: unknown): value is string {
	return asciiWithin(
		value,
		VOICE_MIGRATE_ID_BYTES_MAX,
		(code) => isAlphanumeric(code) || code === 0x2d || code === 0x5f,
	);
}

function voiceMigrateServerIdValid(value: unknown): value is string {
	return asciiWithin(
		value,
		VOICE_MIGRATE_SERVER_ID_BYTES_MAX,
		(code) => isAlphanumeric(code) || code === 0x2d || code === 0x5f || code === 0x2e,
	);
}

function regionIdValid(value: unknown): value is string {
	return asciiWithin(
		value,
		VOICE_MIGRATE_REGION_ID_BYTES_MAX,
		(code) => isAlphanumeric(code) || code === 0x2d || code === 0x5f,
	);
}

function connValid(value: unknown): value is string {
	return asciiWithin(
		value,
		VOICE_MIGRATE_CONN_BYTES_MAX,
		(code) => (code >= 0x30 && code <= 0x39) || (code >= 0x61 && code <= 0x7a) || code === 0x2d,
	);
}

function endpointValid(value: unknown): value is string {
	if (typeof value !== 'string' || value.length > VOICE_MIGRATE_ENDPOINT_BYTES_MAX) {
		return false;
	}
	const split = value.lastIndexOf(':');
	if (split <= 0) {
		return false;
	}
	const port = value.slice(split + 1);
	let host = value.slice(0, split);
	if (host.startsWith('[') && host.endsWith(']')) {
		host = host.slice(1, -1);
	}
	const portNumber = Number(port);
	return (
		asciiWithin(
			host,
			VOICE_MIGRATE_ENDPOINT_BYTES_MAX,
			(code) => isAlphanumeric(code) || code === 0x2d || code === 0x2e || code === 0x3a,
		) &&
		/^[1-9][0-9]{0,4}$/.test(port) &&
		portNumber <= UINT16_MAX
	);
}

function hostValid(host: string): boolean {
	const bare = host.startsWith('[') && host.endsWith(']') ? host.slice(1, -1) : host;
	return asciiWithin(
		bare,
		VOICE_MIGRATE_ENDPOINT_BYTES_MAX,
		(code) => isAlphanumeric(code) || code === 0x2d || code === 0x2e || code === 0x3a,
	);
}

function gatewayEndpointValid(value: unknown): value is string {
	if (typeof value !== 'string' || value.length > VOICE_MIGRATE_GATEWAY_ENDPOINT_BYTES_MAX) {
		return false;
	}
	const scheme = /^wss?:\/\//.exec(value);
	if (scheme === null) {
		return endpointValid(value);
	}
	const rest = value.slice(scheme[0].length);
	const slash = rest.indexOf('/');
	const authority = slash === -1 ? rest : rest.slice(0, slash);
	const path = slash === -1 ? '' : rest.slice(slash);
	const authorityValid =
		authority.endsWith(']') || !authority.includes(':') ? hostValid(authority) : endpointValid(authority);
	return authorityValid && /^[A-Za-z0-9\-._~/]*$/.test(path);
}

function certificateHashesValid(value: unknown): value is ReadonlyArray<string> {
	return (
		Array.isArray(value) &&
		value.length <= VOICE_CERTIFICATE_SHA256S_MAX &&
		new Set(value).size === value.length &&
		value.every((hash) => typeof hash === 'string' && /^[0-9a-f]{64}$/.test(hash))
	);
}

function requireEnum<T extends string>(value: unknown, allowed: ReadonlySet<string>, context: string): T {
	invariant(typeof value === 'string' && allowed.has(value), `${context} is not a known value`);
	return value as T;
}

function requireUint(value: unknown, max: number, context: string): number {
	invariant(
		typeof value === 'number' && Number.isSafeInteger(value) && value >= 0 && value <= max,
		`${context} is out of range`,
	);
	return value;
}

function decodeTarget(value: unknown): VoiceMoveTarget {
	invariant(isRecord(value), 'voice move target must be an object');
	exactKeys(value, ['endpoint', 'token', 'certificate_hashes', 'region_id', 'server_id', 'native_desktop'], []);
	invariant(gatewayEndpointValid(value.endpoint), 'voice move target endpoint is invalid');
	invariant(
		typeof value.token === 'string' && value.token.length > 0 && value.token.length <= VOICE_MIGRATE_TOKEN_BYTES_MAX,
		'voice move target token is invalid',
	);
	invariant(certificateHashesValid(value.certificate_hashes), 'voice move target certificate hashes are invalid');
	invariant(regionIdValid(value.region_id), 'voice move target region is invalid');
	invariant(voiceMigrateServerIdValid(value.server_id), 'voice move target server is invalid');
	invariant(typeof value.native_desktop === 'boolean', 'voice move target native_desktop must be a boolean');
	return {
		endpoint: value.endpoint,
		token: value.token,
		certificateHashes: [...value.certificate_hashes],
		regionId: value.region_id,
		serverId: value.server_id,
		nativeDesktop: value.native_desktop,
	};
}

export function decodeVoiceMove(data: unknown): VoiceMove {
	invariant(isRecord(data), 'voice move payload must be an object');
	exactKeys(data, ['move_id', 'phase', 'reason'], ['target', 'deadline_ms']);
	invariant(voiceMigrateIdValid(data.move_id), 'voice move id is invalid');
	const phase = requireEnum<VoiceMovePhase>(data.phase, MOVE_PHASES, 'voice move phase');
	const reason = requireEnum<VoiceMoveReason>(data.reason, MOVE_REASONS, 'voice move reason');
	if (phase === VoiceMovePhase.CANCEL) {
		invariant(!Object.hasOwn(data, 'target'), 'voice move cancel must not have a target');
		invariant(!Object.hasOwn(data, 'deadline_ms'), 'voice move cancel must not have a deadline');
		return {moveId: data.move_id, phase, reason};
	}
	const deadlineMs = requireUint(data.deadline_ms, VOICE_MOVE_DEADLINE_MS_MAX, 'voice move deadline_ms');
	invariant(deadlineMs >= 1, 'voice move deadline_ms must be positive');
	return {moveId: data.move_id, phase, target: decodeTarget(data.target), deadlineMs, reason};
}

function decodeSwitchTrack(value: unknown, context: string): VoiceMoveSwitchTrack {
	invariant(isRecord(value), `${context} must be an object`);
	exactKeys(value, ['ssrc', 'first_seq', 'mode'], []);
	const ssrc = requireUint(value.ssrc, UINT32_MAX, `${context}.ssrc`);
	invariant(ssrc > 0, `${context}.ssrc must be positive`);
	return {
		ssrc,
		firstSeq: requireUint(value.first_seq, UINT16_MAX, `${context}.first_seq`),
		mode: requireEnum<VoiceMoveSwitchMode>(value.mode, MOVE_SWITCH_MODES, `${context}.mode`),
	};
}

export function decodeVoiceMoveSwitch(data: unknown): VoiceMoveSwitch {
	invariant(isRecord(data), 'voice move switch payload must be an object');
	invariant(voiceMigrateIdValid(data.move_id), 'voice move switch id is invalid');
	if (data.kind === 'signalling') {
		exactKeys(data, ['kind', 'move_id', 'last_seq'], []);
		return {
			kind: 'signalling',
			moveId: data.move_id,
			lastSeq: requireUint(data.last_seq, UINT16_MAX, 'voice move switch last_seq'),
		};
	}
	invariant(data.kind === 'tracks', 'voice move switch kind must be signalling or tracks');
	exactKeys(data, ['kind', 'move_id', 'tracks'], []);
	invariant(
		Array.isArray(data.tracks) && data.tracks.length <= VOICE_MOVE_TRACKS_MAX,
		'voice move switch tracks must be a bounded array',
	);
	const tracks = data.tracks.map((track, index) => decodeSwitchTrack(track, `voice move switch tracks[${index}]`));
	invariant(
		new Set(tracks.map((track) => track.ssrc)).size === tracks.length,
		'voice move switch tracks must name each SSRC once',
	);
	return {kind: 'tracks', moveId: data.move_id, tracks};
}

export function decodeVoiceReadyMigrate(data: Record<string, unknown>, offered: boolean): boolean {
	if (!Object.hasOwn(data, VOICE_MIGRATE_IDENTIFY_FIELD)) {
		return false;
	}
	invariant(offered, 'voice ready echoed migrate without the opt-in');
	invariant(data[VOICE_MIGRATE_IDENTIFY_FIELD] === VOICE_MIGRATE_VERSION, 'voice ready migrate must echo the version');
	return true;
}

export function decodeVoiceReadyMove(data: Record<string, unknown>, offered: boolean): VoiceReadyMove | null {
	if (!Object.hasOwn(data, VOICE_MOVE_IDENTIFY_FIELD)) {
		invariant(!offered, 'voice ready must answer an Identify move');
		return null;
	}
	invariant(offered, 'voice ready sent a move without an Identify move');
	const move = data[VOICE_MOVE_IDENTIFY_FIELD];
	invariant(isRecord(move), 'voice ready move must be an object');
	exactKeys(move, ['bound', 'leaf_index', 'epoch', 'transition_id'], []);
	invariant(typeof move.bound === 'boolean', 'voice ready move bound must be a boolean');
	const epoch = requireUint(move.epoch, Number.MAX_SAFE_INTEGER, 'voice ready move epoch');
	const leafIndex = requireUint(move.leaf_index, UINT32_MAX, 'voice ready move leaf_index');
	const transitionId = requireUint(move.transition_id, UINT16_MAX, 'voice ready move transition_id');
	invariant(
		epoch >= 1 || (leafIndex === 0 && transitionId === 0),
		'voice ready move epoch must be at least 1 unless the room has no group',
	);
	return {
		bound: move.bound,
		leafIndex,
		epoch: BigInt(epoch),
		transitionId,
	};
}

export function voiceMoveStatusPayload(status: VoiceMoveStatus): Record<string, unknown> {
	invariant(voiceMigrateIdValid(status.moveId), 'voice move status id is invalid');
	invariant(
		(status.state === VoiceMoveStatusState.FAILED) === (status.reason != null),
		'voice move status has a reason exactly when it failed',
	);
	return {
		move_id: status.moveId,
		state: status.state,
		...(status.reason == null ? {} : {reason: status.reason}),
		...(status.rttMs == null ? {} : {rtt_ms: status.rttMs}),
		...(status.gapAudioMs == null ? {} : {gap_audio_ms: status.gapAudioMs}),
		...(status.gapVideoMs == null ? {} : {gap_video_ms: status.gapVideoMs}),
		...(status.overlapMs == null ? {} : {overlap_ms: status.overlapMs}),
	};
}

export function voiceMoveTracksPayload(moveId: string, ssrcs: ReadonlyArray<SSRC>): Record<string, unknown> {
	invariant(voiceMigrateIdValid(moveId), 'voice move tracks id is invalid');
	invariant(ssrcs.length > 0 && ssrcs.length <= VOICE_MOVE_TRACKS_MAX, 'voice move tracks must name 1 to 64 SSRCs');
	invariant(new Set(ssrcs).size === ssrcs.length, 'voice move tracks must name each SSRC once');
	return {move_id: moveId, ssrcs: [...ssrcs]};
}

export function isVoiceMoveStatusState(value: unknown): value is VoiceMoveStatusState {
	return typeof value === 'string' && MOVE_STATUS_STATES.has(value);
}

export function isVoiceMoveFailure(value: unknown): value is VoiceMoveFailure {
	return typeof value === 'string' && MOVE_FAILURES.has(value);
}

export function jwtPayload(token: string): Record<string, unknown> | null {
	const segments = token.split('.');
	if (segments.length !== JWT_SEGMENTS || segments[1] == null || segments[1].length === 0) {
		return null;
	}
	try {
		const standard = segments[1].replaceAll('-', '+').replaceAll('_', '/');
		const binary = atob(standard.padEnd(Math.ceil(standard.length / 4) * 4, '='));
		const bytes = Uint8Array.from(binary, (character) => character.charCodeAt(0));
		const payload: unknown = JSON.parse(new TextDecoder('utf-8', {fatal: true}).decode(bytes));
		return isRecord(payload) ? payload : null;
	} catch {
		return null;
	}
}

export function decodeVoiceMigrateClaim(token: string): VoiceMigrateClaim | null {
	const claim = jwtPayload(token)?.mig;
	if (!isRecord(claim) || claim.v !== VOICE_MIGRATE_CLAIM_VERSION) {
		return null;
	}
	if (typeof claim.kind !== 'string' || !CLAIM_KINDS.has(claim.kind) || !connValid(claim.conn)) {
		return null;
	}
	const kind = claim.kind as VoiceMigrateClaimKind;
	const ownerEpoch =
		typeof claim.owner_epoch === 'number' && Number.isSafeInteger(claim.owner_epoch) && claim.owner_epoch >= 0
			? claim.owner_epoch
			: null;
	const moveId = voiceMigrateIdValid(claim.move_id) ? claim.move_id : null;
	if (
		kind === VoiceMigrateClaimKind.JOIN ? ownerEpoch != null || moveId != null : ownerEpoch == null || moveId == null
	) {
		return null;
	}
	return {kind, conn: claim.conn, ownerEpoch, moveId};
}

export function voiceTokenPlacement(token: string): VoiceTokenPlacement {
	const metadata = jwtPayload(token)?.metadata;
	let parsed: unknown = null;
	if (typeof metadata === 'string') {
		try {
			parsed = JSON.parse(metadata);
		} catch {
			parsed = null;
		}
	}
	const record = isRecord(parsed) ? parsed : {};
	return {
		serverId: voiceMigrateServerIdValid(record.server_id) ? record.server_id : null,
		regionId: regionIdValid(record.region_id) ? record.region_id : null,
	};
}

export function voiceTokenLifetimeMs(token: string): number | null {
	const payload = jwtPayload(token);
	const issuedAt = payload?.iat;
	const expiresAt = payload?.exp;
	if (
		typeof issuedAt !== 'number' ||
		typeof expiresAt !== 'number' ||
		!Number.isSafeInteger(issuedAt) ||
		!Number.isSafeInteger(expiresAt) ||
		expiresAt <= issuedAt
	) {
		return null;
	}
	return (expiresAt - issuedAt) * 1_000;
}

export function isVoiceRescueTicket(token: string): boolean {
	return decodeVoiceMigrateClaim(token)?.kind === VoiceMigrateClaimKind.RESCUE;
}

export function voiceMoveGatewayEndpoint(endpoint: string): string {
	return endpoint.includes('://') ? endpoint : `wss://${endpoint}`;
}

export function voiceEndpointAuthority(endpoint: string): string | null {
	let url: URL;
	try {
		url = new URL(endpoint.includes('://') ? endpoint : `wss://${endpoint}`);
	} catch {
		return null;
	}
	const host = url.hostname.toLowerCase().replace(/\.$/, '');
	if (host.length === 0) {
		return null;
	}
	const secure = url.protocol === 'wss:' || url.protocol === 'https:';
	const port = url.port.length > 0 ? url.port : secure ? DEFAULT_SECURE_PORT : '80';
	return `${host}:${port}${url.pathname.replace(/\/+$/, '')}`;
}

function base64Url(bytes: Uint8Array): string {
	let binary = '';
	for (const byte of bytes) {
		binary += String.fromCharCode(byte);
	}
	return btoa(binary).replaceAll('+', '-').replaceAll('/', '_').replace(/=+$/, '');
}

export async function voiceMoveProof(resumeCredential: string, moveId: string): Promise<string> {
	invariant(voiceMigrateIdValid(moveId), 'voice move proof needs a valid move id');
	const subtle = globalThis.crypto.subtle;
	const encoder = new TextEncoder();
	const ikm = await subtle.importKey('raw', encoder.encode(resumeCredential), 'HKDF', false, ['deriveBits']);
	const seed = new Uint8Array(
		await subtle.deriveBits(
			{name: 'HKDF', hash: 'SHA-256', salt: new Uint8Array(0), info: encoder.encode(VOICE_MOVE_PROOF_INFO)},
			ikm,
			VOICE_MOVE_PROOF_SEED_BYTES * 8,
		),
	);
	try {
		const key = await subtle.importKey('raw', seed, {name: 'HMAC', hash: 'SHA-256'}, false, ['sign']);
		return base64Url(new Uint8Array(await subtle.sign('HMAC', key, encoder.encode(moveId))));
	} finally {
		seed.fill(0);
	}
}
