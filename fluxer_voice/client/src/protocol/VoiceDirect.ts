// SPDX-License-Identifier: AGPL-3.0-or-later

import {UINT32_MAX} from '../internal/UnsignedIntegerBounds';
import {jwtPayload} from './VoiceMigrate';

export const VOICE_DIRECT_ID_HEX_LEN = 32;
export const VOICE_DIRECT_ICE_GENERATION_MAX = 0xffff;
export const VOICE_DIRECT_LINKS_MAX = 3;
export const VOICE_DIRECT_CONSENT_PER_SECOND_MAX = 2;
export const VOICE_DIRECT_LOCAL_CANDIDATES_MAX = 12;
export const VOICE_DIRECT_RETRY_AFTER_MS_MAX = 600_000;
export const VOICE_DIRECT_USER_ID_BYTES_MAX = 20;
export const VOICE_DIRECT_CONNECTION_ID_BYTES_MAX = 32;

const DIRECT_ID_PATTERN = /^[0-9a-f]{32}$/;

export const VoiceDirectMode = Object.freeze({
	PAIR: 'pair',
	MESH: 'mesh',
} as const);
export type VoiceDirectMode = (typeof VoiceDirectMode)[keyof typeof VoiceDirectMode];

export const VoiceDirectSwitchMode = Object.freeze({
	DIRECT: 'direct',
	HOSTED: 'hosted',
} as const);
export type VoiceDirectSwitchMode = (typeof VoiceDirectSwitchMode)[keyof typeof VoiceDirectSwitchMode];

export const VoiceDirectState = Object.freeze({
	CHECKING: 'checking',
	CONNECTED: 'connected',
	SWITCHED: 'switched',
	HOSTED: 'hosted',
	LOST: 'lost',
	FAILED: 'failed',
	WITHDRAWN: 'withdrawn',
	UP: 'up',
	PATH: 'path',
} as const);
export type VoiceDirectState = (typeof VoiceDirectState)[keyof typeof VoiceDirectState];

export const VoiceDirectPath = Object.freeze({
	HOST: 'host',
	SRFLX: 'srflx',
	PRFLX: 'prflx',
	RELAY: 'relay',
} as const);
export type VoiceDirectPath = (typeof VoiceDirectPath)[keyof typeof VoiceDirectPath];

export const VoiceDirectFamily = Object.freeze({
	V4: 'v4',
	V6: 'v6',
} as const);
export type VoiceDirectFamily = (typeof VoiceDirectFamily)[keyof typeof VoiceDirectFamily];

export const VoiceDirectStatusReason = Object.freeze({
	ICE: 'ice',
	QUIC: 'quic',
	HELLO: 'hello',
	SILENCE: 'silence',
	CONSENT_EXPIRED: 'consent_expired',
	CLOSED: 'closed',
	MOVING: 'moving',
	CONSENT: 'consent',
	NETWORK: 'network',
	INGRESS: 'ingress',
} as const);
export type VoiceDirectStatusReason = (typeof VoiceDirectStatusReason)[keyof typeof VoiceDirectStatusReason];

export const VoiceDirectEndReason = Object.freeze({
	THIRD_MEMBER: 'third_member',
	LEFT: 'left',
	REPLACED: 'replaced',
	TIMEOUT: 'timeout',
	FAILED: 'failed',
	LOST: 'lost',
	WITHDRAWN: 'withdrawn',
	MOVING: 'moving',
	DISABLED: 'disabled',
	ATTEMPTS: 'attempts',
	BUDGET: 'budget',
	UNREACHABLE: 'unreachable',
	GRANT: 'grant',
} as const);
export type VoiceDirectEndReason = (typeof VoiceDirectEndReason)[keyof typeof VoiceDirectEndReason];

export const VoiceDirectAvailabilityState = Object.freeze({
	AVAILABLE: 'available',
	UNAVAILABLE: 'unavailable',
} as const);
export type VoiceDirectAvailabilityState =
	(typeof VoiceDirectAvailabilityState)[keyof typeof VoiceDirectAvailabilityState];

export const VoiceDirectAvailabilityReason = Object.freeze({
	PEER_WEB: 'peer_web',
	PEER_UNSUPPORTED: 'peer_unsupported',
	DISABLED: 'disabled',
} as const);
export type VoiceDirectAvailabilityReason =
	(typeof VoiceDirectAvailabilityReason)[keyof typeof VoiceDirectAvailabilityReason];

export interface VoiceDirectAttemptKey {
	readonly directId: string;
	readonly generation: number;
}

export interface VoiceDirectPeer {
	readonly userId: string;
	readonly connectionId: string;
}

export interface VoiceDirectPrepare extends VoiceDirectAttemptKey {
	readonly mode: VoiceDirectMode;
	readonly peer: VoiceDirectPeer;
	readonly relayOnly: boolean;
	readonly serversRev: number;
	readonly grantRev: number;
	readonly raw: string;
}

export interface VoiceDirectIceMessage extends VoiceDirectAttemptKey {
	readonly iceGeneration: number;
	readonly raw: string;
}

export interface VoiceDirectSwitch extends VoiceDirectAttemptKey {
	readonly mode: VoiceDirectSwitchMode;
	readonly raw: string;
}

export interface VoiceDirectEnd extends VoiceDirectAttemptKey {
	readonly reason: VoiceDirectEndReason;
	readonly retryAfterMs: number | null;
	readonly raw: string;
}

export interface VoiceDirectIceServers extends VoiceDirectAttemptKey {
	readonly serversRev: number;
	readonly raw: string;
}

export interface VoiceDirectGrant extends VoiceDirectAttemptKey {
	readonly grantRev: number;
	readonly raw: string;
}

export interface VoiceDirectAvailability {
	readonly state: VoiceDirectAvailabilityState;
	readonly reason: VoiceDirectAvailabilityReason | null;
}

export interface VoiceDirectStatus extends VoiceDirectAttemptKey {
	readonly iceGeneration: number;
	readonly state: VoiceDirectState;
	readonly path: VoiceDirectPath | null;
	readonly family: VoiceDirectFamily | null;
	readonly reason: VoiceDirectStatusReason | null;
	readonly payload: Readonly<Record<string, unknown>>;
}

export interface VoiceDirectConsent {
	readonly consent: boolean;
	readonly relayOnly: boolean;
	readonly seq: number;
}

function record(value: unknown): Readonly<Record<string, unknown>> | null {
	return typeof value === 'object' && value !== null && !Array.isArray(value)
		? (value as Readonly<Record<string, unknown>>)
		: null;
}

function member<T extends string>(values: Readonly<Record<string, T>>, value: unknown): T | null {
	return typeof value === 'string' && (Object.values(values) as ReadonlyArray<string>).includes(value)
		? (value as T)
		: null;
}

function integerIn(value: unknown, min: number, max: number): number | null {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= min && value <= max ? value : null;
}

function boundedString(value: unknown, maxBytes: number): string | null {
	return typeof value === 'string' && value.length > 0 && value.length <= maxBytes ? value : null;
}

export function voiceDirectIdValid(value: unknown): value is string {
	return typeof value === 'string' && value.length === VOICE_DIRECT_ID_HEX_LEN && DIRECT_ID_PATTERN.test(value);
}

function attemptKey(data: Readonly<Record<string, unknown>>): VoiceDirectAttemptKey | null {
	const generation = integerIn(data.generation, 1, UINT32_MAX);
	if (!voiceDirectIdValid(data.direct_id) || generation === null) {
		return null;
	}
	return {directId: data.direct_id, generation};
}

function iceGeneration(value: unknown): number | null {
	return integerIn(value, 1, VOICE_DIRECT_ICE_GENERATION_MAX);
}

function raw(data: Readonly<Record<string, unknown>>): string {
	return JSON.stringify(data);
}

export function decodeVoiceDirectPrepare(value: unknown): VoiceDirectPrepare | null {
	const data = record(value);
	const key = data === null ? null : attemptKey(data);
	if (data === null || key === null) {
		return null;
	}
	const mode = member(VoiceDirectMode, data.mode);
	const peer = record(data.peer);
	const userId = boundedString(peer?.user_id, VOICE_DIRECT_USER_ID_BYTES_MAX);
	const connectionId = boundedString(peer?.connection_id, VOICE_DIRECT_CONNECTION_ID_BYTES_MAX);
	const serversRev = integerIn(data.servers_rev, 0, UINT32_MAX);
	const grantRev = integerIn(data.grant_rev, 0, UINT32_MAX);
	if (
		mode === null ||
		userId === null ||
		connectionId === null ||
		typeof data.relay_only !== 'boolean' ||
		serversRev === null ||
		grantRev === null
	) {
		return null;
	}
	return {
		...key,
		mode,
		peer: {userId, connectionId},
		relayOnly: data.relay_only,
		serversRev,
		grantRev,
		raw: raw(data),
	};
}

export function decodeVoiceDirectIceMessage(value: unknown): VoiceDirectIceMessage | null {
	const data = record(value);
	const key = data === null ? null : attemptKey(data);
	const generation = data === null ? null : iceGeneration(data.ice_generation);
	if (data === null || key === null || generation === null) {
		return null;
	}
	return {...key, iceGeneration: generation, raw: raw(data)};
}

export function decodeVoiceDirectSwitch(value: unknown): VoiceDirectSwitch | null {
	const data = record(value);
	const key = data === null ? null : attemptKey(data);
	const mode = member(VoiceDirectSwitchMode, data?.mode);
	if (data === null || key === null || mode === null) {
		return null;
	}
	return {...key, mode, raw: raw(data)};
}

export function decodeVoiceDirectEnd(value: unknown): VoiceDirectEnd | null {
	const data = record(value);
	const key = data === null ? null : attemptKey(data);
	const reason = member(VoiceDirectEndReason, data?.reason);
	if (data === null || key === null || reason === null) {
		return null;
	}
	let retryAfterMs: number | null = null;
	if (data.retry_after_ms !== undefined) {
		retryAfterMs = integerIn(data.retry_after_ms, 0, VOICE_DIRECT_RETRY_AFTER_MS_MAX);
		if (retryAfterMs === null) {
			return null;
		}
	}
	return {...key, reason, retryAfterMs, raw: raw(data)};
}

export function decodeVoiceDirectIceServers(value: unknown): VoiceDirectIceServers | null {
	const data = record(value);
	const key = data === null ? null : attemptKey(data);
	const serversRev = integerIn(data?.servers_rev, 1, UINT32_MAX);
	if (data === null || key === null || serversRev === null) {
		return null;
	}
	return {...key, serversRev, raw: raw(data)};
}

export function decodeVoiceDirectGrant(value: unknown): VoiceDirectGrant | null {
	const data = record(value);
	const key = data === null ? null : attemptKey(data);
	const grantRev = integerIn(data?.grant_rev, 1, UINT32_MAX);
	if (data === null || key === null || grantRev === null) {
		return null;
	}
	return {...key, grantRev, raw: raw(data)};
}

export function decodeVoiceDirectAvailability(value: unknown): VoiceDirectAvailability | null {
	const data = record(value);
	const state = member(VoiceDirectAvailabilityState, data?.state);
	if (data === null || state === null) {
		return null;
	}
	if (data.reason === undefined) {
		return {state, reason: null};
	}
	const reason = member(VoiceDirectAvailabilityReason, data.reason);
	return reason === null ? null : {state, reason};
}

export function decodeVoiceDirectStatus(value: unknown): VoiceDirectStatus | null {
	const data = record(value);
	const key = data === null ? null : attemptKey(data);
	const generation = data === null ? null : iceGeneration(data.ice_generation);
	const state = member(VoiceDirectState, data?.state);
	if (data === null || key === null || generation === null || state === null) {
		return null;
	}
	const path = data.path === undefined ? null : member(VoiceDirectPath, data.path);
	const family = data.family === undefined ? null : member(VoiceDirectFamily, data.family);
	const reason = data.reason === undefined ? null : member(VoiceDirectStatusReason, data.reason);
	if (
		(data.path !== undefined && path === null) ||
		(data.family !== undefined && family === null) ||
		(data.reason !== undefined && reason === null)
	) {
		return null;
	}
	return {...key, iceGeneration: generation, state, path, family, reason, payload: data};
}

export function voiceDirectPayloadRecord(payload: string): Readonly<Record<string, unknown>> | null {
	try {
		return record(JSON.parse(payload));
	} catch {
		return null;
	}
}

export function sameVoiceDirectAttempt(left: VoiceDirectAttemptKey, right: VoiceDirectAttemptKey): boolean {
	return left.directId === right.directId && left.generation === right.generation;
}

export interface VoiceDirectClaim {
	readonly consent: boolean;
	readonly eligible: boolean;
	readonly native: boolean;
	readonly relayOnly: boolean;
	readonly mesh: boolean;
}

export function decodeVoiceDirectClaim(token: string): VoiceDirectClaim | null {
	const direct = record(jwtPayload(token)?.direct);
	if (direct === null) {
		return null;
	}
	return {
		consent: direct.consent === true,
		eligible: direct.eligible === true,
		native: direct.native === true,
		relayOnly: direct.relay_only === true,
		mesh: direct.mesh === true,
	};
}
