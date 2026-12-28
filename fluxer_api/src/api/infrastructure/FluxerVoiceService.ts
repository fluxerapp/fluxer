// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import {
	bodySha256,
	FLUXER_VOICE_CLOCK_TOLERANCE_SECONDS,
	FLUXER_VOICE_CONNECT_AUDIENCE,
	FLUXER_VOICE_CONTROL_PATH_PREFIX,
	FLUXER_VOICE_EVENT_AUDIENCE,
	type FluxerVoiceJwtResult,
	fluxerVoiceJwtHeader,
	isNonNegativeInteger,
	signFluxerVoiceControlToken,
	signHs256,
	verifyHs256,
} from '@app/api/infrastructure/FluxerVoiceJwt';
import type {
	GetParticipantResult,
	ListParticipantsResult,
	ListRoomsParams,
	ListRoomsResult,
	LiveKitParticipantRef,
} from '@app/api/infrastructure/ILiveKitService';
import {
	voiceParticipantIdentity,
	voiceParticipantMetadata,
	voiceRoomName,
} from '@app/api/infrastructure/VoiceRoomContext';
import {parseUntrustedJson} from '@app/api/utils/LosslessJsonParser';
import type {FluxerVoiceNodeLoad} from '@app/api/voice/FluxerVoiceNodeLoad';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {
	type FluxerVoicePing,
	FluxerVoicePingBody,
	resolveRoomServiceEndpoint,
	toHttpUrl,
} from '@app/api/voice/VoiceServerEndpoints';
import type {VoiceTopology} from '@app/api/voice/VoiceTopology';
import type {StageParticipantRole} from '@fluxer/constants/src/StageConstants';
import {VOICE_MIGRATE_CAPABILITY} from '@fluxer/constants/src/VoiceOpsConstants';
import {VOICE_QOS_CAPABILITY} from '@fluxer/constants/src/VoiceQosConstants';
import type {VoiceMediaCaps} from '@fluxer/limits/src/VoiceMediaCaps';
import type {VoiceQosClaim} from '@fluxer/limits/src/VoiceQos';
import {type MigRefusal, MigRefusalSchema} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import {z} from 'zod';

const CONNECT_TOKEN_TTL_SECONDS = 60 * 10;
const EVENT_TOKEN_MAX_LIFETIME_SECONDS = 300;
const CONTROL_TIMEOUT_MS = 2000;
const CONNECTION_ID_PATTERN = /^[a-z0-9-]{1,32}$/;
const MEDIA_CAP_KEYS = [
	'camera_max_framerate',
	'camera_max_height',
	'screen_max_bitrate_bps',
	'screen_max_framerate',
	'screen_max_height',
] as const;

interface FluxerVoiceGrants {
	speak: boolean;
	video: boolean;
	stream: boolean;
	subscribe: boolean;
	prioritySpeaker: boolean;
}

export interface FluxerVoiceDirectClaim {
	consent: boolean;
	eligible: boolean;
	assigned: boolean;
	native: boolean;
	relay_only?: true;
	mesh?: true;
	mesh_max?: number;
	probe_ms?: number;
	attempts_max?: number;
}

const DIRECT_SET_NODE_TIMEOUT_MS = 2_000;

export interface FluxerVoiceCreateTokenParams {
	userId: UserID;
	guildId?: GuildID;
	channelId: ChannelID;
	connectionId: string;
	tokenNonce: string;
	regionId: string;
	serverId: string;
	mute: boolean;
	deaf: boolean;
	grants: FluxerVoiceGrants;
	mediaCaps: VoiceMediaCaps;
	qos?: VoiceQosClaim;
	mig?: FluxerVoiceMigrateClaim;
	stageRole?: StageParticipantRole;
	stream?: FluxerVoiceStreamClaim;
	authorizedUs?: number;
	rejoinSize?: number;
	direct?: FluxerVoiceDirectClaim;
}

interface FluxerVoiceStreamClaim {
	key: string;
	rtcServerId: string;
}

export type FluxerVoiceMigrateClaim = {kind: 'join'} | {kind: 'move' | 'rescue'; moveId: string; ownerEpoch: number};

type CapabilityReader = Pick<FluxerVoiceNodeLoad, 'capability'>;

export interface FluxerVoiceUpdateParticipantParams {
	regionId: string;
	serverId: string;
	roomName: string;
	userId: UserID;
	identity?: string;
	mute?: boolean;
	deaf?: boolean;
	canSpeak?: boolean;
	canStream?: boolean;
	canVideo?: boolean;
	subscribe?: boolean;
	prioritySpeaker?: boolean;
	version?: number;
	subscribeVersion?: number;
	stageRole?: StageParticipantRole;
}

export interface FluxerVoiceRemoveParticipantParams extends LiveKitParticipantRef {
	reason: string;
}

export interface FluxerVoiceListParticipantsParams {
	regionId: string;
	serverId: string;
	roomName: string;
}

interface FluxerVoiceControlFailure {
	status: 'error';
	errorCode: string;
	retryable: boolean;
	serverMissing?: boolean;
	refusal?: MigRefusal;
}

export interface FluxerVoiceControlOptions {
	timeoutMs?: number;
	retry?: boolean;
}

export interface FluxerVoiceServiceOptions {
	controlTimeoutMs?: number;
}

export type FluxerVoiceControlResult<T> = {status: 'ok'; value: T} | FluxerVoiceControlFailure;

type FluxerVoiceControlReply<T> = {status: 'ok'; value: T; headers: Headers} | FluxerVoiceControlFailure;

export interface FluxerVoiceEventClaims {
	aud: string;
	exp: number;
	iat: number;
	iss: string;
	jti: string;
	sha256: string;
}

const ParticipantSchema = z.object({
	identity: z.string(),
	joined_at_ms: z.number().int().nonnegative(),
	metadata: z.string(),
});
const RoomsSchema = z.array(z.object({name: z.string(), num_participants: z.number().int().nonnegative()}));
const ParticipantsSchema = z.array(ParticipantSchema);
const IgnoredSchema = z.unknown();
const ROOMS_UNLISTED_HEADER = 'fluxer-voice-rooms-unlisted';
const UNLISTED_PATTERN = /^[0-9]+$/;

const NodeErrorSchema = z.object({error: z.string()});
const ROUTING_REFUSALS: ReadonlySet<MigRefusal['error']> = new Set(['not_home', 'stale_epoch']);

const HOME_ROUTED_METHODS: ReadonlySet<string> = new Set([
	'update_participant',
	'remove_participant',
	'get_participant',
	'list_participants',
	'qos_apply',
	'qos_set_room',
	'qos_action',
]);

function notHomeOf(result: FluxerVoiceControlResult<unknown>): string | null {
	if (result.status !== 'error' || result.refusal?.error !== 'not_home') return null;
	return result.refusal.home;
}

function migRefusalOf(method: string, value: unknown): MigRefusal | null {
	const parsed = MigRefusalSchema.safeParse(value);
	if (!parsed.success) return null;
	if (method.startsWith('mig_') || ROUTING_REFUSALS.has(parsed.data.error)) return parsed.data;
	return null;
}

const SERVER_MISSING: FluxerVoiceControlFailure = {
	status: 'error',
	errorCode: 'server_missing',
	retryable: false,
	serverMissing: true,
};

function connectKind(
	stream: FluxerVoiceStreamClaim | undefined,
	guildId: GuildID | undefined,
): 'stream' | 'call' | 'guild' {
	if (stream !== undefined) return 'stream';
	return guildId === undefined ? 'call' : 'guild';
}

export function streamRoomName(rtcServerId: string): string {
	return `stream_${rtcServerId}`;
}

export function isStreamRoomName(room: string): boolean {
	return room.startsWith('stream_');
}

export function isFluxerVoiceConnectionId(connectionId: string): boolean {
	return CONNECTION_ID_PATTERN.test(connectionId);
}

function fluxerVoiceControlUrl(server: VoiceServerRecord, method: string): string {
	const base = new URL(toHttpUrl(resolveRoomServiceEndpoint(server)));
	return `${base.origin}${base.pathname.replace(/\/+$/, '')}${FLUXER_VOICE_CONTROL_PATH_PREFIX}${method}`;
}

export class FluxerVoiceService {
	private readonly controlTimeoutMs: number;

	constructor(
		private readonly topology: VoiceTopology,
		private readonly capabilities: CapabilityReader | null = null,
		options: FluxerVoiceServiceOptions = {},
	) {
		this.controlTimeoutMs = options.controlTimeoutMs ?? CONTROL_TIMEOUT_MS;
	}

	supportsQos(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean {
		return this.capabilities?.capability(server, VOICE_QOS_CAPABILITY) === 'supported';
	}

	supportsMigrate(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean {
		return this.capabilities?.capability(server, VOICE_MIGRATE_CAPABILITY) === 'supported';
	}

	createToken(params: FluxerVoiceCreateTokenParams): {token: string; endpoint: string} {
		const {userId, guildId, channelId, connectionId, tokenNonce, regionId, serverId, mute, deaf, grants} = params;
		if (!isFluxerVoiceConnectionId(connectionId)) {
			throw new Error(`Invalid fluxer_voice connection id: ${connectionId}`);
		}
		const mediaCaps = requireMediaCaps(params.mediaCaps);
		const server = this.topology.getFluxerVoiceServer(regionId, serverId);
		if (server === null) {
			throw new Error(`Unknown fluxer_voice server: ${regionId}/${serverId}`);
		}
		const nowMs = Date.now();
		const iat = Math.floor(nowMs / 1000);
		const claims = {
			aud: FLUXER_VOICE_CONNECT_AUDIENCE,
			authorized_us: params.authorizedUs ?? nowMs * 1000,
			cid: channelId.toString(),
			conn: connectionId,
			deaf,
			...(params.direct !== undefined && {direct: params.direct}),
			entity_key: params.stream?.key ?? (guildId ?? channelId).toString(),
			exp: iat + CONNECT_TOKEN_TTL_SECONDS,
			grants: {
				priority_speaker: grants.prioritySpeaker,
				speak: grants.speak,
				stream: grants.stream,
				subscribe: grants.subscribe,
				video: grants.video,
			},
			iat,
			iss: server.apiKey,
			jti: tokenNonce,
			kind: connectKind(params.stream, guildId),
			media_caps: mediaCaps,
			metadata: voiceParticipantMetadata({
				userId,
				guildId,
				channelId,
				connectionId,
				regionId,
				serverId,
				tokenNonce,
				issuedAtSeconds: iat,
				...(params.stageRole !== undefined && {stageRole: params.stageRole}),
			}),
			...(params.mig !== undefined && this.supportsMigrate(server) && {mig: migrateClaim(params.mig, connectionId)}),
			mute,
			nbf: iat,
			...(params.qos !== undefined && this.supportsQos(server) && {qos: params.qos}),
			...(params.rejoinSize !== undefined && {rejoin_size: params.rejoinSize}),
			room: params.stream !== undefined ? streamRoomName(params.stream.rtcServerId) : voiceRoomName(guildId, channelId),
			sub: voiceParticipantIdentity(userId, connectionId),
			uid: userId.toString(),
		};
		return {token: signHs256(fluxerVoiceJwtHeader(server.apiKey), claims, server.apiSecret), endpoint: server.endpoint};
	}

	verifyEventToken(
		token: string,
		body: string,
		server: VoiceServerRecord,
	): FluxerVoiceJwtResult<FluxerVoiceEventClaims> {
		const nowMs = Date.now();
		const verified = verifyHs256(token, {
			aud: FLUXER_VOICE_EVENT_AUDIENCE,
			issuer: server.apiKey,
			secrets: [server.apiSecret],
			nowMs,
			toleranceSec: FLUXER_VOICE_CLOCK_TOLERANCE_SECONDS,
		});
		if (!verified.ok) return verified;
		const {claims} = verified;
		const {exp, iat, jti, sha256} = claims;
		if (
			!isNonNegativeInteger(exp) ||
			!isNonNegativeInteger(iat) ||
			typeof jti !== 'string' ||
			jti === '' ||
			typeof sha256 !== 'string'
		) {
			return {ok: false, error: 'malformed'};
		}
		const nowSeconds = Math.floor(nowMs / 1000);
		if (exp > nowSeconds + EVENT_TOKEN_MAX_LIFETIME_SECONDS + FLUXER_VOICE_CLOCK_TOLERANCE_SECONDS) {
			return {ok: false, error: 'lifetime_too_long'};
		}
		if (sha256 !== bodySha256(body)) {
			return {ok: false, error: 'bad_body_hash'};
		}
		return {ok: true, claims: {aud: FLUXER_VOICE_EVENT_AUDIENCE, exp, iat, iss: server.apiKey, jti, sha256}};
	}

	async ping(params: ListRoomsParams): Promise<FluxerVoiceControlResult<FluxerVoicePing>> {
		return this.call(params, 'ping', {}, FluxerVoicePingBody);
	}

	async updateParticipant(params: FluxerVoiceUpdateParticipantParams): Promise<FluxerVoiceControlResult<null>> {
		const result = await this.call(
			params,
			'update_participant',
			{
				room: params.roomName,
				user_id: params.userId.toString(),
				identity: params.identity,
				mute: params.mute,
				deaf: params.deaf,
				can_speak: params.canSpeak,
				can_stream: params.canStream,
				can_video: params.canVideo,
				subscribe: params.subscribe,
				priority_speaker: params.prioritySpeaker,
				version: params.version,
				subscribe_version: params.subscribeVersion,
				stage_role: params.stageRole,
			},
			IgnoredSchema,
		);
		return result.status === 'error' ? result : {status: 'ok', value: null};
	}

	async removeParticipant(params: FluxerVoiceRemoveParticipantParams): Promise<FluxerVoiceControlResult<null>> {
		const result = await this.call(
			params,
			'remove_participant',
			{
				room: params.roomName,
				identity: params.identity,
				reason: params.reason,
				jti: params.tokenNonce,
				decided_us: params.tokenNonce === undefined ? params.decidedUs : undefined,
			},
			IgnoredSchema,
		);
		return result.status === 'error' ? result : {status: 'ok', value: null};
	}

	async getParticipant(params: LiveKitParticipantRef): Promise<GetParticipantResult> {
		const result = await this.call(
			params,
			'get_participant',
			{room: params.roomName, identity: params.identity},
			ParticipantSchema,
		);
		if (result.status === 'error') {
			return result.errorCode === 'not_found' ? {status: 'ok', participant: null} : result;
		}
		return {status: 'ok', participant: {joinedAt: result.value.joined_at_ms, metadata: result.value.metadata}};
	}

	async listRooms(params: ListRoomsParams): Promise<ListRoomsResult> {
		const result = await this.reply(params, 'list_rooms', {}, RoomsSchema, {});
		if (result.status === 'error') return result;
		const unlisted = unlistedRooms(result.headers);
		if (unlisted === null) return {status: 'error', errorCode: 'invalid_response', retryable: false};
		return {
			status: 'ok',
			rooms: result.value.map((room) => ({name: room.name, numParticipants: room.num_participants})),
			unlisted,
		};
	}

	async listParticipants(
		params: FluxerVoiceListParticipantsParams,
		options: FluxerVoiceControlOptions = {},
	): Promise<ListParticipantsResult> {
		const result = await this.call(params, 'list_participants', {room: params.roomName}, ParticipantsSchema, options);
		if (result.status === 'error') return result;
		return {
			status: 'ok',
			participants: result.value.map((participant) => ({
				identity: participant.identity,
				joinedAt: participant.joined_at_ms,
				metadata: participant.metadata,
			})),
		};
	}

	async setDirectOnNodes(nodes: ReadonlyArray<ListRoomsParams>, enabled: boolean): Promise<number> {
		const results = await Promise.all(
			nodes.map((node) =>
				this.control(node, 'direct_set_node', {enabled}, z.unknown(), {timeoutMs: DIRECT_SET_NODE_TIMEOUT_MS}),
			),
		);
		return results.filter((result) => result.status === 'ok').length;
	}

	async setDirectConsent(
		node: ListRoomsParams,
		connectionId: string,
		consent: boolean,
		seq: number | undefined,
	): Promise<boolean> {
		const result = await this.control(
			node,
			'direct_consent_set',
			{connection_id: connectionId, consent, ...(seq !== undefined && {seq})},
			z.unknown(),
			{timeoutMs: DIRECT_SET_NODE_TIMEOUT_MS},
		);
		return result.status === 'ok';
	}

	async setDirectRing(node: ListRoomsParams, room: string, holdMs: number): Promise<boolean> {
		const result = await this.control(node, 'direct_ring_set', {room, hold_ms: holdMs}, z.unknown(), {
			timeoutMs: DIRECT_SET_NODE_TIMEOUT_MS,
		});
		return result.status === 'ok';
	}

	control<T>(
		ref: ListRoomsParams,
		method: string,
		payload: Record<string, unknown>,
		schema: z.ZodType<T>,
		options: FluxerVoiceControlOptions = {},
	): Promise<FluxerVoiceControlResult<T>> {
		return this.call(ref, method, payload, schema, options);
	}

	private async call<T>(
		ref: ListRoomsParams,
		method: string,
		payload: Record<string, unknown>,
		schema: z.ZodType<T>,
		options: FluxerVoiceControlOptions = {},
	): Promise<FluxerVoiceControlResult<T>> {
		const result = await this.reply(ref, method, payload, schema, options);
		return result.status === 'ok' ? {status: 'ok', value: result.value} : result;
	}

	private async reply<T>(
		ref: ListRoomsParams,
		method: string,
		payload: Record<string, unknown>,
		schema: z.ZodType<T>,
		options: FluxerVoiceControlOptions,
	): Promise<FluxerVoiceControlReply<T>> {
		const first = await this.callOnce(ref, method, payload, schema, options);
		const home = HOME_ROUTED_METHODS.has(method) ? notHomeOf(first) : null;
		if (home === null) return first;
		const region = this.topology.getServerIdRegion(home);
		if (typeof region !== 'string' || home === ref.serverId) return first;
		return this.callOnce({regionId: region, serverId: home}, method, payload, schema, options);
	}

	private async callOnce<T>(
		ref: ListRoomsParams,
		method: string,
		payload: Record<string, unknown>,
		schema: z.ZodType<T>,
		options: FluxerVoiceControlOptions,
	): Promise<FluxerVoiceControlReply<T>> {
		const server = this.topology.getFluxerVoiceServer(ref.regionId, ref.serverId);
		if (server === null) return SERVER_MISSING;
		const url = fluxerVoiceControlUrl(server, method);
		const body = JSON.stringify(payload);
		const path = `${FLUXER_VOICE_CONTROL_PATH_PREFIX}${method}`;
		const timeoutMs = options.timeoutMs ?? this.controlTimeoutMs;
		const first = await sendControl(server, method, url, path, body, schema, timeoutMs);
		if (first.status === 'ok' || !first.retryable || options.retry === false) return first;
		return sendControl(server, method, url, path, body, schema, timeoutMs);
	}
}

function migrateClaim(claim: FluxerVoiceMigrateClaim, connectionId: string): Record<string, unknown> {
	if (claim.kind === 'join') return {v: 1, kind: 'join', conn: connectionId};
	return {v: 1, kind: claim.kind, conn: connectionId, owner_epoch: claim.ownerEpoch, move_id: claim.moveId};
}

function requireMediaCaps(mediaCaps: VoiceMediaCaps | undefined): VoiceMediaCaps {
	if (mediaCaps === undefined || mediaCaps === null) {
		throw new Error('fluxer_voice tokens need media_caps');
	}
	for (const key of MEDIA_CAP_KEYS) {
		if (!isNonNegativeInteger(mediaCaps[key])) {
			throw new Error(`fluxer_voice media_caps.${key} must be a non-negative integer`);
		}
	}
	return {
		camera_max_framerate: mediaCaps.camera_max_framerate,
		camera_max_height: mediaCaps.camera_max_height,
		screen_max_bitrate_bps: mediaCaps.screen_max_bitrate_bps,
		screen_max_framerate: mediaCaps.screen_max_framerate,
		screen_max_height: mediaCaps.screen_max_height,
	};
}

async function sendControl<T>(
	server: VoiceServerRecord,
	method: string,
	url: string,
	path: string,
	body: string,
	schema: z.ZodType<T>,
	timeoutMs: number,
): Promise<FluxerVoiceControlReply<T>> {
	let response: Response;
	try {
		response = await fetch(url, {
			method: 'POST',
			headers: {
				authorization: `Bearer ${signFluxerVoiceControlToken(server, path, body)}`,
				'content-type': 'application/json',
			},
			body,
			signal: AbortSignal.timeout(timeoutMs),
		});
	} catch (error) {
		const timedOut = error instanceof Error && error.name === 'TimeoutError';
		return {status: 'error', errorCode: timedOut ? 'timeout' : 'unreachable', retryable: true};
	}
	const answer = await readJson(response);
	if (answer.status === 'error') return answer;
	if (!response.ok) {
		const nodeError = NodeErrorSchema.safeParse(answer.value);
		if (response.status === 404 && nodeError.success && nodeError.data.error === 'not_found') {
			return {status: 'error', errorCode: 'not_found', retryable: false};
		}
		const refusal = migRefusalOf(method, answer.value);
		return {
			status: 'error',
			errorCode: `http_${response.status}`,
			retryable: response.status >= 500,
			...(refusal !== null && {refusal}),
		};
	}
	const parsed = schema.safeParse(answer.value);
	if (!parsed.success) {
		return {status: 'error', errorCode: 'invalid_response', retryable: false};
	}
	return {status: 'ok', value: parsed.data, headers: response.headers};
}

function unlistedRooms(headers: Headers): number | null {
	const raw = headers.get(ROOMS_UNLISTED_HEADER)?.trim();
	if (raw === undefined || !UNLISTED_PATTERN.test(raw)) return null;
	const unlisted = Number(raw);
	return Number.isSafeInteger(unlisted) ? unlisted : null;
}

async function readJson(response: Response): Promise<FluxerVoiceControlResult<unknown>> {
	try {
		const text = await response.text();
		if (text === '') return {status: 'ok', value: null};
		return {status: 'ok', value: parseUntrustedJson(text)};
	} catch (error) {
		if (error instanceof Error && error.name === 'TimeoutError') {
			return {status: 'error', errorCode: 'timeout', retryable: true};
		}
		if (!response.ok) return {status: 'ok', value: null};
		return {status: 'error', errorCode: 'invalid_response', retryable: false};
	}
}
