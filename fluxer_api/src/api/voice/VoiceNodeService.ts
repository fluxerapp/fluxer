// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, createHmac, randomUUID, timingSafeEqual} from 'node:crypto';
import {isIP} from 'node:net';
import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {createGuildIDSet, createUserIDSet, type UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {VoiceJoinTokenRow} from '@app/api/database/types/VoiceTypes';
import {Logger} from '@app/api/Logger';
import {calculateDistance} from '@app/api/utils/GeoUtils';
import {parseUntrustedJson} from '@app/api/utils/LosslessJsonParser';
import type {FluxerVoiceRevocationReplay} from '@app/api/voice/FluxerVoiceRemovalOutbox';
import type {VoiceOpsStoppingOutcome} from '@app/api/voice/ops/VoiceOpsHooks';
import type {VoiceJoinTokenRepository} from '@app/api/voice/VoiceJoinTokenRepository';
import type {VoiceRegionRecord, VoiceServerBackend, VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {VoiceRepository, VoiceServerNodeFields} from '@app/api/voice/VoiceRepository';
import {
	bundledVoiceServerId,
	checkFluxerVoicePing,
	checkLiveKitKeys,
	type FluxerVoicePing,
	mediaOriginOf,
	mediaOriginOnEndpointHost,
	parseNodeEndpoint,
	probeLiveKit,
	VoiceEndpointError,
} from '@app/api/voice/VoiceServerEndpoints';
import {healthOf, toHealthResponse, type VoiceServerHealthSource} from '@app/api/voice/VoiceServerHealth';
import type {VoiceServerNodeState} from '@app/api/voice/VoiceTopology';
import {API_CODE_VERSION} from '@fluxer/constants/src/AppConstants';
import {
	VOICE_NODE_FEATURE_EVACUATE,
	VOICE_NODE_FEATURE_MIGRATE,
	VOICE_NODE_FEATURE_OPERATOR_STATE,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {FeatureTemporarilyDisabledError} from '@fluxer/errors/src/domains/core/FeatureTemporarilyDisabledError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {UnknownVoiceRegionError} from '@fluxer/errors/src/domains/voice/UnknownVoiceRegionError';
import {VoiceJoinEndpointInvalidError} from '@fluxer/errors/src/domains/voice/VoiceJoinEndpointInvalidError';
import {VoiceJoinEndpointUnreachableError} from '@fluxer/errors/src/domains/voice/VoiceJoinEndpointUnreachableError';
import {VoiceJoinKeyMismatchError} from '@fluxer/errors/src/domains/voice/VoiceJoinKeyMismatchError';
import {VoiceJoinTokenBusyError} from '@fluxer/errors/src/domains/voice/VoiceJoinTokenBusyError';
import {VoiceJoinTokenInvalidError} from '@fluxer/errors/src/domains/voice/VoiceJoinTokenInvalidError';
import {VoiceNodeSignatureInvalidError} from '@fluxer/errors/src/domains/voice/VoiceNodeSignatureInvalidError';
import {VoiceNodeTokenExpiredError} from '@fluxer/errors/src/domains/voice/VoiceNodeTokenExpiredError';
import {VoiceNodeUnknownError} from '@fluxer/errors/src/domains/voice/VoiceNodeUnknownError';
import {VoiceServerApiKeyInUseError} from '@fluxer/errors/src/domains/voice/VoiceServerApiKeyInUseError';
import {VoiceServerIdInUseError} from '@fluxer/errors/src/domains/voice/VoiceServerIdInUseError';
import {
	type UpdateVoiceNodeRequest,
	VoiceDirectTurn,
	type VoiceJoinPreviewRequest,
	type VoiceJoinPreviewResponse,
	type VoiceJoinRequest,
	type VoiceJoinResponse,
	type VoiceNodeResponse,
	type VoiceTurnServer,
} from '@fluxer/schema/src/domains/voice/VoiceNodeSchemas';
import {lookupGeoipByIp} from '@pkgs/geoip/src/GeoipLookup';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export const VOICE_JOIN_TOKEN_PREFIX = 'fvj_';

export function voiceJoinCommand(webApp: string, baseDomain: string, token: string): string {
	const instance = URL.parse(webApp)?.host || baseDomain;
	return `curl -fsSL https://fluxer.dev/install.sh | sh -s -- voice ${instance} ${token}`;
}

function operatorManaged(backend: string | null): boolean {
	return backend === 'fluxer_voice' && !Config.instance.selfHosted;
}

function suggestedVoiceHostname(regionId: string, baseDomain: string): string {
	return isIP(baseDomain.replace(/^\[(.*)\]$/u, '$1')) ? '' : `voice-${regionId}.${baseDomain}`;
}

const VOICE_NODE_AUDIENCE = 'fluxer-voice-node';
export const VOICE_NODE_PATH = '/voice/node';

const CLAIM_STALE_MS = 2 * 60 * 1000;
const NODE_TOKEN_LIFETIME_SECONDS = 120;
const NODE_TOKEN_LEEWAY_SECONDS = 60;
const LEGACY_NODE_TOKEN_MAX_AHEAD_SECONDS = 5 * 60;
const NODE_TOKEN_JTI = /^[A-Za-z0-9_-]{16,128}$/;
const NODE_TOKEN_JTI_KEY_PREFIX = 'voice:node:jti';
const PROBE_TIMEOUT_MS = 10_000;

export function hashJoinSecret(secret: string): string {
	return createHash('sha256').update(secret).digest('hex');
}

function parseJoinToken(header: string | undefined): {tokenId: bigint; secret: string} | null {
	const value = header?.startsWith('VoiceJoin ') ? header.slice('VoiceJoin '.length) : null;
	const match = value ? /^fvj_(\d{1,20})_([A-Za-z0-9_-]{43})$/.exec(value) : null;
	if (!match) return null;
	return {tokenId: BigInt(match[1]!), secret: match[2]!};
}

function sameHash(a: string, b: string): boolean {
	const left = Buffer.from(a, 'hex');
	const right = Buffer.from(b, 'hex');
	return left.length === right.length && timingSafeEqual(left, right);
}

export type JoinTokenStatus = 'pending' | 'used' | 'expired' | 'revoked';

export function joinTokenStatus(row: VoiceJoinTokenRow, now = new Date()): JoinTokenStatus {
	if (row.used_at) return 'used';
	if (row.revoked_at) return 'revoked';
	if (row.expires_at.getTime() <= now.getTime()) return 'expired';
	return 'pending';
}

function round(value: number): number {
	return Math.round(value * 10) / 10;
}

function bodyHash(body: string): string {
	return body === '' ? '' : createHash('sha256').update(body).digest('base64');
}

function decodeSegment(segment: string): Record<string, unknown> | null {
	try {
		const value: unknown = parseUntrustedJson(Buffer.from(segment, 'base64url').toString('utf8'));
		return value && typeof value === 'object' && !Array.isArray(value) ? (value as Record<string, unknown>) : null;
	} catch {
		return null;
	}
}

interface NodeTokenParts {
	issuer: string;
	signingInput: string;
	signature: Buffer;
	claims: Record<string, unknown>;
}

function splitNodeToken(header: string | undefined): NodeTokenParts | null {
	const token = header?.startsWith('Bearer ') ? header.slice('Bearer '.length) : null;
	const parts = token?.split('.');
	if (parts?.length !== 3) return null;
	const [head, payload, signature] = parts as [string, string, string];
	const headerJson = decodeSegment(head);
	const claims = decodeSegment(payload);
	if (headerJson?.['alg'] !== 'HS256' || !claims || typeof claims['iss'] !== 'string') return null;
	return {
		issuer: claims['iss'],
		signingInput: `${head}.${payload}`,
		signature: Buffer.from(signature, 'base64url'),
		claims,
	};
}

function signatureMatches(parts: NodeTokenParts, secret: string): boolean {
	const expected = createHmac('sha256', secret).update(parts.signingInput).digest();
	return expected.length === parts.signature.length && timingSafeEqual(expected, parts.signature);
}

type EndpointVerifier = (
	endpoint: string,
	keys: {apiKey: string; apiSecret: string},
	internalEndpoint: string | null,
	probePublic: boolean,
	backend: VoiceServerBackend,
) => Promise<FluxerVoicePing | null>;

const verifyNodeEndpoint: EndpointVerifier = async (endpoint, keys, internalEndpoint, probePublic, backend) => {
	const base = internalEndpoint ?? endpoint;
	const options = {
		checkAddress: internalEndpoint === null,
		allowPrivate: Config.voice.joinAllowPrivateEndpoints,
		timeoutMs: PROBE_TIMEOUT_MS,
	};
	if (probePublic && internalEndpoint !== null) {
		await probeLiveKit(endpoint, {...options, checkAddress: true}).catch((error: unknown) => {
			Logger.warn(
				{endpoint, error: error instanceof Error ? error.message : String(error)},
				"The API can't connect to the new public endpoint of a voice server with an internal endpoint",
			);
		});
	}
	await probeLiveKit(base, options);
	if (backend === 'fluxer_voice') return checkFluxerVoicePing(base, keys, options);
	await checkLiveKitKeys(base, keys, options);
	return null;
};

function checkedMediaOrigin(ping: FluxerVoicePing | null, endpoint: string): string | null {
	if (ping === null) return null;
	const origin = mediaOriginOf(ping.mediaOrigin);
	if (origin === null || !mediaOriginOnEndpointHost(endpoint, origin)) {
		throw new VoiceJoinEndpointInvalidError(
			`The voice server reported the media origin ${ping.mediaOrigin}, which must be an https URL on the host of the endpoint ${endpoint}`,
		);
	}
	return origin;
}

function webhookUrl(): string {
	return `${Config.endpoints.apiPublic}/webhooks/livekit`;
}

function eventsUrl(backend: string | null): {events_url?: string} {
	return backend === 'fluxer_voice' ? {events_url: `${Config.endpoints.apiPublic}/webhooks/fluxer-voice`} : {};
}

function asApiError(error: unknown): Error {
	if (!(error instanceof VoiceEndpointError)) return error as Error;
	switch (error.reason) {
		case 'invalid':
		case 'private':
			return new VoiceJoinEndpointInvalidError(error.message);
		case 'key_mismatch':
			return new VoiceJoinKeyMismatchError();
		default:
			return new VoiceJoinEndpointUnreachableError(error.message);
	}
}

interface VoiceNodeServiceDeps {
	voiceRepository: VoiceRepository;
	joinTokenRepository: VoiceJoinTokenRepository;
	auditService: AdminAuditService;
	health: VoiceServerHealthSource | null;
	publish: (message: string) => Promise<void>;
	kv: Pick<IKVProvider, 'setnx'>;
	markStopping?: (server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>) => void;
	evacuate?: (server: VoiceServerRecord, stopGraceMs: number) => Promise<VoiceOpsStoppingOutcome>;
	replayRevocations?: (server: VoiceServerRecord) => Promise<FluxerVoiceRevocationReplay | null>;
	cordon: (server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>, actor: string) => Promise<boolean>;
	fluxerVoiceEnabled: () => Promise<boolean>;
}

const VOICE_NODE_FEATURES = [
	'server_addresses',
	'stopping',
	VOICE_NODE_FEATURE_EVACUATE,
	VOICE_NODE_FEATURE_MIGRATE,
	VOICE_NODE_FEATURE_OPERATOR_STATE,
] as const;

export interface VoiceNodeUpdateResult {
	node: VoiceNodeResponse;
	evacuating: boolean;
}

type RegionSource = 'token' | 'requested' | 'nearest' | 'default';

interface ChosenRegion {
	id: string;
	name: string;
	isNew: boolean;
	distanceKm: number | null;
	emoji: string;
	source: RegionSource;
}

export class VoiceNodeService {
	constructor(private readonly deps: VoiceNodeServiceDeps) {}

	async authenticateJoin(header: string | undefined): Promise<VoiceJoinTokenRow> {
		const parsed = parseJoinToken(header);
		if (!parsed) throw new VoiceJoinTokenInvalidError();
		const row = await this.deps.joinTokenRepository.get(parsed.tokenId);
		if (!row || !sameHash(row.secret_hash, hashJoinSecret(parsed.secret)) || joinTokenStatus(row) !== 'pending') {
			throw new VoiceJoinTokenInvalidError();
		}
		return row;
	}

	async preview(row: VoiceJoinTokenRow, body: VoiceJoinPreviewRequest, clientIp: string | null) {
		await this.assertManagedBackendOpen(row.backend);
		const point = await this.locate(body.public_ipv4 ?? body.public_ipv6 ?? clientIp);
		const region = await this.chooseRegion(row, body.region_id, point, !operatorManaged(row.backend));
		const servers = await this.deps.voiceRepository.listAllServers();
		const response: VoiceJoinPreviewResponse = {
			server_id: row.server_id ?? this.suggestServerId(region.id, servers),
			server_id_pinned: row.server_id !== null,
			region: {
				id: region.id,
				name: region.name,
				distance_km: region.distanceKm,
				new: region.isNew,
				source: region.source,
			},
			latitude: point ? round(point.latitude) : null,
			longitude: point ? round(point.longitude) : null,
			hostname: row.hostname,
			suggested_hostname: suggestedVoiceHostname(region.id, Config.instance.baseDomain),
			soft_connection_limit: row.soft_connection_limit,
			webhook_url: webhookUrl(),
			...eventsUrl(row.backend),
			api_code_version: API_CODE_VERSION,
			release: process.env.BUILD_VERSION?.trim() ?? '',
			expires_at: row.expires_at.toISOString(),
			turn_servers: turnServers(),
			...directTurn(),
		};
		return response;
	}

	async join(row: VoiceJoinTokenRow, body: VoiceJoinRequest, clientIp: string | null): Promise<VoiceJoinResponse> {
		const {joinTokenRepository, voiceRepository} = this.deps;
		const backend = body.backend ?? 'livekit';
		if (row.backend !== null && row.backend !== backend) {
			throw InputValidationError.create('backend', `This join token is for a ${row.backend} voice server.`);
		}
		await this.assertManagedBackendOpen(backend);
		const now = new Date();
		if (row.claim_id && row.claimed_at && now.getTime() - row.claimed_at.getTime() < CLAIM_STALE_MS) {
			throw new VoiceJoinTokenBusyError();
		}
		const claimId = randomUUID();
		if (!(await joinTokenRepository.claim(row, claimId, now))) {
			throw new VoiceJoinTokenBusyError();
		}
		try {
			const point =
				body.latitude !== undefined && body.longitude !== undefined
					? {latitude: body.latitude, longitude: body.longitude}
					: await this.locate(body.public_ipv4 ?? body.public_ipv6 ?? clientIp);
			const managed = operatorManaged(backend);
			const region = await this.chooseRegion(row, body.region_id, point, !managed);
			const servers = await voiceRepository.listAllServers();
			const serverId = row.server_id ?? body.server_id ?? this.suggestServerId(region.id, servers);
			if (serverId === bundledVoiceServerId() || servers.some((server) => server.serverId === serverId)) {
				throw new VoiceServerIdInUseError();
			}
			if (servers.some((server) => server.apiKey === body.api_key)) throw new VoiceServerApiKeyInUseError();
			const endpoint = this.checkEndpoint(body.endpoint, row.hostname);
			const ping = await verifyNodeEndpoint(
				endpoint,
				{apiKey: body.api_key, apiSecret: body.api_secret},
				row.internal_endpoint,
				false,
				backend,
			).catch((error: unknown) => {
				throw asApiError(error);
			});
			const mediaOrigin = checkedMediaOrigin(ping, endpoint);
			if (region.isNew) {
				await voiceRepository.createRegion({
					id: region.id,
					name: region.name,
					emoji: region.emoji,
					latitude: row.region_latitude ?? point?.latitude ?? 0,
					longitude: row.region_longitude ?? point?.longitude ?? 0,
					isDefault: false,
					hidden: false,
					restrictions: emptyRestrictions(),
				});
			}
			if (managed && !(await this.deps.cordon({regionId: region.id, serverId}, `voice_join:${row.token_id}`))) {
				throw new FeatureTemporarilyDisabledError();
			}
			const created = await voiceRepository.createServerIfAbsent({
				regionId: region.id,
				serverId,
				endpoint,
				apiKey: body.api_key,
				apiSecret: body.api_secret,
				latitude: point ? round(point.latitude) : null,
				longitude: point ? round(point.longitude) : null,
				isActive: true,
				draining: false,
				internalEndpoint: row.internal_endpoint,
				pinnedHostname: row.hostname ?? null,
				pinnedSoftLimit: row.soft_connection_limit != null,
				publicIpv4: body.public_ipv4 ?? null,
				publicIpv6: body.public_ipv6 ?? null,
				backend,
				mediaOrigin,
				softConnectionLimit: row.soft_connection_limit ?? body.soft_connection_limit ?? null,
				notes: row.notes ?? `Joined with a join token on ${now.toISOString().slice(0, 10)}`,
				restrictions: {
					vipOnly: row.vip_only ?? false,
					requiredGuildFeatures: new Set(row.required_guild_features ?? []),
					allowedGuildIds: createGuildIDSet(new Set(row.allowed_guild_ids ?? [])),
					allowedUserIds: createUserIDSet(new Set(row.allowed_user_ids ?? [])),
				},
			});
			if (!created) throw new VoiceServerIdInUseError();
			await joinTokenRepository.markUsed(row, claimId, {at: new Date(), ip: clientIp, serverId});
			await this.deps.publish(JSON.stringify({type: 'server_created', regionId: region.id, serverId}));
			await this.deps.auditService.createAuditLog({
				targetId: 0n,
				adminUserId: row.created_by as UserID,
				targetType: 'voice_server',
				action: 'create_voice_server',
				auditLogReason: null,
				metadata: new Map([
					['region_id', region.id],
					['server_id', serverId],
					['endpoint', endpoint],
					['via', `voice_join:${row.token_id}`],
					['node_ip', clientIp ?? ''],
					['admin_state', managed ? 'cordoned' : 'active'],
				]),
			});
			return {
				server_id: serverId,
				region_id: region.id,
				endpoint,
				webhook_url: webhookUrl(),
				...eventsUrl(backend),
				node_url: `${Config.endpoints.apiPublic}${VOICE_NODE_PATH}`,
				turn_servers: turnServers(),
				...directTurn(),
			};
		} catch (error) {
			await joinTokenRepository.release(row, claimId).catch(() => false);
			throw error;
		}
	}

	async authenticateNode(header: string | undefined, method: string, body: string): Promise<VoiceServerRecord> {
		const parts = splitNodeToken(header);
		if (!parts) throw new VoiceNodeSignatureInvalidError();
		const candidates = (await this.deps.voiceRepository.listAllServers()).filter(
			(server) => server.apiKey === parts.issuer,
		);
		if (candidates.length === 0) throw new VoiceNodeUnknownError();
		const server = candidates.find((candidate) => signatureMatches(parts, candidate.apiSecret));
		const {claims} = parts;
		const bound =
			claims['aud'] === VOICE_NODE_AUDIENCE &&
			claims['method'] === method &&
			claims['path'] === VOICE_NODE_PATH &&
			claims['sha256'] === bodyHash(body) &&
			claims['video'] === undefined;
		if (!bound || !server) throw new VoiceNodeSignatureInvalidError();
		const now = Math.floor(Date.now() / 1000);
		if (claims['jti'] === undefined && server.backend !== 'fluxer_voice') {
			if (typeof claims['exp'] !== 'number') throw new VoiceNodeSignatureInvalidError();
			const exp = claims['exp'];
			const iat = typeof claims['iat'] === 'number' ? claims['iat'] : null;
			const current =
				exp > now - NODE_TOKEN_LEEWAY_SECONDS &&
				exp <= now + LEGACY_NODE_TOKEN_MAX_AHEAD_SECONDS + NODE_TOKEN_LEEWAY_SECONDS &&
				(iat === null || iat <= now + NODE_TOKEN_LEEWAY_SECONDS);
			if (!current) throw new VoiceNodeTokenExpiredError();
			return server;
		}
		const valid =
			Number.isSafeInteger(claims['exp']) &&
			Number.isSafeInteger(claims['iat']) &&
			typeof claims['jti'] === 'string' &&
			NODE_TOKEN_JTI.test(claims['jti']);
		if (!valid) throw new VoiceNodeSignatureInvalidError();
		const exp = claims['exp'] as number;
		const iat = claims['iat'] as number;
		const jti = claims['jti'] as string;
		const lifetime = exp - iat;
		if (lifetime <= 0 || lifetime > NODE_TOKEN_LIFETIME_SECONDS + NODE_TOKEN_LEEWAY_SECONDS) {
			throw new VoiceNodeSignatureInvalidError();
		}
		const current =
			exp > now - NODE_TOKEN_LEEWAY_SECONDS &&
			exp <= now + NODE_TOKEN_LIFETIME_SECONDS + NODE_TOKEN_LEEWAY_SECONDS &&
			iat <= now + NODE_TOKEN_LEEWAY_SECONDS;
		if (!current) throw new VoiceNodeTokenExpiredError();
		const fresh = await this.deps.kv.setnx(
			`${NODE_TOKEN_JTI_KEY_PREFIX}:${server.serverId}:${jti}`,
			'1',
			exp - now + NODE_TOKEN_LEEWAY_SECONDS,
		);
		if (!fresh) throw new VoiceNodeSignatureInvalidError();
		return server;
	}

	describe(server: VoiceServerRecord): VoiceNodeResponse {
		return {
			region_id: server.regionId,
			server_id: server.serverId,
			endpoint: server.endpoint,
			latitude: server.latitude,
			longitude: server.longitude,
			is_active: server.isActive,
			draining: server.draining,
			soft_connection_limit: server.softConnectionLimit,
			public_ipv4: server.publicIpv4,
			public_ipv6: server.publicIpv6,
			turn_servers: turnServers(),
			...directTurn(),
			features: [...VOICE_NODE_FEATURES],
			health: toHealthResponse(healthOf(this.deps.health, server)),
		};
	}

	async update(server: VoiceServerRecord, body: UpdateVoiceNodeRequest): Promise<VoiceNodeResponse> {
		return (await this.updateNode(server, body)).node;
	}

	async updateNode(server: VoiceServerRecord, body: UpdateVoiceNodeRequest): Promise<VoiceNodeUpdateResult> {
		const fields: VoiceServerNodeFields = {};
		if (body.endpoint !== undefined && body.endpoint !== server.endpoint) {
			fields.endpoint = this.checkEndpoint(body.endpoint, server.pinnedHostname);
			const ping = await verifyNodeEndpoint(
				fields.endpoint,
				server,
				server.internalEndpoint,
				true,
				server.backend,
			).catch((error: unknown) => {
				throw asApiError(error);
			});
			if (server.backend === 'fluxer_voice') fields.mediaOrigin = checkedMediaOrigin(ping, fields.endpoint);
		}
		const current = await this.deps.voiceRepository.getServer(server.regionId, server.serverId);
		if (!current) throw new VoiceNodeUnknownError();
		if (
			current.pinnedSoftLimit &&
			body.soft_connection_limit !== undefined &&
			body.soft_connection_limit !== current.softConnectionLimit
		) {
			throw InputValidationError.create(
				'soft_connection_limit',
				'The join token set the soft limit of this server. Change it in the admin panel.',
			);
		}
		if (body.draining !== undefined) fields.draining = body.draining;
		if (body.stopping === true) fields.draining = true;
		if (body.latitude !== undefined) fields.latitude = body.latitude;
		if (body.longitude !== undefined) fields.longitude = body.longitude;
		if (body.soft_connection_limit !== undefined) fields.softConnectionLimit = body.soft_connection_limit;
		if (body.public_ipv4 !== undefined) fields.publicIpv4 = body.public_ipv4 || null;
		if (body.public_ipv6 !== undefined) fields.publicIpv6 = body.public_ipv6 || null;
		const updatedAt = new Date();
		await this.deps.voiceRepository.patchServerNodeFields(server.regionId, server.serverId, fields, updatedAt);
		const updated: VoiceServerRecord = {...current, ...fields, updatedAt};
		const evacuating = await this.startEvacuation(updated, body);
		const node = body.evacuate === true ? null : nodeStateOf(body);
		if (node === 'stopping' && current.backend === 'fluxer_voice') {
			this.deps.markStopping?.(current);
			Logger.info({regionId: server.regionId, serverId: server.serverId}, 'fluxer_voice node is stopping');
		}
		if (node === 'ready' && current.backend === 'fluxer_voice') void this.replayRevocations(current);
		await this.deps.publish(
			JSON.stringify({
				type: 'server_updated',
				regionId: server.regionId,
				serverId: server.serverId,
				...(node !== null && {node}),
			}),
		);
		await this.audit(server, 'update_voice_server', Object.keys(body).sort().join(','));
		return {node: this.describe(updated), evacuating};
	}

	private async replayRevocations(server: VoiceServerRecord): Promise<void> {
		const ref = {regionId: server.regionId, serverId: server.serverId};
		try {
			const replay = (await this.deps.replayRevocations?.(server)) ?? null;
			if (replay !== null && replay.replayed + replay.queued > 0) {
				Logger.info({...ref, ...replay}, 'fluxer_voice node is ready and has its open revocations again');
			}
		} catch (error) {
			Logger.error({...ref, error}, 'Failed to replay revocations to a ready fluxer_voice node');
		}
	}

	private async startEvacuation(server: VoiceServerRecord, body: UpdateVoiceNodeRequest): Promise<boolean> {
		if (body.evacuate !== true || body.stop_grace_ms === undefined || server.backend !== 'fluxer_voice') return false;
		if (this.deps.evacuate === undefined) return false;
		const outcome = await this.deps.evacuate(server, body.stop_grace_ms);
		if (outcome.evacuating) {
			Logger.info(
				{regionId: server.regionId, serverId: server.serverId, jobId: outcome.jobId},
				'fluxer_voice node is stopping and its calls are moving',
			);
		}
		return outcome.evacuating;
	}

	async remove(server: VoiceServerRecord): Promise<void> {
		await this.deps.voiceRepository.deleteServer(server.regionId, server.serverId);
		await this.deps.publish(
			JSON.stringify({type: 'server_deleted', regionId: server.regionId, serverId: server.serverId}),
		);
		await this.audit(server, 'delete_voice_server', '');
	}

	private async audit(server: VoiceServerRecord, action: string, fields: string): Promise<void> {
		const metadata = new Map([
			['region_id', server.regionId],
			['server_id', server.serverId],
			['via', `voice_node:${server.serverId}`],
		]);
		if (fields) metadata.set('fields', fields);
		await this.deps.auditService.createAuditLog({
			targetId: 0n,
			adminUserId: 0n as UserID,
			targetType: 'voice_server',
			action,
			auditLogReason: null,
			metadata,
		});
	}

	private checkEndpoint(endpoint: string, hostname: string | null): string {
		try {
			const url = parseNodeEndpoint(endpoint);
			if (hostname && url.hostname.toLowerCase() !== hostname.toLowerCase()) {
				throw new VoiceEndpointError('invalid', `The endpoint must use the hostname ${hostname}`);
			}
			return url.toString().replace(/\/$/, '');
		} catch (error) {
			throw asApiError(error);
		}
	}

	private async locate(ip: string | null): Promise<{latitude: number; longitude: number} | null> {
		if (!ip || !Config.geoip.maxmindDbPath) return null;
		const result = await lookupGeoipByIp(ip, Config.geoip.maxmindDbPath).catch(() => null);
		if (result?.latitude == null || result.longitude == null) return null;
		return {latitude: result.latitude, longitude: result.longitude};
	}

	private async assertManagedBackendOpen(backend: string | null): Promise<void> {
		if (operatorManaged(backend) && !(await this.deps.fluxerVoiceEnabled())) {
			throw new FeatureTemporarilyDisabledError();
		}
	}

	private async chooseRegion(
		row: VoiceJoinTokenRow,
		requested: string | undefined,
		point: {latitude: number; longitude: number} | null,
		newRegionAllowed: boolean,
	): Promise<ChosenRegion> {
		const regions = await this.deps.voiceRepository.listRegions();
		const distance = (region: VoiceRegionRecord) =>
			point ? Math.round(calculateDistance(point.latitude, point.longitude, region.latitude, region.longitude)) : null;
		const pick = (region: VoiceRegionRecord, source: RegionSource): ChosenRegion => ({
			id: region.id,
			name: region.name,
			emoji: region.emoji,
			isNew: false,
			distanceKm: distance(region),
			source,
		});
		const wanted = row.region_id ?? requested ?? null;
		if (wanted) {
			const source = row.region_id ? 'token' : 'requested';
			const existing = regions.find((region) => region.id === wanted);
			if (existing) return pick(existing, source);
			if (newRegionAllowed && row.region_id && row.region_name) {
				return {
					id: row.region_id,
					name: row.region_name,
					emoji: row.region_emoji ?? '🌍',
					isNew: true,
					distanceKm: 0,
					source,
				};
			}
			throw new UnknownVoiceRegionError();
		}
		if (regions.length === 0) throw new UnknownVoiceRegionError();
		if (point) {
			const nearest = regions.reduce((best, region) =>
				(distance(region) ?? 0) < (distance(best) ?? 0) ? region : best,
			);
			return pick(nearest, 'nearest');
		}
		return pick(regions.find((region) => region.isDefault) ?? regions[0]!, 'default');
	}

	private suggestServerId(regionId: string, servers: Array<VoiceServerRecord>): string {
		const used = new Set(servers.map((server) => server.serverId));
		const bundled = bundledVoiceServerId();
		if (bundled) used.add(bundled);
		for (let n = 1; ; n++) {
			const id = `${regionId}-server-${n}`;
			if (!used.has(id)) return id;
		}
	}
}

function nodeStateOf(body: UpdateVoiceNodeRequest): VoiceServerNodeState | null {
	if (body.stopping === true) return 'stopping';
	if (body.draining === false) return 'ready';
	return null;
}

function turnServers(): Array<VoiceTurnServer> {
	return Config.voice.turnServers.map((server) => ({...server}));
}

function directTurn(): {direct_turn?: VoiceDirectTurn} {
	const config = Config.voice.directTurn;
	if (config === null) return {};
	const parsed = VoiceDirectTurn.safeParse(config);
	if (!parsed.success) {
		Logger.warn('integrations.voice.direct_turn is not valid and is not handed to voice servers');
		return {};
	}
	return {direct_turn: parsed.data};
}

function emptyRestrictions(): VoiceRegionRecord['restrictions'] {
	return {
		vipOnly: false,
		requiredGuildFeatures: new Set(),
		allowedGuildIds: createGuildIDSet(new Set()),
		allowedUserIds: createUserIDSet(new Set()),
	};
}
