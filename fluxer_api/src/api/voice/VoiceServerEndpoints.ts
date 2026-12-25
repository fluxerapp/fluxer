// SPDX-License-Identifier: AGPL-3.0-or-later

import {lookup} from 'node:dns/promises';
import http from 'node:http';
import https from 'node:https';
import {isIP, type LookupFunction} from 'node:net';
import {Config} from '@app/api/Config';
import {FLUXER_VOICE_CONTROL_PATH_PREFIX, signFluxerVoiceControlToken} from '@app/api/infrastructure/FluxerVoiceJwt';
import {parseUntrustedJson} from '@app/api/utils/LosslessJsonParser';
import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import {isPublicIpAddress} from '@fluxer/ip_utils/src/IpAddress';
import {type MigPingFields, MigPingFieldsSchema} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import {AccessToken} from 'livekit-server-sdk';
import {z} from 'zod';

export interface FluxerVoiceNodeLoadReport {
	egressBps: number | null;
	egressBudgetBps: number | null;
	sessions: number | null;
	sessionsMax: number | null;
	roomConnectionsHardMax: number | null;
	sessionsBudget: number | null;
	sessionsHeadroom: number | null;
	roomsBudget: number | null;
	roomsHeadroom: number | null;
	egressHeadroomBps: number | null;
	daveMembersCeiling: number | null;
	pendingSocketsHeadroom?: number | null;
}

export interface FluxerVoiceMediaTransport {
	v: 1;
	hostname: string;
	quic_port: number;
	quic_tls_authentication: {mode: 'web_pki'} | {mode: 'certificate_hash'; leaf_certificate_sha256s: Array<string>};
}

export interface FluxerVoicePing {
	serverId: string;
	mediaOrigin: string;
	version: string;
	load?: FluxerVoiceNodeLoadReport;
	mediaTransport?: FluxerVoiceMediaTransport;
	linkCertificateSha256s?: ReadonlyArray<string>;
	capabilities?: ReadonlyArray<string>;
	migrate?: MigPingFields;
}

const LoadFieldSchema = z.number().int().nonnegative().optional();

const LEAF_CERTIFICATE_SHA256S_MAX = 2;
const CAPABILITIES_MAX = 64;
const CAPABILITY_LEN_MAX = 64;

const LinkCertificateSha256sSchema = z
	.array(z.string().regex(/^[0-9a-f]{64}$/))
	.min(1)
	.max(LEAF_CERTIFICATE_SHA256S_MAX);

const FluxerVoiceCapabilitiesSchema = z.array(z.string().min(1).max(CAPABILITY_LEN_MAX)).max(CAPABILITIES_MAX);

const FluxerVoiceMediaTransportSchema = z
	.object({
		v: z.literal(1),
		hostname: z.string().min(1).max(253),
		quic_port: z.number().int().min(1).max(65_535),
		quic_tls_authentication: z.discriminatedUnion('mode', [
			z.object({mode: z.literal('web_pki')}).strict(),
			z
				.object({
					mode: z.literal('certificate_hash'),
					leaf_certificate_sha256s: z
						.array(z.string().regex(/^[0-9a-f]{64}$/))
						.min(1)
						.max(LEAF_CERTIFICATE_SHA256S_MAX),
				})
				.strict(),
		]),
	})
	.strict();

export const FluxerVoicePingBody = z
	.object({
		server_id: z.string(),
		media_origin: z.string(),
		version: z.string(),
		egress_bps: LoadFieldSchema,
		egress_budget_bps: LoadFieldSchema,
		sessions: LoadFieldSchema,
		sessions_max: LoadFieldSchema,
		room_connections_hard_max: LoadFieldSchema,
		sessions_budget: LoadFieldSchema,
		sessions_headroom: LoadFieldSchema,
		rooms_budget: LoadFieldSchema,
		rooms_headroom: LoadFieldSchema,
		egress_headroom_bps: LoadFieldSchema,
		dave_members_ceiling: LoadFieldSchema,
		pending_sockets_headroom: LoadFieldSchema,
		media_transport: z.unknown().optional(),
		link_certificate_sha256s: z.unknown().optional(),
		capabilities: z.unknown().optional(),
		boot_id: z.unknown().optional(),
		build: z.unknown().optional(),
		admin_state: z.unknown().optional(),
		migrate_mode: z.unknown().optional(),
		rooms: z.unknown().optional(),
		spanned_rooms: z.unknown().optional(),
		links: z.unknown().optional(),
		reservations: z.unknown().optional(),
	})
	.transform(
		({
			server_id,
			media_origin,
			version,
			media_transport,
			link_certificate_sha256s,
			capabilities,
			...rest
		}): FluxerVoicePing => {
			const {boot_id, build, admin_state, migrate_mode, rooms, spanned_rooms, links, reservations, ...reported} = rest;
			const ping: FluxerVoicePing = {serverId: server_id, mediaOrigin: media_origin, version};
			const migrate = MigPingFieldsSchema.safeParse({
				boot_id,
				build,
				admin_state,
				migrate_mode,
				rooms,
				spanned_rooms,
				links,
				reservations,
			});
			if (boot_id !== undefined && migrate.success) {
				ping.migrate = migrate.data;
			}
			const advertised = FluxerVoiceCapabilitiesSchema.safeParse(capabilities);
			if (capabilities !== undefined && advertised.success) {
				ping.capabilities = advertised.data;
			}
			const mediaTransport = FluxerVoiceMediaTransportSchema.safeParse(media_transport);
			if (mediaTransport.success) {
				ping.mediaTransport = mediaTransport.data;
			}
			const linkPins = LinkCertificateSha256sSchema.safeParse(link_certificate_sha256s);
			if (link_certificate_sha256s !== undefined && linkPins.success) {
				ping.linkCertificateSha256s = linkPins.data;
			}
			if (Object.values(reported).some((field) => field !== undefined)) {
				ping.load = {
					egressBps: reported.egress_bps ?? null,
					egressBudgetBps: reported.egress_budget_bps ?? null,
					sessions: reported.sessions ?? null,
					sessionsMax: reported.sessions_max ?? null,
					roomConnectionsHardMax: reported.room_connections_hard_max ?? null,
					sessionsBudget: reported.sessions_budget ?? null,
					sessionsHeadroom: reported.sessions_headroom ?? null,
					roomsBudget: reported.rooms_budget ?? null,
					roomsHeadroom: reported.rooms_headroom ?? null,
					egressHeadroomBps: reported.egress_headroom_bps ?? null,
					daveMembersCeiling: reported.dave_members_ceiling ?? null,
				};
				if (reported.pending_sockets_headroom !== undefined) {
					ping.load.pendingSocketsHeadroom = reported.pending_sockets_headroom;
				}
			}
			return ping;
		},
	);

export function toHttpUrl(wsUrl: string): string {
	return wsUrl.replace(/^wss:\/\//, 'https://').replace(/^ws:\/\//, 'http://');
}

export function bundledVoiceServerId(): string | null {
	const defaultRegion = Config.voice.defaultRegion;
	if (!defaultRegion || !Config.voice.bundled) {
		return null;
	}
	return `${defaultRegion.id}-server-1`;
}

function isConfiguredInternalServer(server: Pick<VoiceServerRecord, 'regionId' | 'serverId'>): boolean {
	const serverId = bundledVoiceServerId();
	if (!serverId || !Config.voice.internalUrl) {
		return false;
	}
	return server.regionId === Config.voice.defaultRegion?.id && server.serverId === serverId;
}

export function resolveRoomServiceEndpoint(server: VoiceServerRecord): string {
	if (server.internalEndpoint) {
		return server.internalEndpoint;
	}
	if (isConfiguredInternalServer(server)) {
		return Config.voice.internalUrl!;
	}
	return server.endpoint;
}

export function usesPublicEndpoint(server: VoiceServerRecord): boolean {
	return !server.internalEndpoint && !isConfiguredInternalServer(server);
}

export function endpointOrigin(endpoint: string): string | null {
	try {
		const url = new URL(endpoint);
		if (url.protocol !== 'wss:' && url.protocol !== 'ws:') {
			return null;
		}
		return `${url.protocol}//${url.host}`;
	} catch {
		return null;
	}
}

export function mediaOriginOf(mediaOrigin: string | null): string | null {
	if (!mediaOrigin) return null;
	try {
		const url = new URL(mediaOrigin);
		if (url.protocol !== 'https:' || !url.hostname) {
			return null;
		}
		return `https://${url.host}`;
	} catch {
		return null;
	}
}

export function mediaOriginOnEndpointHost(endpoint: string, mediaOrigin: string): boolean {
	try {
		return new URL(mediaOrigin).hostname === new URL(endpoint).hostname;
	} catch {
		return false;
	}
}

export class VoiceEndpointError extends Error {
	constructor(
		readonly reason: 'invalid' | 'private' | 'unreachable' | 'key_mismatch',
		message: string,
	) {
		super(message);
		this.name = 'VoiceEndpointError';
	}
}

type Resolve = (host: string) => Promise<Array<string>>;

const resolveHost: Resolve = async (host) => (await lookup(host, {all: true, verbatim: true})).map((r) => r.address);

function bareHost(url: URL): string {
	return url.hostname.replace(/^\[|\]$/g, '');
}

export function parseNodeEndpoint(endpoint: string): URL {
	let url: URL;
	try {
		url = new URL(endpoint);
	} catch {
		throw new VoiceEndpointError('invalid', 'The endpoint is not a URL');
	}
	if (url.protocol !== 'wss:') {
		throw new VoiceEndpointError('invalid', 'The endpoint must start with wss://');
	}
	if (url.username || url.password || url.search || url.hash) {
		throw new VoiceEndpointError('invalid', 'The endpoint must not have credentials, a query or a fragment');
	}
	if (isIP(bareHost(url)) === 6) {
		throw new VoiceEndpointError(
			'invalid',
			'An endpoint can be an IPv4 address but not an IPv6 address. Give a voice server on IPv6 a hostname with an AAAA record',
		);
	}
	return url;
}

async function resolveCheckedAddresses(url: URL, allowPrivate: boolean): Promise<Array<string>> {
	const host = bareHost(url);
	const addresses = isIP(host) ? [host] : await resolveHost(host).catch(() => []);
	if (addresses.length === 0) {
		throw new VoiceEndpointError('unreachable', `${host} does not resolve`);
	}
	if (!allowPrivate && addresses.some((address) => !isPublicIpAddress(address))) {
		throw new VoiceEndpointError('private', `${host} resolves to an address that is not public`);
	}
	return addresses;
}

interface ProbeResponse {
	status: number;
	body: string;
}

function pinnedLookup(address: string): LookupFunction {
	const family = isIP(address);
	return (_hostname, opts, callback) => {
		if (opts.all) {
			callback(null, [{address, family}]);
			return;
		}
		callback(null, address, family);
	};
}

function request(
	url: URL,
	options: {method: string; address: string | null; headers?: Record<string, string>; body?: string; timeoutMs: number},
): Promise<ProbeResponse> {
	const client = url.protocol === 'https:' ? https : http;
	const host = bareHost(url);
	return new Promise((resolve, reject) => {
		const req = client.request(
			url,
			{
				method: options.method,
				headers: {...options.headers, Host: url.host},
				agent: false,
				servername: isIP(host) ? undefined : host,
				timeout: options.timeoutMs,
				lookup: options.address ? pinnedLookup(options.address) : undefined,
			},
			(res) => {
				let body = '';
				res.setEncoding('utf8');
				res.on('data', (chunk: string) => {
					if (body.length < 4096) body += chunk;
				});
				res.on('end', () => resolve({status: res.statusCode ?? 0, body}));
				res.on('error', reject);
			},
		);
		const deadline = setTimeout(() => req.destroy(new Error('timed out')), options.timeoutMs);
		req.on('close', () => clearTimeout(deadline));
		req.on('timeout', () => req.destroy(new Error('timed out')));
		req.on('error', reject);
		req.end(options.body);
	});
}

function withPath(base: string, path: string): URL {
	const url = new URL(toHttpUrl(base));
	url.pathname = `${url.pathname.replace(/\/+$/, '')}${path}`;
	return url;
}

function transportError(error: unknown): string {
	if (error && typeof error === 'object' && 'code' in error && typeof error.code === 'string') {
		return error.code;
	}
	return error instanceof Error ? error.message : 'connection failed';
}

async function requestAny(
	url: URL,
	addresses: Array<string | null>,
	options: Omit<Parameters<typeof request>[1], 'address'>,
): Promise<ProbeResponse> {
	const errors: Array<string> = [];
	for (const address of addresses) {
		try {
			return await request(url, {...options, address});
		} catch (error) {
			errors.push(address ? `${address}: ${transportError(error)}` : transportError(error));
		}
	}
	throw new VoiceEndpointError('unreachable', errors.join(', '));
}

export async function probeLiveKit(
	base: string,
	options: {checkAddress: boolean; allowPrivate: boolean; timeoutMs: number},
): Promise<void> {
	const url = withPath(base, '/');
	const addresses = options.checkAddress ? await resolveCheckedAddresses(url, options.allowPrivate) : [null];
	const response = await requestAny(url, addresses, {method: 'GET', timeoutMs: options.timeoutMs});
	if (response.status !== 200 || response.body.trim() !== 'OK') {
		throw new VoiceEndpointError('unreachable', `HTTP ${response.status}`);
	}
}

export async function checkLiveKitKeys(
	base: string,
	keys: {apiKey: string; apiSecret: string},
	options: {checkAddress: boolean; allowPrivate: boolean; timeoutMs: number},
): Promise<void> {
	const url = withPath(base, '/twirp/livekit.RoomService/ListRooms');
	const addresses = options.checkAddress ? await resolveCheckedAddresses(url, options.allowPrivate) : [null];
	const token = new AccessToken(keys.apiKey, keys.apiSecret, {ttl: 60});
	token.addGrant({roomList: true});
	const response = await requestAny(url, addresses, {
		method: 'POST',
		timeoutMs: options.timeoutMs,
		headers: {Authorization: `Bearer ${await token.toJwt()}`, 'Content-Type': 'application/json'},
		body: '{}',
	});
	if (response.status === 401 || response.status === 403) {
		throw new VoiceEndpointError('key_mismatch', `HTTP ${response.status}`);
	}
	if (response.status !== 200) {
		throw new VoiceEndpointError('unreachable', `HTTP ${response.status}`);
	}
}

export async function checkFluxerVoicePing(
	base: string,
	keys: {apiKey: string; apiSecret: string},
	options: {checkAddress: boolean; allowPrivate: boolean; timeoutMs: number},
): Promise<FluxerVoicePing> {
	const path = `${FLUXER_VOICE_CONTROL_PATH_PREFIX}ping`;
	const url = withPath(base, path);
	const addresses = options.checkAddress ? await resolveCheckedAddresses(url, options.allowPrivate) : [null];
	const body = '{}';
	const response = await requestAny(url, addresses, {
		method: 'POST',
		timeoutMs: options.timeoutMs,
		headers: {
			Authorization: `Bearer ${signFluxerVoiceControlToken(keys, path, body)}`,
			'Content-Type': 'application/json',
		},
		body,
	});
	if (response.status === 401 || response.status === 403) {
		throw new VoiceEndpointError('key_mismatch', `HTTP ${response.status}`);
	}
	if (response.status !== 200) {
		throw new VoiceEndpointError('unreachable', `HTTP ${response.status}`);
	}
	let json: unknown;
	try {
		json = parseUntrustedJson(response.body);
	} catch {
		json = null;
	}
	const parsed = FluxerVoicePingBody.safeParse(json);
	if (!parsed.success) {
		throw new VoiceEndpointError('unreachable', 'The voice server sent a ping response Fluxer cannot read');
	}
	return parsed.data;
}
