// SPDX-License-Identifier: AGPL-3.0-or-later

import {VOICE_NODE_STOP_GRACE_MS_MAX, VOICE_NODE_STOP_GRACE_MS_MIN} from '@fluxer/constants/src/VoiceOpsConstants';
import {
	VOICE_SERVER_BACKENDS,
	VoicePublicIpv4Type,
	VoicePublicIpv6Type,
	VoiceServerHealthResponse,
} from '@fluxer/schema/src/domains/admin/AdminVoiceSchemas';
import {createStringType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {z} from 'zod';

const VoiceIdType = z
	.string()
	.min(1)
	.max(64)
	.regex(/^[a-z0-9][a-z0-9-]*$/, {error: 'Use lowercase letters, digits and dashes'});

const LatitudeType = z.number().min(-90).max(90);
const LongitudeType = z.number().min(-180).max(180);
const SoftLimitType = z.number().int().min(1).max(2147483647);

export const VoiceTurnServer = z.object({
	host: z.string().describe('Hostname or IPv4 address of the TURN server'),
	port: z.number().int().describe('Port of the TURN server'),
	protocol: z.enum(['udp', 'tcp', 'tls']).describe('Transport clients use to connect to the TURN server'),
	username: z.string().optional().describe('Fixed TURN username'),
	credential: z.string().optional().describe('Fixed TURN password'),
	secret: z.string().optional().describe('Shared secret LiveKit signs short-lived TURN credentials with'),
	ttl: z.number().int().optional().describe('Lifetime of the signed credentials in seconds'),
});

export type VoiceTurnServer = z.infer<typeof VoiceTurnServer>;

const DIRECT_TURN_URLS_MAX = 4;
const DIRECT_ICE_URL_BYTES_MAX = 256;
const DIRECT_TURN_URL_PATTERN = /^turn:(.+):(\d{1,5})(\?transport=udp)?$/u;
const DIRECT_STUN_URL_PATTERN = /^stun:(.+):(\d{1,5})$/u;
const DIRECT_IPV4_PATTERN = /^(25[0-5]|2[0-4]\d|1\d\d|[1-9]?\d)(\.(25[0-5]|2[0-4]\d|1\d\d|[1-9]?\d)){3}$/u;
const DIRECT_IPV6_PATTERN = /^\[[0-9a-fA-F:.]+\]$/u;

function directIceHostUsable(host: string): boolean {
	if (DIRECT_IPV4_PATTERN.test(host)) {
		const first = Number(host.split('.')[0]);
		return host !== '0.0.0.0' && !(first >= 224 && first <= 239);
	}
	if (!DIRECT_IPV6_PATTERN.test(host)) return false;
	let hostname: string;
	try {
		hostname = new URL(`http://${host}/`).hostname.toLowerCase();
	} catch {
		return false;
	}
	return hostname !== '[::]' && !hostname.startsWith('[ff') && !hostname.startsWith('[::ffff:');
}

function directIceUrlValid(url: string, pattern: RegExp): boolean {
	if (url.length > DIRECT_ICE_URL_BYTES_MAX) return false;
	const match = pattern.exec(url);
	if (match === null) return false;
	const port = Number(match[2]);
	return port >= 1 && port <= 65535 && directIceHostUsable(match[1] ?? '');
}

const DirectTurnUrlType = z
	.string()
	.max(DIRECT_ICE_URL_BYTES_MAX)
	.regex(DIRECT_TURN_URL_PATTERN)
	.refine((url) => directIceUrlValid(url, DIRECT_TURN_URL_PATTERN), {
		error: 'Use turn: with an IP literal and a port, optionally with ?transport=udp',
	});

const DirectStunUrlType = z
	.string()
	.max(DIRECT_ICE_URL_BYTES_MAX)
	.regex(DIRECT_STUN_URL_PATTERN)
	.refine((url) => directIceUrlValid(url, DIRECT_STUN_URL_PATTERN), {
		error: 'Use stun: with an IP literal and a port',
	});

export const VoiceDirectTurn = z
	.object({
		urls: z
			.array(DirectTurnUrlType)
			.min(1)
			.max(DIRECT_TURN_URLS_MAX)
			.describe('turn: URLs of the relay server with an IP literal and a port, over UDP, IPv4, IPv6 or both'),
		secret: z.string().min(1).describe('Shared secret the voice server mints per-attempt relay credentials with'),
		stun_urls: z
			.array(DirectStunUrlType)
			.max(DIRECT_TURN_URLS_MAX)
			.optional()
			.describe('stun: URLs with an IP literal and a port'),
	})
	.describe(
		'Relay server for direct calls between apps, separate from turn_servers. Apps never get it, only credentials the voice server mints for one attempt',
	);

export type VoiceDirectTurn = z.infer<typeof VoiceDirectTurn>;

const EventsUrlType = z
	.string()
	.optional()
	.describe('URL a fluxer_voice server sends its events to, present only for a fluxer_voice server');

const TurnServersType = z
	.array(VoiceTurnServer)
	.describe('TURN servers of the instance, for the LiveKit configuration of the voice server');

export const VoiceJoinPreviewRequest = z.object({
	public_ipv4: z.ipv4().nullable().optional().describe('Public IPv4 address of the voice machine'),
	public_ipv6: z.ipv6().nullable().optional().describe('Public IPv6 address of the voice machine'),
	region_id: VoiceIdType.optional().describe('Existing region the operator asked for'),
	cpu_count: z.number().int().min(1).max(4096).optional().describe('CPU count of the voice machine'),
	memory_bytes: z.number().int().min(0).optional().describe('Memory of the voice machine in bytes'),
	rexctl_version: z.string().max(64).optional().describe('Version of rexctl on the voice machine'),
});

export type VoiceJoinPreviewRequest = z.infer<typeof VoiceJoinPreviewRequest>;

export const VoiceJoinPreviewResponse = z.object({
	server_id: z.string().describe('Suggested server id, or the preset of the token'),
	server_id_pinned: z.boolean().describe('Whether the token sets the server id, which the join then always uses'),
	region: z.object({
		id: z.string().describe('Region id'),
		name: z.string().describe('Region name'),
		distance_km: z.number().nullable().describe('Distance from the voice machine, or null without GeoIP data'),
		new: z.boolean().describe('Whether the region is created when the server joins'),
		source: z
			.enum(['token', 'requested', 'nearest', 'default'])
			.describe('Why Fluxer picked the region, from the token, region_id, the nearest region or the default region'),
	}),
	latitude: z.number().nullable().describe('Server latitude from GeoIP, rounded to 0.1 degrees'),
	longitude: z.number().nullable().describe('Server longitude from GeoIP, rounded to 0.1 degrees'),
	hostname: z.string().nullable().describe('Hostname preset of the token, or null'),
	suggested_hostname: z.string().describe('A hostname under the instance domain the operator may use'),
	soft_connection_limit: z.number().nullable().describe('Soft limit preset of the token, or null'),
	webhook_url: z.string().describe('URL the server sends LiveKit webhooks to'),
	events_url: EventsUrlType,
	api_code_version: z.number().int().describe('Version of the API server code'),
	release: z.string().describe('Fluxer release of the API, or an empty string for a development build'),
	expires_at: z.string().describe('ISO 8601 timestamp when the token stops working'),
	turn_servers: TurnServersType,
	direct_turn: VoiceDirectTurn.optional(),
});

export type VoiceJoinPreviewResponse = z.infer<typeof VoiceJoinPreviewResponse>;

export const VoiceJoinRequest = z
	.object({
		server_id: VoiceIdType.optional().describe('Server id, ignored when the token has a preset'),
		region_id: VoiceIdType.optional().describe('Existing region, ignored when the token has a preset'),
		endpoint: z.url({protocol: /^wss$/}).max(512).describe('Public wss endpoint of the server'),
		api_key: createStringType(1, 256).describe('LiveKit API key of the server'),
		api_secret: createStringType(32, 256).describe('LiveKit API secret of the server'),
		latitude: LatitudeType.optional(),
		longitude: LongitudeType.optional(),
		soft_connection_limit: SoftLimitType.optional(),
		public_ipv4: z.ipv4().optional().describe('Public IPv4 address of the voice machine'),
		public_ipv6: z.ipv6().optional().describe('Public IPv6 address of the voice machine'),
		backend: z
			.enum(VOICE_SERVER_BACKENDS)
			.optional()
			.describe(
				'Voice server software of the server, livekit when omitted. A join token made for one backend refuses the other',
			),
	})
	.refine((data) => (data.latitude === undefined) === (data.longitude === undefined), {
		error: 'Latitude and longitude must both be provided or both be omitted',
		path: ['latitude'],
	});

export type VoiceJoinRequest = z.infer<typeof VoiceJoinRequest>;

export const VoiceJoinResponse = z.object({
	server_id: z.string().describe('ID of the new server'),
	region_id: z.string().describe('Region of the new server'),
	endpoint: z.string().describe('Endpoint of the new server'),
	webhook_url: z.string().describe('URL the server sends LiveKit webhooks to'),
	events_url: EventsUrlType,
	node_url: z.string().describe('URL of the node routes for this server'),
	turn_servers: TurnServersType,
	direct_turn: VoiceDirectTurn.optional(),
});

export type VoiceJoinResponse = z.infer<typeof VoiceJoinResponse>;

export const VoiceNodeResponse = z.object({
	region_id: z.string().describe('Region of the server'),
	server_id: z.string().describe('ID of the server'),
	endpoint: z.string().describe('Endpoint of the server'),
	latitude: z.number().nullable().describe('Server latitude'),
	longitude: z.number().nullable().describe('Server longitude'),
	is_active: z.boolean().describe('Whether an admin keeps the server turned on'),
	draining: z.boolean().describe('Whether placement sends new calls elsewhere'),
	soft_connection_limit: z.number().nullable().describe('Soft connection limit, or null'),
	public_ipv4: z.string().nullable().describe('Public IPv4 address the server last reported, or null'),
	public_ipv6: z.string().nullable().describe('Public IPv6 address the server last reported, or null'),
	turn_servers: TurnServersType,
	direct_turn: VoiceDirectTurn.optional(),
	features: z
		.array(z.string())
		.describe(
			'What this API supports for voice servers. server_addresses means it accepts public_ipv4 and public_ipv6 in updates, stopping means it accepts stopping in updates, evacuate means it moves calls off a stopping server that requests it, migrate means participant events may have topology and owner epochs, operator_state means the operator state of the server is stored on the API',
		),
	health: VoiceServerHealthResponse.describe('Health of the server as this API node last saw it'),
});

export type VoiceNodeResponse = z.infer<typeof VoiceNodeResponse>;

export const UpdateVoiceNodeRequest = z
	.object({
		endpoint: z.url({protocol: /^wss$/}).max(512).optional().describe('New public wss endpoint'),
		draining: z.boolean().optional().describe('Whether placement sends new calls elsewhere'),
		latitude: LatitudeType.nullable().optional(),
		longitude: LongitudeType.nullable().optional(),
		soft_connection_limit: SoftLimitType.nullable().optional(),
		public_ipv4: z
			.union([VoicePublicIpv4Type, z.literal('')])
			.optional()
			.describe('Public IPv4 address, or an empty string for none'),
		public_ipv6: z
			.union([VoicePublicIpv6Type, z.literal('')])
			.optional()
			.describe('Public IPv6 address, or an empty string for none'),
		stopping: z
			.literal(true)
			.optional()
			.describe(
				'Sent once by a server that is about to exit. Placement treats it as draining and down until it sends draining false again',
			),
		evacuate: z
			.literal(true)
			.optional()
			.describe(
				'Sent with stopping by a server that asks the API to move its calls to other servers before it exits. Only sent when the features list evacuate',
			),
		stop_grace_ms: z
			.number()
			.int()
			.min(VOICE_NODE_STOP_GRACE_MS_MIN)
			.max(VOICE_NODE_STOP_GRACE_MS_MAX)
			.optional()
			.describe('Time left before the server is killed, sent with evacuate'),
	})
	.strict()
	.refine((data) => (data.latitude === undefined) === (data.longitude === undefined), {
		error: 'Latitude and longitude must both be provided or both be omitted',
		path: ['latitude'],
	})
	.refine((data) => !(data.stopping === true && data.draining === false), {
		error: 'A stopping server cannot clear its draining flag',
		path: ['stopping'],
	})
	.refine((data) => data.evacuate !== true || data.stopping === true, {
		error: 'Only a stopping server requests an evacuation',
		path: ['evacuate'],
	})
	.refine((data) => (data.evacuate === true) === (data.stop_grace_ms !== undefined), {
		error: 'An evacuation needs the stop grace and the stop grace needs an evacuation',
		path: ['stop_grace_ms'],
	});

export type UpdateVoiceNodeRequest = z.infer<typeof UpdateVoiceNodeRequest>;
