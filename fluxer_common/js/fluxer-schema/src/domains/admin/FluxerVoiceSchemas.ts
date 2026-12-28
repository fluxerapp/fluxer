// SPDX-License-Identifier: AGPL-3.0-or-later

import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {EXPERIMENT_BUCKET_RESOLUTION, experimentBucket} from '@fluxer/schema/src/domains/experiment/ExperimentBucket';
import {schemaMetadata} from '@fluxer/schema/src/SchemaMetadata';
import {z} from 'zod';

export const ROOM_CONNECTIONS_CEILING = 16384;

const FLUXER_VOICE_ROOM_LIMIT_MIN = 2;
const FLUXER_VOICE_MAX_TARGETED_IDS = 1000;
const DEFAULT_FLUXER_VOICE_USER_SALT = 'fluxer-voice-user-v1';
const DEFAULT_FLUXER_VOICE_NATIVE_SALT = 'fluxer-voice-native-v1';

export const FLUXER_VOICE_STAGE_LINK_SHARE_DEFAULT = 0.25;
const FLUXER_VOICE_STAGE_LINK_SHARE_MIN = 0.01;
const FLUXER_VOICE_STAGE_LINK_SHARE_MAX = 1;

const FLUXER_VOICE_SALT_PATTERN = /^[\x20-\x7e]+$/u;

export const FLUXER_VOICE_DIRECT_PROBE_MS_MIN = 3000;
export const FLUXER_VOICE_DIRECT_PROBE_MS_MAX = 20000;
export const FLUXER_VOICE_DIRECT_PROBE_MS_DEFAULT = 8000;
export const FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_MIN = 1;
export const FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_MAX = 5;
export const FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT = 3;

export const FluxerVoiceNativePlatformSchema = z.enum(['windows', 'macos', 'linux']);

export const FluxerVoiceClientOsSchema = z.enum([...FluxerVoiceNativePlatformSchema.options, 'other']);

export type FluxerVoiceClientOs = z.infer<typeof FluxerVoiceClientOsSchema>;

const FluxerVoiceTargetIdsSchema = z.array(z.string().regex(/^\d{1,20}$/u)).max(FLUXER_VOICE_MAX_TARGETED_IDS);
const FluxerVoiceBasisPointsSchema = z.number().int().min(0).max(EXPERIMENT_BUCKET_RESOLUTION);
const FluxerVoiceSaltSchema = z.string().trim().min(1).max(64).regex(FLUXER_VOICE_SALT_PATTERN);
const FluxerVoiceRoomLimitSchema = z
	.number()
	.int()
	.min(FLUXER_VOICE_ROOM_LIMIT_MIN)
	.max(ROOM_CONNECTIONS_CEILING)
	.nullable()
	.optional();

const desktopNativeFields = {
	enabled: z.boolean().describe('Whether the desktop app can use its native voice engine on the Fluxer voice server'),
	platforms: z
		.array(FluxerVoiceNativePlatformSchema)
		.max(FluxerVoiceNativePlatformSchema.options.length)
		.describe('The desktop platforms that can use the native voice engine'),
	forced_user_ids: FluxerVoiceTargetIdsSchema.describe(
		'Users whose desktop app always uses the native voice engine on a listed platform',
	),
	user_basis_points: FluxerVoiceBasisPointsSchema.describe(
		'The share of other users, in basis points from 0 to 10000, whose desktop app uses the native voice engine',
	),
	user_salt: FluxerVoiceSaltSchema.describe(
		'The salt that places each user in or out of the native voice engine share, where a new salt picks a new set of users',
	),
};

const FluxerVoiceDesktopNativeConfigSchema = z.object({
	enabled: desktopNativeFields.enabled.default(false),
	platforms: desktopNativeFields.platforms.default([]),
	forced_user_ids: desktopNativeFields.forced_user_ids.default([]),
	user_basis_points: desktopNativeFields.user_basis_points.default(0),
	user_salt: desktopNativeFields.user_salt.default(DEFAULT_FLUXER_VOICE_NATIVE_SALT),
});

const fluxerVoiceConfigFields = {
	enabled: z
		.boolean()
		.describe(
			'Whether new calls can start on the Fluxer voice server, where a call already on it stays there until everyone has left',
		),
	config_version: z.number().int().min(0),
	scope_guild_voice: z
		.boolean()
		.describe('Whether voice channels in the guilds of forced_guild_ids start on the Fluxer voice server'),
	scope_guild_voice_by_user: z
		.boolean()
		.describe(
			'Whether a guild voice channel starts on the Fluxer voice server when a forced user with a capable app is the first to join',
		),
	scope_dm: z
		.boolean()
		.describe(
			'Whether a direct message call starts on the Fluxer voice server when both people are forced users and the caller has a capable app',
		),
	scope_group_dm: z
		.boolean()
		.describe(
			'Whether a group direct message call starts on the Fluxer voice server when every member is a forced user and the caller has a capable app',
		),
	scope_p2p: z
		.boolean()
		.describe(
			'Whether a call that asks for peer-to-peer follows the other scopes and can start on the Fluxer voice server, end-to-end encrypted, where off keeps it on the older peer-to-peer path. With direct_enabled, two people on the desktop app who agreed to peer-to-peer then send their media directly to each other. A call with someone on the web always stays on the voice server, because browsers cannot open a direct path. The peer-to-peer experiment assignment still applies',
		),
	direct_enabled: z
		.boolean()
		.describe(
			'Kill switch for direct media on the Fluxer voice server. When on, a call with exactly two people on the desktop app who both agreed to peer-to-peer sends its media directly between them, still end-to-end encrypted, and moves back to the voice server without anyone doing anything when a third person joins, the direct path fails or the server moves the call. A call with someone on the web stays on the voice server and shows that it does. Turning it off moves every direct call back to the voice server at once and disconnects members of channels pinned to peer-to-peer. Needs scope_p2p, and the peer-to-peer experiment assignment still applies',
		),
	direct_mesh: z
		.boolean()
		.describe(
			'Whether voice channels pinned to peer-to-peer in guilds on the Fluxer voice server connect every member directly to every other member, up to the peer-to-peer participant cap, with only signalling and encryption keys going through the voice server. People on the web are refused with a request to join from the desktop app. Needs direct_enabled, and the peer-to-peer experiment assignment still applies',
		),
	direct_relay_only: z
		.boolean()
		.describe(
			'Whether every direct path uses only the relay (TURN) server, so neither person learns the IP address of the other. People can also turn this on for themselves in their privacy settings',
		),
	direct_probe_ms: z
		.number()
		.int()
		.min(FLUXER_VOICE_DIRECT_PROBE_MS_MIN)
		.max(FLUXER_VOICE_DIRECT_PROBE_MS_MAX)
		.describe(
			`How long, in milliseconds from ${FLUXER_VOICE_DIRECT_PROBE_MS_MIN} to ${FLUXER_VOICE_DIRECT_PROBE_MS_MAX}, a direct path may take to connect before the call stays on the voice server`,
		),
	direct_attempts_max: z
		.number()
		.int()
		.min(FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_MIN)
		.max(FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_MAX)
		.describe(
			`How many failed direct path attempts, from ${FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_MIN} to ${FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_MAX}, one call may make before it stays on the voice server`,
		),
	forced_guild_ids: FluxerVoiceTargetIdsSchema.describe(
		'Guilds whose voice channels start on the Fluxer voice server while scope_guild_voice is on',
	),
	excluded_guild_ids: FluxerVoiceTargetIdsSchema.describe(
		'Guilds that never start on the Fluxer voice server through forced_guild_ids, even when listed there',
	),
	forced_user_ids: FluxerVoiceTargetIdsSchema.describe('Users who always count as forced users'),
	forced_user_basis_points: FluxerVoiceBasisPointsSchema.describe(
		'The share of other users, in basis points from 0 to 10000, who count as forced users',
	),
	user_salt: FluxerVoiceSaltSchema.describe(
		'The salt that places each user in or out of the forced user share, where a new salt picks a new set of users',
	),
	excluded_user_ids: FluxerVoiceTargetIdsSchema.describe(
		'Users who never count as forced users, even when listed in forced_user_ids',
	),
	room_users_max: FluxerVoiceRoomLimitSchema.describe(
		'The most users in one room on the Fluxer voice server, or null for no limit beyond what its voice servers report',
	),
	room_connections_max: FluxerVoiceRoomLimitSchema.describe(
		'The most connections in one room on the Fluxer voice server, or null for no limit beyond what its voice servers report',
	),
	soundboard_enabled: z
		.boolean()
		.describe(
			'Whether the guild soundboard and join sounds are on inside the Fluxer voice server rollout: for guilds with the FLUXER_VOICE feature or in forced_guild_ids while scope_guild_voice is on, for forced users while a user scope is on, and for calls on the Fluxer voice server. Needs enabled. Everywhere else soundboards are hidden and refused, stored sounds are kept, and the old entrance sounds stay',
		),
	stage_link_share: z
		.number()
		.min(FLUXER_VOICE_STAGE_LINK_SHARE_MIN)
		.max(FLUXER_VOICE_STAGE_LINK_SHARE_MAX)
		.describe(
			'The share of a voice server egress budget, from 0.01 to 1, that its links to child servers of a stage may use, where a lower share spreads a large stage audience over more servers',
		),
};

export const FluxerVoiceConfigSchema = z.object({
	enabled: fluxerVoiceConfigFields.enabled.default(false),
	config_version: fluxerVoiceConfigFields.config_version.default(0),
	scope_guild_voice: fluxerVoiceConfigFields.scope_guild_voice.default(false),
	scope_guild_voice_by_user: fluxerVoiceConfigFields.scope_guild_voice_by_user.default(false),
	scope_dm: fluxerVoiceConfigFields.scope_dm.default(false),
	scope_group_dm: fluxerVoiceConfigFields.scope_group_dm.default(false),
	scope_p2p: fluxerVoiceConfigFields.scope_p2p.default(false),
	direct_enabled: fluxerVoiceConfigFields.direct_enabled.default(false),
	direct_mesh: fluxerVoiceConfigFields.direct_mesh.default(false),
	direct_relay_only: fluxerVoiceConfigFields.direct_relay_only.default(false),
	direct_probe_ms: fluxerVoiceConfigFields.direct_probe_ms.default(FLUXER_VOICE_DIRECT_PROBE_MS_DEFAULT),
	direct_attempts_max: fluxerVoiceConfigFields.direct_attempts_max.default(FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT),
	forced_guild_ids: fluxerVoiceConfigFields.forced_guild_ids.default([]),
	excluded_guild_ids: fluxerVoiceConfigFields.excluded_guild_ids.default([]),
	forced_user_ids: fluxerVoiceConfigFields.forced_user_ids.default([]),
	forced_user_basis_points: fluxerVoiceConfigFields.forced_user_basis_points.default(0),
	user_salt: fluxerVoiceConfigFields.user_salt.default(DEFAULT_FLUXER_VOICE_USER_SALT),
	excluded_user_ids: fluxerVoiceConfigFields.excluded_user_ids.default([]),
	room_users_max: fluxerVoiceConfigFields.room_users_max,
	room_connections_max: fluxerVoiceConfigFields.room_connections_max,
	soundboard_enabled: fluxerVoiceConfigFields.soundboard_enabled.default(false),
	stage_link_share: fluxerVoiceConfigFields.stage_link_share.default(FLUXER_VOICE_STAGE_LINK_SHARE_DEFAULT),
	desktop_native: FluxerVoiceDesktopNativeConfigSchema.prefault({}),
});

export type FluxerVoiceConfig = z.infer<typeof FluxerVoiceConfigSchema>;

export const DEFAULT_FLUXER_VOICE_CONFIG: FluxerVoiceConfig = FluxerVoiceConfigSchema.parse({});

export const FluxerVoiceConfigUpdateRequest = z
	.object({...fluxerVoiceConfigFields, desktop_native: z.object(desktopNativeFields).partial()})
	.omit({config_version: true})
	.partial()
	.register(schemaMetadata, {preserveNullFields: true});

export type FluxerVoiceConfigUpdateRequest = z.infer<typeof FluxerVoiceConfigUpdateRequest>;

export const FluxerVoiceConfigResponse = FluxerVoiceConfigSchema;

export type FluxerVoiceConfigResponse = z.infer<typeof FluxerVoiceConfigResponse>;

export const FluxerVoiceAssignmentResponse = z.object({
	enabled: z
		.boolean()
		.describe('Whether the fluxer_voice experiment is on, so the client asks the gateway for stage voice states'),
	soundboard: z
		.boolean()
		.default(false)
		.describe(
			'Whether the soundboard and join sounds are on for this user as a forced user of the fluxer_voice experiment',
		),
});

export type FluxerVoiceAssignmentResponse = z.infer<typeof FluxerVoiceAssignmentResponse>;

export function resolveFluxerVoiceAssignment(
	config: FluxerVoiceConfig,
	userId: string,
): FluxerVoiceAssignmentResponse | undefined {
	return config.enabled
		? {
				enabled: true,
				soundboard: isSoundboardUser(config, userId),
			}
		: undefined;
}

export function isDirectOn(config: FluxerVoiceConfig): boolean {
	return config.enabled && config.scope_p2p && config.direct_enabled;
}

export function isDirectMeshOn(config: FluxerVoiceConfig): boolean {
	return isDirectOn(config) && config.direct_mesh;
}

export function isSoundboardOn(config: FluxerVoiceConfig): boolean {
	return config.enabled && config.soundboard_enabled;
}

export function isSoundboardGuild(config: FluxerVoiceConfig, guildId: string, features: ReadonlySet<string>): boolean {
	if (!isSoundboardOn(config)) return false;
	if (features.has(GuildFeatures.FLUXER_VOICE)) return true;
	return config.scope_guild_voice && isForcedGuild(config, guildId);
}

export function isSoundboardUser(config: FluxerVoiceConfig, userId: string): boolean {
	if (!isSoundboardOn(config)) return false;
	if (!config.scope_guild_voice_by_user && !config.scope_dm && !config.scope_group_dm) return false;
	return isForcedUser(config, userId);
}

export function soundboardGuildIds(config: FluxerVoiceConfig): Array<string> {
	if (!isSoundboardOn(config) || !config.scope_guild_voice) return [];
	return config.forced_guild_ids.filter((guildId) => !isExcludedGuild(config, guildId));
}

export function meshGuildIds(config: FluxerVoiceConfig): Array<string> {
	if (!isDirectMeshOn(config) || !config.scope_guild_voice) return [];
	return config.forced_guild_ids.filter((guildId) => !isExcludedGuild(config, guildId));
}

export function isExcludedGuild(config: FluxerVoiceConfig, guildId: string): boolean {
	return config.excluded_guild_ids.includes(guildId);
}

export function isForcedGuild(config: FluxerVoiceConfig, guildId: string): boolean {
	if (isExcludedGuild(config, guildId)) return false;
	return config.forced_guild_ids.includes(guildId);
}

export function isExcludedUser(config: FluxerVoiceConfig, userId: string): boolean {
	return config.excluded_user_ids.includes(userId);
}

export function isForcedUser(config: FluxerVoiceConfig, userId: string): boolean {
	if (isExcludedUser(config, userId)) return false;
	if (config.forced_user_ids.includes(userId)) return true;
	return experimentBucket(userId, config.user_salt) < config.forced_user_basis_points;
}

export function isNativeDesktopUser(config: FluxerVoiceConfig, userId: string, clientOs: FluxerVoiceClientOs): boolean {
	const native = config.desktop_native;
	if (!native.enabled) return false;
	if (clientOs === 'other' || !native.platforms.includes(clientOs)) return false;
	if (native.forced_user_ids.includes(userId)) return true;
	return experimentBucket(userId, native.user_salt) < native.user_basis_points;
}
