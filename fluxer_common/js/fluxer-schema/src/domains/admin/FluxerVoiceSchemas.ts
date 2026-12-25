// SPDX-License-Identifier: AGPL-3.0-or-later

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
			'Whether the guild soundboard and join sounds are on for every guild on both voice engines, where off keeps the old entrance sounds',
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
});

export type FluxerVoiceAssignmentResponse = z.infer<typeof FluxerVoiceAssignmentResponse>;

export function resolveFluxerVoiceAssignment(config: FluxerVoiceConfig): FluxerVoiceAssignmentResponse | undefined {
	return config.enabled ? {enabled: true} : undefined;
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
