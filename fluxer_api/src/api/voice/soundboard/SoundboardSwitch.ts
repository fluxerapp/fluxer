// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildID, type GuildID, type UserID} from '@app/api/BrandedTypes';
import type {GatewayVoiceStateEntry} from '@app/api/infrastructure/IGatewayService';
import {getGuildRepository, getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {SOUNDBOARD_DEFAULT_PERMISSIONS} from '@fluxer/constants/src/ChannelConstants';
import {AppNotFoundHandler} from '@fluxer/errors/src/domains/core/ErrorHandlers';
import {isSoundboardGuild, isSoundboardOn, isSoundboardUser} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';
import {createMiddleware} from 'hono/factory';

const GUILD_ID_PARAM_PATTERN = /^\d{1,20}$/u;

export async function isSoundboardEnabled(): Promise<boolean> {
	return isSoundboardOn(await getInstanceConfigRepository().getFluxerVoiceConfig());
}

async function isSoundboardGuildActive(guildId: GuildID, features: ReadonlySet<string>): Promise<boolean> {
	return isSoundboardGuild(await getInstanceConfigRepository().getFluxerVoiceConfig(), guildId.toString(), features);
}

export async function isSoundboardGuildIdActive(guildId: GuildID): Promise<boolean> {
	const guild = await getGuildRepository().findUnique(guildId);
	return guild !== null && (await isSoundboardGuildActive(guildId, guild.features));
}

async function isSoundboardUserActive(userId: UserID): Promise<boolean> {
	const config = await getInstanceConfigRepository().getFluxerVoiceConfig();
	if (!isSoundboardOn(config)) return false;
	if (isSoundboardUser(config, userId.toString())) return true;
	const guilds = await getGuildRepository().listUserGuilds(userId);
	return guilds.some((guild) => isSoundboardGuild(config, guild.id.toString(), guild.features));
}

export async function isSoundboardJoinSoundScopeActive(userId: UserID, guildId: GuildID | null): Promise<boolean> {
	return guildId === null ? isSoundboardUserActive(userId) : isSoundboardGuildIdActive(guildId);
}

export function isSoundboardCall(voiceStates: ReadonlyArray<GatewayVoiceStateEntry>): boolean {
	return voiceStates.length > 0 && voiceStates.every((state) => state.fluxerVoice);
}

export const SoundboardRouteGate = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (await isSoundboardEnabled()) return next();
	return AppNotFoundHandler(ctx);
});

export const SoundboardGuildGate = createMiddleware<HonoEnv>(async (ctx, next) => {
	const raw = ctx.req.param('guild_id');
	if (raw === undefined || !GUILD_ID_PARAM_PATTERN.test(raw)) return next();
	const guildId = createGuildID(BigInt(raw));
	const guild = await getGuildRepository().findUnique(guildId);
	if (guild === null || (await isSoundboardGuildActive(guildId, guild.features))) return next();
	return AppNotFoundHandler(ctx);
});

export const SoundboardUserGate = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (await isSoundboardUserActive(ctx.get('user').id)) return next();
	return AppNotFoundHandler(ctx);
});

export async function soundboardEveryonePermissions(): Promise<bigint> {
	return (await isSoundboardEnabled()) ? SOUNDBOARD_DEFAULT_PERMISSIONS : 0n;
}

export async function soundboardPermissionMask(mask: bigint): Promise<bigint> {
	return (await isSoundboardEnabled()) ? mask : mask & ~SOUNDBOARD_DEFAULT_PERMISSIONS;
}
