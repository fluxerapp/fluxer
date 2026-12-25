// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import {mapGuildSoundboardSoundsToGatewayResponse, mapSoundboardAvailabilityChanges} from '@app/api/guild/GuildModel';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import {resolveGuildSoundboardSlots} from '@app/api/guild/services/content/ExpressionHelpers';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import type {LimitConfigService} from '@app/api/limits/LimitConfigService';
import {isSoundboardEnabled} from '@app/api/voice/soundboard/SoundboardSwitch';

export interface SoundboardSlotsDeps {
	limits: Pick<LimitConfigService, 'getConfigSnapshot'>;
	guilds: Pick<GuildRepository, 'listSoundboardSounds'>;
	gateway: Pick<IGatewayService, 'dispatchGuild'>;
}

export async function dispatchSoundboardSlotsChange(
	deps: Omit<SoundboardSlotsDeps, 'limits'>,
	params: {guildId: GuildID; beforeSlots: number; afterSlots: number},
): Promise<boolean> {
	const {guildId, beforeSlots, afterSlots} = params;
	if (beforeSlots === afterSlots) return false;
	if (!(await isSoundboardEnabled())) return false;
	const sounds = await deps.guilds.listSoundboardSounds(guildId);
	const changed = mapSoundboardAvailabilityChanges({before: sounds, beforeSlots, after: sounds, afterSlots});
	if (changed.length === 0) return false;
	await deps.gateway.dispatchGuild({
		guildId,
		event: 'GUILD_SOUNDBOARD_SOUNDS_UPDATE',
		data: {guild_id: guildId.toString(), soundboard_sounds: changed},
	});
	return true;
}

export async function resendGuildSoundboardSounds(
	deps: Omit<SoundboardSlotsDeps, 'limits'>,
	params: {guildId: GuildID; slots: number},
): Promise<boolean> {
	if (!(await isSoundboardEnabled())) return false;
	const sounds = await deps.guilds.listSoundboardSounds(params.guildId);
	if (sounds.length === 0) return false;
	await deps.gateway.dispatchGuild({
		guildId: params.guildId,
		event: 'GUILD_SOUNDBOARD_SOUNDS_UPDATE',
		data: {
			guild_id: params.guildId.toString(),
			soundboard_sounds: mapGuildSoundboardSoundsToGatewayResponse(sounds, params.slots),
		},
	});
	return true;
}

export async function resendSoundboardSlotsAfterFeatureChange(
	deps: SoundboardSlotsDeps,
	params: {guildId: GuildID; before: ReadonlySet<string>; after: ReadonlySet<string>},
): Promise<void> {
	const {guildId, before, after} = params;
	try {
		await dispatchSoundboardSlotsChange(deps, {
			guildId,
			beforeSlots: resolveGuildSoundboardSlots(deps.limits, before),
			afterSlots: resolveGuildSoundboardSlots(deps.limits, after),
		});
	} catch (error) {
		Logger.error(
			{error, guildId: guildId.toString()},
			'Failed to resend soundboard availability after a feature change',
		);
	}
}
