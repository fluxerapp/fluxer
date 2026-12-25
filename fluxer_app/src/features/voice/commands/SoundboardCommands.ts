// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {http} from '@app/features/platform/transport/RestTransport';
import UserGuildSettings from '@app/features/user/state/UserGuildSettings';
import SoundboardCooldowns, {soundboardSendRetryAfterMs} from '@app/features/voice/state/SoundboardCooldowns';
import type {SoundboardSound, SoundboardSoundWire} from '@app/features/voice/state/SoundboardSounds';
import {soundboardSoundFromWire} from '@app/features/voice/state/SoundboardSounds';
import {SOUNDBOARD_SOUND_SEND_INTERVAL_MS} from '@fluxer/constants/src/SoundboardConstants';
import type {GuildSoundboardSoundListResponse} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';
import type {JoinSound} from '@fluxer/schema/src/domains/user/JoinSoundSchemas';

interface GuildSoundboardSoundFields {
	name: string;
	volume: number;
	emoji_id: string | null;
	emoji_name: string | null;
}

export interface GuildSoundboardSoundWithUser extends SoundboardSound {
	readonly creator: GuildSoundboardSoundListResponse['items'][number]['user'] | null;
}

export async function sendSoundboardSound(channelId: string, sound: SoundboardSound): Promise<void> {
	const sentAt = Date.now();
	if (SoundboardCooldowns.isCoolingDown(channelId, sentAt)) return;
	const cooldown = SoundboardCooldowns.start(channelId, sentAt, SOUNDBOARD_SOUND_SEND_INTERVAL_MS);
	try {
		await http.post(Endpoints.CHANNEL_SEND_SOUNDBOARD_SOUND(channelId), {
			body: {sound_id: sound.soundId, ...(sound.guildId ? {source_guild_id: sound.guildId} : {})},
		});
	} catch (error) {
		const retryAfterMs = soundboardSendRetryAfterMs(error);
		if (retryAfterMs === null) {
			SoundboardCooldowns.release(channelId, cooldown);
			throw error;
		}
		SoundboardCooldowns.extend(channelId, cooldown, Date.now(), retryAfterMs);
	}
}

export async function sendCustomCallSound(channelId: string): Promise<void> {
	await http.post(Endpoints.CHANNEL_CUSTOM_CALL_SOUNDS(channelId), {body: {}});
}

export async function setJoinSound(guildId: string | null, joinSound: JoinSound | null): Promise<void> {
	await http.patch(guildId === null ? Endpoints.USER_GUILD_SETTINGS_ME : Endpoints.USER_GUILD_SETTINGS(guildId), {
		body: {join_sound: joinSound},
	});
	UserGuildSettings.updateGuildSettings(guildId, {join_sound: joinSound});
}

export async function listGuildSounds(guildId: string): Promise<ReadonlyArray<GuildSoundboardSoundWithUser>> {
	const response = await http.get<GuildSoundboardSoundListResponse>(Endpoints.GUILD_SOUNDBOARD_SOUNDS(guildId));
	return response.body.items.map((wire) => ({
		...soundboardSoundFromWire(wire as SoundboardSoundWire, guildId),
		creator: wire.user ?? null,
	}));
}

export async function createGuildSound(
	guildId: string,
	request: GuildSoundboardSoundFields & {sound: string},
): Promise<void> {
	await http.post(Endpoints.GUILD_SOUNDBOARD_SOUNDS(guildId), {body: request});
}

export async function updateGuildSound(
	guildId: string,
	soundId: string,
	request: Partial<GuildSoundboardSoundFields>,
): Promise<void> {
	await http.patch(Endpoints.GUILD_SOUNDBOARD_SOUND(guildId, soundId), {body: request});
}

export async function deleteGuildSound(guildId: string, soundId: string): Promise<void> {
	await http.delete(Endpoints.GUILD_SOUNDBOARD_SOUND(guildId, soundId));
}
