// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import {http} from '@app/features/platform/transport/RestTransport';
import {HttpError} from '@app/features/platform/types/EndpointError';
import UserGuildSettings from '@app/features/user/state/UserGuildSettings';
import SoundboardSendTokens from '@app/features/voice/state/SoundboardSendTokens';
import type {SoundboardSound, SoundboardSoundWire} from '@app/features/voice/state/SoundboardSounds';
import {soundboardSoundFromWire} from '@app/features/voice/state/SoundboardSounds';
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

const MS_PER_SECOND = 1000;

export class SoundboardCallBusyError extends Error {
	readonly retryAfterMs: number;

	constructor(retryAfterMs: number) {
		super('Too many soundboard sounds in this call');
		this.name = 'SoundboardCallBusyError';
		this.retryAfterMs = retryAfterMs;
	}
}

interface SoundboardRateLimit {
	readonly retryAfterMs: number;
	readonly shared: boolean;
}

function retryAfterMs(error: HttpError): number {
	const body = error.body;
	if (typeof body === 'object' && body !== null) {
		const retryAfter = (body as Record<string, unknown>).retry_after;
		if (typeof retryAfter === 'number' && Number.isFinite(retryAfter) && retryAfter >= 0) {
			return retryAfter * MS_PER_SECOND;
		}
	}
	const header = Number(error.responseHeaders['retry-after']);
	return Number.isFinite(header) && header >= 0 ? header * MS_PER_SECOND : 0;
}

function soundboardRateLimit(error: unknown): SoundboardRateLimit | null {
	if (!(error instanceof HttpError) || error.status !== 429) return null;
	return {retryAfterMs: retryAfterMs(error), shared: error.responseHeaders['x-ratelimit-scope'] === 'shared'};
}

export async function sendSoundboardSound(channelId: string, sound: SoundboardSound): Promise<void> {
	const sentAt = Date.now();
	const callBusyMs = SoundboardSendTokens.callBusyMs(channelId, sentAt);
	if (callBusyMs > 0) throw new SoundboardCallBusyError(callBusyMs);
	const epoch = SoundboardSendTokens.take(channelId, sentAt);
	if (epoch === null) return;
	try {
		await http.post(Endpoints.CHANNEL_SEND_SOUNDBOARD_SOUND(channelId), {
			body: {sound_id: sound.soundId, ...(sound.guildId ? {source_guild_id: sound.guildId} : {})},
		});
	} catch (error) {
		const rateLimit = soundboardRateLimit(error);
		if (rateLimit === null) {
			SoundboardSendTokens.refund(channelId, epoch, Date.now());
			throw error;
		}
		if (!rateLimit.shared) {
			SoundboardSendTokens.exhaust(channelId, epoch, Date.now(), rateLimit.retryAfterMs);
			return;
		}
		SoundboardSendTokens.markCallBusy(channelId, epoch, Date.now(), rateLimit.retryAfterMs);
		throw new SoundboardCallBusyError(rateLimit.retryAfterMs);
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
