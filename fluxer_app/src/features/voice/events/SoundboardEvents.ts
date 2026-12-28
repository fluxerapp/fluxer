// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import SoundboardSounds, {type SoundboardSoundWire} from '@app/features/voice/state/SoundboardSounds';

interface GuildSoundboardSoundPayload extends SoundboardSoundWire {
	guild_id: string;
}

interface GuildSoundboardSoundDeletePayload {
	guild_id: string;
	sound_id: string;
}

interface GuildSoundboardSoundsPayload {
	guild_id: string;
	soundboard_sounds: ReadonlyArray<SoundboardSoundWire>;
}

export function handleGuildSoundboardSoundUpsert(
	data: GuildSoundboardSoundPayload,
	_context: GatewayHandlerContext,
): void {
	SoundboardSounds.handleSoundUpsert(data.guild_id, [data]);
}

export function handleGuildSoundboardSoundDelete(
	data: GuildSoundboardSoundDeletePayload,
	_context: GatewayHandlerContext,
): void {
	SoundboardSounds.handleSoundDelete(data.guild_id, data.sound_id);
}

export function handleGuildSoundboardSoundsUpdate(
	data: GuildSoundboardSoundsPayload,
	_context: GatewayHandlerContext,
): void {
	SoundboardSounds.handleSoundsUpdate(data.guild_id, data.soundboard_sounds);
}

export function handleSoundboardSounds(data: GuildSoundboardSoundsPayload, _context: GatewayHandlerContext): void {
	SoundboardSounds.handleSoundboardSounds(data.guild_id, data.soundboard_sounds);
}
