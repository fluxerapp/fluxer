// SPDX-License-Identifier: AGPL-3.0-or-later

import {SOUNDBOARD_DEFAULT_SOUNDS, type SoundboardDefaultSound} from '@fluxer/constants/src/SoundboardDefaultSounds';
import type {SoundboardSoundResponse} from '@fluxer/schema/src/domains/guild/GuildSoundboardSchemas';

function mapDefaultSoundboardSound(sound: SoundboardDefaultSound): SoundboardSoundResponse {
	return {
		sound_id: sound.sound_id,
		name: sound.name,
		volume: sound.volume,
		emoji_id: null,
		emoji_name: sound.emoji_name,
		available: true,
	};
}

export function listDefaultSoundboardSounds(): Array<SoundboardSoundResponse> {
	return SOUNDBOARD_DEFAULT_SOUNDS.map(mapDefaultSoundboardSound);
}

export function findDefaultSoundboardSound(soundId: bigint): SoundboardDefaultSound | null {
	return SOUNDBOARD_DEFAULT_SOUNDS.find((sound) => sound.sound_id === soundId.toString()) ?? null;
}
