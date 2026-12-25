// SPDX-License-Identifier: AGPL-3.0-or-later

import type {SoundboardSoundFormat} from '@fluxer/constants/src/SoundboardConstants';

export interface SoundboardDefaultSound {
	readonly sound_id: string;
	readonly name: string;
	readonly volume: number;
	readonly emoji_name: string | null;
	readonly format: SoundboardSoundFormat;
}

function defaultSound(soundId: number, name: string, emojiName: string): SoundboardDefaultSound {
	return Object.freeze({sound_id: soundId.toString(), name, volume: 1, emoji_name: emojiName, format: 'mp3'});
}

export const SOUNDBOARD_DEFAULT_SOUNDS: ReadonlyArray<SoundboardDefaultSound> = Object.freeze([
	defaultSound(1, 'Quack', '🦆'),
	defaultSound(2, 'Air horn', '📯'),
	defaultSound(3, 'Crickets', '🦗'),
	defaultSound(4, 'Golf clap', '⛳'),
	defaultSound(5, 'Sad trombone', '🎺'),
	defaultSound(6, 'Ba dum tss', '🥁'),
	defaultSound(7, 'Yay', '🙌'),
	defaultSound(8, 'Applause', '👏'),
	defaultSound(9, 'Drumroll', '🪘'),
	defaultSound(10, 'Record scratch', '💿'),
	defaultSound(11, 'Gasp', '😱'),
	defaultSound(12, 'Laugh track', '😂'),
	defaultSound(13, 'Boing', '🪀'),
	defaultSound(14, 'Ta-da', '🎉'),
]);
