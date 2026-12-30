// SPDX-License-Identifier: AGPL-3.0-or-later

export const SOUNDBOARD_SOUND_MAX_BYTES = 512 * 1024;
export const SOUNDBOARD_SOUND_MAX_DURATION_MS = 5200;
export const SOUNDBOARD_SOUND_NAME_MIN_LENGTH = 2;
export const SOUNDBOARD_SOUND_NAME_MAX_LENGTH = 32;
export const SOUNDBOARD_SOUND_VOLUME_MIN = 0;
export const SOUNDBOARD_SOUND_VOLUME_MAX = 1;

export type SoundboardSoundFormat = 'mp3' | 'ogg';

export const SOUNDBOARD_SOUND_CONTENT_TYPES: Readonly<Record<SoundboardSoundFormat, string>> = Object.freeze({
	mp3: 'audio/mpeg',
	ogg: 'audio/ogg',
});

export const SOUNDBOARD_SOUND_VOLUME_DEFAULT = 1;

export const SOUNDBOARD_SOUND_SEND_BURST = 4;
export const SOUNDBOARD_SOUND_SEND_REFILL_MS = 1500;
export const SOUNDBOARD_SOUND_SEND_ARRIVAL_JITTER_MS = 250;

const SOUNDBOARD_SOUND_FORMAT_ALIASES: Readonly<Record<string, SoundboardSoundFormat>> = Object.freeze({
	mp3: 'mp3',
	mpeg: 'mp3',
	'audio/mpeg': 'mp3',
	'audio/mp3': 'mp3',
	ogg: 'ogg',
	oga: 'ogg',
	opus: 'ogg',
	vorbis: 'ogg',
	'audio/ogg': 'ogg',
	'audio/opus': 'ogg',
});

export function soundboardSoundFormatFromProbe(
	format: string | null | undefined,
	contentType: string | null | undefined,
): SoundboardSoundFormat | null {
	const candidates = [...(format ?? '').split(','), (contentType ?? '').split(';', 1)[0] ?? ''].map((value) =>
		value.trim().toLowerCase(),
	);
	for (const candidate of candidates) {
		const match = SOUNDBOARD_SOUND_FORMAT_ALIASES[candidate];
		if (match) return match;
	}
	return null;
}

export const VoiceChannelEffectAnimationTypes = {
	PREMIUM: 0,
	BASIC: 1,
} as const;

export const VOICE_CHANNEL_EFFECT_ANIMATION_ID_MAX = 20;
