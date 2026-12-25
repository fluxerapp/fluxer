// SPDX-License-Identifier: AGPL-3.0-or-later

export const VOICE_AUDIO_SAMPLE_RATE_HZ = 48_000;

export const VoiceAudioSampleFormat = Object.freeze({
	F32_PLANAR: 'f32-planar',
} as const);

export type VoiceAudioSampleFormat = (typeof VoiceAudioSampleFormat)[keyof typeof VoiceAudioSampleFormat];
