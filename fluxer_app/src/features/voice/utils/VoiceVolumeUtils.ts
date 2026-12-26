// SPDX-License-Identifier: AGPL-3.0-or-later

export const VOICE_VOLUME_MAX_PERCENT = 200;
const FLUXER_VOICE_VOLUME_MAX_PERCENT = 800;
const VOICE_VOLUME_MAX_GAIN = 4;
const FLUXER_VOICE_VOLUME_MAX_GAIN = 8;
export const VOICE_TRACK_MAX_TOTAL_GAIN = 12;
const UNITY_GAIN_PERCENT = 100;
const QUIET_RANGE_EXPONENT = 3;
const LEGACY_QUIET_RANGE_DECADES = 1.2;
const SOUNDBOARD_SOUND_MAX_GAIN = 3;

function clampPercent(value: number, maxPercent: number): number {
	if (!Number.isFinite(value)) {
		return UNITY_GAIN_PERCENT;
	}
	return Math.max(0, Math.min(maxPercent, value));
}

export function clampVoiceVolumePercent(value: number): number {
	return clampPercent(value, VOICE_VOLUME_MAX_PERCENT);
}

export function voiceVolumeMaxPercent(isFluxerVoice: boolean): number {
	return isFluxerVoice ? FLUXER_VOICE_VOLUME_MAX_PERCENT : VOICE_VOLUME_MAX_PERCENT;
}

export function clampStoredRemoteVoiceVolumePercent(value: number): number {
	return clampPercent(value, FLUXER_VOICE_VOLUME_MAX_PERCENT);
}

export function clampRemoteVoiceVolumePercent(value: number, isFluxerVoice: boolean): number {
	return clampPercent(value, voiceVolumeMaxPercent(isFluxerVoice));
}

export function clampVoicePan(value: number): number {
	if (!Number.isFinite(value)) {
		return 0;
	}
	return Math.max(-1, Math.min(1, value));
}

export function inputVoiceVolumePercentToGain(value: number): number {
	return boostedVoiceVolumePercentToTrackVolume(clampVoiceVolumePercent(value));
}

export function boostedVoiceVolumePercentToTrackVolume(value: number): number {
	const clamped = clampStoredRemoteVoiceVolumePercent(value);
	if (clamped === 0) {
		return 0;
	}
	if (clamped <= UNITY_GAIN_PERCENT) {
		return (clamped / UNITY_GAIN_PERCENT) ** QUIET_RANGE_EXPONENT;
	}
	if (clamped <= VOICE_VOLUME_MAX_PERCENT) {
		return VOICE_VOLUME_MAX_GAIN ** ((clamped - UNITY_GAIN_PERCENT) / (VOICE_VOLUME_MAX_PERCENT - UNITY_GAIN_PERCENT));
	}
	return (
		VOICE_VOLUME_MAX_GAIN *
		(FLUXER_VOICE_VOLUME_MAX_GAIN / VOICE_VOLUME_MAX_GAIN) **
			((clamped - VOICE_VOLUME_MAX_PERCENT) / (FLUXER_VOICE_VOLUME_MAX_PERCENT - VOICE_VOLUME_MAX_PERCENT))
	);
}

export function composeVoiceVolumeGain(...volumePercents: Array<number>): number {
	return volumePercents.reduce((gain, percent) => gain * boostedVoiceVolumePercentToTrackVolume(percent), 1);
}

export function soundboardSoundGain(
	soundVolume: number,
	soundboardVolumePercent: number,
	outputPercent: number,
	masterPercent: number,
): number {
	const sound = Number.isFinite(soundVolume) ? Math.max(0, Math.min(1, soundVolume)) : 1;
	const soundboard = Number.isFinite(soundboardVolumePercent)
		? Math.max(0, Math.min(100, soundboardVolumePercent))
		: 100;
	return Math.min(
		SOUNDBOARD_SOUND_MAX_GAIN,
		((sound * soundboard) / 100) *
			composeVoiceVolumeGain(clampVoiceVolumePercent(outputPercent), clampVoiceVolumePercent(masterPercent)),
	);
}

export function recalibrateStoredVoiceVolumePercent(value: number): number {
	if (!Number.isFinite(value) || value <= UNITY_GAIN_PERCENT) {
		return value;
	}
	return UNITY_GAIN_PERCENT;
}

export function recalibrateStoredVoiceVolumes<T extends Record<string, number>>(volumes: T): T {
	const entries = Object.entries(volumes);
	if (!entries.some(([, value]) => recalibrateStoredVoiceVolumePercent(value) !== value)) {
		return volumes;
	}
	return Object.fromEntries(entries.map(([key, value]) => [key, recalibrateStoredVoiceVolumePercent(value)])) as T;
}

export function cubicStoredVoiceVolumePercent(value: number): number {
	if (!Number.isFinite(value) || value <= 0 || value >= UNITY_GAIN_PERCENT) {
		return value;
	}
	const legacyGain = 10 ** (((value - UNITY_GAIN_PERCENT) / UNITY_GAIN_PERCENT) * LEGACY_QUIET_RANGE_DECADES);
	return Math.round(UNITY_GAIN_PERCENT * legacyGain ** (1 / QUIET_RANGE_EXPONENT));
}

export function cubicStoredVoiceVolumes<T extends Record<string, number>>(volumes: T): T {
	const entries = Object.entries(volumes);
	if (!entries.some(([, value]) => cubicStoredVoiceVolumePercent(value) !== value)) {
		return volumes;
	}
	return Object.fromEntries(entries.map(([key, value]) => [key, cubicStoredVoiceVolumePercent(value)])) as T;
}

export function clampVoiceTrackTotalGain(gain: number): number {
	if (!Number.isFinite(gain)) {
		return 1;
	}
	return Math.max(0, Math.min(VOICE_TRACK_MAX_TOTAL_GAIN, gain));
}
