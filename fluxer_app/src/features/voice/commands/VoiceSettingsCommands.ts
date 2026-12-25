// SPDX-License-Identifier: AGPL-3.0-or-later

import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import SoundboardPrefs from '@app/features/voice/state/SoundboardPrefs';
import type {VoiceSettingsUpdate} from '@app/features/voice/state/VoiceSettings';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {getActiveInputDeviceLabel, type VoiceProcessingMode} from '@app/features/voice/utils/VoiceProcessingProfile';
import type {FluxerVoiceInputChannels} from '@fluxer/voice_client/policy';

type VoiceSettingsPatch = VoiceSettingsUpdate;

interface VoiceSettingsUpdateOptions {
	refreshCameraBackground?: boolean;
}

const CAMERA_BACKGROUND_REFRESH_KEYS: Array<keyof VoiceSettingsPatch> = [
	'backgroundImageId',
	'backgroundImages',
	'backgroundBlurStrength',
];
const CAMERA_CAPTURE_REFRESH_KEYS: Array<keyof VoiceSettingsPatch> = ['cameraResolution', 'videoDeviceId'];
const SCREEN_SHARE_CODEC_NEGOTIATION_REFRESH_KEYS: Array<keyof VoiceSettingsPatch> = [
	'preferredScreenShareCodec',
	'screenShareAv1OptIn',
	'screenShareHevcOptIn',
	'screenShareEncoderMode',
];
function refreshCameraBackground(): void {
	VoiceRuntime.engine?.refreshCameraBackgroundFromSettings();
}

function refreshCameraCapture(): void {
	VoiceRuntime.engine?.refreshCameraCaptureFromSettings();
}

function refreshScreenShareCodecNegotiation(): void {
	VoiceRuntime.engine?.refreshScreenShareCodecNegotiationFromSettings();
}

function shouldRefreshCameraBackground(settings: VoiceSettingsPatch): boolean {
	return CAMERA_BACKGROUND_REFRESH_KEYS.some((key) => settings[key] !== undefined);
}

function shouldRefreshScreenShareCodecNegotiation(settings: VoiceSettingsPatch): boolean {
	return SCREEN_SHARE_CODEC_NEGOTIATION_REFRESH_KEYS.some((key) => settings[key] !== undefined);
}

function readCameraCaptureRefreshValues(): VoiceSettingsPatch {
	return {
		cameraResolution: VoiceSettings.cameraResolution,
		videoDeviceId: VoiceSettings.videoDeviceId,
	};
}

function shouldRefreshCameraCapture(
	settings: VoiceSettingsPatch,
	before: VoiceSettingsPatch,
	after: VoiceSettingsPatch,
): boolean {
	return CAMERA_CAPTURE_REFRESH_KEYS.some((key) => settings[key] !== undefined && before[key] !== after[key]);
}

function applyUpdatedVoiceSettings(settings: VoiceSettingsPatch, options: VoiceSettingsUpdateOptions = {}): void {
	const cameraCaptureBefore = readCameraCaptureRefreshValues();
	VoiceSettings.updateSettings(settings);
	if (settings.muteStreamAudio !== undefined) {
		VoiceRuntime.engine?.setScreenShareAudioMuted(settings.muteStreamAudio);
	}
	if (settings.outputVolume !== undefined) {
		if (VoiceRuntime.room) {
			VoiceRuntime.engine?.applyAllLocalAudioPreferences();
		}
	}
	if (options.refreshCameraBackground !== false && shouldRefreshCameraBackground(settings)) {
		refreshCameraBackground();
	}
	if (shouldRefreshCameraCapture(settings, cameraCaptureBefore, readCameraCaptureRefreshValues())) {
		refreshCameraCapture();
	}
	if (shouldRefreshScreenShareCodecNegotiation(settings)) {
		refreshScreenShareCodecNegotiation();
	}
}

export function setActiveInputVoiceProcessingMode(mode: VoiceProcessingMode): void {
	const label = getActiveInputDeviceLabel(VoiceSettings);
	if (label) {
		VoiceSettings.setVoiceProcessingModeForDeviceLabel(label, mode);
	} else {
		applyUpdatedVoiceSettings({voiceProcessingMode: mode});
	}
}

export function setActiveInputWindowsAudioEffects(enabled: boolean): void {
	const label = getActiveInputDeviceLabel(VoiceSettings);
	if (label) {
		VoiceSettings.setWindowsAudioEffectsForDeviceLabel(label, enabled);
	}
}

export function setActiveInputChannels(channels: FluxerVoiceInputChannels): void {
	const label = getActiveInputDeviceLabel(VoiceSettings);
	if (label) {
		VoiceSettings.setInputChannelsForDeviceLabel(label, channels);
	}
}

export function update(settings: VoiceSettingsPatch, options?: VoiceSettingsUpdateOptions): void {
	applyUpdatedVoiceSettings(settings, options);
}

export function resetToDefaults(): void {
	const cameraCaptureBefore = readCameraCaptureRefreshValues();
	VoiceSettings.resetToDefaults();
	SoundboardPrefs.resetListenerDefaults();
	VoiceRuntime.engine?.setScreenShareAudioMuted(VoiceSettings.muteStreamAudio);
	if (VoiceRuntime.room) {
		VoiceRuntime.engine?.applyAllLocalAudioPreferences();
	}
	refreshCameraBackground();
	const cameraCaptureAfter = readCameraCaptureRefreshValues();
	if (CAMERA_CAPTURE_REFRESH_KEYS.some((key) => cameraCaptureBefore[key] !== cameraCaptureAfter[key])) {
		refreshCameraCapture();
	}
	refreshScreenShareCodecNegotiation();
}
