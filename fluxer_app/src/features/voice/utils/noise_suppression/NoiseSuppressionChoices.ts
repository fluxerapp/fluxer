// SPDX-License-Identifier: AGPL-3.0-or-later

import * as VoiceSettingsCommands from '@app/features/voice/commands/VoiceSettingsCommands';
import {expectedCaptureEngine} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {prefetchDeepFilterAssets} from '@app/features/voice/utils/noise_suppression/DeepFilter';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import {
	isNoiseSuppressionBackendSupported,
	isVoiceNoiseSuppressionBackend,
	VOICE_NOISE_SUPPRESSION_BACKENDS,
	type VoiceNoiseSuppressionBackend,
} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionBackends';
import {readNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionRuntime';
import {
	readNoiseSuppressionRuntimeCapabilities,
	supportsStereoCapture,
} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionSelection';
import {
	resolveFluxerVoiceCaptureFromState,
	resolveVoiceProcessingFromStateForDeviceLabel,
} from '@app/features/voice/utils/VoiceProcessingProfile';
import {
	FLUXER_VOICE_NOISE_MODES,
	isFluxerVoiceNoiseMode,
	isFluxerVoiceNoiseModeAvailable,
	NsMode,
} from '@fluxer/voice_client/policy';

export type NoiseSuppressionChoice = VoiceNoiseSuppressionBackend | NsMode;

function picksFluxerVoiceModes(): boolean {
	return expectedCaptureEngine() === 'fluxerVoice';
}

export function getNoiseSuppressionChoiceValues(): ReadonlyArray<NoiseSuppressionChoice> {
	if (picksFluxerVoiceModes()) return FLUXER_VOICE_NOISE_MODES;
	const capabilities = readNoiseSuppressionRuntimeCapabilities();
	if (NoiseSuppressionAvailability.nativeEnhancedNoise !== null) {
		return VOICE_NOISE_SUPPRESSION_BACKENDS.filter((backend) =>
			NoiseSuppressionAvailability.isNativeBackendSupported(backend),
		);
	}
	return VOICE_NOISE_SUPPRESSION_BACKENDS.filter((backend) =>
		isNoiseSuppressionBackendSupported(backend, capabilities),
	);
}

export function getSelectedNoiseSuppressionChoice(): NoiseSuppressionChoice {
	if (!picksFluxerVoiceModes()) return readNoiseSuppressionBackend();
	return resolveFluxerVoiceCaptureFromState(VoiceSettings).noiseMode;
}

export function isNoiseSuppressionChoiceDisabled(choice: NoiseSuppressionChoice): boolean {
	if (!picksFluxerVoiceModes() || !isFluxerVoiceNoiseMode(choice)) return false;
	if (choice === NsMode.DEEP_FILTER && NoiseSuppressionAvailability.nativeEnhancedNoise === false) return true;
	const {stereoCapture} = resolveFluxerVoiceCaptureFromState(VoiceSettings);
	return !isFluxerVoiceNoiseModeAvailable(choice, stereoCapture);
}

export function isNoiseSuppressionChoiceOff(choice: NoiseSuppressionChoice): boolean {
	return choice === 'none' || choice === NsMode.OFF;
}

export function isFluxerVoiceStereoNoiseLimitActive(): boolean {
	return picksFluxerVoiceModes() && resolveFluxerVoiceCaptureFromState(VoiceSettings).stereoCapture;
}

export function setNoiseSuppressionChoice(choice: NoiseSuppressionChoice): void {
	if (picksFluxerVoiceModes()) {
		if (!isFluxerVoiceNoiseMode(choice)) return;
		const before = resolveFluxerVoiceCaptureFromState(VoiceSettings).noiseMode;
		VoiceSettingsCommands.update({fluxerVoiceNoiseMode: choice});
		const after = resolveFluxerVoiceCaptureFromState(VoiceSettings).noiseMode;
		if (after === NsMode.DEEP_FILTER && before !== NsMode.DEEP_FILTER) {
			NoiseSuppressionAvailability.clearBackendFailure('deep_filter');
			NoiseSuppressionAvailability.resetDeepFilterSuspension();
		}
		return;
	}
	if (!isVoiceNoiseSuppressionBackend(choice)) return;
	NoiseSuppressionAvailability.clearBackendFailure(choice);
	VoiceSettingsCommands.update({noiseSuppressionBackend: choice});
	prefetchDeepFilterAssets();
}

export function isStereoMicrophoneChoiceAvailable(deviceLabel: string | null): boolean {
	return supportsStereoCapture(resolveVoiceProcessingFromStateForDeviceLabel(VoiceSettings, deviceLabel));
}

export function isStereoMicrophoneEnabled(): boolean {
	return VoiceSettings.getStereoMicrophone() === true;
}
