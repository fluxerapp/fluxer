// SPDX-License-Identifier: AGPL-3.0-or-later

import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import type {VoiceNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionBackends';
import {resolveNoiseSuppressionBackend} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionSelection';
import {
	getActiveInputDeviceLabel,
	getActiveVoiceProcessingMode,
	resolveFluxerVoiceCaptureFromState,
	resolveVoiceProcessingFromStateForDeviceLabel,
} from '@app/features/voice/utils/VoiceProcessingProfile';
import {NsMode} from '@fluxer/voice_client/policy';

export interface NoiseSuppressionState {
	readonly mode: VoiceNoiseSuppressionBackend | NsMode;
	readonly fallback: string | null;
}

export function readNoiseSuppressionBackend(): VoiceNoiseSuppressionBackend {
	return resolveNoiseSuppressionBackend(VoiceSettings.getNoiseSuppressionBackend());
}

export function readRequestedNoiseSuppressionBackend(): VoiceNoiseSuppressionBackend {
	const mode = getActiveVoiceProcessingMode(VoiceSettings);
	if (mode === 'studio') return 'none';
	return resolveNoiseSuppressionBackend(mode === 'voice' ? null : VoiceSettings.getNoiseSuppressionBackend());
}

export function readEffectiveNoiseSuppressionBackend(): VoiceNoiseSuppressionBackend {
	return (
		NoiseSuppressionAvailability.runningBackend ??
		resolveVoiceProcessingFromStateForDeviceLabel(VoiceSettings, getActiveInputDeviceLabel(VoiceSettings))
			.noiseSuppressionBackend
	);
}

function deepFilterFallback(): string | null {
	if (NoiseSuppressionAvailability.nativeEnhancedNoise === false) return 'unavailable';
	if (NoiseSuppressionAvailability.failures.get('deep_filter')?.active === true) return 'failed';
	if (NoiseSuppressionAvailability.deepFilterSuspended) return 'suspended';
	return NoiseSuppressionAvailability.deepFilterPending ? 'loading' : null;
}

export function readNoiseSuppressionState(): NoiseSuppressionState {
	if (!isFluxerVoiceCaptureActive()) return {mode: readEffectiveNoiseSuppressionBackend(), fallback: null};
	const mode = resolveFluxerVoiceCaptureFromState(VoiceSettings).noiseMode;
	return {mode, fallback: mode === NsMode.DEEP_FILTER ? deepFilterFallback() : null};
}

export function readVoiceInputDiagnostics() {
	const profile = resolveVoiceProcessingFromStateForDeviceLabel(
		VoiceSettings,
		getActiveInputDeviceLabel(VoiceSettings),
	);
	const capture = NoiseSuppressionAvailability.captureSettings;
	const browserEchoCancellation =
		capture?.echoCancellation === undefined ? profile.echoCancellation : Boolean(capture.echoCancellation);
	const browserAutoGainControl = capture?.autoGainControl ?? profile.autoGainControl;
	const engineApm = profile.fluxerVoice?.apm;
	const noiseSuppression = readNoiseSuppressionState();
	return {
		echoCancellation: engineApm === undefined ? browserEchoCancellation : engineApm.aecEnabled,
		browserNoiseSuppression: capture?.noiseSuppression ?? profile.browserNoiseSuppression,
		autoGainControl: engineApm === undefined ? browserAutoGainControl : engineApm.agcEnabled,
		noiseSuppressionMode: noiseSuppression.mode,
		noiseSuppressionFallback: noiseSuppression.fallback,
		processingMode: profile.mode,
		voiceInputGraphUnavailable: NoiseSuppressionAvailability.voiceInputGraphUnavailable,
	};
}

export function readCaptureNoiseSuppressionBackend(track: MediaStreamTrack): 'standard' | 'none' {
	const actual = track.getSettings().noiseSuppression;
	if (actual !== undefined) return actual ? 'standard' : 'none';
	const constraint = track.getConstraints().noiseSuppression;
	const enabled = typeof constraint === 'object' ? (constraint.exact ?? constraint.ideal) : constraint;
	return enabled === true ? 'standard' : 'none';
}
