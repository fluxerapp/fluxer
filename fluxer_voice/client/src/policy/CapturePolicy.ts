// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ApmConfig, DEFAULT_VAD_THRESHOLDS, NsMode, type VadThresholds} from '../media/core/ClientCoreBinding';
import {clampInputGain} from '../media/InputGain';
import {isPumpInputChannels, type PumpCaptureProcessingStats, PumpInputChannels} from '../media/MediaPumpProtocol';

export type FluxerVoiceProcessingMode = 'voice' | 'studio' | 'custom';

export type FluxerVoiceInputChannels = PumpInputChannels;

export const DEFAULT_FLUXER_VOICE_INPUT_CHANNELS: FluxerVoiceInputChannels = PumpInputChannels.FIRST_TWO;

export const FLUXER_VOICE_INPUT_CHANNEL_PICKER_MIN_CHANNELS = 3;

export function isFluxerVoiceInputChannels(value: unknown): value is FluxerVoiceInputChannels {
	return isPumpInputChannels(value);
}

export const FLUXER_VOICE_NOISE_MODES: ReadonlyArray<NsMode> = Object.freeze([
	NsMode.DEEP_FILTER,
	NsMode.RNNOISE,
	NsMode.OFF,
]);

export const DEFAULT_FLUXER_VOICE_NOISE_MODE: NsMode = NsMode.DEEP_FILTER;

export function isFluxerVoiceNoiseMode(value: unknown): value is NsMode {
	return typeof value === 'string' && (FLUXER_VOICE_NOISE_MODES as ReadonlyArray<string>).includes(value);
}

export const FLUXER_VOICE_ACTIVITY_SLIDER_DEFAULT = 50;
const FLUXER_VOICE_ACTIVITY_SLIDER_MAX = 100;
const FLUXER_VOICE_ACTIVITY_PROBABILITY_PER_STEP = 0.005;

export function fluxerVoiceVadThresholds(activityThreshold: number | null): VadThresholds {
	if (activityThreshold === null || !Number.isFinite(activityThreshold)) {
		return DEFAULT_VAD_THRESHOLDS;
	}
	const slider = Math.min(FLUXER_VOICE_ACTIVITY_SLIDER_MAX, Math.max(0, activityThreshold));
	if (slider === FLUXER_VOICE_ACTIVITY_SLIDER_DEFAULT) {
		return DEFAULT_VAD_THRESHOLDS;
	}
	const shift = (slider - FLUXER_VOICE_ACTIVITY_SLIDER_DEFAULT) * FLUXER_VOICE_ACTIVITY_PROBABILITY_PER_STEP;
	return {on: DEFAULT_VAD_THRESHOLDS.on + shift, off: DEFAULT_VAD_THRESHOLDS.off + shift};
}

export function sameVadThresholds(left: VadThresholds, right: VadThresholds): boolean {
	return left.on === right.on && left.off === right.off;
}

export interface FluxerVoiceCaptureSettings {
	readonly mode: FluxerVoiceProcessingMode;
	readonly echoCancellation: boolean;
	readonly autoGainControl: boolean;
	readonly noiseMode: NsMode;
	readonly stereoPreferred: boolean;
	readonly inputGain: number;
	readonly osAudioEffects: boolean;
	readonly inputChannels: PumpInputChannels;
	readonly activityThreshold: number | null;
}

export interface FluxerVoiceCaptureConstraints {
	readonly echoCancellation: false;
	readonly noiseSuppression: false;
	readonly autoGainControl: false;
}

export interface FluxerVoiceCapture {
	readonly processingMode: FluxerVoiceProcessingMode;
	readonly constraints: FluxerVoiceCaptureConstraints;
	readonly apm: ApmConfig;
	readonly noiseMode: NsMode;
	readonly vad: VadThresholds;
	readonly stereoCapture: boolean;
	readonly inputGain: number;
	readonly osAudioEffects: boolean;
	readonly inputChannels: PumpInputChannels;
}

const BROWSER_PROCESSING_OFF: FluxerVoiceCaptureConstraints = Object.freeze({
	echoCancellation: false,
	noiseSuppression: false,
	autoGainControl: false,
});

export function isFluxerVoiceNoiseModeAvailable(mode: NsMode, stereoCapture: boolean): boolean {
	return mode === NsMode.OFF || !stereoCapture;
}

export function supportsFluxerVoiceStereoCapture(apm: ApmConfig): boolean {
	return !apm.aecEnabled && !apm.agcEnabled;
}

function resolveApm(settings: FluxerVoiceCaptureSettings): ApmConfig {
	switch (settings.mode) {
		case 'studio':
			return {aecEnabled: false, highPassEnabled: false, agcEnabled: false};
		case 'custom':
			return {
				aecEnabled: settings.echoCancellation,
				highPassEnabled: true,
				agcEnabled: settings.autoGainControl,
			};
		case 'voice':
			return {aecEnabled: true, highPassEnabled: true, agcEnabled: settings.autoGainControl};
	}
}

function requestedNoiseMode(settings: FluxerVoiceCaptureSettings): NsMode {
	switch (settings.mode) {
		case 'studio':
			return NsMode.OFF;
		case 'voice':
			return DEFAULT_FLUXER_VOICE_NOISE_MODE;
		case 'custom':
			return isFluxerVoiceNoiseMode(settings.noiseMode) ? settings.noiseMode : DEFAULT_FLUXER_VOICE_NOISE_MODE;
	}
}

export function resolveFluxerVoiceCapture(settings: FluxerVoiceCaptureSettings): FluxerVoiceCapture {
	const apm = resolveApm(settings);
	const stereoCapture = settings.mode !== 'voice' && settings.stereoPreferred && supportsFluxerVoiceStereoCapture(apm);
	const requested = requestedNoiseMode(settings);
	return {
		processingMode: settings.mode,
		constraints: BROWSER_PROCESSING_OFF,
		apm,
		noiseMode: isFluxerVoiceNoiseModeAvailable(requested, stereoCapture) ? requested : NsMode.OFF,
		vad: fluxerVoiceVadThresholds(settings.mode === 'custom' ? settings.activityThreshold : null),
		stereoCapture,
		inputGain: clampInputGain(settings.inputGain),
		osAudioEffects: settings.osAudioEffects,
		inputChannels: settings.inputChannels,
	};
}

const OS_PROCESSED_CAPTURE_MODES: ReadonlySet<string> = new Set([
	'windows_processed_default',
	'windows_processed_communications',
]);

export function captureOsNoiseSuppressionActive(capture: PumpCaptureProcessingStats | null): boolean {
	if (capture == null || !OS_PROCESSED_CAPTURE_MODES.has(capture.mode)) {
		return false;
	}
	return capture.osNoiseSuppression || capture.osDeepNoiseSuppression;
}

export function fluxerVoiceCaptureChannels(capture: FluxerVoiceCapture): number {
	return capture.stereoCapture ? 2 : 1;
}

export function sameFluxerVoiceApm(left: ApmConfig, right: ApmConfig): boolean {
	return (
		left.aecEnabled === right.aecEnabled &&
		left.highPassEnabled === right.highPassEnabled &&
		left.agcEnabled === right.agcEnabled
	);
}
