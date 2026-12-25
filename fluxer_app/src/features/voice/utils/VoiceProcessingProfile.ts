// SPDX-License-Identifier: AGPL-3.0-or-later

import {isFluxerVoiceCaptureActive} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCapture';
import VoiceDevicePermissionState from '@app/features/voice/engine/VoiceDevicePermissionState';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import type VoiceSettings from '@app/features/voice/state/VoiceSettings';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import {
	getNoiseSuppressionBackendDescriptor,
	type VoiceNoiseSuppressionBackend,
} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionBackends';
import {
	resolveNoiseSuppressionBackend,
	resolveStereoCapture,
} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionSelection';
import {resolveEffectiveDeviceId} from '@app/features/voice/utils/VoiceDeviceManager';
import {inputVoiceVolumePercentToGain} from '@app/features/voice/utils/VoiceVolumeUtils';
import {
	DEFAULT_FLUXER_VOICE_INPUT_CHANNELS,
	DEFAULT_FLUXER_VOICE_NOISE_MODE,
	type FluxerVoiceCapture,
	type FluxerVoiceInputChannels,
	type NsMode,
	resolveFluxerVoiceCapture,
} from '@fluxer/voice_client/policy';

export type VoiceProcessingMode = 'voice' | 'studio' | 'custom';

export interface VoiceProcessingSettingsLike {
	voiceProcessingMode: VoiceProcessingMode;
	echoCancellation: boolean;
	autoGainControl: boolean;
}

export interface ResolvedVoiceProcessing {
	mode: VoiceProcessingMode;
	echoCancellation: boolean;
	browserNoiseSuppression: boolean;
	autoGainControl: boolean;
	deepFilter: boolean;
	contentHint: '' | 'speech' | 'music';
	noiseSuppressionBackend: VoiceNoiseSuppressionBackend;
	stereoCapture: boolean;
	fluxerVoice?: FluxerVoiceCapture;
}

export type VoiceCaptureEngine = 'livekit' | 'fluxerVoice';

export const DEFAULT_VOICE_PROCESSING_MODE: VoiceProcessingMode = 'voice';

const CONTENT_HINTS: Readonly<Record<VoiceProcessingMode, '' | 'speech' | 'music'>> = {
	voice: 'speech',
	studio: 'music',
	custom: '',
};

function resolveFluxerVoiceCaptureFor(
	settings: VoiceProcessingSettingsLike,
	noiseMode: NsMode,
	stereoPreferred: boolean,
	osAudioEffects: boolean,
	inputChannels: FluxerVoiceInputChannels,
	inputGain = 1,
	activityThreshold: number | null = null,
): FluxerVoiceCapture {
	return resolveFluxerVoiceCapture({
		mode: settings.voiceProcessingMode,
		echoCancellation: settings.echoCancellation,
		autoGainControl: settings.autoGainControl,
		noiseMode,
		stereoPreferred,
		inputGain,
		osAudioEffects,
		inputChannels,
		activityThreshold,
	});
}

function resolveModeBackend(
	settings: VoiceProcessingSettingsLike,
	backend: VoiceNoiseSuppressionBackend,
): VoiceNoiseSuppressionBackend {
	return settings.voiceProcessingMode === 'voice'
		? NoiseSuppressionAvailability.resolveEffectiveBackend(resolveNoiseSuppressionBackend(null))
		: backend;
}

function resolveBaseVoiceProcessing(
	settings: VoiceProcessingSettingsLike,
	backend: VoiceNoiseSuppressionBackend,
	fluxerVoice: FluxerVoiceCapture | null,
): ResolvedVoiceProcessing {
	if (fluxerVoice !== null) {
		return {
			mode: settings.voiceProcessingMode,
			echoCancellation: fluxerVoice.constraints.echoCancellation,
			browserNoiseSuppression: fluxerVoice.constraints.noiseSuppression,
			autoGainControl: fluxerVoice.constraints.autoGainControl,
			deepFilter: false,
			contentHint: CONTENT_HINTS[settings.voiceProcessingMode],
			noiseSuppressionBackend: 'none',
			stereoCapture: fluxerVoice.stereoCapture,
			fluxerVoice,
		};
	}
	const effectiveBackend = resolveModeBackend(settings, backend);
	const noiseSuppression = {
		browserNoiseSuppression: getNoiseSuppressionBackendDescriptor(effectiveBackend).browserNoiseSuppression,
		deepFilter: effectiveBackend === 'deep_filter',
		noiseSuppressionBackend: effectiveBackend,
		stereoCapture: false,
	};
	switch (settings.voiceProcessingMode) {
		case 'studio':
			return {
				mode: 'studio',
				echoCancellation: false,
				browserNoiseSuppression: false,
				autoGainControl: false,
				deepFilter: false,
				contentHint: 'music',
				noiseSuppressionBackend: 'none',
				stereoCapture: false,
			};
		case 'custom':
			return {
				...noiseSuppression,
				mode: 'custom',
				echoCancellation: settings.echoCancellation,
				autoGainControl: settings.autoGainControl,
				contentHint: '',
			};
		default:
			return {
				...noiseSuppression,
				mode: 'voice',
				echoCancellation: true,
				autoGainControl: settings.autoGainControl,
				contentHint: 'speech',
			};
	}
}

export function resolveVoiceProcessing(
	settings: VoiceProcessingSettingsLike,
	backend: VoiceNoiseSuppressionBackend,
	stereoPreferred: boolean,
	engine: VoiceCaptureEngine = 'livekit',
	osAudioEffects = false,
	fluxerVoiceNoiseMode: NsMode = DEFAULT_FLUXER_VOICE_NOISE_MODE,
): ResolvedVoiceProcessing {
	if (engine === 'fluxerVoice') {
		return resolveBaseVoiceProcessing(
			settings,
			backend,
			resolveFluxerVoiceCaptureFor(
				settings,
				fluxerVoiceNoiseMode,
				stereoPreferred,
				osAudioEffects,
				DEFAULT_FLUXER_VOICE_INPUT_CHANNELS,
			),
		);
	}
	const profile = resolveBaseVoiceProcessing(settings, backend, null);
	return {...profile, stereoCapture: resolveStereoCapture(profile, stereoPreferred)};
}

export function resolveFluxerVoiceCaptureFromState(store: typeof VoiceSettings): FluxerVoiceCapture {
	const label = getActiveInputDeviceLabel(store);
	const {settings, stereoPreferred} = readVoiceProcessingInputs(
		store,
		store.getVoiceProcessingModeForDeviceLabel(label),
	);
	return resolveFluxerVoiceCaptureFor(
		settings,
		store.getFluxerVoiceNoiseMode(),
		stereoPreferred,
		store.getWindowsAudioEffectsForDeviceLabel(label),
		store.getInputChannelsForDeviceLabel(label),
		inputVoiceVolumePercentToGain(store.getInputVolume()),
		store.getVadAutoSensitivity() ? null : store.getVadThreshold(),
	);
}

export function resolveVoiceProcessingFromStateForDeviceLabel(
	store: typeof VoiceSettings,
	label: string | null | undefined,
): ResolvedVoiceProcessing {
	return resolveVoiceProcessingFromStateForMode(
		store,
		store.getVoiceProcessingModeForDeviceLabel(label),
		store.getWindowsAudioEffectsForDeviceLabel(label),
	);
}

function readVoiceProcessingInputs(store: typeof VoiceSettings, voiceProcessingMode: VoiceProcessingMode) {
	return {
		settings: {
			voiceProcessingMode,
			echoCancellation: store.echoCancellation,
			autoGainControl: store.autoGainControl,
		},
		backend: NoiseSuppressionAvailability.resolveEffectiveBackend(
			resolveNoiseSuppressionBackend(store.getNoiseSuppressionBackend()),
		),
		stereoPreferred: store.getStereoMicrophone() === true,
	};
}

function resolveVoiceProcessingFromStateForMode(
	store: typeof VoiceSettings,
	voiceProcessingMode: VoiceProcessingMode,
	osAudioEffects: boolean,
	engine: VoiceCaptureEngine = isFluxerVoiceCaptureActive() ? 'fluxerVoice' : 'livekit',
): ResolvedVoiceProcessing {
	const {settings, backend, stereoPreferred} = readVoiceProcessingInputs(store, voiceProcessingMode);
	if (engine === 'livekit') return resolveVoiceProcessing(settings, backend, stereoPreferred, engine, osAudioEffects);
	return resolveVoiceProcessing(
		settings,
		backend,
		stereoPreferred,
		engine,
		osAudioEffects,
		store.getFluxerVoiceNoiseMode(),
	);
}

export function getActiveInputDeviceLabel(store: typeof VoiceSettings): string | null {
	const {inputDevices} = VoiceDevicePermissionState.getState();
	const effectiveId = resolveEffectiveDeviceId(store.inputDeviceId, inputDevices);
	if (!effectiveId) return null;
	const device = inputDevices.find((d) => d.deviceId === effectiveId);
	return device?.label || null;
}

export function getActiveVoiceProcessingMode(store: typeof VoiceSettings): VoiceProcessingMode {
	return store.getVoiceProcessingModeForDeviceLabel(getActiveInputDeviceLabel(store));
}

export function buildRecordingAudioConstraints(
	store: typeof VoiceSettings,
	device: 'chosen' | 'default' = 'chosen',
): MediaTrackConstraints {
	const label = getActiveInputDeviceLabel(store);
	const profile = resolveVoiceProcessingFromStateForMode(
		store,
		store.getVoiceProcessingModeForDeviceLabel(label),
		store.getWindowsAudioEffectsForDeviceLabel(label),
		'livekit',
	);
	return {
		echoCancellation: profile.echoCancellation,
		noiseSuppression: profile.noiseSuppressionBackend !== 'none',
		autoGainControl: profile.autoGainControl,
		...(device === 'default' || store.inputDeviceId === 'default' ? {} : {deviceId: {exact: store.inputDeviceId}}),
	};
}

export interface RecordingStream {
	readonly stream: MediaStream;
	readonly fellBackToDefault: boolean;
}

export function isMissingDeviceError(error: unknown): boolean {
	return error instanceof Error && (error.name === 'OverconstrainedError' || error.name === 'NotFoundError');
}

export async function acquireRecordingStream(
	store: typeof VoiceSettings,
	getUserMedia: (constraints: MediaStreamConstraints) => Promise<MediaStream>,
): Promise<RecordingStream> {
	if (!isFluxerVoiceSwitchOn()) {
		return {stream: await getUserMedia({audio: buildRecordingAudioConstraints(store)}), fellBackToDefault: false};
	}
	try {
		return {stream: await getUserMedia({audio: buildRecordingAudioConstraints(store)}), fellBackToDefault: false};
	} catch (error) {
		if (store.inputDeviceId === 'default' || !isMissingDeviceError(error)) throw error;
		return {
			stream: await getUserMedia({audio: buildRecordingAudioConstraints(store, 'default')}),
			fellBackToDefault: true,
		};
	}
}

export function applyContentHintToTrack(track: MediaStreamTrack, hint: '' | 'speech' | 'music'): void {
	try {
		(
			track as MediaStreamTrack & {
				contentHint?: string;
			}
		).contentHint = hint;
	} catch {}
}
