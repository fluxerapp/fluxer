// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceProcessingMode} from '../internal/MediaBridgeTypes';
import {type ApmConfig, NsMode, type VadThresholds} from '../media/core/ClientCoreBinding';
import {DEFAULT_MICROPHONE_PUBLISH_OPTIONS, type MicrophonePublishOptions} from '../media/FluxerVoiceMediaPump';
import type {NoiseStageFailure} from '../media/MediaPumpProtocol';
import {
	type FluxerVoiceCapture,
	fluxerVoiceCaptureChannels,
	sameFluxerVoiceApm,
	sameVadThresholds,
} from '../policy/CapturePolicy';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';

export interface FluxerVoiceCaptureSource {
	current(): FluxerVoiceCapture;
	subscribe(listener: () => void): () => void;
}

export interface FluxerVoiceCaptureProcessingPump {
	readonly native: boolean;
	setNoiseSuppression(mode: NsMode): void;
	setApmConfig(apm: ApmConfig): void;
	setVadThresholds(vad: VadThresholds): void;
	setInputGain(gain: number): void;
	setCaptureOsEffects(enabled: boolean): void;
	setMicrophoneProcessingMode(mode: VoiceProcessingMode): void;
	onNoiseStageFailed(listener: (stage: NoiseStageFailure, reason: string | null) => void): () => void;
	onNoiseSuppressionFallback(listener: (active: boolean) => void): () => void;
	onDeepFilterPending(listener: (pending: boolean) => void): () => void;
	onEnhancedNoiseAvailability(listener: (available: boolean) => void): () => void;
}

export interface FluxerVoiceCaptureProcessingHost {
	readonly onEnhancedNoiseFailed: (stage: NoiseStageFailure) => void;
	readonly onEnhancedNoiseAvailability: (available: boolean) => void;
	readonly onNoiseSuppressionFallback: (active: boolean) => void;
	readonly onDeepFilterPending: (pending: boolean) => void;
	readonly logger: VoiceClientLogger;
}

export class FluxerVoiceCaptureProcessing {
	private applied: FluxerVoiceCapture | null = null;
	private sentInputGain = 1;
	private disposed = false;
	private readonly unsubscribeNoiseStage: () => void;
	private readonly unsubscribeFallback: () => void;
	private readonly unsubscribePending: () => void;
	private readonly unsubscribeAvailability: () => void;

	constructor(
		private readonly pump: FluxerVoiceCaptureProcessingPump,
		private readonly host: FluxerVoiceCaptureProcessingHost,
	) {
		this.unsubscribeNoiseStage = pump.onNoiseStageFailed((stage, reason) => this.onNoiseStageFailed(stage, reason));
		this.unsubscribeFallback = pump.onNoiseSuppressionFallback((active) => this.onNoiseSuppressionFallback(active));
		this.unsubscribePending = pump.onDeepFilterPending((pending) => this.onDeepFilterPending(pending));
		this.unsubscribeAvailability = pump.native
			? pump.onEnhancedNoiseAvailability((available) => this.onEnhancedNoiseAvailability(available))
			: () => {};
	}

	publishOptions(capture: FluxerVoiceCapture): MicrophonePublishOptions {
		this.applied = capture;
		this.syncInputGain(capture.inputGain);
		this.pump.setCaptureOsEffects(capture.osAudioEffects);
		return {
			...DEFAULT_MICROPHONE_PUBLISH_OPTIONS,
			channels: fluxerVoiceCaptureChannels(capture),
			inputChannels: capture.inputChannels,
			processingMode: capture.processingMode,
			apm: capture.apm,
			noiseMode: capture.noiseMode,
			vad: capture.vad,
		};
	}

	apply(capture: FluxerVoiceCapture): void {
		if (this.disposed) {
			return;
		}
		const applied = this.applied;
		this.applied = capture;
		if (applied == null) {
			return;
		}
		if (applied.noiseMode !== capture.noiseMode) {
			this.pump.setNoiseSuppression(capture.noiseMode);
		}
		if (!sameFluxerVoiceApm(applied.apm, capture.apm)) {
			this.pump.setApmConfig(capture.apm);
		}
		if (!sameVadThresholds(applied.vad, capture.vad)) {
			this.pump.setVadThresholds(capture.vad);
		}
		if (applied.processingMode !== capture.processingMode) {
			this.pump.setMicrophoneProcessingMode(capture.processingMode);
		}
		this.syncInputGain(capture.inputGain);
		if (applied.osAudioEffects !== capture.osAudioEffects) {
			this.pump.setCaptureOsEffects(capture.osAudioEffects);
		}
	}

	private syncInputGain(gain: number): void {
		if (this.sentInputGain === gain) {
			return;
		}
		this.sentInputGain = gain;
		this.pump.setInputGain(gain);
	}

	dispose(): void {
		if (this.disposed) {
			return;
		}
		this.disposed = true;
		this.unsubscribeNoiseStage();
		this.unsubscribeFallback();
		this.unsubscribePending();
		this.unsubscribeAvailability();
		this.host.onNoiseSuppressionFallback(false);
		this.host.onDeepFilterPending(false);
	}

	private onEnhancedNoiseAvailability(available: boolean): void {
		if (!this.disposed) {
			this.host.onEnhancedNoiseAvailability(available);
		}
	}

	private onNoiseSuppressionFallback(active: boolean): void {
		if (!this.disposed) {
			this.host.onNoiseSuppressionFallback(active);
		}
	}

	private onDeepFilterPending(pending: boolean): void {
		if (!this.disposed) {
			this.host.onDeepFilterPending(pending);
		}
	}

	private onNoiseStageFailed(stage: NoiseStageFailure, reason: string | null): void {
		if (this.disposed || this.applied?.noiseMode !== NsMode.DEEP_FILTER) {
			return;
		}
		this.host.logger.warn('voice.fluxer_voice_deep_filter.failed', {stage, reason});
		this.host.onEnhancedNoiseFailed(stage);
	}
}
