// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	getNoiseSuppressionBackendDescriptor,
	type VoiceNoiseSuppressionBackend,
} from '@app/features/voice/utils/noise_suppression/NoiseSuppressionBackends';
import {makeAutoObservable} from 'mobx';

type DeepFilterAssetState = 'idle' | 'loading' | 'ready';

export type NoiseSuppressionFailureReason = 'assets' | 'model_encoding' | 'build' | 'runtime' | 'sample_rate';

type NoiseSuppressionFallback = 'loading' | 'failed';

interface NoiseSuppressionFailure {
	count: number;
	retryAtMs: number;
	reason: NoiseSuppressionFailureReason;
	active: boolean;
}

const FAILURE_BACKOFF_BASE_MS = 30_000;
const FAILURE_BACKOFF_MAX_MS = 15 * 60_000;

class NoiseSuppressionAvailability {
	deepFilterAssets: DeepFilterAssetState = 'idle';
	failures = new Map<VoiceNoiseSuppressionBackend, NoiseSuppressionFailure>();
	inputContextRate: number | null = null;
	voiceInputGraphUnavailable = false;
	runningBackend: VoiceNoiseSuppressionBackend | null = null;
	captureSettings: MediaTrackSettings | null = null;
	nativeEnhancedNoise: boolean | null = null;
	deepFilterSuspended = false;
	deepFilterPending = false;
	private deepFilterSuspendNoticed = false;
	private noiseOwner: object | null = null;
	private runtimeOwner: object | null = null;
	private listeners = new Set<() => void>();

	constructor() {
		makeAutoObservable<
			this,
			'listeners' | 'notifyListeners' | 'runtimeOwner' | 'noiseOwner' | 'deepFilterSuspendNoticed'
		>(
			this,
			{
				listeners: false,
				notifyListeners: false,
				runtimeOwner: false,
				noiseOwner: false,
				deepFilterSuspendNoticed: false,
			},
			{autoBind: true},
		);
	}

	subscribe(listener: () => void): () => void {
		this.listeners.add(listener);
		return () => {
			this.listeners.delete(listener);
		};
	}

	private notifyListeners(): void {
		for (const listener of [...this.listeners]) {
			listener();
		}
	}

	isNativeBackendSupported(backend: VoiceNoiseSuppressionBackend): boolean {
		return backend !== 'deep_filter' || this.nativeEnhancedNoise === true;
	}

	isBackendUsable(backend: VoiceNoiseSuppressionBackend): boolean {
		if (this.failures.get(backend)?.active) return false;
		if (this.nativeEnhancedNoise !== null) return this.isNativeBackendSupported(backend);
		const descriptor = getNoiseSuppressionBackendDescriptor(backend);
		if (descriptor.engine === 'worklet' || descriptor.engine === 'deep_filter') {
			if (this.voiceInputGraphUnavailable) return false;
			const rates = descriptor.supportedSampleRates;
			if (this.inputContextRate !== null && rates !== null && !rates.includes(this.inputContextRate)) return false;
		}
		return backend !== 'deep_filter' || this.deepFilterAssets === 'ready';
	}

	resolveEffectiveBackend(requested: VoiceNoiseSuppressionBackend): VoiceNoiseSuppressionBackend {
		return this.isBackendUsable(requested) ? requested : 'standard';
	}

	getFallback(requested: VoiceNoiseSuppressionBackend): NoiseSuppressionFallback | null {
		if (this.failures.get(requested)?.active) return 'failed';
		if (this.nativeEnhancedNoise !== null) return this.isNativeBackendSupported(requested) ? null : 'failed';
		if (requested === 'deep_filter' && this.deepFilterAssets !== 'ready') return 'loading';
		if (!this.isBackendUsable(requested)) return 'failed';
		return null;
	}

	claimNoiseState(owner: object, nativeEnhancedNoise: boolean | null): void {
		this.noiseOwner = owner;
		if (this.nativeEnhancedNoise === nativeEnhancedNoise) return;
		this.nativeEnhancedNoise = nativeEnhancedNoise;
		this.notifyListeners();
	}

	settleNativeEnhancedNoise(owner: object, enhancedNoise: boolean): void {
		if (this.noiseOwner !== owner || this.nativeEnhancedNoise === null) return;
		if (this.nativeEnhancedNoise === enhancedNoise) return;
		this.nativeEnhancedNoise = enhancedNoise;
		this.notifyListeners();
	}

	releaseNoiseState(owner: object): void {
		if (this.noiseOwner !== owner) return;
		this.noiseOwner = null;
		this.resetDeepFilterSuspension();
		if (this.nativeEnhancedNoise === null) return;
		this.nativeEnhancedNoise = null;
		this.notifyListeners();
	}

	setVoiceInputRuntime(
		owner: object,
		backend: VoiceNoiseSuppressionBackend,
		captureSettings: MediaTrackSettings,
	): void {
		this.runtimeOwner = owner;
		this.runningBackend = backend;
		this.captureSettings = captureSettings;
	}

	clearVoiceInputRuntime(owner: object): void {
		if (this.runtimeOwner !== owner) return;
		this.runtimeOwner = null;
		this.runningBackend = null;
		this.captureSettings = null;
	}

	setDeepFilterSuspended(owner: object, suspended: boolean): boolean {
		if (this.noiseOwner !== owner) return false;
		return this.applyDeepFilterSuspended(suspended);
	}

	private applyDeepFilterSuspended(suspended: boolean): boolean {
		if (this.deepFilterSuspended === suspended) return false;
		this.deepFilterSuspended = suspended;
		const firstNotice = suspended && !this.deepFilterSuspendNoticed;
		if (firstNotice) this.deepFilterSuspendNoticed = true;
		this.notifyListeners();
		return firstNotice;
	}

	setDeepFilterPending(pending: boolean): void {
		if (this.deepFilterPending === pending) return;
		this.deepFilterPending = pending;
		this.notifyListeners();
	}

	resetDeepFilterSuspension(): void {
		this.deepFilterSuspendNoticed = false;
		this.applyDeepFilterSuspended(false);
	}

	setDeepFilterAssetState(state: DeepFilterAssetState): void {
		if (this.deepFilterAssets === state) return;
		this.deepFilterAssets = state;
		this.notifyListeners();
	}

	setInputContextRate(rate: number): void {
		if (this.inputContextRate === rate) return;
		this.inputContextRate = rate;
		this.notifyListeners();
	}

	setVoiceInputGraphUnavailable(unavailable: boolean): void {
		if (this.voiceInputGraphUnavailable === unavailable) return;
		this.voiceInputGraphUnavailable = unavailable;
		this.notifyListeners();
	}

	markBackendFailed(backend: VoiceNoiseSuppressionBackend, reason: NoiseSuppressionFailureReason, nowMs: number): void {
		const count = (this.failures.get(backend)?.count ?? 0) + 1;
		const backoffMs = Math.min(FAILURE_BACKOFF_BASE_MS * 2 ** (count - 1), FAILURE_BACKOFF_MAX_MS);
		this.failures.set(backend, {count, retryAtMs: nowMs + backoffMs, reason, active: true});
		this.notifyListeners();
	}

	clearBackendFailure(backend: VoiceNoiseSuppressionBackend): void {
		if (!this.failures.delete(backend)) return;
		this.notifyListeners();
	}

	releaseExpiredFailures(nowMs: number): void {
		let changed = false;
		for (const [backend, failure] of this.failures) {
			if (!failure.active || failure.retryAtMs > nowMs) continue;
			this.failures.set(backend, {...failure, active: false});
			changed = true;
		}
		if (changed) this.notifyListeners();
	}
}

export default new NoiseSuppressionAvailability();
