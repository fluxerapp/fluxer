// SPDX-License-Identifier: AGPL-3.0-or-later

import {desktopModuleNameForAsset} from '@app/features/platform/utils/DesktopModuleAssetName';
import {
	ensureDesktopModuleForAsset,
	isDesktopModuleUnavailable,
} from '@app/features/platform/utils/DesktopModuleAssets';
import {safeReaction} from '@app/features/platform/utils/SafeReaction';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import type {FluxerVoiceCaptureSource, FluxerVoiceTargetOptions} from '@fluxer/voice_client/livekit';
import {type FluxerVoiceCapture, NsMode} from '@fluxer/voice_client/policy';
import {compareStructural, observable, runInAction} from 'mobx';

const DeepFilterModuleState = Object.freeze({
	PENDING: 'pending',
	READY: 'ready',
	UNAVAILABLE: 'unavailable',
} as const);

type DeepFilterModuleState = (typeof DeepFilterModuleState)[keyof typeof DeepFilterModuleState];

export interface FluxerVoiceDeepFilterModule {
	readonly capture: FluxerVoiceCaptureSource;
	readonly stop: () => void;
}

export function watchFluxerVoiceDeepFilterModule(
	assetUrl: string,
	capture: FluxerVoiceCaptureSource,
	logger: FluxerVoiceTargetOptions['logger'],
): FluxerVoiceDeepFilterModule | null {
	const moduleName = desktopModuleNameForAsset(assetUrl);
	if (moduleName === null) return null;
	const state = observable.box<DeepFilterModuleState>(DeepFilterModuleState.PENDING);
	let stopped = false;
	let pendingShown = false;
	const stopPending = safeReaction(
		() => capture.current().noiseMode === NsMode.DEEP_FILTER && state.get() === DeepFilterModuleState.PENDING,
		(pending) => {
			if (pending === pendingShown) return;
			pendingShown = pending;
			NoiseSuppressionAvailability.setDeepFilterPending(pending);
		},
		{fireImmediately: true},
	);
	const settle = (installed: boolean, error: unknown): void => {
		if (stopped) return;
		runInAction(() => state.set(installed ? DeepFilterModuleState.READY : DeepFilterModuleState.UNAVAILABLE));
		if (installed) return;
		logger.warn('voice.fluxer_voice_deep_filter.failed', {
			stage: 'module',
			reason: isDesktopModuleUnavailable(moduleName) ? 'unavailable' : 'request_failed',
			error,
		});
		NoiseSuppressionAvailability.markBackendFailed('deep_filter', 'assets', Date.now());
	};
	ensureDesktopModuleForAsset(assetUrl).then(
		(installed) => settle(installed, null),
		(error: unknown) => settle(false, error),
	);
	const current = (): FluxerVoiceCapture => {
		const resolved = capture.current();
		if (resolved.noiseMode !== NsMode.DEEP_FILTER || state.get() === DeepFilterModuleState.READY) return resolved;
		return {...resolved, noiseMode: NsMode.RNNOISE};
	};
	return {
		capture: {
			current,
			subscribe: (listener) => safeReaction(current, listener, {equals: compareStructural}),
		},
		stop: () => {
			if (stopped) return;
			stopped = true;
			stopPending();
			if (pendingShown) NoiseSuppressionAvailability.setDeepFilterPending(false);
		},
	};
}
