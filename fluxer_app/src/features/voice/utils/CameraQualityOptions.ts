// SPDX-License-Identifier: AGPL-3.0-or-later

import {getCameraCaptureDimensions} from '@app/features/voice/engine/v2/VoiceEngineV2AppCameraResolutionPresets';
import type {CameraResolution} from '@app/features/voice/state/VoiceSettings';
import type {VideoQualityCaps} from '@app/features/voice/utils/VideoQualityCaps';

const CAMERA_RESOLUTIONS: ReadonlyArray<CameraResolution> = ['low', 'medium', 'high'];
const CAMERA_RESOLUTION_FALLBACK: CameraResolution = 'medium';

type CameraQualityLimit = 'premium' | 'instance';

interface CameraQualityState {
	options: ReadonlyArray<{value: CameraResolution; isDisabled: boolean}>;
	effective: CameraResolution;
	limit: CameraQualityLimit | null;
	highestAllowed: CameraResolution;
	saved: CameraResolution | null;
}

function capsAllowCameraResolution(caps: VideoQualityCaps, resolution: CameraResolution): boolean {
	return getCameraCaptureDimensions(resolution).height <= caps.cameraMaxHeight;
}

export function resolveEffectiveCameraResolution(stored: CameraResolution, caps: VideoQualityCaps): CameraResolution {
	return capsAllowCameraResolution(caps, stored) ? stored : CAMERA_RESOLUTION_FALLBACK;
}

export function resolveCameraQualityState(input: {
	stored: CameraResolution;
	caps: VideoQualityCaps;
	selfHosted: boolean;
}): CameraQualityState {
	const {stored, caps, selfHosted} = input;
	const options = CAMERA_RESOLUTIONS.map((value) => ({value, isDisabled: !capsAllowCameraResolution(caps, value)}));
	const effective = resolveEffectiveCameraResolution(stored, caps);
	const allowed = options.filter((option) => !option.isDisabled).map((option) => option.value);
	const highestAllowed = allowed[allowed.length - 1] ?? CAMERA_RESOLUTION_FALLBACK;
	const limitKind: CameraQualityLimit = selfHosted ? 'instance' : 'premium';
	return {
		options,
		effective,
		limit: options.some((option) => option.isDisabled) ? limitKind : null,
		highestAllowed,
		saved: effective === stored ? null : stored,
	};
}

export function resolveLiveKitCameraQualityState(input: {
	stored: CameraResolution;
	caps: VideoQualityCaps;
	selfHosted: boolean;
}): CameraQualityState {
	const {stored, caps, selfHosted} = input;
	const highAllowed = capsAllowCameraResolution(caps, 'high');
	const options: Array<{value: CameraResolution; isDisabled: boolean}> = [
		{value: 'low', isDisabled: false},
		{value: 'medium', isDisabled: false},
	];
	if (highAllowed || !selfHosted) options.push({value: 'high', isDisabled: !highAllowed});
	return {
		options,
		effective: stored,
		limit: null,
		highestAllowed: highAllowed ? 'high' : 'medium',
		saved: null,
	};
}
