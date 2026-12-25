// SPDX-License-Identifier: AGPL-3.0-or-later

export interface VideoCaptureDimensions {
	readonly width: number;
	readonly height: number;
}

export const MAX_VIDEO_FRAME_RATE = 120;

export const MAX_VIDEO_BITRATE_BPS = 100000000;

export const CAMERA_MAX_DIMENSIONS: VideoCaptureDimensions = Object.freeze({width: 1920, height: 1080});

export const SCREEN_SHARE_MAX_PIXELS = 8294400;

export const SCREEN_SHARE_MAX_EDGE = 5120;

export const SCREEN_SHARE_PRESET_MAX_DIMENSIONS: VideoCaptureDimensions = Object.freeze({
	width: 3840,
	height: 2160,
});

export function clampVideoFrameRate(frameRate: number): number {
	if (!Number.isFinite(frameRate)) {
		return MAX_VIDEO_FRAME_RATE;
	}
	if (frameRate <= 0) {
		return MAX_VIDEO_FRAME_RATE;
	}
	return Math.min(Math.floor(frameRate), MAX_VIDEO_FRAME_RATE);
}

function dimensionsArePositiveFinite(width: number, height: number): boolean {
	if (!Number.isFinite(width)) {
		return false;
	}
	if (!Number.isFinite(height)) {
		return false;
	}
	if (width <= 0) {
		return false;
	}
	return height > 0;
}

export function fitWithinPixelBudget(width: number, height: number): VideoCaptureDimensions {
	if (!dimensionsArePositiveFinite(width, height)) {
		return SCREEN_SHARE_PRESET_MAX_DIMENSIONS;
	}
	const areaScale = Math.sqrt(SCREEN_SHARE_MAX_PIXELS / (width * height));
	const edgeScale = Math.min(SCREEN_SHARE_MAX_EDGE / width, SCREEN_SHARE_MAX_EDGE / height);
	const scale = Math.min(1, areaScale, edgeScale);
	return {width: roundedEvenDimension(width * scale), height: roundedEvenDimension(height * scale)};
}

export function fitWithinDimensions(
	width: number,
	height: number,
	maximum: VideoCaptureDimensions,
): VideoCaptureDimensions {
	if (!dimensionsArePositiveFinite(width, height)) {
		return maximum;
	}
	const scale = Math.min(1, maximum.width / width, maximum.height / height);
	return {width: roundedEvenDimension(width * scale), height: roundedEvenDimension(height * scale)};
}

export interface VideoSizeLimit {
	readonly maxPixels: number | null;
	readonly maxLongEdge: number | null;
}

const SIZE_LIMIT_SCALE_STEPS: ReadonlyArray<readonly [number, number]> = [
	[1, 1],
	[3, 4],
	[1, 2],
	[3, 8],
	[1, 4],
	[3, 16],
	[1, 8],
	[3, 32],
	[1, 16],
];

export function fitWithinSizeLimit(width: number, height: number, limit: VideoSizeLimit): VideoCaptureDimensions {
	const {maxPixels, maxLongEdge} = limit;
	if (!dimensionsArePositiveFinite(width, height) || (maxPixels == null && maxLongEdge == null)) {
		return {width, height};
	}
	const pixels = width * height;
	const longEdge = Math.max(width, height);
	const [numerator, denominator] = SIZE_LIMIT_SCALE_STEPS.find(
		([top, bottom]) =>
			(maxPixels == null || pixels * top * top <= maxPixels * bottom * bottom) &&
			(maxLongEdge == null || longEdge * top <= maxLongEdge * bottom),
	) ?? [1, 16];
	if (numerator === denominator) {
		return {width, height};
	}
	return {
		width: toEvenDimension((width * numerator) / denominator),
		height: toEvenDimension((height * numerator) / denominator),
	};
}

function roundedEvenDimension(value: number): number {
	const rounded = Math.round(value);
	return Math.max(2, rounded - (rounded % 2));
}

function toEvenDimension(value: number): number {
	return Math.max(2, Math.floor(value / 2) * 2);
}
