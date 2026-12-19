// SPDX-License-Identifier: AGPL-3.0-or-later

export const MIN_ZOOM = 1;
export const MAX_ZOOM = 8;

export interface ZoomView {
	scale: number;
	x: number;
	y: number;
}

export const IDENTITY_ZOOM_VIEW: ZoomView = {scale: MIN_ZOOM, x: 0, y: 0};

function clamp(value: number, min: number, max: number): number {
	return Math.min(max, Math.max(min, value));
}

// Translation is applied to a top-left-origin element, so x/y are always in [size * (1 - scale), 0].
export function clampZoomView(view: ZoomView, width: number, height: number): ZoomView {
	const scale = clamp(view.scale, MIN_ZOOM, MAX_ZOOM);
	if (scale <= MIN_ZOOM) return IDENTITY_ZOOM_VIEW;
	return {
		scale,
		x: clamp(view.x, width * (1 - scale), 0),
		y: clamp(view.y, height * (1 - scale), 0),
	};
}

export function zoomViewAt(
	view: ZoomView,
	nextScale: number,
	anchorX: number,
	anchorY: number,
	width: number,
	height: number,
): ZoomView {
	const scale = clamp(nextScale, MIN_ZOOM, MAX_ZOOM);
	const ratio = scale / view.scale;
	return clampZoomView(
		{scale, x: anchorX - (anchorX - view.x) * ratio, y: anchorY - (anchorY - view.y) * ratio},
		width,
		height,
	);
}

export function centerZoomViewOn(
	view: ZoomView,
	normalizedX: number,
	normalizedY: number,
	width: number,
	height: number,
): ZoomView {
	return clampZoomView(
		{
			scale: view.scale,
			x: width / 2 - normalizedX * width * view.scale,
			y: height / 2 - normalizedY * height * view.scale,
		},
		width,
		height,
	);
}

export function getVisibleRegion(view: ZoomView, width: number, height: number) {
	return {
		left: width > 0 ? -view.x / (width * view.scale) : 0,
		top: height > 0 ? -view.y / (height * view.scale) : 0,
		width: 1 / view.scale,
		height: 1 / view.scale,
	};
}

export function getZoomTransform(view: ZoomView): string | undefined {
	if (view.scale <= MIN_ZOOM) return undefined;
	return `translate(${view.x}px, ${view.y}px) scale(${view.scale})`;
}
