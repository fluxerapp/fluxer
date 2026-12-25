// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	centerZoomViewOn,
	clampZoomView,
	IDENTITY_ZOOM_VIEW,
	MIN_ZOOM,
	type ZoomView,
	zoomViewAt,
} from '@app/features/voice/components/voice_participant_tile/ScreenShareZoomMath';
import type React from 'react';
import {useCallback, useEffect, useRef, useState} from 'react';

export const ZOOM_UI_ATTRIBUTE = 'data-screen-share-zoom-ui';

const WHEEL_ZOOM_SPEED = 0.0015;
const PINCH_WHEEL_ZOOM_SPEED = 0.01;
const DRAG_THRESHOLD_PX = 4;
const LINE_HEIGHT_PX = 16;

interface UseScreenShareZoomOptions {
	tileRef: React.RefObject<HTMLElement | null>;
	enabled: boolean;
	resetKey: string;
}

export interface ScreenShareZoomController {
	view: ZoomView;
	isZoomed: boolean;
	isPanning: boolean;
	panelOpen: boolean;
	setPanelOpen: (open: boolean) => void;
	zoomToScale: (scale: number) => void;
	panToNormalized: (x: number, y: number) => void;
}

function isInsideZoomUi(target: EventTarget | null): boolean {
	return target instanceof Element && target.closest(`[${ZOOM_UI_ATTRIBUTE}]`) !== null;
}

export function useScreenShareZoom({tileRef, enabled, resetKey}: UseScreenShareZoomOptions): ScreenShareZoomController {
	const [view, setViewState] = useState<ZoomView>(IDENTITY_ZOOM_VIEW);
	const [panelOpen, setPanelOpen] = useState(false);
	const [isPanning, setIsPanning] = useState(false);
	const viewRef = useRef(view);
	const frameRef = useRef(0);

	// Pointer and wheel events outpace frames; render the heavy tile at most once per frame.
	const commit = useCallback((next: ZoomView) => {
		viewRef.current = next;
		if (frameRef.current !== 0) return;
		frameRef.current = requestAnimationFrame(() => {
			frameRef.current = 0;
			setViewState(viewRef.current);
		});
	}, []);

	useEffect(() => () => cancelAnimationFrame(frameRef.current), []);

	const getSize = useCallback(() => {
		const rect = tileRef.current?.getBoundingClientRect();
		return {width: rect?.width ?? 0, height: rect?.height ?? 0};
	}, [tileRef]);

	const reset = useCallback(() => {
		cancelAnimationFrame(frameRef.current);
		frameRef.current = 0;
		viewRef.current = IDENTITY_ZOOM_VIEW;
		setViewState(IDENTITY_ZOOM_VIEW);
		setPanelOpen(false);
	}, []);

	useEffect(() => {
		reset();
	}, [resetKey, reset]);

	useEffect(() => {
		if (!enabled) reset();
	}, [enabled, reset]);

	const zoomToScale = useCallback(
		(scale: number) => {
			const {width, height} = getSize();
			if (width === 0 || height === 0) return;
			commit(zoomViewAt(viewRef.current, scale, width / 2, height / 2, width, height));
		},
		[commit, getSize],
	);

	const panToNormalized = useCallback(
		(x: number, y: number) => {
			const {width, height} = getSize();
			if (width === 0 || height === 0) return;
			commit(centerZoomViewOn(viewRef.current, x, y, width, height));
		},
		[commit, getSize],
	);

	useEffect(() => {
		const tile = tileRef.current;
		if (!enabled || !tile) return;

		const handleWheel = (event: WheelEvent) => {
			if (isInsideZoomUi(event.target)) return;
			const rect = tile.getBoundingClientRect();
			if (rect.width === 0 || rect.height === 0) return;
			const current = viewRef.current;
			// Browsers report touchpad pinch as a wheel event with ctrlKey set.
			const speed = event.ctrlKey ? PINCH_WHEEL_ZOOM_SPEED : WHEEL_ZOOM_SPEED;
			const delta = event.deltaMode === 1 ? event.deltaY * LINE_HEIGHT_PX : event.deltaY;
			const nextScale = current.scale * Math.exp(-delta * speed);
			const next = zoomViewAt(
				current,
				nextScale,
				event.clientX - rect.left,
				event.clientY - rect.top,
				rect.width,
				rect.height,
			);
			if (next.scale === current.scale && next.x === current.x && next.y === current.y) {
				if (current.scale > MIN_ZOOM || delta > 0) return;
			}
			event.preventDefault();
			commit(next);
			setPanelOpen(true);
		};

		const pointers = new Map<number, {x: number; y: number}>();
		let dragOrigin: {x: number; y: number; view: ZoomView} | null = null;
		let pinchStart: {distance: number; scale: number} | null = null;
		let didMove = false;

		const getPinchDistance = () => {
			const [a, b] = [...pointers.values()];
			return Math.hypot(a.x - b.x, a.y - b.y);
		};

		const handlePointerDown = (event: PointerEvent) => {
			if (isInsideZoomUi(event.target)) return;
			if (event.pointerType === 'mouse' && event.button !== 0) return;
			pointers.set(event.pointerId, {x: event.clientX, y: event.clientY});
			didMove = false;
			if (pointers.size === 2) {
				pinchStart = {distance: getPinchDistance(), scale: viewRef.current.scale};
				dragOrigin = null;
				didMove = true;
			} else if (viewRef.current.scale > MIN_ZOOM) {
				dragOrigin = {x: event.clientX, y: event.clientY, view: viewRef.current};
			}
		};

		const handlePointerMove = (event: PointerEvent) => {
			if (!pointers.has(event.pointerId)) return;
			// The button was released outside the tile before a drag captured the pointer.
			if (event.pointerType === 'mouse' && event.buttons === 0) {
				handlePointerEnd(event);
				return;
			}
			pointers.set(event.pointerId, {x: event.clientX, y: event.clientY});
			const rect = tile.getBoundingClientRect();
			if (pointers.size === 2 && pinchStart && pinchStart.distance > 0) {
				const [a, b] = [...pointers.values()];
				const next = zoomViewAt(
					viewRef.current,
					pinchStart.scale * (getPinchDistance() / pinchStart.distance),
					(a.x + b.x) / 2 - rect.left,
					(a.y + b.y) / 2 - rect.top,
					rect.width,
					rect.height,
				);
				setIsPanning(true);
				commit(next);
				setPanelOpen(true);
				return;
			}
			if (!dragOrigin) return;
			const dx = event.clientX - dragOrigin.x;
			const dy = event.clientY - dragOrigin.y;
			if (!didMove && Math.hypot(dx, dy) < DRAG_THRESHOLD_PX) return;
			if (!didMove) tile.setPointerCapture(event.pointerId);
			didMove = true;
			setIsPanning(true);
			commit(
				clampZoomView(
					{scale: dragOrigin.view.scale, x: dragOrigin.view.x + dx, y: dragOrigin.view.y + dy},
					rect.width,
					rect.height,
				),
			);
		};

		const handlePointerEnd = (event: PointerEvent) => {
			pointers.delete(event.pointerId);
			if (pointers.size < 2) pinchStart = null;
			if (pointers.size === 0) {
				dragOrigin = null;
				setIsPanning(false);
			}
		};

		// Without this a drag or pinch would end in a click that toggles the focused stream.
		const handleClickCapture = (event: MouseEvent) => {
			if (!didMove) return;
			didMove = false;
			event.stopPropagation();
			event.preventDefault();
		};

		// Translation is in pixels, so keep the same content in view when the tile is resized.
		let lastSize = getSize();
		const resizeObserver = new ResizeObserver(() => {
			const {width, height} = getSize();
			const previous = lastSize;
			lastSize = {width, height};
			const current = viewRef.current;
			if (current.scale <= MIN_ZOOM || previous.width === 0 || previous.height === 0 || width === 0 || height === 0) {
				return;
			}
			commit(
				clampZoomView(
					{
						scale: current.scale,
						x: (current.x / previous.width) * width,
						y: (current.y / previous.height) * height,
					},
					width,
					height,
				),
			);
		});
		resizeObserver.observe(tile);

		tile.addEventListener('wheel', handleWheel, {passive: false});
		tile.addEventListener('pointerdown', handlePointerDown);
		tile.addEventListener('pointermove', handlePointerMove);
		tile.addEventListener('pointerup', handlePointerEnd);
		tile.addEventListener('pointercancel', handlePointerEnd);
		tile.addEventListener('click', handleClickCapture, true);
		return () => {
			resizeObserver.disconnect();
			tile.removeEventListener('wheel', handleWheel);
			tile.removeEventListener('pointerdown', handlePointerDown);
			tile.removeEventListener('pointermove', handlePointerMove);
			tile.removeEventListener('pointerup', handlePointerEnd);
			tile.removeEventListener('pointercancel', handlePointerEnd);
			tile.removeEventListener('click', handleClickCapture, true);
		};
	}, [commit, enabled, getSize, tileRef]);

	const isZoomed = view.scale > MIN_ZOOM;
	useEffect(() => {
		const tile = tileRef.current;
		if (!tile || !enabled) return;
		tile.style.cursor = isZoomed ? 'grab' : '';
		tile.style.touchAction = 'none';
		return () => {
			tile.style.cursor = '';
			tile.style.touchAction = '';
		};
	}, [enabled, tileRef, isZoomed]);

	return {view, isZoomed, isPanning, panelOpen, setPanelOpen, zoomToScale, panToNormalized};
}
