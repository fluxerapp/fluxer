// SPDX-License-Identifier: AGPL-3.0-or-later

import {Slider} from '@app/features/ui/components/Slider';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import styles from '@app/features/voice/components/voice_participant_tile/ScreenShareZoomControl.module.css';
import {
	getVisibleRegion,
	MAX_ZOOM,
	MIN_ZOOM,
} from '@app/features/voice/components/voice_participant_tile/ScreenShareZoomMath';
import {useCallControlsLift} from '@app/features/voice/components/voice_participant_tile/useCallControlsLift';
import {
	type ScreenShareZoomController,
	ZOOM_UI_ATTRIBUTE,
} from '@app/features/voice/components/voice_participant_tile/useScreenShareZoom';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {MagnifyingGlassMinusIcon, MagnifyingGlassPlusIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import type React from 'react';
import {useCallback, useEffect, useLayoutEffect, useRef, useState} from 'react';

const ZOOM_BUTTON_STEP = 0.5;
const MINIMAP_REFRESH_MS = 100;
const PANEL_IDLE_CLOSE_MS = 3000;

const ZOOM_DESCRIPTOR = msg({
	message: 'Zoom',
	comment: 'Label of the button and panel that zoom into a focused screen share. Keep short.',
});
const ZOOM_IN_DESCRIPTOR = msg({
	message: 'Zoom in',
	comment: 'Accessible label of the button that increases the zoom of a focused screen share.',
});
const ZOOM_OUT_DESCRIPTOR = msg({
	message: 'Zoom out',
	comment: 'Accessible label of the button that decreases the zoom of a focused screen share.',
});
const ZOOM_LEVEL_DESCRIPTOR = msg({
	message: 'Zoom level',
	comment: 'Accessible label of the slider that sets the zoom of a focused screen share.',
});

interface ScreenShareZoomControlProps {
	controller: ScreenShareZoomController;
	tileRef: React.RefObject<HTMLElement | null>;
	videoRef: React.RefObject<HTMLVideoElement | null>;
}

interface ZoomPanelProps extends ScreenShareZoomControlProps {
	autoFocus: boolean;
	onCloseWithFocus: () => void;
}

function stopPropagation(event: React.SyntheticEvent) {
	event.stopPropagation();
}

function useMinimapCanvas(
	enabled: boolean,
	canvasRef: React.RefObject<HTMLCanvasElement | null>,
	videoRef: React.RefObject<HTMLVideoElement | null>,
) {
	useEffect(() => {
		if (!enabled) return;
		let frame = 0;
		let lastDraw = 0;
		const draw = (now: number) => {
			frame = requestAnimationFrame(draw);
			if (now - lastDraw < MINIMAP_REFRESH_MS) return;
			lastDraw = now;
			const canvas = canvasRef.current;
			const video = videoRef.current;
			const context = canvas?.getContext('2d');
			if (!canvas || !video || !context || video.videoWidth === 0 || video.videoHeight === 0) return;
			const scale = Math.min(canvas.width / video.videoWidth, canvas.height / video.videoHeight);
			const width = video.videoWidth * scale;
			const height = video.videoHeight * scale;
			context.clearRect(0, 0, canvas.width, canvas.height);
			context.drawImage(video, (canvas.width - width) / 2, (canvas.height - height) / 2, width, height);
		};
		frame = requestAnimationFrame(draw);
		return () => cancelAnimationFrame(frame);
	}, [enabled, canvasRef, videoRef]);
}

function ZoomPanel({controller, tileRef, videoRef, autoFocus, onCloseWithFocus}: ZoomPanelProps) {
	const {i18n} = useLingui();
	const {view, isPanning, zoomToScale, panToNormalized, setPanelOpen} = controller;
	const [isHovered, setIsHovered] = useState(false);
	const [isSliderActive, setIsSliderActive] = useState(false);

	// Idle timeout: any zoom/pan change restarts it, and it is paused while the pointer is on the panel.
	useEffect(() => {
		if (isHovered || isSliderActive || isPanning) return;
		const timer = setTimeout(() => setPanelOpen(false), PANEL_IDLE_CLOSE_MS);
		return () => clearTimeout(timer);
	}, [isHovered, isSliderActive, isPanning, view.scale, view.x, view.y, setPanelOpen]);
	const panelRef = useRef<HTMLDivElement | null>(null);
	const minimapRef = useRef<HTMLDivElement | null>(null);
	const canvasRef = useRef<HTMLCanvasElement | null>(null);
	useMinimapCanvas(true, canvasRef, videoRef);

	useEffect(() => {
		if (autoFocus) panelRef.current?.focus();
	}, [autoFocus]);

	// Layout cleanup runs before the panel leaves the DOM, while it can still hold focus.
	const onCloseWithFocusRef = useRef(onCloseWithFocus);
	onCloseWithFocusRef.current = onCloseWithFocus;
	useLayoutEffect(() => {
		const panel = panelRef.current;
		return () => {
			if (panel?.contains(panel.ownerDocument.activeElement)) onCloseWithFocusRef.current();
		};
	}, []);

	const tileRect = tileRef.current?.getBoundingClientRect();
	const aspectRatio = tileRect && tileRect.height > 0 ? tileRect.width / tileRect.height : 16 / 9;
	const region = getVisibleRegion(view, tileRect?.width ?? 0, tileRect?.height ?? 0);

	const panFromPointer = useCallback(
		(event: React.PointerEvent<HTMLDivElement>) => {
			const rect = minimapRef.current?.getBoundingClientRect();
			if (!rect || rect.width === 0 || rect.height === 0) return;
			panToNormalized((event.clientX - rect.left) / rect.width, (event.clientY - rect.top) / rect.height);
		},
		[panToNormalized],
	);

	const handleMinimapPointerDown = (event: React.PointerEvent<HTMLDivElement>) => {
		event.currentTarget.setPointerCapture(event.pointerId);
		panFromPointer(event);
	};
	const handleMinimapPointerMove = (event: React.PointerEvent<HTMLDivElement>) => {
		if (event.currentTarget.hasPointerCapture(event.pointerId)) panFromPointer(event);
	};

	return (
		<div
			ref={panelRef}
			className={styles.panel}
			{...{[ZOOM_UI_ATTRIBUTE]: ''}}
			role="group"
			aria-label={i18n._(ZOOM_DESCRIPTOR)}
			tabIndex={-1}
			onDoubleClick={stopPropagation}
			onPointerEnter={() => setIsHovered(true)}
			onPointerLeave={() => setIsHovered(false)}
			onPointerDown={stopPropagation}
			data-flx="voice.screen-share-zoom.panel"
		>
			<div
				ref={minimapRef}
				className={styles.minimap}
				style={{aspectRatio}}
				onPointerDown={handleMinimapPointerDown}
				onPointerMove={handleMinimapPointerMove}
				data-flx="voice.screen-share-zoom.minimap"
			>
				<canvas
					ref={canvasRef}
					className={styles.minimapCanvas}
					width={320}
					height={180}
					data-flx="voice.voice-participant-tile.screen-share-zoom-control.zoom-panel.minimap-canvas"
				/>
				<div
					className={styles.minimapViewport}
					style={{
						left: `${region.left * 100}%`,
						top: `${region.top * 100}%`,
						width: `${region.width * 100}%`,
						height: `${region.height * 100}%`,
					}}
					data-flx="voice.screen-share-zoom.minimap-viewport"
				/>
			</div>
			<div className={styles.sliderRow} data-flx="voice.screen-share-zoom.slider-row">
				<FocusRing offset={-2} data-flx="voice.screen-share-zoom.focus-ring-1">
					<button
						type="button"
						className={styles.stepButton}
						aria-label={i18n._(ZOOM_OUT_DESCRIPTOR)}
						disabled={view.scale <= MIN_ZOOM}
						onClick={() => zoomToScale(view.scale - ZOOM_BUTTON_STEP)}
						data-flx="voice.screen-share-zoom.zoom-out"
					>
						<MagnifyingGlassMinusIcon
							weight="bold"
							size={16}
							data-flx="voice.voice-participant-tile.screen-share-zoom-control.zoom-panel.magnifying-glass-minus-icon"
						/>
					</button>
				</FocusRing>
				<div className={styles.slider} data-flx="voice.screen-share-zoom.slider-wrapper">
					<Slider
						mini
						value={view.scale}
						minValue={MIN_ZOOM}
						maxValue={MAX_ZOOM}
						defaultValue={MIN_ZOOM}
						factoryDefaultValue={MIN_ZOOM}
						step={0.05}
						ariaLabel={i18n._(ZOOM_LEVEL_DESCRIPTOR)}
						onValueChange={zoomToScale}
						asValueChanges={zoomToScale}
						onPointerInteractionChange={setIsSliderActive}
						data-flx="voice.voice-participant-tile.screen-share-zoom-control.zoom-panel.slider"
					/>
				</div>
				<FocusRing offset={-2} data-flx="voice.screen-share-zoom.focus-ring-2">
					<button
						type="button"
						className={styles.stepButton}
						aria-label={i18n._(ZOOM_IN_DESCRIPTOR)}
						disabled={view.scale >= MAX_ZOOM}
						onClick={() => zoomToScale(view.scale + ZOOM_BUTTON_STEP)}
						data-flx="voice.screen-share-zoom.zoom-in"
					>
						<MagnifyingGlassPlusIcon
							weight="bold"
							size={16}
							data-flx="voice.voice-participant-tile.screen-share-zoom-control.zoom-panel.magnifying-glass-plus-icon"
						/>
					</button>
				</FocusRing>
			</div>
		</div>
	);
}

export function ScreenShareZoomControl({controller, tileRef, videoRef}: ScreenShareZoomControlProps) {
	const {i18n} = useLingui();
	const {panelOpen, setPanelOpen} = controller;
	const rootRef = useRef<HTMLDivElement | null>(null);
	const openButtonRef = useRef<HTMLButtonElement | null>(null);
	const openedWithKeyboardRef = useRef(false);
	const restoreFocusRef = useRef(false);
	const lift = useCallControlsLift(rootRef, tileRef);

	// The focused control unmounts with the panel; hand focus to the button instead of dropping it on the body.
	useEffect(() => {
		if (panelOpen) return;
		openedWithKeyboardRef.current = false;
		if (!restoreFocusRef.current) return;
		restoreFocusRef.current = false;
		openButtonRef.current?.focus();
	}, [panelOpen]);

	const handleCloseWithFocus = useCallback(() => {
		restoreFocusRef.current = true;
	}, []);
	const handleKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
		event.stopPropagation();
		if (event.key === 'Escape' && panelOpen) setPanelOpen(false);
	};

	useEffect(() => {
		if (!panelOpen) return;
		const root = rootRef.current;
		const ownerDocument = root?.ownerDocument ?? document;
		let pressStartedInside = false;
		const isInside = (target: EventTarget | null) => target instanceof Node && Boolean(root?.contains(target));
		const handlePointerDown = (event: PointerEvent) => {
			pressStartedInside = isInside(event.target);
		};
		// A click, not pointerdown: pressing the frame to pan it must not dismiss the panel, and a pan swallows its click.
		const handleClick = (event: MouseEvent) => {
			if (pressStartedInside || isInside(event.target)) return;
			setPanelOpen(false);
		};
		ownerDocument.addEventListener('pointerdown', handlePointerDown, true);
		ownerDocument.addEventListener('click', handleClick);
		return () => {
			ownerDocument.removeEventListener('pointerdown', handlePointerDown, true);
			ownerDocument.removeEventListener('click', handleClick);
		};
	}, [panelOpen, setPanelOpen]);

	return (
		<div
			ref={rootRef}
			role="group"
			className={styles.root}
			style={{'--screen-share-zoom-lift': `${lift}px`} as React.CSSProperties}
			{...{[ZOOM_UI_ATTRIBUTE]: ''}}
			onClick={stopPropagation}
			onKeyDown={handleKeyDown}
			data-flx="voice.screen-share-zoom.root"
		>
			{panelOpen ? (
				<ZoomPanel
					controller={controller}
					tileRef={tileRef}
					videoRef={videoRef}
					autoFocus={openedWithKeyboardRef.current}
					onCloseWithFocus={handleCloseWithFocus}
					data-flx="voice.voice-participant-tile.screen-share-zoom-control.zoom-panel"
				/>
			) : (
				<Tooltip text={i18n._(ZOOM_DESCRIPTOR)} position="top" data-flx="voice.screen-share-zoom.tooltip">
					<FocusRing offset={-2} data-flx="voice.screen-share-zoom.focus-ring-3">
						<button
							ref={openButtonRef}
							type="button"
							className={clsx(styles.openButton, controller.isZoomed && styles.openButtonActive)}
							aria-label={i18n._(ZOOM_DESCRIPTOR)}
							aria-expanded={false}
							onClick={(event) => {
								openedWithKeyboardRef.current = event.detail === 0;
								setPanelOpen(true);
							}}
							data-flx="voice.screen-share-zoom.open-button"
						>
							<MagnifyingGlassPlusIcon
								weight="bold"
								size={20}
								data-flx="voice.voice-participant-tile.screen-share-zoom-control.magnifying-glass-plus-icon"
							/>
						</button>
					</FocusRing>
				</Tooltip>
			)}
		</div>
	);
}
