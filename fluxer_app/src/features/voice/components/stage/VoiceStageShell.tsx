// SPDX-License-Identifier: AGPL-3.0-or-later

import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {CALL_SURFACE_CLASS_NAME} from '@app/features/voice/components/CallSurface';
import styles from '@app/features/voice/components/CompactVoiceCallView.module.css';
import {CompactCallHeightToggleButton} from '@app/features/voice/components/compact_voice_call_view/CompactCallHeightToggleButton';
import {COMPACT_HEIGHT_MIN} from '@app/features/voice/components/compact_voice_call_view/CompactVoiceCallHeightBounds';
import {
	getCompactAudioAvatarLayoutStyle,
	resolveCompactAudioAvatarLayoutMetrics,
} from '@app/features/voice/components/compact_voice_call_view/CompactVoiceCallLayoutMetrics';
import {
	type CompactCallMetrics,
	type CompactVoiceCallContainerStyle,
	type CompactVoiceCallHeightToggle,
	hasCompactCallMetricsChanged,
	RESIZE_CALL_VIEW_DESCRIPTOR,
	toLayoutPx,
} from '@app/features/voice/components/compact_voice_call_view/shared';
import {useCompactVoiceCallResize} from '@app/features/voice/components/compact_voice_call_view/useCompactVoiceCallResize';
import stageStyles from '@app/features/voice/components/stage/VoiceStage.module.css';
import voiceCallStyles from '@app/features/voice/components/VoiceCallView.module.css';
import type {VoiceStageMode} from '@app/features/voice/presentation/VoiceStagePhase';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState} from 'react';

export interface VoiceStageShellProps {
	heightKey: string;
	containerRef: React.RefObject<HTMLElement | null>;
	className?: string;
	stateClassName?: string;
	hideHeader?: boolean;
	fillHeight?: boolean;
	reserveHeaderChrome?: boolean;
	participantCount: number;
	cornerLift?: number;
	ariaLabel: string;
	ariaBusy: boolean;
	stageMode?: VoiceStageMode;
	reconnecting?: boolean;
	avatarMode: boolean;
	forceHudVisible: boolean;
	heightToggle?: CompactVoiceCallHeightToggle;
	before?: React.ReactNode;
	content: React.ReactNode;
	controlBar: React.ReactNode;
	controlBarClassName?: string;
	overlays?: React.ReactNode;
	sectionProps?: React.HTMLAttributes<HTMLElement> & {'data-voice-call-popped-out'?: string};
	onResizingChange?: (resizing: boolean) => void;
	onContentHeightChange?: (height: number) => void;
}

export const VoiceStageShell = observer(function VoiceStageShell({
	heightKey,
	containerRef,
	className,
	stateClassName,
	hideHeader = false,
	fillHeight = false,
	reserveHeaderChrome = false,
	participantCount,
	cornerLift = 0,
	ariaLabel,
	ariaBusy,
	stageMode,
	reconnecting = false,
	avatarMode,
	forceHudVisible,
	heightToggle,
	before,
	content,
	controlBar,
	controlBarClassName,
	overlays,
	sectionProps,
	onResizingChange,
	onContentHeightChange,
}: VoiceStageShellProps) {
	const {i18n} = useLingui();
	const {keyboardModeEnabled} = KeyboardMode;
	const isMobile = MobileLayout.isMobileLayout();
	const isResizable = !isMobile && !fillHeight;
	const callViewId = useMemo(() => `compact-call-view-${heightKey}`, [heightKey]);
	const contentAreaRef = useRef<HTMLDivElement | null>(null);
	const controlBarRef = useRef<HTMLElement | null>(null);
	const hasControlBar = controlBar != null;
	const [compactCallMetrics, setCompactCallMetrics] = useState<CompactCallMetrics | null>(null);
	const {
		compactHeight,
		compactHeightMin,
		remScale,
		maxHeight,
		isResizing,
		handleResizePointerDown,
		handleResizeKeyDown,
	} = useCompactVoiceCallResize({
		containerRef,
		heightKey,
		isResizable,
		compactHeightMin: COMPACT_HEIGHT_MIN,
	});
	useEffect(() => {
		onResizingChange?.(isResizing);
	}, [isResizing, onResizingChange]);
	const recomputeCompactCallMetrics = useCallback(() => {
		const containerNode = containerRef.current;
		const contentAreaNode = contentAreaRef.current;
		if (!containerNode || !contentAreaNode) return;
		const containerRect = containerNode.getBoundingClientRect();
		const contentRect = contentAreaNode.getBoundingClientRect();
		const controlBarRect = controlBarRef.current?.getBoundingClientRect() ?? null;
		const nextMetrics: CompactCallMetrics = {
			width: toLayoutPx(containerRect.width),
			height: toLayoutPx(containerRect.height),
			contentHeight: toLayoutPx(contentRect.height),
			controlBarHeight: controlBarRect ? toLayoutPx(controlBarRect.height) : 0,
		};
		setCompactCallMetrics((previousMetrics) => {
			if (previousMetrics && !hasCompactCallMetricsChanged(previousMetrics, nextMetrics)) return previousMetrics;
			return nextMetrics;
		});
	}, [containerRef]);
	const measuredContentHeight = compactCallMetrics?.contentHeight ?? null;
	useEffect(() => {
		if (measuredContentHeight !== null) onContentHeightChange?.(measuredContentHeight);
	}, [measuredContentHeight, onContentHeightChange]);
	useLayoutEffect(() => {
		recomputeCompactCallMetrics();
	}, [compactHeight, fillHeight, hasControlBar, heightKey, recomputeCompactCallMetrics, avatarMode]);
	useLayoutEffect(() => {
		const containerNode = containerRef.current;
		const contentAreaNode = contentAreaRef.current;
		if (!containerNode || !contentAreaNode) return;
		if (typeof ResizeObserver === 'undefined') {
			let rafId: number | null = null;
			const scheduleRecompute = () => {
				if (rafId != null) return;
				rafId = requestAnimationFrame(() => {
					rafId = null;
					recomputeCompactCallMetrics();
				});
			};
			window.addEventListener('resize', scheduleRecompute);
			return () => {
				if (rafId != null) cancelAnimationFrame(rafId);
				window.removeEventListener('resize', scheduleRecompute);
			};
		}
		const resizeObserver = new ResizeObserver(recomputeCompactCallMetrics);
		resizeObserver.observe(containerNode);
		resizeObserver.observe(contentAreaNode);
		if (controlBarRef.current) resizeObserver.observe(controlBarRef.current);
		return () => resizeObserver.disconnect();
	}, [containerRef, hasControlBar, recomputeCompactCallMetrics]);
	const containerStyle = useMemo(() => {
		const measuredWidth = compactCallMetrics?.width ?? 0;
		const measuredHeight = compactCallMetrics?.height ?? 0;
		const measuredContentHeight = compactCallMetrics?.contentHeight ?? 0;
		const measuredControlBarHeight = (compactCallMetrics?.controlBarHeight ?? 0) + cornerLift;
		const compactCallHeight = isResizable && compactHeight != null ? compactHeight : measuredHeight;
		const nextStyle: CompactVoiceCallContainerStyle = {
			'--compact-call-participant-count': `${participantCount}`,
			'--voice-call-corner-lift': `${cornerLift}px`,
		};
		if (measuredWidth > 0) nextStyle['--compact-call-width'] = `${Math.round(measuredWidth)}px`;
		if (compactCallHeight > 0) nextStyle['--compact-call-height'] = `${Math.round(compactCallHeight)}px`;
		if (measuredContentHeight > 0)
			nextStyle['--compact-call-content-height'] = `${Math.round(measuredContentHeight)}px`;
		if (measuredControlBarHeight > 0) {
			nextStyle['--compact-call-control-height'] = `${Math.round(measuredControlBarHeight)}px`;
		}
		Object.assign(
			nextStyle,
			getCompactAudioAvatarLayoutStyle(
				resolveCompactAudioAvatarLayoutMetrics({
					callHeight: compactCallHeight,
					controlBarHeight: measuredControlBarHeight,
					hasControlBar,
					remScale,
				}),
			),
		);
		if (isResizable && compactHeight != null) {
			nextStyle.height = compactHeight;
			nextStyle.minHeight = compactHeightMin;
			nextStyle.maxHeight = maxHeight;
		}
		return nextStyle;
	}, [
		compactCallMetrics?.contentHeight,
		compactCallMetrics?.controlBarHeight,
		compactCallMetrics?.height,
		compactCallMetrics?.width,
		compactHeight,
		compactHeightMin,
		cornerLift,
		hasControlBar,
		isResizable,
		maxHeight,
		participantCount,
		remScale,
	]);
	return (
		<section
			{...sectionProps}
			id={callViewId}
			ref={containerRef}
			data-voice-call-root
			className={clsx(
				styles.container,
				voiceCallStyles.voiceRoot,
				stageStyles.stageRoot,
				className,
				hideHeader && styles.containerNoHeader,
				!hasControlBar && styles.containerNoControlBar,
				reserveHeaderChrome && styles.containerReserveHeaderChrome,
				fillHeight && styles.containerFillHeight,
				isResizing && styles.containerResizing,
				isResizing && voiceCallStyles.interactionActive,
				forceHudVisible && voiceCallStyles.forceHudVisible,
				keyboardModeEnabled && voiceCallStyles.keyboardModeActive,
				stateClassName,
			)}
			aria-label={ariaLabel}
			aria-busy={ariaBusy ? 'true' : undefined}
			style={containerStyle}
			data-voice-call-avatar-mode={avatarMode ? 'true' : undefined}
			data-voice-stage-mode={stageMode}
			data-voice-stage-reconnecting={reconnecting ? 'true' : undefined}
			data-flx="voice.stage.voice-stage-shell.section"
		>
			{before}
			<div
				ref={contentAreaRef}
				className={clsx(styles.contentArea, CALL_SURFACE_CLASS_NAME, avatarMode && styles.contentAreaAudioOnly)}
				data-audio-only={avatarMode ? 'true' : undefined}
				data-flx="voice.stage.voice-stage-shell.content-area"
			>
				{content}
			</div>
			{hasControlBar && (
				<footer
					ref={controlBarRef}
					className={clsx(
						styles.controlBarSection,
						CALL_SURFACE_CLASS_NAME,
						controlBarClassName ?? [voiceCallStyles.voiceChrome, voiceCallStyles.voiceEdgeFadeBottom],
					)}
					data-flx="voice.stage.voice-stage-shell.control-bar-section"
				>
					<div className={styles.controlBarInner} data-flx="voice.stage.voice-stage-shell.control-bar-inner">
						{controlBar}
					</div>
				</footer>
			)}
			<CompactCallHeightToggleButton
				heightToggle={heightToggle}
				callViewId={callViewId}
				data-flx="voice.stage.voice-stage-shell.compact-call-height-toggle-button"
			/>
			{overlays}
			{isResizable && (
				<FocusRing offset={-2} data-flx="voice.stage.voice-stage-shell.focus-ring">
					<div
						className={clsx(styles.resizeHandle, voiceCallStyles.voiceChrome)}
						onPointerDown={handleResizePointerDown}
						onKeyDown={handleResizeKeyDown}
						role="separator"
						aria-orientation="horizontal"
						aria-label={i18n._(RESIZE_CALL_VIEW_DESCRIPTOR)}
						aria-valuemin={compactHeightMin}
						aria-valuemax={maxHeight}
						aria-valuenow={compactHeight ?? compactHeightMin}
						tabIndex={0}
						data-flx="voice.stage.voice-stage-shell.resize-handle"
					>
						<div className={styles.resizePill} data-flx="voice.stage.voice-stage-shell.resize-pill" />
					</div>
				</FocusRing>
			)}
		</section>
	);
});
