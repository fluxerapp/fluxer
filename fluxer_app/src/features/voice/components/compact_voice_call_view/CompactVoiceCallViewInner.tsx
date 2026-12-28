// SPDX-License-Identifier: AGPL-3.0-or-later

import ContextMenu, {isContextMenuNodeTarget} from '@app/features/ui/state/ContextMenu';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {isTrackReference} from '@app/features/voice/call/CallHooks';
import {CALL_SURFACE_CLASS_NAME} from '@app/features/voice/components/CallSurface';
import styles from '@app/features/voice/components/CompactVoiceCallView.module.css';
import type {CompactVoiceCallViewProps} from '@app/features/voice/components/compact_voice_call_view/shared';
import {FocusedStreamVolumeControl} from '@app/features/voice/components/FocusedStreamVolumeControl';
import {LiveKitCompactVoiceCallViewInner} from '@app/features/voice/components/livekit_compact_call_view/LiveKitCompactVoiceCallViewInner';
import {PoppedOutOverlay} from '@app/features/voice/components/popout/PoppedOutOverlay';
import {
	selectPoppedOutOverlayTransition,
	shouldRenderPoppedOutOverlay,
} from '@app/features/voice/components/popout/PoppedOutSurfaceStateMachine';
import {usePoppedOutTransition} from '@app/features/voice/components/popout/usePoppedOutTransition';
import {isStageHudPinned} from '@app/features/voice/components/stage/StageHud';
import {StageView} from '@app/features/voice/components/stage/StageView';
import {useVoiceStageSurface} from '@app/features/voice/components/stage/useVoiceStageSurface';
import {VoiceStageControlSlot} from '@app/features/voice/components/stage/VoiceStageControlSlot';
import {VoiceStageShell} from '@app/features/voice/components/stage/VoiceStageShell';
import {resolveVoiceStageView} from '@app/features/voice/components/stage/VoiceStageViewModel';
import {useVoiceCallAppFullscreen} from '@app/features/voice/components/useVoiceCallAppFullscreen';
import {useVoiceCallCornerLift} from '@app/features/voice/components/useVoiceCallCornerLift';
import {useVoiceCallTracksAndLayout} from '@app/features/voice/components/useVoiceCallTracksAndLayout';
import {VoiceCallCornerControls} from '@app/features/voice/components/VoiceCallCornerControls';
import {VOICE_HUD_IDLE_TIMEOUT_MS} from '@app/features/voice/components/VoiceCallHudVisibility';
import {VoiceCallLayoutContent} from '@app/features/voice/components/VoiceCallLayoutContent';
import voiceCallStyles from '@app/features/voice/components/VoiceCallView.module.css';
import {VoiceControlBar} from '@app/features/voice/components/VoiceControlBar';
import {VoiceChannelParticipantAvatarList} from '@app/features/voice/components/VoiceParticipantAvatarList';
import {withVoiceRoomScope} from '@app/features/voice/components/VoiceRoomScope';
import {VoiceDebugStatsForwarder} from '@app/features/voice/diagnostics/VoiceDebugStatsForwarder';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import OwnCameraHandoff from '@app/features/voice/engine/OwnCameraHandoff';
import {SELF_VOICE_MEMBER_KEY} from '@app/features/voice/engine/PendingSelfVoiceState';
import {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import {isFluxerVoiceUiIn} from '@app/features/voice/state/FluxerVoiceUi';
import PopoutWindowManager, {
	getVoiceCallPopoutKey,
	isVoicePopoutSupported,
} from '@app/features/voice/state/PopoutWindowManager';
import {VOICE_CALL_DESCRIPTOR as VOICE_CALL_TITLE_DESCRIPTOR} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {
	ENTER_FULLSCREEN_DESCRIPTOR,
	EXIT_FULLSCREEN_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {useLingui} from '@lingui/react/macro';
import {CornersInIcon, CornersOutIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {forwardRef, useCallback, useEffect, useMemo, useRef, useState} from 'react';

const VOICE_CHROME_PIN_RELEASE_DELAY_MS = 320;
const NO_TRACKS: Array<never> = [];
const FluxerCompactVoiceCallViewInner: React.FC<CompactVoiceCallViewProps> = observer(
	function FluxerCompactVoiceCallViewInner({
		channel,
		className,
		hideHeader = false,
		hideControlBar = false,
		controlBar,
		avatarFallback,
		showAvatarFallback = true,
		audioOnly = false,
		onFullscreenRequest,
		fillHeight = false,
		reserveHeaderChrome = false,
		heightToggle,
		avatarFallbackFullBleed = false,
		stageSlot,
	}) {
		const {i18n} = useLingui();
		const isStage = channel.isStage();
		useVoiceRuntimeVersion();
		const containerRef = useRef<HTMLElement>(null);
		const hudPointerTimeoutRef = useRef<number | null>(null);
		const isMobile = MobileLayout.isMobileLayout();
		const [isPointerHudActive, setIsPointerHudActive] = useState(false);
		const [isResizing, setIsResizing] = useState(false);
		const [contentHeight, setContentHeight] = useState<number | null>(null);
		const surface = useVoiceStageSurface(channel);
		const stageEnabled = stageSlot !== undefined;
		const {phase, stage, guildId} = surface;
		const live = !stageEnabled || phase.mode === 'live';
		const {
			isFullscreen: isVoiceCallAppFullscreen,
			supportsFullscreen: supportsVoiceCallAppFullscreen,
			exitFullscreen: exitVoiceCallAppFullscreen,
			toggleFullscreen: toggleVoiceCallAppFullscreen,
		} = useVoiceCallAppFullscreen({containerRef});
		const cornerLift = useVoiceCallCornerLift(containerRef);
		const [expandedUserIds, setExpandedUserIds] = useState<Set<string>>(() => new Set());
		const handleExpandUser = useCallback((userId: string) => {
			setExpandedUserIds((previous) => {
				const next = new Set(previous);
				if (next.has(userId)) next.delete(userId);
				else next.add(userId);
				return next;
			});
		}, []);
		const stageInput = useMemo(
			() => (stageEnabled ? {entries: stage.entries, mode: phase.mode} : null),
			[phase.mode, stage.entries, stageEnabled],
		);
		const {
			layoutMode,
			pinnedParticipantIdentity,
			hasScreenShare,
			cameraTracksAll,
			screenShareTracks,
			filteredCameraTracks,
			gridEntries,
			focusMainTrack,
			carouselTracks,
			pipTrack,
			participantCount,
		} = useVoiceCallTracksAndLayout({channel, expandedUserIds, stage: stageInput});
		const ownCameraTurnedOn = OwnCameraHandoff.displayTrack !== null;
		const hasRenderableCallMedia = useMemo(
			() =>
				ownCameraTurnedOn ||
				screenShareTracks.length > 0 ||
				cameraTracksAll.some(
					(track) => isTrackReference(track) && track.publication != null && !track.publication.isMuted,
				),
			[cameraTracksAll, ownCameraTurnedOn, screenShareTracks],
		);
		const stageLive = isStage && phase.mode === 'live';
		const stageTracks = useMemo(
			() => (stageLive ? [...screenShareTracks, ...cameraTracksAll] : NO_TRACKS),
			[stageLive, screenShareTracks, cameraTracksAll],
		);
		const view = resolveVoiceStageView({
			stageEnabled,
			stageChannel: isStage,
			mode: phase.mode,
			presentCount: surface.presentCount,
			hasAvatarFallback: avatarFallback != null,
			audioOnly,
			fillHeight,
			showAvatarFallback,
			hasRenderableCallMedia,
			contentHeight: isMobile ? null : contentHeight,
		});
		const {
			shouldRenderCallLayout,
			useFullHeightCallLayout,
			useShortCallLayout,
			shouldShowAvatarFallback,
			shouldForceFloatingHudVisible,
		} = view;
		const isAnyContextMenuOpen = useMemo(() => {
			const contextMenu = ContextMenu.contextMenu;
			const target = contextMenu?.target?.target ?? null;
			const container = containerRef.current;
			if (!contextMenu || !container || !isContextMenuNodeTarget(target)) return false;
			return Boolean(container.contains(target));
		}, [ContextMenu.contextMenu]);
		const [isChromePinned, setIsChromePinned] = useState(isAnyContextMenuOpen);
		const isPoppedOut = PopoutWindowManager.isCallPopoutOpenForChannel(channel.id);
		const poppedOutTransition = usePoppedOutTransition(isPoppedOut);
		const hasLiveControlBar = MediaEngine.room !== null || MediaEngine.connected;
		let controlBarContent: React.ReactNode = null;
		if (!hideControlBar) {
			controlBarContent =
				stageSlot !== undefined ? (
					<VoiceStageControlSlot
						channelId={channel.id}
						mode={phase.mode}
						join={stageSlot.join}
						live={
							hasLiveControlBar ? (
								<VoiceControlBar data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.voice-control-bar" />
							) : null
						}
						onDisconnect={surface.handleDisconnect}
						data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.voice-stage-control-slot"
					/>
				) : (
					(controlBar ?? (
						<VoiceControlBar data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.voice-control-bar--2" />
					))
				);
		}
		const handleToggleVoiceCallAppFullscreen = useCallback(() => {
			if (!isVoiceCallAppFullscreen && onFullscreenRequest) {
				onFullscreenRequest();
				return;
			}
			void toggleVoiceCallAppFullscreen();
		}, [isVoiceCallAppFullscreen, onFullscreenRequest, toggleVoiceCallAppFullscreen]);
		const fullscreenButtonLabel = isVoiceCallAppFullscreen
			? i18n._(EXIT_FULLSCREEN_DESCRIPTOR)
			: i18n._(ENTER_FULLSCREEN_DESCRIPTOR);
		const FullscreenButtonIcon = useMemo(() => {
			const BaseIcon = isVoiceCallAppFullscreen ? CornersInIcon : CornersOutIcon;
			const BoldIcon = forwardRef<SVGSVGElement, React.ComponentProps<typeof BaseIcon>>((props, ref) => (
				<BaseIcon ref={ref} weight="fill" data-flx="voice.compact-voice-call-view.bold-icon.base-icon--2" {...props} />
			));
			BoldIcon.displayName = 'FullscreenButtonIcon';
			return BoldIcon;
		}, [isVoiceCallAppFullscreen]);
		const handlePopOutCall = useCallback(() => {
			const didOpen = PopoutWindowManager.openCallPopout({
				channelId: channel.id,
				guildId: channel.guildId ?? null,
				title: channel.name ?? i18n._(VOICE_CALL_TITLE_DESCRIPTOR),
			});
			if (didOpen && isVoiceCallAppFullscreen) {
				void exitVoiceCallAppFullscreen();
			}
		}, [channel.guildId, channel.id, channel.name, exitVoiceCallAppFullscreen, i18n, isVoiceCallAppFullscreen]);
		const canPopOut = !isMobile && isVoicePopoutSupported();
		const clearHudPointerTimeout = useCallback(() => {
			if (hudPointerTimeoutRef.current == null) return;
			window.clearTimeout(hudPointerTimeoutRef.current);
			hudPointerTimeoutRef.current = null;
		}, []);
		const scheduleHudIdleState = useCallback(() => {
			clearHudPointerTimeout();
			hudPointerTimeoutRef.current = window.setTimeout(() => {
				hudPointerTimeoutRef.current = null;
				setIsPointerHudActive(false);
			}, VOICE_HUD_IDLE_TIMEOUT_MS);
		}, [clearHudPointerTimeout]);
		useEffect(() => {
			if (isAnyContextMenuOpen) {
				setIsChromePinned(true);
				return;
			}
			const timeout = window.setTimeout(() => {
				if (containerRef.current?.matches(':hover')) {
					setIsPointerHudActive(true);
					scheduleHudIdleState();
				}
				setIsChromePinned(false);
			}, VOICE_CHROME_PIN_RELEASE_DELAY_MS);
			return () => window.clearTimeout(timeout);
		}, [isAnyContextMenuOpen, scheduleHudIdleState]);
		const handleVoiceRootPointerActivity = useCallback(
			(event: React.PointerEvent<HTMLElement>) => {
				if (event.pointerType === 'touch') return;
				setIsPointerHudActive(true);
				scheduleHudIdleState();
			},
			[scheduleHudIdleState],
		);
		const handleVoiceRootPointerLeave = useCallback(
			(event: React.PointerEvent<HTMLElement>) => {
				if (event.pointerType === 'touch') return;
				if (isResizing) return;
				clearHudPointerTimeout();
				setIsPointerHudActive(false);
			},
			[clearHudPointerTimeout, isResizing],
		);
		useEffect(() => {
			return () => {
				clearHudPointerTimeout();
			};
		}, [clearHudPointerTimeout]);
		let effectiveLayoutMode = layoutMode;
		let layoutFocusTrack = focusMainTrack;
		let layoutCarouselTracks = carouselTracks;
		if (!live) {
			effectiveLayoutMode = 'grid';
			layoutFocusTrack = null;
			layoutCarouselTracks = NO_TRACKS;
		} else if (useShortCallLayout) {
			effectiveLayoutMode = 'focus';
			layoutFocusTrack = pipTrack;
			layoutCarouselTracks = NO_TRACKS;
		}
		const layoutNode = useMemo(
			() => (
				<div
					className={clsx(
						styles.layoutHost,
						useShortCallLayout && styles.layoutHostShort,
						useFullHeightCallLayout && styles.layoutHostFullHeight,
						useFullHeightCallLayout && effectiveLayoutMode === 'grid' && styles.layoutHostFullHeightGrid,
						useFullHeightCallLayout && effectiveLayoutMode === 'focus' && styles.layoutHostFullHeightFocus,
					)}
					data-flx="voice.compact-voice-call-view.layout-node.layout-host"
				>
					<VoiceCallLayoutContent
						channel={channel}
						layoutMode={effectiveLayoutMode}
						focusMainTrack={layoutFocusTrack}
						carouselTracks={layoutCarouselTracks}
						filteredCameraTracks={live ? filteredCameraTracks : NO_TRACKS}
						gridEntries={gridEntries}
						hasScreenShare={live && hasScreenShare}
						pinnedParticipantIdentity={live ? pinnedParticipantIdentity : null}
						compact={!useFullHeightCallLayout}
						isVoiceCallAppFullscreen={isVoiceCallAppFullscreen}
						onExpandUser={handleExpandUser}
						data-flx="voice.compact-voice-call-view.layout-node.voice-call-layout-content"
					/>
				</div>
			),
			[
				channel,
				effectiveLayoutMode,
				filteredCameraTracks,
				gridEntries,
				handleExpandUser,
				hasScreenShare,
				isVoiceCallAppFullscreen,
				layoutCarouselTracks,
				layoutFocusTrack,
				live,
				pinnedParticipantIdentity,
				useFullHeightCallLayout,
				useShortCallLayout,
			],
		);
		const avatarFallbackNode = (
			<div
				className={clsx(styles.audioAvatarLayout, avatarFallbackFullBleed && styles.audioAvatarLayoutFullBleed)}
				data-flx="voice.compact-voice-call-view.avatar-fallback-node.audio-avatar-layout"
			>
				<div
					className={clsx(
						styles.audioAvatarLayoutInner,
						avatarFallbackFullBleed && styles.audioAvatarLayoutInnerFullBleed,
					)}
					data-flx="voice.compact-voice-call-view.avatar-fallback-node.audio-avatar-layout-inner"
				>
					{view.showEmptyState || (!stageEnabled && avatarFallback != null) ? (
						avatarFallback
					) : (
						<VoiceChannelParticipantAvatarList
							guildId={guildId}
							channelId={channel.id}
							className={styles.audioAvatarList}
							reservedKey={view.selfReserved ? SELF_VOICE_MEMBER_KEY : null}
							data-flx="voice.compact-voice-call-view.direct-call-avatar-layout-node.audio-avatar-list"
						/>
					)}
				</div>
			</div>
		);
		let content: React.ReactNode = null;
		if (isStage && phase.isCallTarget) {
			content = (
				<StageView
					channel={channel}
					tracks={stageTracks}
					data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.stage-view"
				/>
			);
		} else if (shouldRenderCallLayout) content = layoutNode;
		else if (shouldShowAvatarFallback) content = avatarFallbackNode;
		return (
			<VoiceStageShell
				heightKey={surface.heightKey}
				containerRef={containerRef}
				className={clsx(className, isVoiceCallAppFullscreen && voiceCallStyles.voiceCallFullscreen)}
				stateClassName={clsx(
					(isPointerHudActive || isChromePinned) && voiceCallStyles.hudVisible,
					isStage && voiceCallStyles.stageHud,
					isStage && isStageHudPinned(channel) && voiceCallStyles.stageHudPinned,
				)}
				hideHeader={hideHeader}
				fillHeight={fillHeight}
				reserveHeaderChrome={reserveHeaderChrome}
				participantCount={stageEnabled ? surface.presentCount : participantCount}
				cornerLift={cornerLift}
				ariaLabel={surface.ariaLabel}
				ariaBusy={phase.busy}
				stageMode={stageEnabled ? phase.mode : undefined}
				reconnecting={phase.status === 'reconnecting'}
				avatarMode={shouldShowAvatarFallback || isStage}
				forceHudVisible={shouldForceFloatingHudVisible}
				heightToggle={isStage ? undefined : heightToggle}
				onResizingChange={setIsResizing}
				onContentHeightChange={setContentHeight}
				before={
					stageEnabled && phase.mode === 'lobby' ? null : (
						<VoiceDebugStatsForwarder data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.voice-debug-stats-forwarder" />
					)
				}
				content={content}
				controlBar={controlBarContent}
				controlBarClassName={isStage ? clsx(styles.stageControlBarSection, voiceCallStyles.stageHudBar) : undefined}
				sectionProps={{
					onPointerEnter: handleVoiceRootPointerActivity,
					onPointerMove: handleVoiceRootPointerActivity,
					onPointerDown: handleVoiceRootPointerActivity,
					onPointerLeave: handleVoiceRootPointerLeave,
					'data-voice-call-popped-out': isPoppedOut ? 'true' : undefined,
				}}
				overlays={
					<>
						<VoiceCallCornerControls
							wrapClassName={clsx(
								styles.fullscreenButtonWrap,
								CALL_SURFACE_CLASS_NAME,
								isStage ? voiceCallStyles.stageHudItem : voiceCallStyles.voiceChrome,
							)}
							showPopout={canPopOut}
							onPopOut={handlePopOutCall}
							showFullscreen={supportsVoiceCallAppFullscreen}
							isFullscreen={isVoiceCallAppFullscreen}
							fullscreenLabel={fullscreenButtonLabel}
							fullscreenIcon={FullscreenButtonIcon}
							onToggleFullscreen={handleToggleVoiceCallAppFullscreen}
							volumeControl={
								<FocusedStreamVolumeControl
									track={live && layoutMode === 'focus' ? focusMainTrack : null}
									guildId={channel.guildId}
									channelId={channel.id}
									data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.focused-stream-volume-control"
								/>
							}
							data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.voice-call-corner-controls"
						/>
						{shouldRenderPoppedOutOverlay(poppedOutTransition.snapshot) && (
							<PoppedOutOverlay
								popoutKey={getVoiceCallPopoutKey(channel.id)}
								variant="call"
								stage={isStage}
								compact
								transition={selectPoppedOutOverlayTransition(poppedOutTransition.snapshot)}
								onTransitionEnd={poppedOutTransition.handleTransitionEnd}
								data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.popped-out-overlay"
							/>
						)}
					</>
				}
				data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.voice-stage-shell"
			/>
		);
	},
);

const CompactVoiceCallViewInnerUnscoped: React.FC<CompactVoiceCallViewProps> = observer((props) =>
	isFluxerVoiceUiIn(props.channel.id) ? (
		<FluxerCompactVoiceCallViewInner
			{...props}
			data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.fluxer-compact-voice-call-view-inner"
		/>
	) : (
		<LiveKitCompactVoiceCallViewInner
			{...props}
			data-flx="voice.compact-voice-call-view.compact-voice-call-view-inner.live-kit-compact-voice-call-view-inner"
		/>
	),
);

export const CompactVoiceCallViewInner: React.FC<CompactVoiceCallViewProps> = withVoiceRoomScope(
	CompactVoiceCallViewInnerUnscoped,
);
