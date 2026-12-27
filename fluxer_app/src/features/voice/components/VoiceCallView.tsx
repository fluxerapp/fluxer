// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {NativeDragRegion} from '@app/features/app/components/layout/NativeDragRegion';
import channelHeaderStyles from '@app/features/channel/components/ChannelHeader.module.css';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {ChannelHeaderIcon} from '@app/features/channel/components/channel_header_components/ChannelHeaderIcon';
import {InboxButton, StaffToolsButton} from '@app/features/channel/components/channel_header_components/UtilityButtons';
import type {Channel} from '@app/features/channel/models/Channel';
import {
	addToFavoriteChannelsDescriptor,
	removeFromFavoriteChannelsDescriptor,
} from '@app/features/favorites/utils/FavoriteChannelsLabels';
import {
	ADDED_TO_FAVORITES_TOAST_DESCRIPTOR,
	REMOVED_FROM_FAVORITES_TOAST_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import Favorites from '@app/features/messaging/state/Favorites';
import {goBackOr} from '@app/features/platform/components/router/NavigationAdapter';
import {BottomSheet} from '@app/features/ui/bottom_sheet/BottomSheet';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {usePopout} from '@app/features/ui/hooks/usePopout';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import {PortalHostContext} from '@app/features/ui/overlay/PortalHostContext';
import {Popout as PopoverPopout} from '@app/features/ui/popover/PopoverPopout';
import ContextMenu, {isContextMenuNodeTarget} from '@app/features/ui/state/ContextMenu';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import Popout from '@app/features/ui/state/Popout';
import {getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {CALL_SURFACE_CLASS_NAME} from '@app/features/voice/components/CallSurface';
import {CompactVoiceCallView} from '@app/features/voice/components/CompactVoiceCallView';
import {FocusedStreamVolumeControl} from '@app/features/voice/components/FocusedStreamVolumeControl';
import {VoiceDetailsPopout as LiveKitVoiceDetailsPopout} from '@app/features/voice/components/livekit_connection_status/VoiceDetailsPopout';
import {PoppedOutOverlay} from '@app/features/voice/components/popout/PoppedOutOverlay';
import {
	selectPoppedOutOverlayTransition,
	shouldRenderPoppedOutOverlay,
} from '@app/features/voice/components/popout/PoppedOutSurfaceStateMachine';
import {usePoppedOutTransition} from '@app/features/voice/components/popout/usePoppedOutTransition';
import {StreamFocusHeaderInfo} from '@app/features/voice/components/StreamFocusHeaderInfo';
import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import {selectStreamPillQuality} from '@app/features/voice/components/StreamPillQuality';
import {StageHeader} from '@app/features/voice/components/stage/StageHeader';
import {isStageHudPinned} from '@app/features/voice/components/stage/StageHud';
import stageTokens from '@app/features/voice/components/stage/StageTokens.module.css';
import {StageView} from '@app/features/voice/components/stage/StageView';
import stageStyles from '@app/features/voice/components/stage/VoiceStage.module.css';
import type {VoiceGridCapacityInfo} from '@app/features/voice/components/stage/VoiceStageGrid';
import {VoiceStageStatusLine} from '@app/features/voice/components/stage/VoiceStageStatusLine';
import {useStreamSpectators} from '@app/features/voice/components/useStreamSpectators';
import {useStreamTrackInfo} from '@app/features/voice/components/useStreamTrackInfo';
import {
	useVoiceCallAppFullscreen,
	useVoiceCallFullscreenPortalHost,
} from '@app/features/voice/components/useVoiceCallAppFullscreen';
import {useVoiceCallCornerLift} from '@app/features/voice/components/useVoiceCallCornerLift';
import {useVoiceCallTracksAndLayout} from '@app/features/voice/components/useVoiceCallTracksAndLayout';
import {useVoiceCallViewPresence} from '@app/features/voice/components/useVoiceCallViewPresence';
import {useVoiceEngineConnectionState} from '@app/features/voice/components/useVoiceEngineConnectionState';
import {VoiceCallCornerControls} from '@app/features/voice/components/VoiceCallCornerControls';
import {
	isVoiceHudVisible,
	VOICE_HUD_IDLE_TIMEOUT_MS,
	VOICE_HUD_NO_FOCUS,
	type VoiceHudFocus,
} from '@app/features/voice/components/VoiceCallHudVisibility';
import {VoiceCallLayoutContent} from '@app/features/voice/components/VoiceCallLayoutContent';
import styles from '@app/features/voice/components/VoiceCallView.module.css';
import {VoiceControlBar} from '@app/features/voice/components/VoiceControlBar';
import {resolveVoiceGridPackedLayoutMetrics} from '@app/features/voice/components/VoiceGridLayoutMetrics';
import {VoiceChannelParticipantAvatarList} from '@app/features/voice/components/VoiceParticipantAvatarList';
import {VoiceRegionTeleportOverlay} from '@app/features/voice/components/VoiceRegionTeleportOverlay';
import {withVoiceRoomScope} from '@app/features/voice/components/VoiceRoomScope';
import {VoiceDetailsPopout as FluxerVoiceDetailsPopout} from '@app/features/voice/components/voice_connection_status/VoiceDetailsPopout';
import {VoiceDebugStatsForwarder} from '@app/features/voice/diagnostics/VoiceDebugStatsForwarder';
import {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {
	asVoiceEngineConnectionState,
	VoiceEngineConnectionState,
} from '@app/features/voice/engine/VoiceConnectionStateMachine';
import {selectVoiceStagePhaseFor} from '@app/features/voice/engine/VoiceStageSelectors';
import {asVoiceTrackSource, VoiceTrackSource} from '@app/features/voice/engine/VoiceTrackSource';
import ActiveScreenShareSource from '@app/features/voice/state/ActiveScreenShareSource';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {isFluxerVoiceUiIn} from '@app/features/voice/state/FluxerVoiceUi';
import PopoutWindowManager, {
	getVoiceCallPopoutKey,
	isVoicePopoutSupported,
} from '@app/features/voice/state/PopoutWindowManager';
import VoiceCallLayout from '@app/features/voice/state/VoiceCallLayout';
import {hasValidRoomForVoiceCallContext} from '@app/features/voice/utils/VoiceCallContext';
import {VOICE_CALL_DESCRIPTOR} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {parseVoiceParticipantIdentity} from '@app/features/voice/utils/VoiceParticipantIdentity';
import {
	DISCONNECTED_DESCRIPTOR,
	ENTER_FULLSCREEN_DESCRIPTOR,
	EXIT_FULLSCREEN_DESCRIPTOR,
} from '@app/features/voice/utils/VoiceSharedMessageDescriptors';
import {ME} from '@fluxer/constants/src/AppConstants';
import {msg, plural} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ChartBarIcon, CornersInIcon, CornersOutIcon, ListIcon, PhoneIcon, StarIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {forwardRef, useCallback, useContext, useEffect, useMemo, useRef, useState} from 'react';

const CONNECTING_DESCRIPTOR = msg({
	message: 'Connecting...',
	comment: 'Overlay status in the voice call view while joining. Trailing ellipsis indicates in-progress.',
});
const RECONNECTING_DESCRIPTOR = msg({
	message: 'Reconnecting...',
	comment:
		'Overlay status in the voice call view while reconnecting after a drop. Trailing ellipsis indicates in-progress.',
});

const BACK_TO_VOICE_CHANNEL_DESCRIPTOR = msg({
	message: 'Back to voice channel',
	comment: 'Tooltip / aria label on the back button that returns from the call view to the voice channel view.',
});
const CONNECTION_STATS_DESCRIPTOR = msg({
	message: 'Connection stats',
	comment:
		'Tooltip / aria label on the connection-stats button in the voice call header. Opens the voice connection status popout.',
});
const VIEW_CALL_CONTROLS_DESCRIPTOR = msg({
	message: 'View call controls',
	comment: 'Aria label for the show-controls trigger when the call toolbar is auto-hidden.',
});
const VOICE_CALL_STATS_POPOUT_ID = 'voice-call-view-stats-popout';
const VOICE_CHROME_PIN_RELEASE_DELAY_MS = 320;

interface VoiceCallViewProps {
	channel: Channel;
	fullscreenRequestNonce?: number;
	onCloseFullscreenView?: () => void;
	inPopout?: boolean;
}

function useConnectionStateText(connectionState: unknown) {
	const {i18n} = useLingui();
	return useMemo(() => {
		const normalizedConnectionState = asVoiceEngineConnectionState(connectionState);
		switch (normalizedConnectionState) {
			case VoiceEngineConnectionState.Connecting:
				return i18n._(CONNECTING_DESCRIPTOR);
			case VoiceEngineConnectionState.Reconnecting:
			case VoiceEngineConnectionState.SignalReconnecting:
				return i18n._(RECONNECTING_DESCRIPTOR);
			case VoiceEngineConnectionState.Disconnected:
				return i18n._(DISCONNECTED_DESCRIPTOR);
			default:
				return null;
		}
	}, [connectionState, i18n.locale]);
}

const VoiceCallViewInner = observer(
	({
		channel,
		fullscreenRequestNonce,
		onCloseFullscreenView,
		inPopout = false,
	}: {
		channel: Channel;
		fullscreenRequestNonce?: number;
		onCloseFullscreenView?: () => void;
		inPopout?: boolean;
	}) => {
		const {i18n} = useLingui();
		useMediaEngineVersion();
		const isStage = channel.isStage();
		const stageHudPinned = isStage && (inPopout || isStageHudPinned(channel));
		const stagePhase = selectVoiceStagePhaseFor(channel.guildId ?? null, channel.id);
		const containerRef = useRef<HTMLDivElement>(null);
		const [portalHost, setPortalHost] = useState<HTMLElement | null>(null);
		const setPortalHostRef = useCallback((node: HTMLDivElement | null) => {
			setPortalHost(node);
		}, []);
		const hudPointerTimeoutRef = useRef<number | null>(null);
		const previousFullscreenRequestNonceRef = useRef<number | undefined>(undefined);
		const isMobile = MobileLayout.isMobileLayout();
		const {keyboardModeEnabled} = KeyboardMode;
		const [isMobileStatsSheetOpen, setIsMobileStatsSheetOpen] = useState(false);
		const {isOpen: isStatsPopoutOpen, openProps: statsPopoutProps} = usePopout(VOICE_CALL_STATS_POPOUT_ID);
		const isStatsOpen = isMobile ? isMobileStatsSheetOpen : isStatsPopoutOpen;
		const fluxerVoiceUi = isFluxerVoiceUiIn(channel.id);
		const VoiceDetailsPopout = fluxerVoiceUi ? FluxerVoiceDetailsPopout : LiveKitVoiceDetailsPopout;
		const [isCallSheetOpen, setIsCallSheetOpen] = useState(false);
		const [isSpectatorsPopoutOpen, setIsSpectatorsPopoutOpen] = useState(false);
		const {
			isFullscreen: isVoiceCallAppFullscreen,
			supportsFullscreen: supportsVoiceCallAppFullscreen,
			enterFullscreen: enterVoiceCallAppFullscreen,
			exitFullscreen: exitVoiceCallAppFullscreen,
			toggleFullscreen: toggleVoiceCallAppFullscreen,
		} = useVoiceCallAppFullscreen({containerRef});
		const cornerLift = useVoiceCallCornerLift(containerRef);
		const [isPointerHudActive, setIsPointerHudActive] = useState(inPopout);
		const [hudFocus, setHudFocus] = useState<VoiceHudFocus>(VOICE_HUD_NO_FOCUS);
		const fluxerVoice = isFluxerVoiceSwitchOn();
		const connectionState = useVoiceEngineConnectionState();
		const normalizedConnectionState = asVoiceEngineConnectionState(connectionState);
		const connectionStateText = useConnectionStateText(connectionState);
		const isInboxPopoutOpen = Popout.isOpen('inbox');
		const isFavorited = channel ? Boolean(Favorites.getChannel(channel.id)) : false;
		const isAnyContextMenuOpen = useMemo(() => {
			const cm = ContextMenu.contextMenu;
			const target = cm?.target?.target ?? null;
			const container = containerRef.current;
			if (!cm || !container || !isContextMenuNodeTarget(target)) return false;
			return Boolean(container.contains(target));
		}, [ContextMenu.contextMenu]);
		const isPoppedOut = !inPopout && PopoutWindowManager.isCallPopoutOpenForChannel(channel.id);
		const poppedOutTransition = usePoppedOutTransition(isPoppedOut);
		const wantsChromePinned = isAnyContextMenuOpen || isInboxPopoutOpen || isStatsOpen || isSpectatorsPopoutOpen;
		const [isChromePinned, setIsChromePinned] = useState(wantsChromePinned);
		const [expandedUserIds, setExpandedUserIds] = useState<Set<string>>(() => new Set());
		const handleExpandUser = useCallback((userId: string) => {
			setExpandedUserIds((previous) => {
				const next = new Set(previous);
				if (next.has(userId)) next.delete(userId);
				else next.add(userId);
				return next;
			});
		}, []);
		const {
			layoutMode,
			pinnedParticipantIdentity,
			hasScreenShare,
			screenShareTracks,
			filteredCameraTracks,
			gridEntries,
			focusMainTrack,
			carouselTracks,
			pipTrack,
			participantCount,
		} = useVoiceCallTracksAndLayout({channel, expandedUserIds});
		const hasRenderableTiles = hasScreenShare || filteredCameraTracks.length > 0;
		const stageTracks = useMemo(
			() => (isStage ? [...screenShareTracks, ...filteredCameraTracks] : []),
			[isStage, screenShareTracks, filteredCameraTracks],
		);
		const [gridOverflowInset, setGridOverflowInset] = useState<{width: number; height: number} | null>(null);
		const handleGridCapacityChange = useCallback(
			(info: VoiceGridCapacityInfo) => {
				const rootNode = containerRef.current;
				const next =
					info.overflow && rootNode
						? {width: rootNode.clientWidth - info.viewportWidth, height: rootNode.clientHeight - info.viewportHeight}
						: null;
				if (next?.width === gridOverflowInset?.width && next?.height === gridOverflowInset?.height) return;
				setGridOverflowInset(next);
			},
			[gridOverflowInset],
		);
		if (layoutMode !== 'grid' && gridOverflowInset !== null) setGridOverflowInset(null);
		const gridTileCount = gridEntries.length;
		const zoomLevel = Accessibility.zoomLevel;
		useEffect(() => {
			const rootNode = containerRef.current;
			if (!gridOverflowInset || !rootNode) return;
			const ownerWindow = rootNode.ownerDocument.defaultView ?? window;
			const releaseWhenGridFits = () => {
				const {visibleTileCount} = resolveVoiceGridPackedLayoutMetrics({
					tileCount: gridTileCount,
					containerWidth: rootNode.clientWidth - gridOverflowInset.width,
					containerHeight: rootNode.clientHeight - gridOverflowInset.height,
					remScale: getAppRemScale(rootNode.ownerDocument),
				});
				if (visibleTileCount >= gridTileCount) setGridOverflowInset(null);
			};
			releaseWhenGridFits();
			if (typeof ownerWindow.ResizeObserver === 'undefined') return;
			const resizeObserver = new ownerWindow.ResizeObserver(releaseWhenGridFits);
			resizeObserver.observe(rootNode);
			return () => resizeObserver.disconnect();
		}, [gridOverflowInset, gridTileCount, zoomLevel]);
		const effectiveLayoutMode = isMobile || (layoutMode === 'grid' && gridOverflowInset != null) ? 'focus' : layoutMode;
		const effectiveFocusMainTrack =
			effectiveLayoutMode === 'focus' ? (focusMainTrack ?? (isMobile ? pipTrack : null)) : null;
		const effectiveSecondaryFocusTrackCount =
			effectiveFocusMainTrack == null
				? carouselTracks.length
				: carouselTracks.filter(
						(trackRef) =>
							trackRef.participant.identity !== effectiveFocusMainTrack.participant.identity ||
							trackRef.source !== effectiveFocusMainTrack.source,
					).length;
		const mobileFocusMembersVisible =
			isMobile &&
			effectiveLayoutMode === 'focus' &&
			VoiceCallLayout.focusMembersRowVisible &&
			effectiveSecondaryFocusTrackCount > 0;
		const isFocusFullscreenLayout = effectiveLayoutMode === 'focus';
		const mainContentClassName = clsx(
			styles.mainContent,
			CALL_SURFACE_CLASS_NAME,
			effectiveLayoutMode === 'grid' && styles.mainContentGrid,
			isFocusFullscreenLayout && styles.mainContentFocusFullscreen,
			isStage && styles.mainContentStage,
		);
		const isFocusedOnScreenShare =
			effectiveLayoutMode === 'focus' &&
			asVoiceTrackSource(effectiveFocusMainTrack?.source) === VoiceTrackSource.ScreenShare;
		const focusedStreamInfo = useMemo(() => {
			if (!isFocusedOnScreenShare || !effectiveFocusMainTrack) return null;
			const parsedIdentity = parseVoiceParticipantIdentity(effectiveFocusMainTrack.participant.identity);
			if (!parsedIdentity.userId || !parsedIdentity.connectionId) return null;
			return {userId: parsedIdentity.userId, connectionId: parsedIdentity.connectionId};
		}, [isFocusedOnScreenShare, effectiveFocusMainTrack]);
		const focusedStreamerUser = focusedStreamInfo ? Users.getUser(focusedStreamInfo.userId) : null;
		const focusedStreamKey = useMemo(() => {
			if (!focusedStreamInfo) return '';
			return getStreamKey(channel.guildId, channel.id, focusedStreamInfo.connectionId);
		}, [focusedStreamInfo, channel.guildId, channel.id]);
		const isFocusedOwnScreenShare = isFocusedOnScreenShare && effectiveFocusMainTrack?.participant.isLocal === true;
		const focusedCapturedTrackInfo = useStreamTrackInfo(
			fluxerVoice && isFocusedOnScreenShare && !isFocusedOwnScreenShare ? effectiveFocusMainTrack : null,
		);
		const liveKitFocusedStreamTrackInfo = useStreamTrackInfo(
			!fluxerVoice && isFocusedOnScreenShare ? effectiveFocusMainTrack : null,
		);
		const focusedStreamTrackInfo = fluxerVoice
			? selectStreamPillQuality(isFocusedOwnScreenShare, ActiveScreenShareSource, focusedCapturedTrackInfo)
			: liveKitFocusedStreamTrackInfo;
		const focusedStreamerDisplayName = useMemo(() => {
			if (!focusedStreamerUser) return '';
			return NicknameUtils.getNickname(focusedStreamerUser, channel.guildId, channel.id);
		}, [focusedStreamerUser, channel.guildId, channel.id]);
		const {viewerUsers: spectatorUsers, spectatorEntries} = useStreamSpectators(
			focusedStreamKey,
			focusedStreamInfo?.userId,
		);
		const handleSpectatorsPopoutOpenChange = useCallback((open: boolean) => {
			setIsSpectatorsPopoutOpen(open);
		}, []);
		const handleOpenMobileStatsSheet = useCallback(() => setIsMobileStatsSheetOpen(true), []);
		const handleCloseMobileStatsSheet = useCallback(() => setIsMobileStatsSheetOpen(false), []);
		useEffect(() => {
			if (!isMobile && isMobileStatsSheetOpen) {
				setIsMobileStatsSheetOpen(false);
			}
		}, [isMobile, isMobileStatsSheetOpen]);
		useEffect(() => {
			if (!isMobile && isCallSheetOpen) {
				setIsCallSheetOpen(false);
			}
		}, [isCallSheetOpen, isMobile]);
		const handleBackClick = useCallback(() => {
			if (onCloseFullscreenView) {
				onCloseFullscreenView();
				return;
			}
			goBackOr('/');
		}, [onCloseFullscreenView]);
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
			if (wantsChromePinned) {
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
		}, [scheduleHudIdleState, wantsChromePinned]);
		useEffect(() => {
			if (!inPopout) return;
			scheduleHudIdleState();
		}, [inPopout, scheduleHudIdleState]);
		const handleVoiceRootPointerActivity = useCallback(
			(event: React.PointerEvent<HTMLDivElement>) => {
				if (event.pointerType === 'touch') return;
				setIsPointerHudActive(true);
				scheduleHudIdleState();
			},
			[scheduleHudIdleState],
		);
		const handleVoiceRootPointerLeave = useCallback(
			(event: React.PointerEvent<HTMLDivElement>) => {
				if (event.pointerType === 'touch') return;
				clearHudPointerTimeout();
				setIsPointerHudActive(false);
			},
			[clearHudPointerTimeout],
		);
		useEffect(() => {
			const container = containerRef.current;
			const ownerWindow = container?.ownerDocument.defaultView;
			if (!container || !ownerWindow) return;
			const handleFocusIn = (event: FocusEvent) => {
				const target = event.target as Element;
				setHudFocus({within: true, visible: target.matches(':focus-visible')});
			};
			const handleFocusOut = (event: FocusEvent) => {
				const nextTarget = event.relatedTarget as Node | null;
				if (nextTarget != null && container.contains(nextTarget)) return;
				setHudFocus(VOICE_HUD_NO_FOCUS);
			};
			const handleWindowBlur = () => {
				clearHudPointerTimeout();
				setIsPointerHudActive(false);
			};
			container.addEventListener('focusin', handleFocusIn);
			container.addEventListener('focusout', handleFocusOut);
			if (fluxerVoiceUi) ownerWindow.addEventListener('blur', handleWindowBlur);
			return () => {
				container.removeEventListener('focusin', handleFocusIn);
				container.removeEventListener('focusout', handleFocusOut);
				ownerWindow.removeEventListener('blur', handleWindowBlur);
				clearHudPointerTimeout();
			};
		}, [clearHudPointerTimeout, fluxerVoiceUi]);
		const isHudVisible = isVoiceHudVisible({
			pointerActive: isPointerHudActive,
			pinned: isChromePinned,
			keyboardMode: keyboardModeEnabled,
			focus: hudFocus,
		});
		const handleToggleFavorite = useCallback(() => {
			if (!channel) return;
			if (isFavorited) {
				Favorites.removeChannel(channel.id);
				ToastCommands.createToast({type: 'success', children: i18n._(REMOVED_FROM_FAVORITES_TOAST_DESCRIPTOR)});
				return;
			}
			Favorites.addChannel(channel.id, channel.guildId ?? ME);
			ToastCommands.createToast({type: 'success', children: i18n._(ADDED_TO_FAVORITES_TOAST_DESCRIPTOR)});
		}, [channel, isFavorited]);
		const handleOpenCallSheet = useCallback(() => setIsCallSheetOpen(true), []);
		const handleCloseCallSheet = useCallback(() => setIsCallSheetOpen(false), []);
		const handleToggleVoiceCallAppFullscreen = useCallback(() => {
			void toggleVoiceCallAppFullscreen();
		}, [toggleVoiceCallAppFullscreen]);
		const handlePopOutCall = useCallback(() => {
			const didOpen = PopoutWindowManager.openCallPopout({
				channelId: channel.id,
				guildId: channel.guildId ?? null,
				title: channel.name ?? i18n._(VOICE_CALL_DESCRIPTOR),
			});
			if (didOpen && isVoiceCallAppFullscreen) {
				void exitVoiceCallAppFullscreen();
			}
		}, [channel.guildId, channel.id, channel.name, exitVoiceCallAppFullscreen, i18n, isVoiceCallAppFullscreen]);
		const fullscreenButtonLabel = isVoiceCallAppFullscreen
			? i18n._(EXIT_FULLSCREEN_DESCRIPTOR)
			: i18n._(ENTER_FULLSCREEN_DESCRIPTOR);
		const FullscreenButtonIcon = useMemo(() => {
			const BaseIcon = isVoiceCallAppFullscreen ? CornersInIcon : CornersOutIcon;
			const BoldIcon = forwardRef<SVGSVGElement, React.ComponentProps<typeof BaseIcon>>((props, ref) => (
				<BaseIcon ref={ref} weight="fill" data-flx="voice.voice-call-view.bold-icon.base-icon" {...props} />
			));
			BoldIcon.displayName = 'FullscreenButtonIcon';
			return BoldIcon;
		}, [isVoiceCallAppFullscreen]);
		useEffect(() => {
			if (fullscreenRequestNonce == null) return;
			if (previousFullscreenRequestNonceRef.current === fullscreenRequestNonce) return;
			previousFullscreenRequestNonceRef.current = fullscreenRequestNonce;
			void enterVoiceCallAppFullscreen();
		}, [enterVoiceCallAppFullscreen, fullscreenRequestNonce]);
		const inheritedPortalHost = useContext(PortalHostContext);
		const effectivePortalHost = isVoiceCallAppFullscreen || inPopout ? portalHost : null;
		useVoiceCallFullscreenPortalHost(isVoiceCallAppFullscreen, effectivePortalHost);
		const FavoriteIcon = useMemo(() => {
			const Icon = forwardRef<SVGSVGElement, React.ComponentProps<typeof StarIcon>>((props, ref) => (
				<StarIcon
					ref={ref}
					weight={isFavorited ? 'fill' : 'bold'}
					data-flx="voice.voice-call-view.icon.star-icon"
					{...props}
				/>
			));
			Icon.displayName = 'FavoriteIcon';
			return Icon;
		}, [isFavorited]);
		const statsButton = isMobile ? (
			<ChannelHeaderIcon
				icon={ChartBarIcon}
				label={i18n._(CONNECTION_STATS_DESCRIPTOR)}
				isSelected={isStatsOpen}
				onClick={handleOpenMobileStatsSheet}
				aria-expanded={isStatsOpen}
				aria-haspopup="dialog"
				data-flx="voice.voice-call-view.voice-call-view-inner.channel-header-icon.stats-mobile"
			/>
		) : (
			<PopoverPopout
				{...statsPopoutProps}
				position="bottom-end"
				offsetMainAxis={8}
				render={({onClose}) => (
					<VoiceDetailsPopout
						onClose={onClose}
						data-flx="voice.voice-call-view.voice-call-view-inner.voice-details-popout"
					/>
				)}
				data-flx="voice.voice-call-view.voice-call-view-inner.popover-popout.stats"
			>
				<ChannelHeaderIcon
					icon={ChartBarIcon}
					label={i18n._(CONNECTION_STATS_DESCRIPTOR)}
					className={styles.voiceHeaderIconButton}
					isSelected={isStatsPopoutOpen}
					data-flx="voice.voice-call-view.voice-call-view-inner.channel-header-icon.stats-desktop"
				/>
			</PopoverPopout>
		);
		return (
			<PortalHostContext.Provider value={effectivePortalHost ?? inheritedPortalHost}>
				<div
					ref={containerRef}
					data-voice-call-root
					data-voice-call-popped-out={isPoppedOut ? 'true' : undefined}
					data-voice-stage-reconnecting={fluxerVoiceUi && stagePhase.status === 'reconnecting' ? 'true' : undefined}
					aria-busy={fluxerVoiceUi && stagePhase.busy ? 'true' : undefined}
					className={clsx(
						styles.root,
						styles.voiceRoot,
						isStage && stageTokens.tokens,
						isStage && styles.stageHud,
						fluxerVoiceUi && stageStyles.stageRoot,
						isFocusFullscreenLayout && styles.rootFocused,
						isVoiceCallAppFullscreen && styles.voiceCallFullscreen,
						mobileFocusMembersVisible && styles.mobileFocusMembersVisible,
						fluxerVoiceUi && isHudVisible && styles.hudVisible,
						!fluxerVoiceUi && styles.liveKitHud,
						!fluxerVoiceUi && isPointerHudActive && styles.pointerActive,
						!fluxerVoiceUi && isChromePinned && styles.contextMenuActive,
						!fluxerVoiceUi && keyboardModeEnabled && styles.keyboardModeActive,
						stageHudPinned && styles.stageHudPinned,
					)}
					style={{'--voice-call-corner-lift': `${cornerLift}px`} as React.CSSProperties}
					onPointerEnter={handleVoiceRootPointerActivity}
					onPointerMove={handleVoiceRootPointerActivity}
					onPointerDown={handleVoiceRootPointerActivity}
					onPointerLeave={handleVoiceRootPointerLeave}
					data-flx="voice.voice-call-view.voice-call-view-inner.root"
				>
					<VoiceDebugStatsForwarder data-flx="voice.voice-call-view.voice-call-view-inner.voice-debug-stats-forwarder" />
					<output
						className={styles.srOnly}
						aria-live="polite"
						aria-atomic="true"
						data-flx="voice.voice-call-view.voice-call-view-inner.sr-only"
					>
						{plural(
							{count: participantCount},
							{
								one: '# participant in call',
								other: '# participants in call',
							},
						)}
					</output>
					{isStage ? (
						<NativeDragRegion
							className={styles.stageHeaderArea}
							data-flx="voice.voice-call-view.voice-call-view-inner.stage-header-area"
						>
							<StageHeader
								channel={channel}
								onBack={isMobile ? handleBackClick : undefined}
								data-flx="voice.voice-call-view.voice-call-view-inner.stage-header"
							/>
						</NativeDragRegion>
					) : (
						<NativeDragRegion
							className={clsx(
								channelHeaderStyles.headerContainer,
								styles.voiceChrome,
								styles.voiceHeader,
								styles.voiceEdgeFadeTop,
							)}
							data-flx="voice.voice-call-view.voice-call-view-inner.voice-chrome"
						>
							<div
								className={channelHeaderStyles.headerLeftSection}
								data-flx="voice.voice-call-view.voice-call-view-inner.div"
							>
								{isMobile ? (
									<FocusRing offset={-2} data-flx="voice.voice-call-view.voice-call-view-inner.focus-ring">
										<button
											type="button"
											className={channelHeaderStyles.backButton}
											onClick={handleBackClick}
											aria-label={i18n._(BACK_TO_VOICE_CHANNEL_DESCRIPTOR)}
											data-flx="voice.voice-call-view.voice-call-view-inner.button.back-click"
										>
											<ArrowLeftIcon
												className={channelHeaderStyles.backIconBold}
												weight="bold"
												data-flx="voice.voice-call-view.voice-call-view-inner.arrow-left-icon"
											/>
										</button>
									</FocusRing>
								) : (
									<FocusRing offset={-2} data-flx="voice.voice-call-view.voice-call-view-inner.focus-ring--2">
										<button
											type="button"
											className={clsx(channelHeaderStyles.backButtonDesktop, styles.voiceHeaderBackButton)}
											onClick={handleBackClick}
											aria-label={i18n._(BACK_TO_VOICE_CHANNEL_DESCRIPTOR)}
											data-flx="voice.voice-call-view.voice-call-view-inner.button.back-click--2"
										>
											<ListIcon
												weight="bold"
												className={channelHeaderStyles.backIcon}
												data-flx="voice.voice-call-view.voice-call-view-inner.list-icon"
											/>
										</button>
									</FocusRing>
								)}
								<div
									className={channelHeaderStyles.leftContentContainer}
									data-flx="voice.voice-call-view.voice-call-view-inner.div--2"
								>
									<div
										className={channelHeaderStyles.channelInfoContainer}
										data-flx="voice.voice-call-view.voice-call-view-inner.div--3"
									>
										<ChannelIcon
											channel={channel}
											className={channelHeaderStyles.channelIcon}
											data-flx="voice.voice-call-view.voice-call-view-inner.channel-icon"
										/>
										<span
											className={channelHeaderStyles.channelName}
											data-flx="voice.voice-call-view.voice-call-view-inner.span"
										>
											{channel.name ?? ''}
										</span>
										{fluxerVoiceUi && (
											<VoiceStageStatusLine
												guildId={channel.guildId ?? null}
												channelId={channel.id}
												data-flx="voice.voice-call-view.voice-call-view-inner.voice-stage-status-line"
											/>
										)}
									</div>
								</div>
							</div>
							<div
								className={channelHeaderStyles.headerRightSection}
								data-flx="voice.voice-call-view.voice-call-view-inner.div--4"
							>
								{isFocusedOnScreenShare && focusedStreamerUser && (
									<div
										className={channelHeaderStyles.voiceCallHeaderSupplement}
										data-flx="voice.voice-call-view.voice-call-view-inner.stream-focus-header-info-wrapper"
									>
										<StreamFocusHeaderInfo
											streamerUser={focusedStreamerUser}
											streamerDisplayName={focusedStreamerDisplayName}
											viewerUsers={spectatorUsers}
											spectatorEntries={spectatorEntries}
											trackInfo={focusedStreamTrackInfo}
											guildId={channel.guildId ?? undefined}
											channelId={channel.id}
											onOpenChange={handleSpectatorsPopoutOpenChange}
											data-flx="voice.voice-call-view.voice-call-view-inner.stream-focus-header-info"
										/>
									</div>
								)}
								{channel && !isMobile && Accessibility.showFavorites && (
									<ChannelHeaderIcon
										icon={FavoriteIcon}
										label={
											isFavorited
												? i18n._(removeFromFavoriteChannelsDescriptor())
												: i18n._(addToFavoriteChannelsDescriptor())
										}
										className={styles.voiceHeaderIconButton}
										isSelected={isFavorited}
										onClick={handleToggleFavorite}
										data-flx="voice.voice-call-view.voice-call-view-inner.channel-header-icon.toggle-favorite"
									/>
								)}
								{!fluxerVoiceUi && connectionStateText && (
									<div
										className={clsx(
											styles.connectionStatusContainer,
											normalizedConnectionState === VoiceEngineConnectionState.Connecting && styles.statusConnecting,
											(normalizedConnectionState === VoiceEngineConnectionState.Reconnecting ||
												normalizedConnectionState === VoiceEngineConnectionState.SignalReconnecting) &&
												styles.statusReconnecting,
											normalizedConnectionState === VoiceEngineConnectionState.Disconnected &&
												styles.statusDisconnected,
											normalizedConnectionState === VoiceEngineConnectionState.Connected && styles.statusConnected,
										)}
										data-flx="voice.voice-call-view.voice-call-view-inner.connection-status-container"
									>
										<div
											className={styles.connectionStatusDot}
											data-flx="voice.voice-call-view.voice-call-view-inner.connection-status-dot"
										/>
										{connectionStateText}
									</div>
								)}
								{statsButton}
								{isMobile && (
									<ChannelHeaderIcon
										icon={PhoneIcon}
										label={i18n._(VIEW_CALL_CONTROLS_DESCRIPTOR)}
										onClick={handleOpenCallSheet}
										data-flx="voice.voice-call-view.voice-call-view-inner.channel-header-icon.open-call-sheet"
									/>
								)}
								{!isMobile && (
									<StaffToolsButton
										className={styles.voiceHeaderIconButton}
										data-flx="voice.voice-call-view.voice-call-view-inner.staff-tools-button"
									/>
								)}
								{!isMobile && (
									<InboxButton
										className={styles.voiceHeaderIconButton}
										data-flx="voice.voice-call-view.voice-call-view-inner.inbox-button"
									/>
								)}
							</div>
						</NativeDragRegion>
					)}
					<div className={mainContentClassName} data-flx="voice.voice-call-view.voice-call-view-inner.div--5">
						{isStage && (
							<StageView
								channel={channel}
								tracks={stageTracks}
								data-flx="voice.voice-call-view.voice-call-view-inner.stage-view"
							/>
						)}
						{!isStage && hasRenderableTiles && (
							<VoiceCallLayoutContent
								channel={channel}
								layoutMode={effectiveLayoutMode}
								focusMainTrack={effectiveFocusMainTrack}
								carouselTracks={carouselTracks}
								filteredCameraTracks={filteredCameraTracks}
								gridEntries={gridEntries}
								hasScreenShare={hasScreenShare}
								pinnedParticipantIdentity={pinnedParticipantIdentity}
								isVoiceCallAppFullscreen={isMobile || isVoiceCallAppFullscreen}
								onGridCapacityChange={handleGridCapacityChange}
								onExpandUser={handleExpandUser}
								data-flx="voice.voice-call-view.voice-call-view-inner.voice-call-layout-content"
							/>
						)}
						{!isStage && !hasRenderableTiles && (
							<div
								className={styles.audioAvatarFallback}
								data-flx="voice.voice-call-view.voice-call-view-inner.audio-avatar-fallback"
							>
								<VoiceChannelParticipantAvatarList
									guildId={channel.guildId ?? null}
									channelId={channel.id}
									className={styles.audioAvatarFallbackList}
									data-flx="voice.voice-call-view.voice-call-view-inner.audio-avatar-fallback-list"
								/>
							</div>
						)}
					</div>
					<div
						className={clsx(
							styles.controlBarContainer,
							CALL_SURFACE_CLASS_NAME,
							isStage ? styles.stageControlBar : [styles.voiceChrome, styles.voiceEdgeFadeBottom],
							isStage && (isFocusFullscreenLayout ? styles.stageHudItem : styles.stageHudBar),
							isStage && !fluxerVoiceUi && styles.stageHudItem,
						)}
						data-flx="voice.voice-call-view.voice-call-view-inner.control-bar-container"
					>
						<VoiceControlBar data-flx="voice.voice-call-view.voice-call-view-inner.voice-control-bar" />
					</div>
					<VoiceCallCornerControls
						wrapClassName={clsx(
							styles.fullscreenButtonWrap,
							CALL_SURFACE_CLASS_NAME,
							isStage ? styles.stageHudItem : styles.voiceChrome,
						)}
						buttonClassName={styles.voiceHeaderIconButton}
						showPopout={!inPopout && !isMobile && isVoicePopoutSupported()}
						onPopOut={handlePopOutCall}
						showFullscreen={!inPopout && supportsVoiceCallAppFullscreen}
						isFullscreen={isVoiceCallAppFullscreen}
						fullscreenLabel={fullscreenButtonLabel}
						fullscreenIcon={FullscreenButtonIcon}
						onToggleFullscreen={handleToggleVoiceCallAppFullscreen}
						volumeControl={
							<FocusedStreamVolumeControl
								track={isFocusedOnScreenShare ? effectiveFocusMainTrack : null}
								guildId={channel.guildId}
								channelId={channel.id}
								className={styles.voiceHeaderIconButton}
								data-flx="voice.voice-call-view.voice-call-view-inner.focused-stream-volume-control"
							/>
						}
						data-flx="voice.voice-call-view.voice-call-view-inner.voice-call-corner-controls"
					/>
					{isMobile && (
						<BottomSheet
							isOpen={isMobileStatsSheetOpen}
							onClose={handleCloseMobileStatsSheet}
							title={i18n._(CONNECTION_STATS_DESCRIPTOR)}
							snapPoints={[0.3, 0.65, 0.9]}
							data-flx="voice.voice-call-view.voice-call-view-inner.bottom-sheet"
						>
							<VoiceDetailsPopout
								hideHeader
								onClose={handleCloseMobileStatsSheet}
								data-flx="voice.voice-call-view.voice-call-view-inner.voice-details-popout.mobile"
							/>
						</BottomSheet>
					)}
					{isMobile && (
						<BottomSheet
							isOpen={isCallSheetOpen}
							onClose={handleCloseCallSheet}
							title={channel.name ?? i18n._(VOICE_CALL_DESCRIPTOR)}
							snapPoints={[0.35, 0.65, 0.95]}
							disablePadding
							surface="primary"
							data-flx="voice.voice-call-view.voice-call-view-inner.bottom-sheet--2"
						>
							<div
								className={styles.voiceCallSheetContent}
								data-flx="voice.voice-call-view.voice-call-view-inner.voice-call-sheet-content"
							>
								<CompactVoiceCallView
									channel={channel}
									className={styles.voiceCallSheetCompact}
									data-flx="voice.voice-call-view.voice-call-view-inner.voice-call-sheet-compact"
								/>
							</div>
						</BottomSheet>
					)}
					<VoiceRegionTeleportOverlay data-flx="voice.voice-call-view.voice-call-view-inner.region-teleport-overlay" />
					<div
						ref={setPortalHostRef}
						data-voice-call-portal-host
						data-flx="voice.voice-call-view.voice-call-view-inner.portal-host"
					/>
					{shouldRenderPoppedOutOverlay(poppedOutTransition.snapshot) && (
						<PoppedOutOverlay
							popoutKey={getVoiceCallPopoutKey(channel.id)}
							variant="call"
							stage={isStage}
							transition={selectPoppedOutOverlayTransition(poppedOutTransition.snapshot)}
							onTransitionEnd={poppedOutTransition.handleTransitionEnd}
							data-flx="voice.voice-call-view.voice-call-view-inner.popped-out-overlay"
						/>
					)}
				</div>
			</PortalHostContext.Provider>
		);
	},
);

function hasValidRoomForVoiceCallView(channel: Channel): boolean {
	return hasValidRoomForVoiceCallContext(channel.id, channel.guildId);
}

const VoiceCallPendingView = observer(function VoiceCallPendingView({
	channel,
	fullscreenRequestNonce,
	onCloseFullscreenView,
}: VoiceCallViewProps) {
	const {i18n} = useLingui();
	const containerRef = useRef<HTMLDivElement>(null);
	const previousFullscreenRequestNonceRef = useRef<number | undefined>(undefined);
	const isMobile = MobileLayout.isMobileLayout();
	const {
		isFullscreen: isVoiceCallAppFullscreen,
		supportsFullscreen: supportsVoiceCallAppFullscreen,
		enterFullscreen: enterVoiceCallAppFullscreen,
		toggleFullscreen: toggleVoiceCallAppFullscreen,
	} = useVoiceCallAppFullscreen({containerRef});
	const handleBackClick = useCallback(() => {
		if (onCloseFullscreenView) {
			onCloseFullscreenView();
			return;
		}
		goBackOr('/');
	}, [onCloseFullscreenView]);
	const handleToggleVoiceCallAppFullscreen = useCallback(() => {
		void toggleVoiceCallAppFullscreen();
	}, [toggleVoiceCallAppFullscreen]);
	const fullscreenButtonLabel = isVoiceCallAppFullscreen
		? i18n._(EXIT_FULLSCREEN_DESCRIPTOR)
		: i18n._(ENTER_FULLSCREEN_DESCRIPTOR);
	const FullscreenButtonIcon = useMemo(() => {
		const BaseIcon = isVoiceCallAppFullscreen ? CornersInIcon : CornersOutIcon;
		const BoldIcon = forwardRef<SVGSVGElement, React.ComponentProps<typeof BaseIcon>>((props, ref) => (
			<BaseIcon ref={ref} weight="fill" data-flx="voice.voice-call-view.pending.bold-icon.base-icon" {...props} />
		));
		BoldIcon.displayName = 'PendingFullscreenButtonIcon';
		return BoldIcon;
	}, [isVoiceCallAppFullscreen]);
	useEffect(() => {
		if (fullscreenRequestNonce == null) return;
		if (previousFullscreenRequestNonceRef.current === fullscreenRequestNonce) return;
		previousFullscreenRequestNonceRef.current = fullscreenRequestNonce;
		void enterVoiceCallAppFullscreen();
	}, [enterVoiceCallAppFullscreen, fullscreenRequestNonce]);
	return (
		<div
			ref={containerRef}
			data-voice-call-root
			className={clsx(
				styles.root,
				styles.voiceRoot,
				styles.forceHudVisible,
				isVoiceCallAppFullscreen && styles.voiceCallFullscreen,
			)}
			aria-busy={
				!isFluxerVoiceUiIn(channel.id) || selectVoiceStagePhaseFor(channel.guildId ?? null, channel.id).busy
					? 'true'
					: undefined
			}
			data-flx="voice.voice-call-view.pending.root"
		>
			<NativeDragRegion
				className={clsx(channelHeaderStyles.headerContainer, styles.voiceChrome, styles.voiceHeader)}
				data-flx="voice.voice-call-view.pending.voice-chrome"
			>
				<div className={channelHeaderStyles.headerLeftSection} data-flx="voice.voice-call-view.pending.header-left">
					<FocusRing offset={-2} data-flx="voice.voice-call-view.pending.focus-ring">
						<button
							type="button"
							className={
								isMobile
									? channelHeaderStyles.backButton
									: clsx(channelHeaderStyles.backButtonDesktop, styles.voiceHeaderBackButton)
							}
							onClick={handleBackClick}
							aria-label={i18n._(BACK_TO_VOICE_CHANNEL_DESCRIPTOR)}
							data-flx="voice.voice-call-view.pending.button.back-click"
						>
							{isMobile ? (
								<ArrowLeftIcon
									className={channelHeaderStyles.backIconBold}
									weight="bold"
									data-flx="voice.voice-call-view.pending.arrow-left-icon"
								/>
							) : (
								<ListIcon
									weight="bold"
									className={channelHeaderStyles.backIcon}
									data-flx="voice.voice-call-view.pending.list-icon"
								/>
							)}
						</button>
					</FocusRing>
					<div
						className={channelHeaderStyles.leftContentContainer}
						data-flx="voice.voice-call-view.pending.left-content-container"
					>
						<div
							className={channelHeaderStyles.channelInfoContainer}
							data-flx="voice.voice-call-view.pending.channel-info-container"
						>
							<ChannelIcon
								channel={channel}
								className={channelHeaderStyles.channelIcon}
								data-flx="voice.voice-call-view.voice-call-pending-view.channel-icon"
							/>
							<span className={channelHeaderStyles.channelName} data-flx="voice.voice-call-view.pending.channel-name">
								{channel.name ?? ''}
							</span>
							{isFluxerVoiceUiIn(channel.id) && (
								<VoiceStageStatusLine
									guildId={channel.guildId ?? null}
									channelId={channel.id}
									data-flx="voice.voice-call-view.pending.voice-stage-status-line"
								/>
							)}
						</div>
					</div>
				</div>
			</NativeDragRegion>
			<div className={styles.voiceCallPendingMain} data-flx="voice.voice-call-view.pending.main" />
			<div
				className={clsx(styles.controlBarContainer, styles.voiceChrome)}
				data-flx="voice.voice-call-view.pending.footer"
			/>
			<div
				className={clsx(styles.fullscreenButtonWrap, styles.voiceChrome)}
				data-flx="voice.voice-call-view.pending.fullscreen-button-wrap"
			>
				{supportsVoiceCallAppFullscreen && (
					<ChannelHeaderIcon
						icon={FullscreenButtonIcon}
						label={fullscreenButtonLabel}
						className={styles.voiceHeaderIconButton}
						isSelected={isVoiceCallAppFullscreen}
						onClick={handleToggleVoiceCallAppFullscreen}
						data-flx="voice.voice-call-view.pending.channel-header-icon.toggle-voice-call-app-fullscreen"
					/>
				)}
			</div>
		</div>
	);
});
const VoiceCallViewUnscoped = observer(
	({channel, fullscreenRequestNonce, onCloseFullscreenView, inPopout = false}: VoiceCallViewProps) => {
		useMediaEngineVersion();
		useVoiceCallViewPresence(channel.id, true);
		if (!hasValidRoomForVoiceCallView(channel)) {
			return (
				<VoiceCallPendingView
					channel={channel}
					fullscreenRequestNonce={fullscreenRequestNonce}
					onCloseFullscreenView={onCloseFullscreenView}
					data-flx="voice.voice-call-view.voice-call-pending-view"
				/>
			);
		}
		return (
			<VoiceCallViewInner
				channel={channel}
				fullscreenRequestNonce={fullscreenRequestNonce}
				onCloseFullscreenView={onCloseFullscreenView}
				inPopout={inPopout}
				data-flx="voice.voice-call-view.voice-call-view-inner"
			/>
		);
	},
);

export const VoiceCallView = withVoiceRoomScope(VoiceCallViewUnscoped);
