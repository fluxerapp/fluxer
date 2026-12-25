// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	AccountGateBarrier,
	AccountLimitedBarrier,
	BlockedUserBarrier,
	SystemDmBarrier,
} from '@app/features/channel/components/barriers/BarrierComponents';
import {ChannelChatLayout} from '@app/features/channel/components/ChannelChatLayout';
import {ChannelHeader} from '@app/features/channel/components/ChannelHeader';
import styles from '@app/features/channel/components/ChannelIndexPage.module.css';
import {ChannelMembers} from '@app/features/channel/components/ChannelMembers';
import {Messages} from '@app/features/channel/components/ChannelMessages';
import {ChannelSearchResults} from '@app/features/channel/components/ChannelSearchResults';
import {ChannelTextarea} from '@app/features/channel/components/ChannelTextarea';
import {ChannelCompactCallSurface} from '@app/features/channel/components/channel_view/ChannelCompactCallSurface';
import {ChannelViewScaffold} from '@app/features/channel/components/channel_view/ChannelViewScaffold';
import {CallControls} from '@app/features/channel/components/channel_view/dm_channel_view/CallControls';
import {CallParticipantsRow} from '@app/features/channel/components/channel_view/dm_channel_view/CallParticipantsRow';
import {
	CALL_AVAILABLE_DESCRIPTOR,
	IN_CALL_DESCRIPTOR,
	IN_CALL_ON_ANOTHER_DEVICE_DESCRIPTOR,
	logger,
	RESIZE_CALL_VIEW_DESCRIPTOR,
	VIEW_CALL_DESCRIPTOR,
	VIEW_INCOMING_CALL_DESCRIPTOR,
} from '@app/features/channel/components/channel_view/dm_channel_view/shared';
import {LiveKitDMChannelView} from '@app/features/channel/components/channel_view/livekit_dm_channel_view/LiveKitDMChannelView';
import {useCallHeaderState} from '@app/features/channel/components/channel_view/useCallHeaderState';
import {useChannelSearchState} from '@app/features/channel/components/channel_view/useChannelSearchState';
import {useVoiceCallChromePinState} from '@app/features/channel/components/channel_view/useVoiceCallChromePinState';
import dmStyles from '@app/features/channel/components/direct_message/DMChannelView.module.css';
import {useChannelPanelVisibility} from '@app/features/channel/hooks/useChannelPanelVisibility';
import ChannelChatReveal from '@app/features/channel/state/ChannelChatReveal';
import Channels from '@app/features/channel/state/Channels';
import * as ChannelUtils from '@app/features/channel/utils/ChannelUtils';
import {INCOMING_CALL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {useMemberListVisible} from '@app/features/member/hooks/useMemberListVisible';
import LocationSplit from '@app/features/navigation/state/LocationSplit';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import ReadStates from '@app/features/read_state/state/ReadStates';
import Relationships from '@app/features/relationship/state/Relationships';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {isMobileExperienceEnabled} from '@app/features/ui/utils/MobileExperience';
import Users from '@app/features/user/state/Users';
import {canPerform} from '@app/features/user/utils/AccountGates';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import * as CallCommands from '@app/features/voice/commands/CallCommands';
import {useCompactVoiceCallResize} from '@app/features/voice/components/compact_voice_call_view/useCompactVoiceCallResize';
import {
	LazyCompactVoiceCallStreamHeaderInfo,
	LazyDirectCallLobbyBottomSheet,
	LazyVoiceCallView,
} from '@app/features/voice/components/LazyVoiceComponents';
import {PoppedOutBar} from '@app/features/voice/components/popout/PoppedOutBar';
import stageStyles from '@app/features/voice/components/stage/VoiceStage.module.css';
import {VoiceStageStatusLine} from '@app/features/voice/components/stage/VoiceStageStatusLine';
import {useVoiceCallFullscreenViewState} from '@app/features/voice/components/useVoiceCallAppFullscreen';
import barStyles from '@app/features/voice/components/VoiceControlBar.module.css';
import {VoiceE2EEIndicator} from '@app/features/voice/components/VoiceE2EEIndicator';
import {VOICE_CONNECTION_FAILED_DESCRIPTOR} from '@app/features/voice/components/voice_connection_status/VoiceConnectionStatusMessages';
import type {VoiceJoinInputEvent} from '@app/features/voice/engine/VoiceJoinGuards';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {useCompactCallExpansionState} from '@app/features/voice/hooks/useCompactCallExpansionState';
import {COMPACT_VOICE_CALL_HEIGHT_MIN, getCompactCallHeightKey} from '@app/features/voice/state/CompactVoiceCallHeight';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import PopoutWindowManager from '@app/features/voice/state/PopoutWindowManager';
import {VOICE_CALL_DESCRIPTOR} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import {TierGatedActions} from '@fluxer/constants/src/AccountTierConstants';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {Trans, useLingui} from '@lingui/react/macro';
import {ChatTeardropIcon, PhoneIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {type ReactNode, useCallback, useEffect, useMemo, useRef, useState} from 'react';

interface DMChannelViewProps {
	channelId: string;
}

const FluxerDMChannelView = observer(({channelId}: DMChannelViewProps) => {
	const {i18n} = useLingui();
	const channel = Channels.getChannel(channelId);
	const recipientId = channel?.recipientIds?.[0];
	const recipient = recipientId ? Users.getUser(recipientId) : null;
	const isRecipientBlocked = recipientId ? Relationships.isBlocked(recipientId) : false;
	const directMessageGate = canPerform(Users.currentUser, TierGatedActions.DIRECT_MESSAGE);
	const isCurrentUserLimited = Users.currentUser?.accountLimited === true;
	const isSystemDm = channel ? ChannelUtils.isSystemDmChannel(channel) : false;
	const isDM = channel?.type === ChannelTypes.DM;
	const isGroupDM = channel?.type === ChannelTypes.GROUP_DM;
	const isPersonalNotes = channel?.type === ChannelTypes.DM_PERSONAL_NOTES;
	const currentChannelId = channel?.id ?? null;
	const mediaConnected = VoiceRuntime.connected;
	const mediaChannelId = VoiceRuntime.channelId;
	const mediaGuildId = VoiceRuntime.guildId;
	const room = VoiceRuntime.room;
	const searchState = useChannelSearchState(channel);
	const {
		isSearchActive,
		handleSearchClose,
		handleSearchSubmit,
		searchRefreshKey,
		activeSearchQuery,
		activeSearchSegments,
	} = searchState;
	const {enabled: isMobileLayout} = MobileLayout;
	const isSearchPanelVisible = isSearchActive && !isMobileLayout;
	useChannelPanelVisibility(channelId, isSearchPanelVisible);
	const displayName = channel ? ChannelUtils.getDMDisplayName(channel) : null;
	const title = isDM && displayName ? `@${displayName}` : displayName;
	useFluxerDocumentTitle(title);
	const callHeaderState = useCallHeaderState(channel);
	const call = callHeaderState.call;
	const showCompactVoiceView = callHeaderState.isCallTargetHere;
	const isCallRevealedHere = callHeaderState.isCallRevealedHere && room !== null;
	const memberListDefaultHiddenForChannel = Boolean(isGroupDM && showCompactVoiceView);
	const isMemberListVisible = useMemberListVisible({
		channelId: currentChannelId,
		defaultHiddenForChannel: memberListDefaultHiddenForChannel,
	});
	useChannelPanelVisibility(channelId, isMemberListVisible);
	const callExistsAndOngoing = callHeaderState.callExistsAndOngoing;
	const controlsVariant = callHeaderState.controlsVariant;
	const showCallBackground = callExistsAndOngoing && controlsVariant !== 'hidden';
	const hasCallSheet = call !== null || callHeaderState.isCallTargetHere;
	const compactCallUnreadCount = currentChannelId ? ReadStates.getUnreadCount(currentChannelId) : 0;
	const isMobileExperience = isMobileExperienceEnabled();
	const isCallPoppedOut =
		showCompactVoiceView &&
		!isMobileExperience &&
		currentChannelId != null &&
		PopoutWindowManager.isCallPopoutOpenForChannel(currentChannelId);
	const isCompactCallResizable = !isMobileExperience;
	const compactCallHeightMin = COMPACT_VOICE_CALL_HEIGHT_MIN;
	const compactCallHeightKey = currentChannelId
		? getCompactCallHeightKey(currentChannelId, call?.messageId ?? null)
		: null;
	const compactCallContainerRef = useRef<HTMLDivElement>(null);
	const {
		compactHeight: compactCallBannerHeight,
		maxHeight: compactCallMaxHeight,
		isResizing: isResizingCompactCallBanner,
		handleResizePointerDown: handleCompactCallResizePointerDown,
		handleResizeKeyDown: handleCompactCallResizeKeyDown,
	} = useCompactVoiceCallResize({
		containerRef: compactCallContainerRef,
		heightKey: compactCallHeightKey ?? '',
		isResizable: isCompactCallResizable && compactCallHeightKey != null,
		compactHeightMin: compactCallHeightMin,
	});
	const compactCallBannerWrapperStyle =
		isCompactCallResizable && compactCallHeightKey != null && compactCallBannerHeight != null
			? {height: compactCallBannerHeight, minHeight: compactCallHeightMin, maxHeight: compactCallMaxHeight}
			: undefined;
	const [isCallSheetOpen, setIsCallSheetOpen] = useState(false);
	const {
		showFullscreenView: showVoiceCallViewForFullscreen,
		fullscreenRequestNonce: voiceCallFullscreenRequestNonce,
		openFullscreenView: handleOpenVoiceCallFullscreenView,
		closeFullscreenView: handleCloseVoiceCallFullscreenView,
	} = useVoiceCallFullscreenViewState({
		active: showCompactVoiceView,
		scopeKey: `dm-call:${channelId}`,
	});
	const {
		isExpanded: isCompactCallExpandedStored,
		setExpanded: setCompactCallExpanded,
		toggleExpanded: handleToggleCompactCallExpanded,
	} = useCompactCallExpansionState({
		storageKey: compactCallHeightKey,
		defaultExpanded: false,
	});
	const chatRevealRequested = currentChannelId != null && ChannelChatReveal.isRequested(currentChannelId);
	const isCompactCallExpanded = isCompactCallExpandedStored && !chatRevealRequested;
	useEffect(() => {
		if (!showCompactVoiceView || !currentChannelId) return;
		return ComponentBus.subscribe('COMPACT_VOICE_CALL_EXPANSION_TOGGLE', (payload?: unknown) => {
			const {channelId: targetChannelId} = (payload ?? {}) as {channelId?: string};
			if (targetChannelId && targetChannelId !== currentChannelId) return false;
			if (isCallPoppedOut) return false;
			handleToggleCompactCallExpanded();
			return true;
		});
	}, [currentChannelId, handleToggleCompactCallExpanded, isCallPoppedOut, showCompactVoiceView]);
	const {
		voiceCallChromeRef,
		isVoiceCallChromePinned,
		setIsVoiceCallChromePinnedByHeader,
		setIsVoiceCallChromePinnedByStreamInfo,
	} = useVoiceCallChromePinState();
	const wasVoiceCallFullscreenViewOpenRef = useRef(false);
	const handleCloseCompactCallFullscreenView = useCallback(() => {
		setCompactCallExpanded(false);
		handleCloseVoiceCallFullscreenView();
	}, [handleCloseVoiceCallFullscreenView, setCompactCallExpanded]);
	useEffect(() => {
		if (wasVoiceCallFullscreenViewOpenRef.current && !showVoiceCallViewForFullscreen) {
			setCompactCallExpanded(false);
		}
		wasVoiceCallFullscreenViewOpenRef.current = showVoiceCallViewForFullscreen;
	}, [setCompactCallExpanded, showVoiceCallViewForFullscreen]);
	useEffect(() => {
		if (!chatRevealRequested || currentChannelId == null) return;
		ChannelChatReveal.consume(currentChannelId);
		if (showVoiceCallViewForFullscreen) {
			handleCloseVoiceCallFullscreenView();
		}
		if (isCompactCallExpandedStored) {
			setCompactCallExpanded(false);
		}
	}, [
		chatRevealRequested,
		currentChannelId,
		handleCloseVoiceCallFullscreenView,
		isCompactCallExpandedStored,
		setCompactCallExpanded,
		showVoiceCallViewForFullscreen,
	]);
	const handleOpenCallSheet = useCallback(() => setIsCallSheetOpen(true), []);
	const handleCloseCallSheet = useCallback(() => setIsCallSheetOpen(false), []);
	useEffect(() => {
		if (!callExistsAndOngoing) {
			setIsCallSheetOpen(false);
		}
	}, [callExistsAndOngoing]);
	useEffect(() => {
		logger.debug('voice connection state', {
			channelId,
			connected: mediaConnected,
			mediaChannelId,
			mediaGuildId,
			hasRoom: Boolean(room),
			showCompactVoiceView,
		});
	}, [channelId, mediaConnected, mediaChannelId, mediaGuildId, room, showCompactVoiceView]);
	useEffect(() => {
		logger.debug('compact voice view render decision', {
			channelId,
			showCompactVoiceView,
			roomName: room?.name ?? null,
		});
	}, [channelId, showCompactVoiceView, room]);
	const handleJoinCall = useCallback(
		(event: VoiceJoinInputEvent) => {
			if (!currentChannelId) return;
			CallCommands.joinCall(currentChannelId, event.timeStamp, {answer: controlsVariant === 'incoming'});
		},
		[controlsVariant, currentChannelId],
	);
	const handleRejectIncomingCall = useCallback(() => {
		if (currentChannelId) CallCommands.rejectCall(currentChannelId);
	}, [currentChannelId]);
	const handleIgnoreIncomingCall = useCallback(() => {
		if (currentChannelId) CallCommands.ignoreCall(currentChannelId);
	}, [currentChannelId]);
	const shouldRenderMemberList = Boolean(
		isGroupDM && isMemberListVisible && !isSearchActive && LocationSplit.visibleChannelId === null,
	);
	const callStatusLabel = useMemo(() => {
		switch (controlsVariant) {
			case 'incoming':
				return i18n._(INCOMING_CALL_DESCRIPTOR);
			case 'join':
				return i18n._(CALL_AVAILABLE_DESCRIPTOR);
			case 'joining':
				return callHeaderState.isCallFailedHere
					? i18n._(VOICE_CONNECTION_FAILED_DESCRIPTOR)
					: i18n._(VOICE_CALL_DESCRIPTOR);
			case 'inCall':
				return callHeaderState.isDeviceInRoomForChannelCall
					? i18n._(IN_CALL_DESCRIPTOR)
					: i18n._(IN_CALL_ON_ANOTHER_DEVICE_DESCRIPTOR);
			default:
				return i18n._(VOICE_CALL_DESCRIPTOR);
		}
	}, [callHeaderState.isCallFailedHere, callHeaderState.isDeviceInRoomForChannelCall, controlsVariant, i18n.locale]);
	const compactVoiceCallHeaderSupplement =
		channel && isCallRevealedHere ? (
			<LazyCompactVoiceCallStreamHeaderInfo
				channel={channel}
				enabled={isCallRevealedHere}
				onOpenChange={setIsVoiceCallChromePinnedByStreamInfo}
				data-flx="channel.channel-view.dm-channel-view.compact-voice-call-header-supplement.compact-voice-call-stream-header-info"
			/>
		) : null;
	const callSheetButtonLabel = useMemo(() => {
		if (controlsVariant === 'incoming') return i18n._(VIEW_INCOMING_CALL_DESCRIPTOR);
		return i18n._(VIEW_CALL_DESCRIPTOR);
	}, [controlsVariant, i18n.locale]);
	const isCompactCallChatSuppressed = showCompactVoiceView && isCompactCallExpanded && !isCallPoppedOut;
	if (!channel) {
		return (
			<div className={dmStyles.emptyState} data-flx="channel.channel-view.dm-channel-view.div">
				<ChatTeardropIcon
					weight="fill"
					className={dmStyles.emptyStateIcon}
					data-flx="channel.channel-view.dm-channel-view.chat-teardrop-icon"
				/>
				<h2 className={dmStyles.emptyStateTitle} data-flx="channel.channel-view.dm-channel-view.h2">
					<Trans>Conversation not found</Trans>
				</h2>
				<p className={dmStyles.emptyStateDescription} data-flx="channel.channel-view.dm-channel-view.p">
					<Trans>This conversation is no longer available.</Trans>
				</p>
			</div>
		);
	}
	if (isDM && !recipient) {
		return (
			<div className={dmStyles.emptyState} data-flx="channel.channel-view.dm-channel-view.div--2">
				<ChatTeardropIcon
					weight="fill"
					className={dmStyles.emptyStateIcon}
					data-flx="channel.channel-view.dm-channel-view.chat-teardrop-icon--2"
				/>
				<h2 className={dmStyles.emptyStateTitle} data-flx="channel.channel-view.dm-channel-view.h2--2">
					<Trans>User not found</Trans>
				</h2>
				<p className={dmStyles.emptyStateDescription} data-flx="channel.channel-view.dm-channel-view.p--2">
					<Trans>This user is no longer available.</Trans>
				</p>
			</div>
		);
	}
	if (showVoiceCallViewForFullscreen && showCompactVoiceView && !isCallPoppedOut) {
		return (
			<div
				className={styles.voiceChannelContainer}
				data-flx="channel.channel-view.dm-channel-view.voice-channel-container"
			>
				<LazyVoiceCallView
					channel={channel}
					fullscreenRequestNonce={voiceCallFullscreenRequestNonce}
					onCloseFullscreenView={handleCloseCompactCallFullscreenView}
					data-flx="channel.channel-view.dm-channel-view.voice-call-view"
				/>
			</div>
		);
	}
	const mobileCallControls = (
		<CallControls
			mode="mobile"
			controlsVariant={controlsVariant}
			currentChannelId={currentChannelId}
			isDeviceInRoomForChannelCall={callHeaderState.isDeviceInRoomForChannelCall}
			onJoinCall={handleJoinCall}
			onRejectIncomingCall={handleRejectIncomingCall}
			onIgnoreIncomingCall={handleIgnoreIncomingCall}
			data-flx="channel.channel-view.dm-channel-view.call-controls"
		/>
	);
	const voiceControlBarCallControls = (
		<CallControls
			mode="voiceControlBar"
			controlsVariant={controlsVariant}
			currentChannelId={currentChannelId}
			isDeviceInRoomForChannelCall={callHeaderState.isDeviceInRoomForChannelCall}
			onJoinCall={handleJoinCall}
			onRejectIncomingCall={handleRejectIncomingCall}
			onIgnoreIncomingCall={handleIgnoreIncomingCall}
			data-flx="channel.channel-view.dm-channel-view.call-controls--2"
		/>
	);
	const dmStageSlot = {
		join: (
			<div
				className={clsx(barStyles.container, stageStyles.joinContainer)}
				data-flx="channel.channel-view.dm-channel-view.stage-join-container"
			>
				<CallControls
					mode="voiceControlBar"
					controlsVariant="join"
					currentChannelId={currentChannelId}
					isDeviceInRoomForChannelCall={false}
					onJoinCall={handleJoinCall}
					onRejectIncomingCall={handleRejectIncomingCall}
					onIgnoreIncomingCall={handleIgnoreIncomingCall}
					data-flx="channel.channel-view.dm-channel-view.stage-join-controls"
				/>
			</div>
		),
	};
	const channelGridClassName = clsx(
		showCallBackground && styles.channelGridVoiceCallActive,
		isCompactCallChatSuppressed && styles.channelGridVoiceCallExpanded,
	);
	let callSurface: ReactNode = null;
	if (callExistsAndOngoing && channel) {
		if (isMobileExperience) {
			callSurface = (
				<div
					className={dmStyles.callBannerMobile}
					data-jump-section="call"
					data-flx="channel.channel-view.dm-channel-view.div--3"
				>
					<div className={dmStyles.callBannerMobileLabel} data-flx="channel.channel-view.dm-channel-view.div--4">
						{callStatusLabel}
					</div>
					{(controlsVariant !== 'inCall' || !callHeaderState.isDeviceInRoomForChannelCall) && mobileCallControls && (
						<div className={dmStyles.callControlsMobile} data-flx="channel.channel-view.dm-channel-view.div--5">
							{mobileCallControls}
						</div>
					)}
					{hasCallSheet && (
						<Button
							variant="secondary"
							onClick={handleOpenCallSheet}
							leftIcon={
								<PhoneIcon
									size={remFromPx(16)}
									weight="fill"
									data-flx="channel.channel-view.dm-channel-view.phone-icon"
								/>
							}
							data-flx="channel.channel-view.dm-channel-view.button.open-call-sheet"
						>
							{callSheetButtonLabel}
						</Button>
					)}
				</div>
			);
		} else if (isCallPoppedOut) {
			callSurface = (
				<PoppedOutBar
					channelId={channel.id}
					stage={false}
					data-flx="channel.channel-view.dm-channel-view.popped-out-bar"
				/>
			);
		} else if (showCompactVoiceView) {
			callSurface = (
				<ChannelCompactCallSurface
					channel={channel}
					isExpanded={isCompactCallExpanded}
					onToggleExpanded={handleToggleCompactCallExpanded}
					unreadCount={compactCallUnreadCount}
					avatarFallback={
						call ? (
							<CallParticipantsRow
								call={call}
								channel={channel}
								className={dmStyles.compactCallParticipantsRow}
								data-flx="channel.channel-view.dm-channel-view.call-participants-row"
							/>
						) : undefined
					}
					stageSlot={dmStageSlot}
					onFullscreenRequest={handleOpenVoiceCallFullscreenView}
					reserveHeaderChrome
					data-flx="channel.channel-view.dm-channel-view.channel-compact-call-surface"
				/>
			);
		} else if (call) {
			callSurface = (
				<div
					className={clsx(styles.compactCallWrapper, isResizingCompactCallBanner && styles.compactCallWrapperResizing)}
					ref={compactCallContainerRef}
					style={compactCallBannerWrapperStyle}
					data-jump-section="call"
					data-flx="channel.channel-view.dm-channel-view.compact-call-wrapper"
				>
					<div
						className={clsx(dmStyles.callBanner, isCompactCallResizable && dmStyles.callBannerResizable)}
						data-flx="channel.channel-view.dm-channel-view.div--6"
					>
						<div className={dmStyles.callBannerBody} data-flx="channel.channel-view.dm-channel-view.div--7">
							<CallParticipantsRow
								call={call}
								channel={channel}
								data-flx="channel.channel-view.dm-channel-view.call-participants-row--2"
							/>
						</div>
						{voiceControlBarCallControls && (
							<footer className={dmStyles.callControlBarSection} data-flx="channel.channel-view.dm-channel-view.footer">
								<div className={dmStyles.callControlBarInner} data-flx="channel.channel-view.dm-channel-view.div--8">
									<div className={dmStyles.callControls} data-flx="channel.channel-view.dm-channel-view.div--9">
										{voiceControlBarCallControls}
									</div>
									{currentChannelId && controlsVariant !== 'inCall' && (
										<VoiceE2EEIndicator
											guildId={null}
											channelId={currentChannelId}
											variant="call"
											data-flx="channel.channel-view.dm-channel-view.voice-e2-ee-indicator"
										/>
									)}
								</div>
							</footer>
						)}
					</div>
					{isCompactCallResizable && (
						<div
							className={dmStyles.compactCallResizeHandle}
							onPointerDown={handleCompactCallResizePointerDown}
							onKeyDown={handleCompactCallResizeKeyDown}
							role="separator"
							aria-orientation="horizontal"
							aria-label={i18n._(RESIZE_CALL_VIEW_DESCRIPTOR)}
							aria-valuemin={compactCallHeightMin}
							aria-valuemax={compactCallMaxHeight}
							aria-valuenow={compactCallBannerHeight ?? compactCallHeightMin}
							tabIndex={0}
							data-flx="channel.channel-view.dm-channel-view.separator.compact-call-resize-key-down"
						>
							<div className={dmStyles.compactCallResizePill} data-flx="channel.channel-view.dm-channel-view.div--10" />
						</div>
					)}
				</div>
			);
		}
	}
	const channelHeader = (
		<div
			ref={voiceCallChromeRef}
			className={clsx(
				showCallBackground && styles.voiceActiveHeaderWrapper,
				showCompactVoiceView && !isCallPoppedOut && styles.voiceActiveHeaderWrapperOverlay,
				isCompactCallChatSuppressed && styles.voiceActiveHeaderWrapperExpanded,
			)}
			data-voice-call-header-pinned={isVoiceCallChromePinned ? 'true' : undefined}
			data-flx="channel.channel-view.dm-channel-view.voice-active-header-wrapper"
		>
			<ChannelHeader
				channel={channel}
				showMembersToggle={Boolean(isGroupDM)}
				showPins={!isSystemDm}
				onSearchSubmit={handleSearchSubmit}
				onSearchClose={handleSearchClose}
				isSearchResultsOpen={isSearchActive}
				forceVoiceCallStyle={showCallBackground}
				memberListDefaultHiddenForChannel={memberListDefaultHiddenForChannel}
				voiceCallHeaderSupplement={compactVoiceCallHeaderSupplement}
				voiceCallStatusLine={
					showCompactVoiceView ? (
						<VoiceStageStatusLine
							guildId={null}
							channelId={channel.id}
							data-flx="channel.channel-view.dm-channel-view.voice-stage-status-line"
						/>
					) : null
				}
				onVoiceCallChromePinChange={setIsVoiceCallChromePinnedByHeader}
				data-flx="channel.channel-view.dm-channel-view.channel-header"
			/>
			{callSurface}
		</div>
	);
	const channelMessages = (
		<Messages key={channel.id} channel={channel} data-flx="channel.channel-view.dm-channel-view.messages" />
	);
	let channelTextarea: ReactNode;
	if (isSystemDm) {
		channelTextarea = <SystemDmBarrier data-flx="channel.channel-view.dm-channel-view.system-dm-barrier" />;
	} else if (isDM && isRecipientBlocked && recipient) {
		channelTextarea = (
			<BlockedUserBarrier
				userId={recipient.id}
				username={NicknameUtils.getNickname(recipient, null)}
				data-flx="channel.channel-view.dm-channel-view.blocked-user-barrier"
			/>
		);
	} else if (isCurrentUserLimited && !isPersonalNotes) {
		channelTextarea = <AccountLimitedBarrier data-flx="channel.channel-view.dm-channel-view.account-limited-barrier" />;
	} else if (!directMessageGate.allowed && isDM) {
		channelTextarea = (
			<AccountGateBarrier
				gate={directMessageGate}
				data-flx="channel.channel-view.dm-channel-view.account-gate-barrier"
			/>
		);
	} else {
		channelTextarea = (
			<ChannelTextarea
				channel={channel}
				inputSuppressed={isCompactCallChatSuppressed}
				data-flx="channel.channel-view.dm-channel-view.channel-textarea"
			/>
		);
	}
	const channelChatArea = (
		<ChannelChatLayout
			messages={channelMessages}
			textarea={channelTextarea}
			data-flx="channel.channel-view.dm-channel-view.channel-chat-layout"
		/>
	);
	let sidePanel: ReactNode;
	if (isSearchPanelVisible) {
		sidePanel = (
			<div className={styles.searchPanel} data-flx="channel.channel-view.dm-channel-view.search-panel">
				<ChannelSearchResults
					channel={channel}
					searchQuery={activeSearchQuery}
					searchSegments={activeSearchSegments}
					refreshKey={searchRefreshKey}
					onClose={() => searchState.setIsSearchActive(false)}
					data-flx="channel.channel-view.dm-channel-view.channel-search-results"
				/>
			</div>
		);
	} else if (shouldRenderMemberList) {
		sidePanel = <ChannelMembers channel={channel} data-flx="channel.channel-view.dm-channel-view.channel-members" />;
	} else {
		sidePanel = null;
	}
	return (
		<>
			<ChannelViewScaffold
				className={channelGridClassName}
				header={channelHeader}
				chatArea={channelChatArea}
				sidePanel={sidePanel}
				chatAreaInert={isCompactCallChatSuppressed}
				data-flx="channel.channel-view.dm-channel-view.channel-grid-voice-call"
			/>
			{callExistsAndOngoing && hasCallSheet && channel && (
				<LazyDirectCallLobbyBottomSheet
					isOpen={isCallSheetOpen}
					onClose={handleCloseCallSheet}
					channel={channel}
					data-flx="channel.channel-view.dm-channel-view.direct-call-lobby-bottom-sheet"
				/>
			)}
		</>
	);
});

export const DMChannelView = observer(function DMChannelView({channelId}: DMChannelViewProps) {
	return isFluxerVoiceSwitchOn() ? (
		<FluxerDMChannelView channelId={channelId} data-flx="channel.channel-view.dm-channel-view.fluxer-dm-channel-view" />
	) : (
		<LiveKitDMChannelView
			channelId={channelId}
			data-flx="channel.channel-view.dm-channel-view.live-kit-dm-channel-view"
		/>
	);
});
