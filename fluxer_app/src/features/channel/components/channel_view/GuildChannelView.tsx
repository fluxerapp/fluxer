// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelChatLayout} from '@app/features/channel/components/ChannelChatLayout';
import {ChannelHeader} from '@app/features/channel/components/ChannelHeader';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import styles from '@app/features/channel/components/ChannelIndexPage.module.css';
import {ChannelMembers} from '@app/features/channel/components/ChannelMembers';
import {Messages} from '@app/features/channel/components/ChannelMessages';
import {ChannelSearchResults} from '@app/features/channel/components/ChannelSearchResults';
import {ChannelCompactCallSurface} from '@app/features/channel/components/channel_view/ChannelCompactCallSurface';
import {ChannelViewScaffold} from '@app/features/channel/components/channel_view/ChannelViewScaffold';
import {GuildChannelChatArea} from '@app/features/channel/components/channel_view/GuildChannelChatArea';
import {useChannelSearchState} from '@app/features/channel/components/channel_view/useChannelSearchState';
import {useVoiceCallChromePinState} from '@app/features/channel/components/channel_view/useVoiceCallChromePinState';
import {MatureContentChannelGate} from '@app/features/channel/components/MatureContentChannelGate';
import {useChannelPanelVisibility} from '@app/features/channel/hooks/useChannelPanelVisibility';
import type {Channel} from '@app/features/channel/models/Channel';
import ChannelChatReveal from '@app/features/channel/state/ChannelChatReveal';
import Channels from '@app/features/channel/state/Channels';
import DeveloperOptions from '@app/features/devtools/state/DeveloperOptions';
import {ForumChannelView} from '@app/features/forum/components/ForumChannelView';
import GuildMatureContentAgree, {MatureContentGateReason} from '@app/features/guild/state/GuildMatureContentAgree';
import Guilds from '@app/features/guild/state/Guilds';
import GuildVerification from '@app/features/guild/state/GuildVerification';
import {useMemberListVisible} from '@app/features/member/hooks/useMemberListVisible';
import * as NavigationCommands from '@app/features/navigation/commands/NavigationCommands';
import LocationSplit from '@app/features/navigation/state/LocationSplit';
import Permission from '@app/features/permissions/state/Permission';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import ReadStates from '@app/features/read_state/state/ReadStates';
import {ThreadComposerArea} from '@app/features/threads/components/ThreadComposerArea';
import {ThreadMembersPanel} from '@app/features/threads/components/ThreadMembersPanel';
import {ThreadSplitView, useThreadPanelState} from '@app/features/threads/components/ThreadSidePanel';
import {Button} from '@app/features/ui/button/Button';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {isPwaOnMobileOrTablet} from '@app/features/ui/utils/PwaUtils';
import {
	LazyCompactVoiceCallStreamHeaderInfo,
	LazyVoiceCallView,
} from '@app/features/voice/components/LazyVoiceComponents';
import {PoppedOutBar} from '@app/features/voice/components/popout/PoppedOutBar';
import {StageHeader} from '@app/features/voice/components/stage/StageHeader';
import {StageSidePanel} from '@app/features/voice/components/stage/StageSidePanel';
import {StageView} from '@app/features/voice/components/stage/StageView';
import stageStyles from '@app/features/voice/components/stage/VoiceStage.module.css';
import {VOICE_STAGE_SLOT_PRIMARY_ATTRIBUTE} from '@app/features/voice/components/stage/VoiceStageControlSlot';
import {VoiceStageStatusLine} from '@app/features/voice/components/stage/VoiceStageStatusLine';
import {useVoiceCallFullscreenViewState} from '@app/features/voice/components/useVoiceCallAppFullscreen';
import barStyles from '@app/features/voice/components/VoiceControlBar.module.css';
import {VoiceE2EEIndicator} from '@app/features/voice/components/VoiceE2EEIndicator';
import type {VoiceJoinInputEvent} from '@app/features/voice/engine/VoiceJoinGuards';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {selectVoiceStagePhaseFor} from '@app/features/voice/engine/VoiceStageSelectors';
import {useCompactCallExpansionState} from '@app/features/voice/hooks/useCompactCallExpansionState';
import {usePendingVoiceConnection} from '@app/features/voice/hooks/usePendingVoiceConnection';
import {getGuildVoiceCallExpansionKey} from '@app/features/voice/state/CompactVoiceCallHeight';
import FluxerVoiceRollout from '@app/features/voice/state/FluxerVoiceRollout';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import PopoutWindowManager from '@app/features/voice/state/PopoutWindowManager';
import StageChannels from '@app/features/voice/state/StageChannels';
import StagePanel, {type StagePanelKind} from '@app/features/voice/state/StagePanel';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';
import {
	goBackFromMobileVoiceTextChatHistoryEntry,
	isCurrentMobileVoiceTextChatHistoryEntry,
	pushMobileVoiceTextChatHistoryEntry,
} from '@app/features/voice/utils/MobileVoiceTextChatHistory';
import {useFluxerDocumentTitle} from '@app/features/window/hooks/useFluxerDocumentTitle';
import Window from '@app/features/window/state/Window';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useLayoutEffect, useRef} from 'react';

const JOIN_VOICE_CHANNEL_DESCRIPTOR = msg({
	message: 'Join voice channel',
	comment: 'Button in the unjoined voice channel call surface. Joins the current voice channel.',
});
const NO_VOICE_CONNECT_PERMISSION_DESCRIPTOR = msg({
	message: "You don't have permission to join this voice channel",
	comment:
		'Tooltip on the disabled Join voice channel button shown when the user lacks the Connect permission in the voice channel.',
});

function isPortraitDisplay(windowSize: {width: number; height: number}): boolean {
	const orientationType = window.screen.orientation?.type;
	if (orientationType) return orientationType.startsWith('portrait');
	return windowSize.height >= windowSize.width;
}

interface GuildChannelViewProps {
	channelId: string;
	guildId?: string | null;
	messageId?: string;
}

const VoiceChannelJoinEmptyState = observer(function VoiceChannelJoinEmptyState({
	channel,
	onJoin,
	submitting,
}: {
	channel: Channel;
	onJoin: (event: VoiceJoinInputEvent) => void;
	submitting: boolean;
}) {
	const {i18n} = useLingui();
	const channelName = channel.name ?? '';
	const joinLabel = i18n._(JOIN_VOICE_CHANNEL_DESCRIPTOR);
	const voiceLocked = !Permission.can(Permissions.CONNECT, channel);
	const joinButton = (
		<Button
			type="button"
			variant="primary"
			onClick={voiceLocked ? undefined : onJoin}
			disabled={voiceLocked}
			fitContent
			submitting={submitting}
			data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.button.join"
		>
			{joinLabel}
		</Button>
	);
	return (
		<div
			className={styles.voiceJoinEmptyState}
			data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-join-empty-state"
		>
			<div
				className={styles.voiceJoinEmptyContent}
				data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-join-empty-content"
			>
				<div
					className={styles.voiceJoinEmptyMark}
					aria-hidden="true"
					data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-join-empty-mark"
				>
					<ChannelIcon
						channel={channel}
						className={styles.voiceJoinEmptyIcon}
						data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-join-empty-icon"
					/>
				</div>
				{channelName && (
					<h2
						className={styles.voiceJoinEmptyTitle}
						data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-join-empty-title"
					>
						{channelName}
					</h2>
				)}
				{voiceLocked ? (
					<Tooltip
						text={i18n._(NO_VOICE_CONNECT_PERMISSION_DESCRIPTOR)}
						data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.tooltip.locked"
					>
						<span
							className={styles.voiceJoinDisabledWrap}
							data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-join-disabled-wrap"
						>
							{joinButton}
						</span>
					</Tooltip>
				) : (
					joinButton
				)}
				<VoiceE2EEIndicator
					guildId={channel.guildId ?? null}
					channelId={channel.id}
					variant="voice_channel"
					data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-e2-ee-indicator"
				/>
			</div>
		</div>
	);
});

const VoiceChannelLobbyEmptyState = observer(function VoiceChannelLobbyEmptyState({channel}: {channel: Channel}) {
	const channelName = channel.name ?? '';
	return (
		<div
			className={styles.voiceJoinEmptyState}
			data-flx="channel.channel-view.guild-channel-view.voice-channel-lobby-empty-state.voice-join-empty-state"
		>
			<div
				className={styles.voiceJoinEmptyContent}
				data-flx="channel.channel-view.guild-channel-view.voice-channel-lobby-empty-state.voice-join-empty-content"
			>
				<div
					className={styles.voiceJoinEmptyMark}
					aria-hidden="true"
					data-flx="channel.channel-view.guild-channel-view.voice-channel-lobby-empty-state.voice-join-empty-mark"
				>
					<ChannelIcon
						channel={channel}
						className={styles.voiceJoinEmptyIcon}
						data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state.voice-join-empty-icon"
					/>
				</div>
				{channelName && (
					<h2
						className={styles.voiceJoinEmptyTitle}
						data-flx="channel.channel-view.guild-channel-view.voice-channel-lobby-empty-state.voice-join-empty-title"
					>
						{channelName}
					</h2>
				)}
				<VoiceE2EEIndicator
					guildId={channel.guildId ?? null}
					channelId={channel.id}
					variant="voice_channel"
					data-flx="channel.channel-view.guild-channel-view.voice-channel-lobby-empty-state.voice-e2-ee-indicator"
				/>
			</div>
		</div>
	);
});
const StageChannelJoinEmptyState = observer(function StageChannelJoinEmptyState({
	channel,
	onJoin,
	submitting,
}: {
	channel: Channel;
	onJoin: () => void;
	submitting: boolean;
}) {
	return (
		<StageView
			channel={channel}
			prejoin={{onJoin, submitting}}
			data-flx="channel.channel-view.guild-channel-view.stage-channel-join-empty-state.stage-view"
		/>
	);
});

const VoiceChannelJoinControl = observer(function VoiceChannelJoinControl({
	channel,
	onJoin,
}: {
	channel: Channel;
	onJoin: (event: VoiceJoinInputEvent) => void;
}) {
	const {i18n} = useLingui();
	const voiceLocked = !Permission.can(Permissions.CONNECT, channel);
	const joinButton = (
		<Button
			type="button"
			variant="primary"
			onClick={voiceLocked ? undefined : onJoin}
			disabled={voiceLocked}
			fitContent
			className={stageStyles.joinButton}
			{...{[VOICE_STAGE_SLOT_PRIMARY_ATTRIBUTE]: ''}}
			data-flx="channel.channel-view.guild-channel-view.voice-channel-join-control.button.join"
		>
			{i18n._(JOIN_VOICE_CHANNEL_DESCRIPTOR)}
		</Button>
	);
	return (
		<div
			className={clsx(barStyles.container, stageStyles.joinContainer)}
			data-flx="channel.channel-view.guild-channel-view.voice-channel-join-control.container"
		>
			{voiceLocked ? (
				<Tooltip
					text={i18n._(NO_VOICE_CONNECT_PERMISSION_DESCRIPTOR)}
					data-flx="channel.channel-view.guild-channel-view.voice-channel-join-control.tooltip.locked"
				>
					<span
						className={styles.voiceJoinDisabledWrap}
						data-flx="channel.channel-view.guild-channel-view.voice-channel-join-control.voice-join-disabled-wrap"
					>
						{joinButton}
					</span>
				</Tooltip>
			) : (
				joinButton
			)}
		</div>
	);
});

export const GuildChannelView = observer(({channelId, guildId}: GuildChannelViewProps) => {
	const channel = Channels.getChannel(channelId);
	const guild = guildId ? Guilds.getGuild(guildId) : null;
	const isVoiceChannel = Boolean(channel?.isVoiceLike());
	const isStageChannel = Boolean(channel?.isStage());
	const memberListDefaultHiddenForChannel = Boolean(isVoiceChannel);
	const isMemberListVisible = useMemberListVisible({
		channelId,
		defaultHiddenForChannel: memberListDefaultHiddenForChannel,
	});
	const {enabled: isMobileLayout} = MobileLayout;
	const windowSize = Window.windowSize;
	const isPwaVoiceTextSplitLayout = isMobileLayout && isPwaOnMobileOrTablet() && isPortraitDisplay(windowSize);
	const stageDraftHidden = StageStartDraft.hidesStage(channelId);
	const stagePhase = isVoiceChannel ? selectVoiceStagePhaseFor(channel?.guildId ?? null, channelId) : null;
	const isCallTargetThisChannel = stagePhase?.isCallTarget === true && !stageDraftHidden;
	const isCallRevealedHere = stagePhase?.revealed === true && VoiceRuntime.room !== null && !stageDraftHidden;
	const fluxerVoiceSwitch = isFluxerVoiceSwitchOn();
	const fluxerVoice = fluxerVoiceSwitch && FluxerVoiceRollout.enabled;
	const isConnectedToThisChannel = Boolean(
		isVoiceChannel &&
			VoiceRuntime.channelId === channelId &&
			(VoiceRuntime.guildId ?? null) === (channel?.guildId ?? null) &&
			(VoiceRuntime.room || channel?.isStage()) &&
			!stageDraftHidden,
	);
	const callShownHere = fluxerVoiceSwitch ? isCallTargetThisChannel : isConnectedToThisChannel;
	const callMediaShownHere = fluxerVoiceSwitch ? isCallRevealedHere : isConnectedToThisChannel;
	let compactCallMediaMode: 'live' | 'placeholder' | undefined;
	if (!fluxerVoiceSwitch) compactCallMediaMode = isConnectedToThisChannel ? 'live' : 'placeholder';
	const compactCallAudioOnly = fluxerVoiceSwitch ? undefined : !isConnectedToThisChannel;
	const showPoppedOutChat =
		callShownHere &&
		!isMobileLayout &&
		channel != null &&
		Permission.can(Permissions.VIEW_CHANNEL | Permissions.READ_MESSAGE_HISTORY, channel) &&
		PopoutWindowManager.isCallPopoutOpenForChannel(channelId);
	const threadPanelState = useThreadPanelState(channel);
	const threadPanelOpen = threadPanelState.thread != null || threadPanelState.createMessageId !== undefined;
	const matureContentGateReason = GuildMatureContentAgree.getGateReason({channelId, guildId});
	const matureContentResolved = GuildMatureContentAgree.getResolvedContext({channelId, guildId});
	const showMatureContentGate = matureContentGateReason !== MatureContentGateReason.NONE;
	const forceMockMatureContentGate = DeveloperOptions.mockMatureContentGateReason !== 'none';
	const searchState = useChannelSearchState(channel);
	const {
		isSearchActive,
		handleSearchClose,
		handleSearchSubmit,
		setIsSearchActive,
		searchRefreshKey,
		activeSearchQuery,
		activeSearchSegments,
	} = searchState;
	const isSearchPanelVisible = isSearchActive && !isMobileLayout;
	const {
		showFullscreenView: showVoiceCallFullscreenView,
		fullscreenRequestNonce: voiceCallFullscreenRequestNonce,
		openFullscreenView: handleOpenVoiceCallFullscreenView,
		closeFullscreenView: handleCloseVoiceCallFullscreenView,
	} = useVoiceCallFullscreenViewState({
		active: callShownHere,
		scopeKey: `guild-voice:${channelId}`,
	});
	const {isPending: isVoiceConnectionPending, startConnection: startVoiceConnection} = usePendingVoiceConnection({
		guildId: channel?.guildId,
		channelId: channel?.id,
	});
	const handleVoiceJoinButtonClick = useCallback(
		(event: VoiceJoinInputEvent) => {
			startVoiceConnection({skipConfirm: true, inputTimeStamp: event.timeStamp});
		},
		[startVoiceConnection],
	);
	const handleStageJoinClick = useCallback(() => {
		startVoiceConnection({skipConfirm: true, inputTimeStamp: performance.now()});
	}, [startVoiceConnection]);
	const voiceTextCallExpandedKey = getGuildVoiceCallExpansionKey(channelId);
	const voiceTextUnreadCount = ReadStates.getUnreadCount(channelId);
	const {isExpanded: isVoiceTextCallExpandedStored, setExpanded: setVoiceTextCallExpanded} =
		useCompactCallExpansionState({
			storageKey: voiceTextCallExpandedKey,
			defaultExpanded: true,
			persistByDefault: !isMobileLayout,
		});
	const chatRevealRequested = ChannelChatReveal.isRequested(channelId);
	const isVoiceTextCallExpanded = isVoiceTextCallExpandedStored && !chatRevealRequested;
	const {
		voiceCallChromeRef,
		isVoiceCallChromePinned,
		setIsVoiceCallChromePinnedByHeader,
		setIsVoiceCallChromePinnedByStreamInfo,
	} = useVoiceCallChromePinState();
	const wasVoiceCallFullscreenViewOpenRef = useRef(false);
	const setVoiceTextCallExpandedForLayout = useCallback(
		(nextExpanded: boolean) => {
			setVoiceTextCallExpanded(nextExpanded, {persist: !isMobileLayout});
		},
		[isMobileLayout, setVoiceTextCallExpanded],
	);
	const handleOpenVoiceTextChat = useCallback(() => {
		setVoiceTextCallExpandedForLayout(false);
		if (isMobileLayout && !isPwaVoiceTextSplitLayout) {
			pushMobileVoiceTextChatHistoryEntry(channelId);
		}
	}, [channelId, isMobileLayout, isPwaVoiceTextSplitLayout, setVoiceTextCallExpandedForLayout]);
	const handleOpenVoiceCallFromTextChat = useCallback(() => {
		if (isMobileLayout && !isPwaVoiceTextSplitLayout && goBackFromMobileVoiceTextChatHistoryEntry(channelId)) {
			return;
		}
		setVoiceTextCallExpandedForLayout(true);
	}, [channelId, isMobileLayout, isPwaVoiceTextSplitLayout, setVoiceTextCallExpandedForLayout]);
	const handleToggleVoiceTextCallExpanded = useCallback(() => {
		if (isVoiceTextCallExpanded) {
			handleOpenVoiceTextChat();
			return;
		}
		handleOpenVoiceCallFromTextChat();
	}, [handleOpenVoiceCallFromTextChat, handleOpenVoiceTextChat, isVoiceTextCallExpanded]);
	useEffect(() => {
		if (!isVoiceChannel) return;
		return ComponentBus.subscribe('COMPACT_VOICE_CALL_EXPANSION_TOGGLE', (payload?: unknown) => {
			const {channelId: targetChannelId} = (payload ?? {}) as {channelId?: string};
			if (targetChannelId && targetChannelId !== channelId) return false;
			if (showPoppedOutChat) return false;
			handleToggleVoiceTextCallExpanded();
			return true;
		});
	}, [channelId, handleToggleVoiceTextCallExpanded, isVoiceChannel, showPoppedOutChat]);
	useEffect(() => {
		if (!isStageChannel || !guildId) return;
		StageChannels.watchStage(guildId, channelId);
		return () => StageChannels.unwatchStage(guildId, channelId);
	}, [channelId, guildId, isStageChannel]);
	const handleCollapseVoiceTextCallFullscreen = useCallback(() => {
		handleCloseVoiceCallFullscreenView();
		handleOpenVoiceTextChat();
	}, [handleCloseVoiceCallFullscreenView, handleOpenVoiceTextChat]);
	useLayoutEffect(() => {
		if (!isVoiceChannel || !isMobileLayout) {
			return;
		}
		const shouldShowVoiceTextChat = isCurrentMobileVoiceTextChatHistoryEntry(channelId) || isPwaVoiceTextSplitLayout;
		setVoiceTextCallExpanded(!shouldShowVoiceTextChat, {persist: false});
	}, [channelId, isMobileLayout, isPwaVoiceTextSplitLayout, isVoiceChannel, setVoiceTextCallExpanded]);
	useEffect(() => {
		if (!isVoiceChannel || !isMobileLayout) {
			return;
		}
		const handlePopState = () => {
			if (!Channels.getChannel(channelId)) {
				return;
			}
			const shouldShowVoiceTextChat = isCurrentMobileVoiceTextChatHistoryEntry(channelId) || isPwaVoiceTextSplitLayout;
			setVoiceTextCallExpanded(!shouldShowVoiceTextChat, {persist: false});
		};
		window.addEventListener('popstate', handlePopState);
		return () => {
			window.removeEventListener('popstate', handlePopState);
		};
	}, [channelId, isMobileLayout, isPwaVoiceTextSplitLayout, isVoiceChannel, setVoiceTextCallExpanded]);
	useEffect(() => {
		if (wasVoiceCallFullscreenViewOpenRef.current && !showVoiceCallFullscreenView) {
			handleOpenVoiceTextChat();
		}
		wasVoiceCallFullscreenViewOpenRef.current = showVoiceCallFullscreenView;
	}, [handleOpenVoiceTextChat, showVoiceCallFullscreenView]);
	useEffect(() => {
		if (!chatRevealRequested) return;
		ChannelChatReveal.consume(channelId);
		if (!isVoiceChannel) return;
		if (showVoiceCallFullscreenView) {
			handleCloseVoiceCallFullscreenView();
		}
		if (isStageChannel && !isMobileLayout) {
			StagePanel.open(channelId, 'chat');
			setIsSearchActive(false);
		} else if (isVoiceTextCallExpandedStored) {
			handleOpenVoiceTextChat();
		}
	}, [
		channelId,
		chatRevealRequested,
		handleCloseVoiceCallFullscreenView,
		handleOpenVoiceTextChat,
		isMobileLayout,
		isStageChannel,
		isVoiceChannel,
		isVoiceTextCallExpandedStored,
		setIsSearchActive,
		showVoiceCallFullscreenView,
	]);
	useChannelPanelVisibility(channelId, isSearchPanelVisible);
	useChannelPanelVisibility(channelId, isMemberListVisible && !isMobileLayout);
	useEffect(() => {
		const handleGlobalKeydown = (event: Event) => {
			const keyboardEvent = event as KeyboardEvent;
			if (keyboardEvent.key === 'Escape' && isSearchActive) {
				searchState.setIsSearchActive(false);
			}
		};
		const options = {capture: true} as const;
		document.addEventListener('keydown', handleGlobalKeydown, options);
		return () => {
			document.removeEventListener('keydown', handleGlobalKeydown, options);
		};
	}, [isSearchActive, searchState]);
	const channelTitlePart = channel ? `${channel.isVoiceLike() ? '' : '#'}${channel.name ?? ''}` : null;
	const guildTitlePart = guild ? guild.name : null;
	useFluxerDocumentTitle(channel ? [channelTitlePart, guildTitlePart] : undefined);
	if (!(guild && channel)) {
		return null;
	}
	if (showMatureContentGate || forceMockMatureContentGate) {
		return (
			<div className={styles.channelGrid} data-flx="channel.channel-view.guild-channel-view.channel-grid">
				<ChannelHeader
					channel={channel}
					showMembersToggle={false}
					showPins={false}
					data-flx="channel.channel-view.guild-channel-view.channel-header"
				/>
				<MatureContentChannelGate
					channelId={channelId}
					guildId={guild.id}
					scope={matureContentResolved.scope}
					reason={matureContentGateReason}
					data-flx="channel.channel-view.guild-channel-view.mature-content-channel-gate"
				/>
			</div>
		);
	}
	if (channel.isThreadOnly()) {
		return (
			<ThreadSplitView parent={channel} data-flx="channel.channel-view.guild-channel-view.forum-split-view">
				<ForumChannelView forum={channel} data-flx="channel.channel-view.guild-channel-view.forum-channel-view" />
			</ThreadSplitView>
		);
	}
	let voiceLobbyEmptyState: React.ReactNode = null;
	const showsLobbyEmptyState = isVoiceChannel && (fluxerVoice || !isConnectedToThisChannel);
	if (showsLobbyEmptyState && isStageChannel) {
		voiceLobbyEmptyState = (
			<StageChannelJoinEmptyState
				channel={channel}
				onJoin={handleStageJoinClick}
				submitting={isVoiceConnectionPending}
				data-flx="channel.channel-view.guild-channel-view.stage-channel-join-empty-state"
			/>
		);
	} else if (showsLobbyEmptyState && fluxerVoice) {
		voiceLobbyEmptyState = (
			<VoiceChannelLobbyEmptyState
				channel={channel}
				data-flx="channel.channel-view.guild-channel-view.voice-channel-lobby-empty-state"
			/>
		);
	} else if (showsLobbyEmptyState) {
		voiceLobbyEmptyState = (
			<VoiceChannelJoinEmptyState
				channel={channel}
				onJoin={handleVoiceJoinButtonClick}
				submitting={isVoiceConnectionPending}
				data-flx="channel.channel-view.guild-channel-view.voice-channel-join-empty-state"
			/>
		);
	}
	const voiceStageSlot =
		fluxerVoice && isVoiceChannel && !isStageChannel
			? {
					join: (
						<VoiceChannelJoinControl
							channel={channel}
							onJoin={handleVoiceJoinButtonClick}
							data-flx="channel.channel-view.guild-channel-view.voice-channel-join-control"
						/>
					),
				}
			: undefined;
	const passesVerification = channel.isPrivate() || GuildVerification.canAccessGuild(channel.guildId || '');
	if (isVoiceChannel) {
		const isVoiceTextSplitView = isPwaVoiceTextSplitLayout && !isVoiceTextCallExpanded;
		const shouldRenderMemberList =
			isMemberListVisible && !isMobileLayout && !isSearchActive && LocationSplit.visibleChannelId === null;
		const compactVoiceCallHeaderSupplement = callMediaShownHere ? (
			<LazyCompactVoiceCallStreamHeaderInfo
				channel={channel}
				enabled={callMediaShownHere}
				onOpenChange={setIsVoiceCallChromePinnedByStreamInfo}
				data-flx="channel.channel-view.guild-channel-view.compact-voice-call-header-supplement.compact-voice-call-stream-header-info"
			/>
		) : null;
		if (showVoiceCallFullscreenView && !showPoppedOutChat) {
			return (
				<div
					className={clsx(styles.voiceChannelContainer, styles.voiceChannelFullscreenShell)}
					data-flx="channel.channel-view.guild-channel-view.voice-channel"
				>
					<LazyVoiceCallView
						channel={channel}
						fullscreenRequestNonce={voiceCallFullscreenRequestNonce}
						onCloseFullscreenView={handleCollapseVoiceTextCallFullscreen}
						data-flx="channel.channel-view.guild-channel-view.voice-call-view"
					/>
				</div>
			);
		}
		let sidePanel: React.ReactNode = null;
		if (isSearchPanelVisible) {
			sidePanel = (
				<div className={styles.searchPanel} data-flx="channel.channel-view.guild-channel-view.search-panel">
					<ChannelSearchResults
						channel={channel}
						searchQuery={activeSearchQuery}
						searchSegments={activeSearchSegments}
						refreshKey={searchRefreshKey}
						onClose={() => searchState.setIsSearchActive(false)}
						data-flx="channel.channel-view.guild-channel-view.channel-search-results"
					/>
				</div>
			);
		} else if (shouldRenderMemberList) {
			sidePanel = (
				<ChannelMembers
					channel={channel}
					guild={guild}
					data-flx="channel.channel-view.guild-channel-view.channel-members--2"
				/>
			);
		}
		if (isStageChannel && !isMobileLayout && !showPoppedOutChat) {
			let stagePanel: StagePanelKind | 'search' | null = StagePanel.get(channel.id);
			if (isSearchPanelVisible) stagePanel = 'search';
			if (chatRevealRequested) stagePanel = 'chat';
			return (
				<ChannelViewScaffold
					className={clsx(styles.channelGridVoiceCallActive, styles.channelGridVoiceCallExpanded, styles.stageGrid)}
					header={
						<div className={styles.stageShell} data-flx="channel.channel-view.guild-channel-view.stage-shell">
							<div className={styles.stageMain} data-flx="channel.channel-view.guild-channel-view.stage-main">
								<StageHeader
									channel={channel}
									searchable={true}
									data-flx="channel.channel-view.guild-channel-view.stage-header"
								/>
								<ChannelCompactCallSurface
									channel={channel}
									isExpanded={true}
									onToggleExpanded={handleToggleVoiceTextCallExpanded}
									unreadCount={voiceTextUnreadCount}
									mediaMode={compactCallMediaMode}
									avatarFallback={voiceLobbyEmptyState}
									avatarFallbackFullBleed={fluxerVoice ? !isCallTargetThisChannel : !isConnectedToThisChannel}
									audioOnly={compactCallAudioOnly}
									hideControlBar={fluxerVoice ? !isCallRevealedHere : !isConnectedToThisChannel}
									onFullscreenRequest={callShownHere ? handleOpenVoiceCallFullscreenView : undefined}
									data-flx="channel.channel-view.guild-channel-view.stage-compact-call-surface"
								/>
							</div>
							{stagePanel && (
								<StageSidePanel
									channel={channel}
									kind={stagePanel}
									data-flx="channel.channel-view.guild-channel-view.stage-side-panel"
								/>
							)}
						</div>
					}
					chatArea={null}
					chatAreaInert={true}
					data-flx="channel.channel-view.guild-channel-view.stage-grid"
				/>
			);
		}
		const isCallSurfaceExpanded = isVoiceTextCallExpanded && !showPoppedOutChat;
		const stageHeaderVisible = isStageChannel && isCallSurfaceExpanded;
		return (
			<ChannelViewScaffold
				className={clsx(
					styles.channelGridVoiceCallActive,
					isCallSurfaceExpanded && styles.channelGridVoiceCallExpanded,
					stageHeaderVisible && styles.stageGrid,
				)}
				voiceTextSplitView={isVoiceTextSplitView}
				header={
					<div
						ref={voiceCallChromeRef}
						className={clsx(
							styles.voiceActiveHeaderWrapper,
							callShownHere && !showPoppedOutChat && styles.voiceActiveHeaderWrapperOverlay,
							isCallSurfaceExpanded && styles.voiceActiveHeaderWrapperExpanded,
						)}
						data-voice-call-header-pinned={isVoiceCallChromePinned ? 'true' : undefined}
						data-voice-text-split-view={isVoiceTextSplitView ? 'true' : undefined}
						data-flx="channel.channel-view.guild-channel-view.voice-active-header-wrapper"
					>
						{stageHeaderVisible ? (
							<StageHeader
								channel={channel}
								onBack={() => NavigationCommands.selectChannel(channel.guildId ?? '')}
								onOpenChat={handleOpenVoiceTextChat}
								data-flx="channel.channel-view.guild-channel-view.stage-header--2"
							/>
						) : (
							<ChannelHeader
								channel={channel}
								showMembersToggle={true}
								showPins={true}
								onSearchSubmit={handleSearchSubmit}
								onSearchClose={handleSearchClose}
								isSearchResultsOpen={isSearchActive}
								forceVoiceCallStyle={!showPoppedOutChat}
								memberListDefaultHiddenForChannel={memberListDefaultHiddenForChannel}
								onBackClick={isMobileLayout && !isCallSurfaceExpanded ? handleOpenVoiceCallFromTextChat : undefined}
								voiceCallHeaderSupplement={compactVoiceCallHeaderSupplement}
								voiceCallStatusLine={
									<VoiceStageStatusLine
										guildId={channel.guildId ?? null}
										channelId={channel.id}
										data-flx="channel.channel-view.guild-channel-view.voice-stage-status-line"
									/>
								}
								onVoiceCallChromePinChange={setIsVoiceCallChromePinnedByHeader}
								data-flx="channel.channel-view.guild-channel-view.channel-header--2"
							/>
						)}
						{showPoppedOutChat ? (
							<PoppedOutBar
								channelId={channel.id}
								stage={isStageChannel}
								data-flx="channel.channel-view.guild-channel-view.popped-out-bar"
							/>
						) : (
							<ChannelCompactCallSurface
								channel={channel}
								isExpanded={isCallSurfaceExpanded}
								onToggleExpanded={handleToggleVoiceTextCallExpanded}
								unreadCount={voiceTextUnreadCount}
								mediaMode={compactCallMediaMode}
								avatarFallback={voiceLobbyEmptyState}
								avatarFallbackFullBleed={fluxerVoice ? !isCallTargetThisChannel : !isConnectedToThisChannel}
								audioOnly={compactCallAudioOnly}
								stageSlot={voiceStageSlot}
								hideControlBar={fluxerVoice ? isStageChannel && !isCallRevealedHere : !isConnectedToThisChannel}
								onFullscreenRequest={callShownHere ? handleOpenVoiceCallFullscreenView : undefined}
								reserveHeaderChrome={callShownHere}
								data-flx="channel.channel-view.guild-channel-view.channel-compact-call-surface--2"
							/>
						)}
					</div>
				}
				chatArea={
					<ChannelChatLayout
						messages={
							<Messages
								key={channel.id}
								channel={channel}
								allowAutoAck={!isCallSurfaceExpanded}
								data-flx="channel.channel-view.guild-channel-view.messages"
							/>
						}
						textarea={
							<GuildChannelChatArea
								channel={channel}
								inputSuppressed={isCallSurfaceExpanded}
								data-flx="channel.channel-view.guild-channel-view.guild-channel-chat-area"
							/>
						}
						data-flx="channel.channel-view.guild-channel-view.channel-chat-layout"
					/>
				}
				sidePanel={sidePanel}
				showMemberListDivider={shouldRenderMemberList && !isSearchActive}
				chatAreaInert={isCallSurfaceExpanded}
				data-flx="channel.channel-view.guild-channel-view.channel-grid-voice-call"
			/>
		);
	}
	const shouldRenderMemberList =
		isMemberListVisible &&
		!isMobileLayout &&
		!isSearchActive &&
		!threadPanelOpen &&
		LocationSplit.visibleChannelId === null;
	const isThreadChannel = channel.isThread();
	let sidePanel: React.ReactNode = null;
	if (isSearchPanelVisible) {
		sidePanel = (
			<div className={styles.searchPanel} data-flx="channel.channel-view.guild-channel-view.search-panel--2">
				<ChannelSearchResults
					channel={channel}
					searchQuery={activeSearchQuery}
					searchSegments={activeSearchSegments}
					refreshKey={searchRefreshKey}
					onClose={() => searchState.setIsSearchActive(false)}
					data-flx="channel.channel-view.guild-channel-view.channel-search-results--2"
				/>
			</div>
		);
	} else if (shouldRenderMemberList && isThreadChannel) {
		sidePanel = (
			<ThreadMembersPanel thread={channel} data-flx="channel.channel-view.guild-channel-view.thread-members-panel" />
		);
	} else if (shouldRenderMemberList) {
		sidePanel = (
			<ChannelMembers
				channel={channel}
				guild={guild}
				data-flx="channel.channel-view.guild-channel-view.channel-members"
			/>
		);
	}
	const scaffold = (
		<ChannelViewScaffold
			header={
				<ChannelHeader
					channel={channel}
					showMembersToggle={true}
					showPins={true}
					onSearchSubmit={handleSearchSubmit}
					onSearchClose={handleSearchClose}
					isSearchResultsOpen={isSearchActive}
					data-flx="channel.channel-view.guild-channel-view.channel-header--3"
				/>
			}
			chatArea={
				<ChannelChatLayout
					messages={
						<Messages
							key={channel.id}
							channel={channel}
							data-flx="channel.channel-view.guild-channel-view.messages--2"
						/>
					}
					textarea={
						isThreadChannel && passesVerification ? (
							<ThreadComposerArea
								thread={channel}
								data-flx="channel.channel-view.guild-channel-view.thread-composer-area"
							/>
						) : (
							<GuildChannelChatArea
								channel={channel}
								data-flx="channel.channel-view.guild-channel-view.guild-channel-chat-area--2"
							/>
						)
					}
					data-flx="channel.channel-view.guild-channel-view.channel-chat-layout--2"
				/>
			}
			sidePanel={sidePanel}
			showMemberListDivider={shouldRenderMemberList && !isSearchActive}
			data-flx="channel.channel-view.guild-channel-view.channel-view-scaffold"
		/>
	);
	return (
		<ThreadSplitView parent={channel} data-flx="channel.channel-view.guild-channel-view.thread-split-view">
			{scaffold}
		</ThreadSplitView>
	);
});
