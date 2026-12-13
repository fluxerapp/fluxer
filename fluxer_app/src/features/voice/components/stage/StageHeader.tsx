// SPDX-License-Identifier: AGPL-3.0-or-later

import {UserSettingsModal} from '@app/features/app/components/dialogs/LoadableSettingsModals';
import headerStyles from '@app/features/channel/components/ChannelHeader.module.css';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import {SEARCH_DESCRIPTOR} from '@app/features/channel/components/channel_header/shared';
import {ChannelHeaderIcon} from '@app/features/channel/components/channel_header_components/ChannelHeaderIcon';
import {useChannelSearchState} from '@app/features/channel/components/channel_view/useChannelSearchState';
import {MessageSearchBar} from '@app/features/channel/components/message_search_bar/MessageSearchBar';
import type {Channel} from '@app/features/channel/models/Channel';
import {GuildNotificationSettingsModal} from '@app/features/guild/components/modals/GuildNotificationSettingsModal';
import Guilds from '@app/features/guild/state/Guilds';
import {
	BACK_DESCRIPTOR,
	INVITE_PEOPLE_DESCRIPTOR,
	NOTIFICATION_SETTINGS_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {InviteModal} from '@app/features/invite/components/modals/InviteModal';
import type {LexicalSearchInputHandle} from '@app/features/lexical/search/LexicalSearchInput';
import type {SearchSegment} from '@app/features/search/utils/SearchSegmentManager';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {CheckboxItem} from '@app/features/ui/action_menu/ContextMenu';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {MenuBottomSheet} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as VoiceSettingsCommands from '@app/features/voice/commands/VoiceSettingsCommands';
import {HideOwnCameraConfirmModal} from '@app/features/voice/components/modals/HideOwnCameraConfirmModal';
import styles from '@app/features/voice/components/stage/StageHeader.module.css';
import {StageRequestsButton} from '@app/features/voice/components/stage/StageRequests';
import {openEndStageConfirm, openStageTopicModal} from '@app/features/voice/components/stage/StageTopicModal';
import voiceCallStyles from '@app/features/voice/components/VoiceCallView.module.css';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageChannels, {useStageCounts} from '@app/features/voice/state/StageChannels';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import StagePanel from '@app/features/voice/state/StagePanel';
import StageWaitingMusic from '@app/features/voice/state/StageWaitingMusic';
import VoicePrompts from '@app/features/voice/state/VoicePrompts';
import VoiceSettings from '@app/features/voice/state/VoiceSettings';
import {
	EDIT_TOPIC_DESCRIPTOR,
	END_STAGE_FOR_EVERYONE_DESCRIPTOR,
	SHOW_MY_OWN_CAMERA_DESCRIPTOR,
	STAGE_AUDIENCE_COUNT_DESCRIPTOR,
	STAGE_CHAT_DESCRIPTOR,
	STAGE_MORE_OPTIONS_DESCRIPTOR,
	STAGE_MUSIC_MENU_DESCRIPTOR,
	STAGE_SPEAKING_COUNT_DESCRIPTOR,
	START_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, canModerateStage} from '@app/features/voice/utils/StageUtils';
import {getVoiceVideoSettingsLabel} from '@app/features/voice/utils/VoiceMessageDescriptors';
import {isStageVideoAllowed} from '@app/features/voice/utils/VoicePermissionUtils';
import {useLingui} from '@lingui/react/macro';
import {
	ArrowLeftIcon,
	BellIcon,
	BroadcastIcon,
	ChatCircleIcon,
	DotsThreeIcon,
	GearSixIcon,
	HeadphonesIcon,
	MagnifyingGlassIcon,
	MicrophoneIcon,
	MusicNoteIcon,
	PencilSimpleIcon,
	UserPlusIcon,
	VideoCameraIcon,
	XCircleIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useRef, useState} from 'react';

interface StageMenuAction {
	readonly key: string;
	readonly label: string;
	readonly icon: React.ReactNode;
	readonly danger: boolean;
	readonly run: () => void;
	readonly checked?: boolean;
	readonly disabled?: boolean;
	readonly group: 'chat' | 'moderation' | 'general' | 'settings' | 'end';
}

export function openStageInvite(channel: Channel): void {
	ModalCommands.push(
		modal(() => <InviteModal channelId={channel.id} data-flx="voice.stage.stage-header.open-invite.invite-modal" />),
	);
}

function openNotificationSettings(channel: Channel): void {
	if (!channel.guildId) return;
	const guildId = channel.guildId;
	ModalCommands.push(
		modal(() => (
			<GuildNotificationSettingsModal
				guildId={guildId}
				data-flx="voice.stage.stage-header.open-notification-settings.guild-notification-settings-modal"
			/>
		)),
	);
}

function openVoiceVideoSettings(): void {
	ModalCommands.push(
		modal(
			() => (
				<UserSettingsModal
					initialTab="voice_video"
					data-flx="voice.stage.stage-header.open-voice-video-settings.user-settings-modal"
				/>
			),
			'user-settings',
		),
	);
}

function toggleOwnCamera(): void {
	if (!VoiceSettings.showMyOwnCamera) {
		VoiceSettingsCommands.update({showMyOwnCamera: true});
		return;
	}
	if (VoicePrompts.getSkipHideOwnCameraConfirm()) {
		VoiceSettingsCommands.update({showMyOwnCamera: false});
		return;
	}
	ModalCommands.push(
		modal(() => (
			<HideOwnCameraConfirmModal data-flx="voice.stage.stage-header.toggle-own-camera.hide-own-camera-confirm-modal" />
		)),
	);
}

function isLocalStageSpeaker(channel: Channel): boolean {
	const voiceState = VoiceRuntime.getCurrentUserVoiceState(channel.guildId);
	if (voiceState?.channel_id !== channel.id) return false;
	return StageOptimisticRoles.roleOf(voiceState) === 'speaker';
}

function stageMenuActions(
	channel: Channel,
	i18n: ReturnType<typeof useLingui>['i18n'],
	onOpenChat: (() => void) | undefined,
): Array<StageMenuAction> {
	const live = StageChannels.isLive(channel.id);
	const actions: Array<StageMenuAction> = [];
	if (onOpenChat) {
		actions.push({
			key: 'chat',
			label: i18n._(STAGE_CHAT_DESCRIPTOR),
			icon: (
				<ChatCircleIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-header.stage-menu-actions.chat-icon"
				/>
			),
			danger: false,
			run: onOpenChat,
			group: 'chat',
		});
	}
	const moderator = canModerateStage(channel);
	if (moderator) {
		actions.push({
			key: 'topic',
			label: i18n._(live ? EDIT_TOPIC_DESCRIPTOR : START_STAGE_DESCRIPTOR),
			icon: live ? (
				<PencilSimpleIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-header.stage-menu-actions.pencil-simple-icon"
				/>
			) : (
				<BroadcastIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-header.stage-menu-actions.broadcast-icon"
				/>
			),
			danger: false,
			run: () => openStageTopicModal(channel, live ? 'edit' : 'start'),
			group: 'moderation',
		});
	}
	actions.push(
		{
			key: 'invite',
			label: i18n._(INVITE_PEOPLE_DESCRIPTOR),
			icon: (
				<UserPlusIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-header.stage-menu-actions.user-plus-icon"
				/>
			),
			danger: false,
			run: () => openStageInvite(channel),
			group: 'general',
		},
		{
			key: 'notifications',
			label: i18n._(NOTIFICATION_SETTINGS_DESCRIPTOR),
			icon: (
				<BellIcon size={remFromPx(20)} weight="fill" data-flx="voice.stage.stage-header.stage-menu-actions.bell-icon" />
			),
			danger: false,
			run: () => openNotificationSettings(channel),
			group: 'general',
		},
	);
	if (isLocalStageSpeaker(channel) && isStageVideoAllowed(channel.guildId ?? '', channel.id)) {
		actions.push({
			key: 'own-camera',
			label: i18n._(SHOW_MY_OWN_CAMERA_DESCRIPTOR),
			icon: (
				<VideoCameraIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-header.stage-menu-actions.video-camera-icon"
				/>
			),
			danger: false,
			checked: VoiceSettings.showMyOwnCamera,
			run: toggleOwnCamera,
			group: 'settings',
		});
	}
	if (VoiceRuntime.channelId === channel.id) {
		actions.push({
			key: 'stage-music',
			label: i18n._(STAGE_MUSIC_MENU_DESCRIPTOR),
			icon: (
				<MusicNoteIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-header.stage-menu-actions.music-note-icon"
				/>
			),
			danger: false,
			checked: StageWaitingMusic.blocked === null && StageWaitingMusic.on,
			disabled: StageWaitingMusic.blocked !== null,
			run: StageWaitingMusic.toggle,
			group: 'settings',
		});
	}
	actions.push({
		key: 'voice-video-settings',
		label: getVoiceVideoSettingsLabel(i18n),
		icon: (
			<GearSixIcon
				size={remFromPx(20)}
				weight="fill"
				data-flx="voice.stage.stage-header.stage-menu-actions.gear-six-icon"
			/>
		),
		danger: false,
		run: openVoiceVideoSettings,
		group: 'settings',
	});
	if (moderator && live) {
		actions.push({
			key: 'end',
			label: i18n._(END_STAGE_FOR_EVERYONE_DESCRIPTOR),
			icon: (
				<XCircleIcon
					size={remFromPx(20)}
					weight="fill"
					data-flx="voice.stage.stage-header.stage-menu-actions.x-circle-icon"
				/>
			),
			danger: true,
			run: () => openEndStageConfirm(channel),
			group: 'end',
		});
	}
	return actions;
}

const MENU_GROUP_ORDER: ReadonlyArray<StageMenuAction['group']> = ['chat', 'moderation', 'general', 'settings', 'end'];

function groupActions(actions: ReadonlyArray<StageMenuAction>): Array<Array<StageMenuAction>> {
	return MENU_GROUP_ORDER.map((group) => actions.filter((action) => action.group === group)).filter(
		(group) => group.length > 0,
	);
}

export const StageMenuButton = observer(function StageMenuButton({
	channel,
	className,
	iconSize,
	iconClassName,
	placement = 'header',
	onOpenChat,
}: {
	channel: Channel;
	className: string;
	iconSize: number;
	iconClassName?: string;
	placement?: 'header' | 'bar';
	onOpenChat?: () => void;
}) {
	const {i18n} = useLingui();
	const [sheetOpen, setSheetOpen] = useState(false);
	const mobile = MobileLayout.isMobileLayout();
	const label = i18n._(STAGE_MORE_OPTIONS_DESCRIPTOR);
	const groups = groupActions(stageMenuActions(channel, i18n, onOpenChat));
	const renderMenu = ({onClose}: {onClose: () => void}) => (
		<>
			{groupActions(stageMenuActions(channel, i18n, onOpenChat)).map((group) => (
				<MenuGroup key={group[0]?.key} data-flx="voice.stage.stage-header.handle-click.menu-group">
					{group.map((action) =>
						action.checked === undefined ? (
							<MenuItem
								key={action.key}
								icon={action.icon}
								danger={action.danger}
								onClick={() => {
									onClose();
									action.run();
								}}
								data-flx="voice.stage.stage-header.handle-click.menu-item.close"
							>
								{action.label}
							</MenuItem>
						) : (
							<CheckboxItem
								key={action.key}
								icon={action.icon}
								checked={action.checked}
								disabled={action.disabled}
								onCheckedChange={action.run}
								data-flx="voice.stage.stage-header.handle-click.checkbox-item"
							>
								{action.label}
							</CheckboxItem>
						),
					)}
				</MenuGroup>
			))}
		</>
	);
	const handleClick = (event: React.MouseEvent<HTMLButtonElement>) => {
		if (mobile) {
			setSheetOpen(true);
			return;
		}
		if (placement === 'bar') ContextMenuCommands.openAboveElementBottomLeft(event, renderMenu);
		else ContextMenuCommands.openFromElementBottomRight(event, renderMenu);
	};
	return (
		<>
			<Tooltip
				text={label}
				position={placement === 'bar' ? 'top' : 'bottom'}
				data-flx="voice.stage.stage-header.stage-menu-button.tooltip"
			>
				<FocusRing offset={-2} data-flx="voice.stage.stage-header.stage-menu-button.focus-ring">
					<button
						type="button"
						className={className}
						aria-label={label}
						aria-haspopup={mobile ? 'dialog' : 'menu'}
						onClick={handleClick}
						data-flx="voice.stage.stage-header.stage-menu-button.button.click"
					>
						<DotsThreeIcon
							size={iconClassName ? undefined : remFromPx(iconSize)}
							weight="bold"
							className={iconClassName}
							data-flx="voice.stage.stage-header.stage-menu-button.dots-three-icon"
						/>
					</button>
				</FocusRing>
			</Tooltip>
			{mobile && (
				<MenuBottomSheet
					isOpen={sheetOpen}
					onClose={() => setSheetOpen(false)}
					groups={groups.map((group) => ({
						items: group.map((action) =>
							action.checked === undefined
								? {
										icon: action.icon,
										label: action.label,
										danger: action.danger,
										onClick: () => ModalCommands.runAfterBottomSheetClose(() => setSheetOpen(false), action.run),
									}
								: {
										icon: action.icon,
										label: action.label,
										checked: action.checked,
										disabled: action.disabled,
										onChange: () => ModalCommands.runAfterBottomSheetClose(() => setSheetOpen(false), action.run),
									},
						),
					}))}
					data-flx="voice.stage.stage-header.stage-menu-button.menu-bottom-sheet"
				/>
			)}
		</>
	);
});

const StageHeaderCounts = observer(function StageHeaderCounts({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const counts = useStageCounts(channel.guildId, channel.id);
	return (
		<div className={styles.counts} data-flx="voice.stage.stage-header.counts">
			<span className={styles.count} data-flx="voice.stage.stage-header.speaking">
				<MicrophoneIcon
					size={remFromPx(16)}
					weight="fill"
					aria-hidden={true}
					data-flx="voice.stage.stage-header.microphone-icon"
				/>
				{i18n._(STAGE_SPEAKING_COUNT_DESCRIPTOR, {count: counts.speakers})}
			</span>
			<span
				className={clsx(styles.count, counts.listeners === 0 && styles.countHidden)}
				aria-hidden={counts.listeners === 0 || undefined}
				data-flx="voice.stage.stage-header.audience"
			>
				<HeadphonesIcon
					size={remFromPx(16)}
					weight="fill"
					aria-hidden={true}
					data-flx="voice.stage.stage-header.headphones-icon"
				/>
				{i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: Math.max(1, counts.listeners)})}
			</span>
		</div>
	);
});

const StageHeaderSearch = observer(function StageHeaderSearch({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const {searchQuery, searchSegments, isSearchActive, handleSearchInputChange, handleSearchSubmit, handleSearchClose} =
		useChannelSearchState(channel);
	const inputRef = useRef<LexicalSearchInputHandle>(null);
	const latestQueryRef = useRef(searchQuery);
	const latestSegmentsRef = useRef(searchSegments);
	useEffect(() => {
		latestQueryRef.current = searchQuery;
		latestSegmentsRef.current = searchSegments;
	}, [searchQuery, searchSegments]);
	const handleChange = useCallback(
		(query: string, segments: Array<SearchSegment>) => {
			latestQueryRef.current = query;
			latestSegmentsRef.current = segments;
			handleSearchInputChange(query, segments);
		},
		[handleSearchInputChange],
	);
	const handleSearch = useCallback(() => {
		handleSearchSubmit(latestQueryRef.current, latestSegmentsRef.current);
	}, [handleSearchSubmit]);
	const handleClose = useCallback(() => {
		latestQueryRef.current = '';
		latestSegmentsRef.current = [];
		handleSearchInputChange('', []);
		handleSearchClose();
	}, [handleSearchClose, handleSearchInputChange]);
	const expanded = searchQuery.length > 0 || isSearchActive;
	return (
		<FocusRing
			offset={-2}
			within
			focusWithinClassName={headerStyles.messageSearchFocused}
			data-flx="voice.stage.stage-header.search-focus-ring"
		>
			<div
				className={clsx(headerStyles.messageSearchFocusWrapper, expanded && headerStyles.messageSearchExpanded)}
				data-flx="voice.stage.stage-header.search-wrapper"
			>
				<MessageSearchBar
					channel={channel}
					value={searchQuery}
					onChange={handleChange}
					onSearch={handleSearch}
					onClear={handleClose}
					isResultsOpen={isSearchActive}
					onCloseResults={handleClose}
					inputRefExternal={inputRef}
					highContrast={true}
					data-flx="voice.stage.stage-header.message-search-bar"
				/>
				<span className={headerStyles.searchCompactButton} data-flx="voice.stage.stage-header.search-compact-button">
					<ChannelHeaderIcon
						icon={MagnifyingGlassIcon}
						iconWeight="bold"
						label={i18n._(SEARCH_DESCRIPTOR)}
						tabIndex={-1}
						aria-hidden={true}
						onMouseDown={(event) => {
							event.preventDefault();
							inputRef.current?.focus();
						}}
						onClick={() => inputRef.current?.focus()}
						data-flx="voice.stage.stage-header.search-compact-icon"
					/>
				</span>
			</div>
		</FocusRing>
	);
});

export const StageHeader = observer(function StageHeader({
	channel,
	onBack,
	onOpenChat,
	searchable = false,
}: {
	channel: Channel;
	onBack?: () => void;
	onOpenChat?: () => void;
	searchable?: boolean;
}) {
	const {i18n} = useLingui();
	const mobile = MobileLayout.isMobileLayout();
	useVoiceRuntimeVersion();
	const instance = StageChannels.getInstance(channel.id);
	const live = instance !== null;
	const canManage = canManageStageSpeakers(channel);
	const title = channel.name ?? '';
	const topic = !mobile && instance ? instance.topic : '';
	const chatOpen = StagePanel.get(channel.id) === 'chat';
	const visiting = channel.guildId != null && Guilds.getGuild(channel.guildId)?.visiting === true;
	const chatLabel = i18n._(STAGE_CHAT_DESCRIPTOR);
	const iconSize = mobile ? 20 : 24;
	const buttonClass = clsx(
		styles.actionButton,
		mobile ? headerStyles.iconButtonMobile : headerStyles.iconButtonDefault,
	);
	return (
		<header
			className={clsx('theme-dark', mobile ? styles.headerMobile : styles.header)}
			data-stage-header
			data-flx="voice.stage.stage-header.header"
		>
			{mobile && onBack && (
				<FocusRing offset={-2} data-flx="voice.stage.stage-header.back-focus-ring">
					<button
						type="button"
						className={clsx(headerStyles.backButton, styles.backButton)}
						aria-label={i18n._(BACK_DESCRIPTOR)}
						onClick={onBack}
						data-flx="voice.stage.stage-header.back.click"
					>
						<ArrowLeftIcon
							className={headerStyles.backIconBold}
							weight="bold"
							data-flx="voice.stage.stage-header.arrow-left-icon"
						/>
					</button>
				</FocusRing>
			)}
			<div className={styles.lead} data-flx="voice.stage.stage-header.lead">
				<ChannelIcon
					channel={channel}
					state={{live}}
					className={styles.channelIcon}
					data-flx="voice.stage.stage-header.channel-icon"
				/>
				<h1 className={styles.title} data-flx="voice.stage.stage-header.title">
					{title}
				</h1>
				{topic && (
					<>
						<span className={styles.divider} aria-hidden={true} data-flx="voice.stage.stage-header.divider" />
						<Tooltip text={topic} position="bottom" data-flx="voice.stage.stage-header.topic-tooltip">
							<span className={styles.topic} data-flx="voice.stage.stage-header.topic">
								{topic}
							</span>
						</Tooltip>
						<StageHeaderCounts channel={channel} data-flx="voice.stage.stage-header.stage-header-counts" />
					</>
				)}
			</div>
			<div className={clsx(styles.actions, voiceCallStyles.stageHudItem)} data-flx="voice.stage.stage-header.actions">
				{canManage && live && (
					<StageRequestsButton
						channel={channel}
						className={buttonClass}
						iconSize={iconSize}
						data-flx="voice.stage.stage-header.stage-requests-button"
					/>
				)}
				{canManage && !live && (
					<span
						className={clsx(buttonClass, styles.reservedSlot)}
						aria-hidden={true}
						data-flx="voice.stage.stage-header.requests-slot"
					/>
				)}
				{searchable && !mobile && !visiting && (
					<StageHeaderSearch channel={channel} data-flx="voice.stage.stage-header.stage-header-search" />
				)}
				{!mobile && (
					<Tooltip text={chatLabel} position="bottom" data-flx="voice.stage.stage-header.chat-tooltip">
						<FocusRing offset={-2} data-flx="voice.stage.stage-header.chat-focus-ring">
							<button
								type="button"
								className={clsx(
									styles.actionButton,
									chatOpen ? headerStyles.iconButtonSelected : headerStyles.iconButtonDefault,
								)}
								aria-label={chatLabel}
								aria-pressed={chatOpen}
								onClick={() => StagePanel.toggle(channel.id, 'chat')}
								data-flx="voice.stage.stage-header.chat.toggle"
							>
								<ChatCircleIcon
									size={remFromPx(iconSize)}
									weight="fill"
									data-flx="voice.stage.stage-header.chat-circle-icon"
								/>
							</button>
						</FocusRing>
					</Tooltip>
				)}
				<StageMenuButton
					channel={channel}
					className={buttonClass}
					iconSize={iconSize}
					onOpenChat={mobile ? onOpenChat : undefined}
					data-flx="voice.stage.stage-header.stage-menu-button"
				/>
			</div>
		</header>
	);
});
