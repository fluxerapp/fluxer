// SPDX-License-Identifier: AGPL-3.0-or-later

import headerStyles from '@app/features/channel/components/ChannelHeader.module.css';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import type {Channel} from '@app/features/channel/models/Channel';
import {GuildNotificationSettingsModal} from '@app/features/guild/components/modals/GuildNotificationSettingsModal';
import {
	BACK_DESCRIPTOR,
	INVITE_PEOPLE_DESCRIPTOR,
	NOTIFICATION_SETTINGS_DESCRIPTOR,
} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {InviteModal} from '@app/features/invite/components/modals/InviteModal';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {MenuBottomSheet} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import styles from '@app/features/voice/components/stage/StageHeader.module.css';
import {StageRequestsButton} from '@app/features/voice/components/stage/StageRequests';
import {openEndStageConfirm, openStageTopicModal} from '@app/features/voice/components/stage/StageTopicModal';
import VoiceRuntime, {useVoiceRuntimeVersion} from '@app/features/voice/engine/VoiceRuntime';
import StageChannels, {useStageCounts} from '@app/features/voice/state/StageChannels';
import StagePanel from '@app/features/voice/state/StagePanel';
import StageWindowActions from '@app/features/voice/state/StageWindowActions';
import {
	EDIT_TOPIC_DESCRIPTOR,
	END_STAGE_DESCRIPTOR,
	STAGE_AUDIENCE_COUNT_DESCRIPTOR,
	STAGE_CHAT_DESCRIPTOR,
	STAGE_FULL_SCREEN_DESCRIPTOR,
	STAGE_MORE_OPTIONS_DESCRIPTOR,
	STAGE_POP_OUT_DESCRIPTOR,
	STAGE_SPEAKING_COUNT_DESCRIPTOR,
	START_STAGE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, canModerateStage} from '@app/features/voice/utils/StageUtils';
import {useLingui} from '@lingui/react/macro';
import {
	ArrowLeftIcon,
	ArrowSquareOutIcon,
	BellIcon,
	BroadcastIcon,
	ChatCircleIcon,
	CornersOutIcon,
	DotsThreeIcon,
	MicrophoneIcon,
	PencilSimpleIcon,
	StopCircleIcon,
	UserPlusIcon,
	UsersIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

interface StageMenuAction {
	readonly key: string;
	readonly label: string;
	readonly icon: React.ReactNode;
	readonly danger: boolean;
	readonly run: () => void;
	readonly group: 'moderation' | 'general' | 'window';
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
			group: 'general',
		});
	}
	const windowActions = StageWindowActions.get(channel.id);
	if (windowActions?.popOut) {
		actions.push({
			key: 'pop-out',
			label: i18n._(STAGE_POP_OUT_DESCRIPTOR),
			icon: (
				<ArrowSquareOutIcon
					size={remFromPx(20)}
					weight="bold"
					data-flx="voice.stage.stage-header.stage-menu-actions.arrow-square-out-icon"
				/>
			),
			danger: false,
			run: windowActions.popOut,
			group: 'window',
		});
	}
	if (windowActions?.fullscreen) {
		actions.push({
			key: 'full-screen',
			label: i18n._(STAGE_FULL_SCREEN_DESCRIPTOR),
			icon: (
				<CornersOutIcon
					size={remFromPx(20)}
					weight="bold"
					data-flx="voice.stage.stage-header.stage-menu-actions.corners-out-icon"
				/>
			),
			danger: false,
			run: windowActions.fullscreen,
			group: 'window',
		});
	}
	if (canModerateStage(channel)) {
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
		if (live) {
			actions.push({
				key: 'end',
				label: i18n._(END_STAGE_DESCRIPTOR),
				icon: (
					<StopCircleIcon
						size={remFromPx(20)}
						weight="bold"
						data-flx="voice.stage.stage-header.stage-menu-actions.stop-circle-icon"
					/>
				),
				danger: true,
				run: () => openEndStageConfirm(channel),
				group: 'moderation',
			});
		}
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
	return actions;
}

function groupActions(actions: ReadonlyArray<StageMenuAction>): Array<Array<StageMenuAction>> {
	const chat = actions.filter((action) => action.key === 'chat');
	const moderation = actions.filter((action) => action.group === 'moderation');
	const general = actions.filter((action) => action.group === 'general' && action.key !== 'chat');
	const windowGroup = actions.filter((action) => action.group === 'window');
	return [chat, moderation, general, windowGroup].filter((group) => group.length > 0);
}

const StageMenuButton = observer(function StageMenuButton({
	channel,
	className,
	iconSize,
	onOpenChat,
}: {
	channel: Channel;
	className: string;
	iconSize: number;
	onOpenChat?: () => void;
}) {
	const {i18n} = useLingui();
	const [sheetOpen, setSheetOpen] = useState(false);
	const mobile = MobileLayout.isMobileLayout();
	const label = i18n._(STAGE_MORE_OPTIONS_DESCRIPTOR);
	const groups = groupActions(stageMenuActions(channel, i18n, onOpenChat));
	const handleClick = (event: React.MouseEvent<HTMLButtonElement>) => {
		if (mobile) {
			setSheetOpen(true);
			return;
		}
		ContextMenuCommands.openFromElementBottomRight(event, ({onClose}) => (
			<>
				{groups.map((group) => (
					<MenuGroup key={group[0]?.key} data-flx="voice.stage.stage-header.handle-click.menu-group">
						{group.map((action) => (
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
						))}
					</MenuGroup>
				))}
			</>
		));
	};
	return (
		<>
			<Tooltip text={label} data-flx="voice.stage.stage-header.stage-menu-button.tooltip">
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
							size={remFromPx(iconSize)}
							weight="bold"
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
						items: group.map((action) => ({
							icon: action.icon,
							label: action.label,
							danger: action.danger,
							onClick: () => ModalCommands.runAfterBottomSheetClose(() => setSheetOpen(false), action.run),
						})),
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
			<span className={styles.divider} aria-hidden={true} data-flx="voice.stage.stage-header.divider" />
			<span className={styles.count} data-flx="voice.stage.stage-header.speaking">
				<MicrophoneIcon
					size={remFromPx(16)}
					weight="fill"
					aria-hidden={true}
					data-flx="voice.stage.stage-header.microphone-icon"
				/>
				{i18n._(STAGE_SPEAKING_COUNT_DESCRIPTOR, {count: counts.speakers})}
			</span>
			<span className={styles.count} data-flx="voice.stage.stage-header.audience">
				<UsersIcon
					size={remFromPx(16)}
					weight="fill"
					aria-hidden={true}
					data-flx="voice.stage.stage-header.users-icon"
				/>
				{i18n._(STAGE_AUDIENCE_COUNT_DESCRIPTOR, {count: counts.listeners})}
			</span>
		</div>
	);
});

export const StageHeader = observer(function StageHeader({
	channel,
	onBack,
	onOpenChat,
}: {
	channel: Channel;
	onBack?: () => void;
	onOpenChat?: () => void;
}) {
	const {i18n} = useLingui();
	const mobile = MobileLayout.isMobileLayout();
	useVoiceRuntimeVersion();
	const instance = StageChannels.getInstance(channel.id);
	const live = instance !== null;
	const joined = VoiceRuntime.channelId === channel.id && VoiceRuntime.guildId === (channel.guildId ?? null);
	const showTopic = live && !joined;
	const canManage = canManageStageSpeakers(channel);
	const title = showTopic ? instance.topic : (channel.name ?? '');
	const chatOpen = StagePanel.get(channel.id) === 'chat';
	const chatLabel = i18n._(STAGE_CHAT_DESCRIPTOR);
	const iconSize = mobile ? 20 : 24;
	const buttonClass = clsx(
		styles.actionButton,
		mobile ? headerStyles.iconButtonMobile : headerStyles.iconButtonDefault,
	);
	return (
		<header
			className={mobile ? styles.headerMobile : styles.header}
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
				<Tooltip text={title} data-flx="voice.stage.stage-header.title-tooltip">
					<h1 className={styles.title} data-flx="voice.stage.stage-header.title">
						{title}
					</h1>
				</Tooltip>
				{showTopic && !mobile && (
					<StageHeaderCounts channel={channel} data-flx="voice.stage.stage-header.stage-header-counts" />
				)}
			</div>
			<div className={styles.actions} data-flx="voice.stage.stage-header.actions">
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
				{!mobile && (
					<Tooltip text={chatLabel} data-flx="voice.stage.stage-header.chat-tooltip">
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
