// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import type {Channel} from '@app/features/channel/models/Channel';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import Guilds from '@app/features/guild/state/Guilds';
import * as GuildMemberCommands from '@app/features/member/commands/GuildMemberCommands';
import {useRoleHierarchy} from '@app/features/permissions/hooks/useRoleHierarchy';
import Permission from '@app/features/permissions/state/Permission';
import {Button} from '@app/features/ui/button/Button';
import {Avatar} from '@app/features/ui/components/Avatar';
import {Scroller, type ScrollerHandle} from '@app/features/ui/components/Scroller';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import styles from '@app/features/voice/components/stage/StageAudienceModal.module.css';
import StageChannels, {
	buildStageAudienceRanges,
	type StageAudienceEntry,
} from '@app/features/voice/state/StageChannels';
import {
	CANCEL_INVITE_DESCRIPTOR,
	DISMISS_REQUEST_DESCRIPTOR,
	HAND_RAISED_DESCRIPTOR,
	INVITE_TO_SPEAK_DESCRIPTOR,
	INVITED_STATUS_DESCRIPTOR,
	REMOVE_FROM_STAGE_DESCRIPTOR,
	STAGE_AUDIENCE_HEADING_DESCRIPTOR,
	STAGE_LISTENING_COUNT_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, resolveStageRole} from '@app/features/voice/utils/StageUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {EnvelopeSimpleIcon, HandPalmIcon, UserMinusIcon, XIcon} from '@phosphor-icons/react';
import {useVirtualizer} from '@tanstack/react-virtual';
import {observer} from 'mobx-react-lite';
import {useEffect, useId, useRef} from 'react';

const AUDIENCE_ROW_HEIGHT_PX = 48;

async function removeFromStage(guildId: string, userId: string): Promise<void> {
	try {
		await GuildMemberCommands.update(guildId, userId, {channel_id: null});
	} catch (error) {
		StageCommands.showStageActionFailedModal(error);
	}
}
const AUDIENCE_OVERSCAN = 8;

const StageAudienceRow = observer(function StageAudienceRow({
	channel,
	userId,
	voiceState,
	canManageSpeakers,
}: {
	channel: Channel;
	userId: string;
	voiceState: Pick<VoiceState, 'suppress' | 'request_to_speak_timestamp'>;
	canManageSpeakers: boolean;
}) {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? '';
	const user = Users.getUser(userId);
	const role = resolveStageRole(voiceState);
	const name = user ? NicknameUtils.getNickname(user, guildId, channel.id) : userId;
	const isSelf = Users.currentUser?.id === userId;
	const {canManageTarget} = useRoleHierarchy(Guilds.getGuild(guildId) ?? null);
	const canRemove = !isSelf && Permission.can(Permissions.MOVE_MEMBERS, channel) && canManageTarget(userId);
	const canChangeRole = canManageSpeakers && !isSelf;
	const live = StageChannels.isLive(channel.id);
	const nameId = useId();
	return (
		<div className={styles.row} data-flx="voice.stage-audience-modal.row">
			{user ? (
				<Avatar user={user} size={32} guildId={guildId} data-flx="voice.stage-audience-modal.row.avatar" />
			) : (
				<div className={styles.placeholderAvatar} data-flx="voice.stage-audience-modal.row.placeholder-avatar" />
			)}
			<div className={styles.rowText} data-flx="voice.stage-audience-modal.row.text">
				<span id={nameId} className={styles.rowName} data-flx="voice.stage-audience-modal.row.name">
					{name}
				</span>
				{role === 'requesting' && (
					<span className={styles.rowStatus} data-flx="voice.stage-audience-modal.row.status.requesting">
						<HandPalmIcon
							className={styles.rowStatusIcon}
							weight="fill"
							aria-hidden={true}
							data-flx="voice.stage.stage-audience-modal.stage-audience-row.row-status-icon"
						/>
						{i18n._(HAND_RAISED_DESCRIPTOR)}
					</span>
				)}
				{role === 'invited' && (
					<span className={styles.rowStatus} data-flx="voice.stage-audience-modal.row.status.invited">
						<EnvelopeSimpleIcon
							className={styles.rowStatusIcon}
							weight="fill"
							aria-hidden={true}
							data-flx="voice.stage.stage-audience-modal.stage-audience-row.row-status-icon--2"
						/>
						{i18n._(INVITED_STATUS_DESCRIPTOR)}
					</span>
				)}
			</div>
			{(canChangeRole || canRemove) && (
				<div className={styles.rowActions} data-flx="voice.stage-audience-modal.row.actions">
					{canChangeRole && live && role !== 'invited' && (
						<Button
							small
							fitContent
							variant="primary"
							onClick={() => void StageCommands.inviteToSpeak(guildId, channel.id, userId)}
							aria-describedby={nameId}
							data-flx="voice.stage-audience-modal.row.button.invite"
						>
							{i18n._(INVITE_TO_SPEAK_DESCRIPTOR)}
						</Button>
					)}
					{canChangeRole && role === 'invited' && (
						<Tooltip
							text={i18n._(CANCEL_INVITE_DESCRIPTOR)}
							data-flx="voice.stage-audience-modal.row.tooltip.cancel-invite"
						>
							<Button
								small
								square
								variant="secondary"
								icon={
									<XIcon
										weight="bold"
										aria-hidden={true}
										data-flx="voice.stage-audience-modal.row.icon.cancel-invite"
									/>
								}
								aria-label={i18n._(CANCEL_INVITE_DESCRIPTOR)}
								onClick={() => void StageCommands.moveToAudience(guildId, channel.id, userId)}
								aria-describedby={nameId}
								data-flx="voice.stage-audience-modal.row.button.cancel-invite"
							/>
						</Tooltip>
					)}
					{canChangeRole && role === 'requesting' && (
						<Tooltip
							text={i18n._(DISMISS_REQUEST_DESCRIPTOR)}
							data-flx="voice.stage-audience-modal.row.tooltip.dismiss"
						>
							<Button
								small
								square
								variant="secondary"
								icon={<XIcon weight="bold" aria-hidden={true} data-flx="voice.stage-audience-modal.row.icon.dismiss" />}
								aria-label={i18n._(DISMISS_REQUEST_DESCRIPTOR)}
								onClick={() => void StageCommands.moveToAudience(guildId, channel.id, userId)}
								aria-describedby={nameId}
								data-flx="voice.stage-audience-modal.row.button.dismiss"
							/>
						</Tooltip>
					)}
					{canRemove && (
						<Tooltip
							text={i18n._(REMOVE_FROM_STAGE_DESCRIPTOR)}
							data-flx="voice.stage-audience-modal.row.tooltip.remove"
						>
							<Button
								small
								square
								variant="danger"
								icon={
									<UserMinusIcon
										weight="bold"
										aria-hidden={true}
										data-flx="voice.stage-audience-modal.row.icon.remove"
									/>
								}
								aria-label={i18n._(REMOVE_FROM_STAGE_DESCRIPTOR)}
								onClick={() => void removeFromStage(guildId, userId)}
								aria-describedby={nameId}
								data-flx="voice.stage-audience-modal.row.button.remove"
							/>
						</Tooltip>
					)}
				</div>
			)}
		</div>
	);
});

const StageAudienceList = observer(function StageAudienceList({
	channel,
	canManageSpeakers,
}: {
	channel: Channel;
	canManageSpeakers: boolean;
}) {
	const guildId = channel.guildId ?? '';
	const scrollerRef = useRef<ScrollerHandle>(null);
	const list = StageChannels.getAudienceList(channel.id);
	const count = list?.count ?? 0;
	const virtualizer = useVirtualizer({
		count,
		getScrollElement: () => scrollerRef.current?.getViewportElement() ?? null,
		estimateSize: () => AUDIENCE_ROW_HEIGHT_PX,
		overscan: AUDIENCE_OVERSCAN,
	});
	const virtualItems = virtualizer.getVirtualItems();
	const firstIndex = virtualItems[0]?.index ?? 0;
	const lastIndex = virtualItems[virtualItems.length - 1]?.index ?? 0;
	const rangesKey = JSON.stringify(buildStageAudienceRanges(firstIndex, lastIndex));
	useEffect(() => {
		if (!guildId) return;
		StageChannels.subscribeAudience(guildId, channel.id, JSON.parse(rangesKey));
	}, [channel.id, guildId, rangesKey]);
	useEffect(() => {
		if (!guildId) return;
		return () => StageChannels.unsubscribeAudience(guildId, channel.id);
	}, [channel.id, guildId]);
	return (
		<Scroller ref={scrollerRef} className={styles.scroller} data-flx="voice.stage-audience-modal.scroller">
			<div
				className={styles.virtualList}
				role="list"
				style={{height: virtualizer.getTotalSize()}}
				data-flx="voice.stage-audience-modal.virtual-list"
			>
				{virtualItems.map((virtualItem) => {
					const entry: StageAudienceEntry | null = list?.items[virtualItem.index] ?? null;
					return (
						<div
							key={virtualItem.key}
							className={styles.virtualRow}
							role="listitem"
							aria-setsize={count}
							aria-posinset={virtualItem.index + 1}
							aria-busy={entry ? undefined : true}
							style={{height: virtualItem.size, transform: `translateY(${virtualItem.start}px)`}}
							data-flx="voice.stage-audience-modal.virtual-row"
						>
							{entry ? (
								<StageAudienceRow
									channel={channel}
									userId={entry.userId}
									voiceState={entry.voiceState}
									canManageSpeakers={canManageSpeakers}
									data-flx="voice.stage-audience-modal.audience-row"
								/>
							) : (
								<div className={styles.row} data-flx="voice.stage-audience-modal.placeholder-row">
									<div
										className={styles.placeholderAvatar}
										data-flx="voice.stage.stage-audience-modal.stage-audience-list.placeholder-avatar"
									/>
									<div
										className={styles.placeholderName}
										data-flx="voice.stage.stage-audience-modal.stage-audience-list.placeholder-name"
									/>
								</div>
							)}
						</div>
					);
				})}
			</div>
		</Scroller>
	);
});

export const StageAudienceModal = observer(function StageAudienceModal({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const canManageSpeakers = canManageStageSpeakers(channel);
	const counts = StageChannels.getCounts(channel.id);
	return (
		<Modal.Root size="small" centered data-flx="voice.stage-audience-modal.modal-root">
			<Modal.Header
				title={i18n._(STAGE_AUDIENCE_HEADING_DESCRIPTOR)}
				data-flx="voice.stage-audience-modal.modal-header"
			/>
			<Modal.Content contentClassName={styles.content} data-flx="voice.stage-audience-modal.modal-content">
				<section className={styles.section} data-flx="voice.stage-audience-modal.audience">
					<h3 className={styles.sectionHeading} data-flx="voice.stage-audience-modal.audience.heading">
						{i18n._(STAGE_LISTENING_COUNT_DESCRIPTOR, {count: counts.listenerCount})}
					</h3>
					<StageAudienceList
						channel={channel}
						canManageSpeakers={canManageSpeakers}
						data-flx="voice.stage-audience-modal.list"
					/>
				</section>
			</Modal.Content>
		</Modal.Root>
	);
});
