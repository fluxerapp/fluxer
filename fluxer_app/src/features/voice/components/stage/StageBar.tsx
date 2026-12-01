// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import type {Channel} from '@app/features/channel/models/Channel';
import Guilds from '@app/features/guild/state/Guilds';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import {StageAudienceModal} from '@app/features/voice/components/stage/StageAudienceModal';
import styles from '@app/features/voice/components/stage/StageBar.module.css';
import {StageTopicModal} from '@app/features/voice/components/stage/StageTopicModal';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import StageChannels from '@app/features/voice/state/StageChannels';
import {
	BECOME_A_SPEAKER_DESCRIPTOR,
	CANCEL_REQUEST_DESCRIPTOR,
	EDIT_TOPIC_DESCRIPTOR,
	END_STAGE_CONFIRM_BODY_DESCRIPTOR,
	END_STAGE_CONFIRM_TITLE_DESCRIPTOR,
	END_STAGE_DESCRIPTOR,
	INVITED_TO_SPEAK_DESCRIPTOR,
	JOIN_AS_SPEAKER_DESCRIPTOR,
	LEAVE_QUIETLY_DESCRIPTOR,
	MOVE_TO_AUDIENCE_DESCRIPTOR,
	REQUEST_TO_SPEAK_DESCRIPTOR,
	STAGE_AUDIENCE_HEADING_DESCRIPTOR,
	STAGE_ENDED_DESCRIPTOR,
	STAGE_LISTENING_COUNT_DESCRIPTOR,
	STAGE_LIVE_DESCRIPTOR,
	STAGE_NOT_STARTED_DESCRIPTOR,
	STAGE_REQUEST_COUNT_DESCRIPTOR,
	STAGE_VIDEO_LIMIT_DESCRIPTOR,
	START_STAGE_DESCRIPTOR,
	STAY_IN_AUDIENCE_DESCRIPTOR,
	YOU_ARE_LISTENING_DESCRIPTOR,
	YOU_ARE_SPEAKER_DESCRIPTOR,
	YOU_ASKED_TO_SPEAK_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {
	canEndStageForEveryone,
	canManageStageSpeakers,
	canModerateStage,
	canRequestToSpeak,
	resolveStageRole,
	type StageRole,
} from '@app/features/voice/utils/StageUtils';
import {isStageVideoAllowed} from '@app/features/voice/utils/VoicePermissionUtils';
import {useLingui} from '@lingui/react/macro';
import {EnvelopeSimpleIcon, HandPalmIcon, HeadphonesIcon, MicrophoneIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useCallback, useEffect, useState} from 'react';

function useStageAction(): [boolean, (run: () => Promise<unknown>) => void] {
	const [pending, setPending] = useState(false);
	const run = useCallback((action: () => Promise<unknown>) => {
		setPending(true);
		void action().finally(() => setPending(false));
	}, []);
	return [pending, run];
}

export function openAudience(channel: Channel): void {
	ModalCommands.push(
		modal(() => <StageAudienceModal channel={channel} data-flx="voice.stage-bar.stage-audience-modal" />),
	);
}

function openTopicModal(channel: Channel, mode: 'start' | 'edit'): void {
	ModalCommands.push(
		modal(() => <StageTopicModal channel={channel} mode={mode} data-flx="voice.stage-bar.stage-topic-modal" />),
	);
}

function confirmEndStage(channel: Channel, i18n: ReturnType<typeof useLingui>['i18n']): void {
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title={i18n._(END_STAGE_CONFIRM_TITLE_DESCRIPTOR)}
				description={i18n._(END_STAGE_CONFIRM_BODY_DESCRIPTOR)}
				primaryText={i18n._(END_STAGE_DESCRIPTOR)}
				primaryVariant="danger"
				onPrimary={async () => {
					try {
						await StageCommands.endStage(channel.id, {disconnectAll: canEndStageForEveryone(channel)});
					} catch (error) {
						StageCommands.showStageActionFailedModal(error);
					}
				}}
				data-flx="voice.stage-bar.end-stage-confirm-modal"
			/>
		)),
	);
}

export const StageInvitePrompt = observer(function StageInvitePrompt({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const [pending, run] = useStageAction();
	const guildId = channel.guildId ?? '';
	return (
		<div className={styles.invite} role="status" data-flx="voice.stage-bar.invite">
			<span className={styles.inviteText} data-flx="voice.stage-bar.invite.text">
				<EnvelopeSimpleIcon
					className={styles.metaIcon}
					weight="fill"
					aria-hidden={true}
					data-flx="voice.stage.stage-bar.stage-invite-prompt.meta-icon"
				/>
				{i18n._(INVITED_TO_SPEAK_DESCRIPTOR)}
			</span>
			<div className={styles.actions} data-flx="voice.stage-bar.invite.actions">
				<Button
					small
					fitContent
					variant="primary"
					disabled={pending}
					onClick={() => run(() => StageCommands.acceptSpeakerInvite(guildId, channel.id))}
					data-flx="voice.stage-bar.invite.button.accept"
				>
					{i18n._(JOIN_AS_SPEAKER_DESCRIPTOR)}
				</Button>
				<Button
					small
					fitContent
					variant="secondary"
					disabled={pending}
					onClick={() => run(() => StageCommands.declineSpeakerInvite(guildId, channel.id))}
					data-flx="voice.stage-bar.invite.button.decline"
				>
					{i18n._(STAY_IN_AUDIENCE_DESCRIPTOR)}
				</Button>
			</div>
		</div>
	);
});

function roleStatusDescriptor(role: StageRole) {
	switch (role) {
		case 'speaker':
			return YOU_ARE_SPEAKER_DESCRIPTOR;
		case 'requesting':
			return YOU_ASKED_TO_SPEAK_DESCRIPTOR;
		default:
			return YOU_ARE_LISTENING_DESCRIPTOR;
	}
}

const StageRoleActions = observer(function StageRoleActions({channel, role}: {channel: Channel; role: StageRole}) {
	const {i18n} = useLingui();
	const [pending, run] = useStageAction();
	const guildId = channel.guildId ?? '';
	const canManageSpeakers = canManageStageSpeakers(channel);
	const live = StageChannels.isLive(channel.id);
	const leaveQuietly = () => {
		void VoiceRuntime.engine?.disconnectFromVoiceChannel('user');
	};
	return (
		<div className={styles.actions} data-flx="voice.stage-bar.role-actions">
			{role === 'speaker' && (
				<Button
					small
					fitContent
					variant="secondary"
					disabled={pending}
					onClick={() => run(() => StageCommands.moveSelfToAudience(guildId, channel.id))}
					data-flx="voice.stage-bar.button.move-to-audience"
				>
					{i18n._(MOVE_TO_AUDIENCE_DESCRIPTOR)}
				</Button>
			)}
			{role !== 'speaker' && role !== 'invited' && canManageSpeakers && (
				<Button
					small
					fitContent
					variant="primary"
					disabled={pending}
					onClick={() => run(() => StageCommands.becomeSpeaker(guildId, channel.id))}
					data-flx="voice.stage-bar.button.become-speaker"
				>
					<MicrophoneIcon
						weight="bold"
						aria-hidden={true}
						data-flx="voice.stage.stage-bar.stage-role-actions.microphone-icon"
					/>
					{i18n._(BECOME_A_SPEAKER_DESCRIPTOR)}
				</Button>
			)}
			{role === 'audience' && !canManageSpeakers && canRequestToSpeak(channel) && live && (
				<Button
					small
					fitContent
					variant="primary"
					disabled={pending}
					onClick={() => run(() => StageCommands.requestToSpeak(guildId, channel.id))}
					data-flx="voice.stage-bar.button.request-to-speak"
				>
					<HandPalmIcon
						weight="bold"
						aria-hidden={true}
						data-flx="voice.stage.stage-bar.stage-role-actions.hand-palm-icon"
					/>
					{i18n._(REQUEST_TO_SPEAK_DESCRIPTOR)}
				</Button>
			)}
			{role === 'requesting' && (
				<Button
					small
					fitContent
					variant="secondary"
					disabled={pending}
					onClick={() => run(() => StageCommands.cancelRequestToSpeak(guildId, channel.id))}
					data-flx="voice.stage-bar.button.cancel-request"
				>
					{i18n._(CANCEL_REQUEST_DESCRIPTOR)}
				</Button>
			)}
			{role !== 'speaker' && (
				<Button
					small
					fitContent
					variant="secondary"
					onClick={leaveQuietly}
					data-flx="voice.stage-bar.button.leave-quietly"
				>
					{i18n._(LEAVE_QUIETLY_DESCRIPTOR)}
				</Button>
			)}
		</div>
	);
});

export const StageBar = observer(function StageBar({channel}: {channel: Channel}) {
	const {i18n} = useLingui();
	const guildId = channel.guildId ?? '';
	const instance = StageChannels.getInstance(channel.id);
	const counts = StageChannels.getCounts(channel.id);
	const moderator = canModerateStage(channel);
	const handlesRequests = moderator || canManageStageSpeakers(channel);
	const localState = VoiceRuntime.getCurrentUserVoiceState(guildId);
	const role = resolveStageRole(localState?.channel_id === channel.id ? localState : null);
	const guild = Guilds.getGuild(guildId);
	const showVideoLimit = role === 'speaker' && guildId !== '' && !isStageVideoAllowed(guildId, channel.id);
	const topicText = instance
		? instance.topic
		: i18n._(StageChannels.hasEnded(channel.id) ? STAGE_ENDED_DESCRIPTOR : STAGE_NOT_STARTED_DESCRIPTOR);
	useEffect(() => {
		StageChannels.showBar(channel.id);
		return () => StageChannels.hideBar(channel.id);
	}, [channel.id]);
	return (
		<div className={styles.bar} data-flx="voice.stage-bar.bar">
			{role === 'invited' && <StageInvitePrompt channel={channel} data-flx="voice.stage-bar.stage-invite-prompt" />}
			<div className={styles.row} data-flx="voice.stage-bar.summary-row">
				<div className={styles.summary} data-flx="voice.stage-bar.summary">
					<div className={styles.topicLine} data-flx="voice.stage-bar.topic-line">
						{instance && (
							<span className={styles.live} data-flx="voice.stage-bar.live">
								{i18n._(STAGE_LIVE_DESCRIPTOR)}
							</span>
						)}
						<span className={styles.topic} title={topicText} data-flx="voice.stage-bar.topic">
							{topicText}
						</span>
					</div>
					<div className={styles.meta} data-flx="voice.stage-bar.meta">
						<span className={styles.metaItem} data-flx="voice.stage-bar.meta.listening">
							<HeadphonesIcon
								className={styles.metaIcon}
								weight="bold"
								aria-hidden={true}
								data-flx="voice.stage.stage-bar.meta-icon"
							/>
							{i18n._(STAGE_LISTENING_COUNT_DESCRIPTOR, {count: counts.listenerCount})}
						</span>
						<span role="status" className={styles.metaLive} data-flx="voice.stage-bar.meta.requests-live">
							{handlesRequests && counts.requestCount > 0 && (
								<span className={styles.metaItem} data-flx="voice.stage-bar.meta.requests">
									<HandPalmIcon
										className={styles.metaIcon}
										weight="bold"
										aria-hidden={true}
										data-flx="voice.stage.stage-bar.meta-icon--2"
									/>
									{i18n._(STAGE_REQUEST_COUNT_DESCRIPTOR, {count: counts.requestCount})}
								</span>
							)}
						</span>
					</div>
				</div>
				<div className={styles.actions} data-flx="voice.stage-bar.actions">
					<Button
						small
						fitContent
						variant="secondary"
						onClick={() => openAudience(channel)}
						data-flx="voice.stage-bar.button.audience"
					>
						{i18n._(STAGE_AUDIENCE_HEADING_DESCRIPTOR)}
					</Button>
					{moderator && !instance && (
						<Button
							small
							fitContent
							variant="primary"
							onClick={() => openTopicModal(channel, 'start')}
							data-flx="voice.stage-bar.button.start-stage"
						>
							{i18n._(START_STAGE_DESCRIPTOR)}
						</Button>
					)}
					{moderator && instance && (
						<Button
							small
							fitContent
							variant="secondary"
							onClick={() => openTopicModal(channel, 'edit')}
							data-flx="voice.stage-bar.button.edit-topic"
						>
							{i18n._(EDIT_TOPIC_DESCRIPTOR)}
						</Button>
					)}
					{moderator && instance && (
						<Button
							small
							fitContent
							variant="danger"
							onClick={() => confirmEndStage(channel, i18n)}
							data-flx="voice.stage-bar.button.end-stage"
						>
							{i18n._(END_STAGE_DESCRIPTOR)}
						</Button>
					)}
				</div>
			</div>
			<div className={styles.row} data-flx="voice.stage-bar.role-row">
				<span role="status" className={styles.status} data-flx="voice.stage-bar.status">
					{showVideoLimit
						? i18n._(STAGE_VIDEO_LIMIT_DESCRIPTOR, {count: guild?.maxStageVideoChannelUsers ?? 0})
						: i18n._(roleStatusDescriptor(role))}
				</span>
				<StageRoleActions channel={channel} role={role} data-flx="voice.stage-bar.stage-role-actions" />
			</div>
		</div>
	);
});
