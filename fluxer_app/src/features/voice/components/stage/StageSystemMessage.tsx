// SPDX-License-Identifier: AGPL-3.0-or-later

import {SystemMessage} from '@app/features/channel/components/SystemMessage';
import {SystemMessageUsername} from '@app/features/channel/components/SystemMessageUsername';
import Channels from '@app/features/channel/state/Channels';
import {useSystemMessageData} from '@app/features/messaging/hooks/useSystemMessageData';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import styles from '@app/features/theme/styles/Message.module.css';
import {Button} from '@app/features/ui/button/Button';
import * as StageCommands from '@app/features/voice/commands/StageCommands';
import stageStyles from '@app/features/voice/components/stage/StageSystemMessage.module.css';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {dismissRaiseHandLine, isLocalRaiseHandLine} from '@app/features/voice/state/StageRaiseHandLines';
import {
	DISMISS_MESSAGE_DESCRIPTOR,
	INVITE_TO_SPEAK_DESCRIPTOR,
	MODERATORS_ONLY_LINE_DESCRIPTOR,
} from '@app/features/voice/utils/StageMessageDescriptors';
import {canManageStageSpeakers, resolveStageRole} from '@app/features/voice/utils/StageUtils';
import {MessageFlags, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {Trans, useLingui} from '@lingui/react/macro';
import {
	BroadcastIcon,
	EyeIcon,
	HandPalmIcon,
	MicrophoneIcon,
	PencilSimpleIcon,
	StopCircleIcon,
} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const STAGE_SYSTEM_MESSAGE_TYPES: ReadonlySet<number> = new Set([
	MessageTypes.STAGE_START,
	MessageTypes.STAGE_END,
	MessageTypes.STAGE_SPEAKER,
	MessageTypes.STAGE_RAISE_HAND,
	MessageTypes.STAGE_TOPIC,
]);

export function isStageSystemMessage(message: Message): boolean {
	return STAGE_SYSTEM_MESSAGE_TYPES.has(message.type);
}

export const StageSystemMessage = observer(function StageSystemMessage({message}: {message: Message}) {
	const {author, channel, guild} = useSystemMessageData(message);
	if (!channel) return null;
	const username = (
		<SystemMessageUsername
			key={author.id}
			author={author}
			guild={guild}
			message={message}
			data-flx="voice.stage-system-message.system-message-username"
		/>
	);
	const topic = (
		<span className={styles.systemMessageLink} data-flx="voice.stage-system-message.topic">
			{message.content}
		</span>
	);
	switch (message.type) {
		case MessageTypes.STAGE_START:
			return (
				<SystemMessage
					icon={BroadcastIcon}
					iconWeight="fill"
					message={message}
					timeOnly
					messageContent={
						<StageStartContent
							message={message}
							username={username}
							topic={topic}
							data-flx="voice.stage.stage-system-message.stage-start-content"
						/>
					}
					data-flx="voice.stage-system-message.stage-start"
				/>
			);
		case MessageTypes.STAGE_END:
			return (
				<SystemMessage
					icon={StopCircleIcon}
					iconWeight="bold"
					message={message}
					timeOnly
					messageContent={
						<StageEndContent
							message={message}
							username={username}
							topic={topic}
							data-flx="voice.stage.stage-system-message.stage-end-content"
						/>
					}
					data-flx="voice.stage-system-message.stage-end"
				/>
			);
		case MessageTypes.STAGE_SPEAKER:
			return (
				<SystemMessage
					icon={MicrophoneIcon}
					iconWeight="fill"
					message={message}
					timeOnly
					messageContent={<Trans>{username} is now on stage.</Trans>}
					data-flx="voice.stage-system-message.stage-speaker"
				/>
			);
		case MessageTypes.STAGE_RAISE_HAND:
			return (
				<SystemMessage
					icon={HandPalmIcon}
					iconWeight="fill"
					message={message}
					timeOnly
					messageContent={
						<>
							<Trans>{username} raised a hand.</Trans>
							{isLocalRaiseHandLine(message.id) ? (
								<LocalRaiseHandActions message={message} data-flx="voice.stage-system-message.raise-hand-actions" />
							) : (
								<RaiseHandActions message={message} data-flx="voice.stage-system-message.raise-hand-actions" />
							)}
						</>
					}
					data-flx="voice.stage-system-message.stage-raise-hand"
				/>
			);
		case MessageTypes.STAGE_TOPIC:
			return (
				<SystemMessage
					icon={PencilSimpleIcon}
					iconWeight="fill"
					message={message}
					timeOnly
					messageContent={
						<Trans>
							{username} changed the stage topic to {topic}.
						</Trans>
					}
					data-flx="voice.stage-system-message.stage-topic"
				/>
			);
		default:
			return null;
	}
});

const LocalRaiseHandActions = observer(function LocalRaiseHandActions({message}: {message: Message}) {
	const {i18n} = useLingui();
	const channel = Channels.getChannel(message.channelId);
	const guildId = channel?.guildId ?? '';
	return (
		<span className={stageStyles.actions} data-flx="voice.stage-system-message.raise-hand-actions.actions">
			<Button
				small
				variant="primary"
				onClick={() => {
					void StageCommands.bringToStage(guildId, message.channelId, message.author.id);
					dismissRaiseHandLine(message.channelId, message.id);
				}}
				data-flx="voice.stage-system-message.raise-hand-actions.invite"
			>
				{i18n._(INVITE_TO_SPEAK_DESCRIPTOR)}
			</Button>
			<span className={stageStyles.note} data-flx="voice.stage-system-message.raise-hand-actions.note">
				<EyeIcon
					size={remFromPx(16)}
					weight="fill"
					aria-hidden={true}
					data-flx="voice.stage-system-message.raise-hand-actions.eye-icon"
				/>
				{i18n._(MODERATORS_ONLY_LINE_DESCRIPTOR)}
				<button
					type="button"
					className={stageStyles.dismiss}
					onClick={() => dismissRaiseHandLine(message.channelId, message.id)}
					data-flx="voice.stage-system-message.raise-hand-actions.dismiss"
				>
					{i18n._(DISMISS_MESSAGE_DESCRIPTOR)}
				</button>
			</span>
		</span>
	);
});

const RaiseHandActions = observer(function RaiseHandActions({message}: {message: Message}) {
	const {i18n} = useLingui();
	const channel = Channels.getChannel(message.channelId);
	const guildId = channel?.guildId;
	if (!guildId || !canManageStageSpeakers(channel)) return null;
	const own = VoiceRuntime.getCurrentUserVoiceState(guildId);
	if (own?.channel_id !== message.channelId || own.fluxer_voice !== true) return null;
	const state = Object.values(VoiceRuntime.getAllVoiceStatesInChannel(guildId, message.channelId)).find(
		(candidate) => candidate.user_id === message.author.id,
	);
	if (resolveStageRole(state) !== 'requesting') return null;
	return (
		<span className={stageStyles.actions} data-flx="voice.stage-system-message.raise-hand-actions.actions">
			<Button
				small
				variant="primary"
				onClick={() => void StageCommands.bringToStage(guildId, message.channelId, message.author.id)}
				data-flx="voice.stage-system-message.raise-hand-actions.invite"
			>
				{i18n._(INVITE_TO_SPEAK_DESCRIPTOR)}
			</Button>
		</span>
	);
});

function StageStartContent({
	message,
	username,
	topic,
}: {
	message: Message;
	username: React.ReactNode;
	topic: React.ReactNode;
}) {
	if (message.mentionEveryone) {
		return message.content ? (
			<Trans>
				{username} started the stage {topic} and mentioned everyone.
			</Trans>
		) : (
			<Trans>{username} started the stage and mentioned everyone.</Trans>
		);
	}
	return message.content ? (
		<Trans>
			{username} started the stage {topic}.
		</Trans>
	) : (
		<Trans>{username} started the stage.</Trans>
	);
}

function StageEndContent({
	message,
	username,
	topic,
}: {
	message: Message;
	username: React.ReactNode;
	topic: React.ReactNode;
}) {
	const automatic = message.hasFlag(MessageFlags.STAGE_ENDED_AUTOMATICALLY);
	if (automatic) {
		return message.content ? <Trans>The stage {topic} ended.</Trans> : <Trans>The stage ended.</Trans>;
	}
	return message.content ? (
		<Trans>
			{username} ended the stage {topic}.
		</Trans>
	) : (
		<Trans>{username} ended the stage.</Trans>
	);
}
