// SPDX-License-Identifier: AGPL-3.0-or-later

import {SystemMessage} from '@app/features/channel/components/SystemMessage';
import {SystemMessageUsername} from '@app/features/channel/components/SystemMessageUsername';
import {useSystemMessageData} from '@app/features/messaging/hooks/useSystemMessageData';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import styles from '@app/features/theme/styles/Message.module.css';
import {MessageFlags, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import {Trans} from '@lingui/react/macro';
import {BroadcastIcon, HandPalmIcon, MicrophoneIcon, PencilSimpleIcon, StopCircleIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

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
					iconWeight="bold"
					message={message}
					messageContent={
						message.content ? (
							<Trans>
								{username} started the stage {topic}.
							</Trans>
						) : (
							<Trans>{username} started the stage.</Trans>
						)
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
					iconWeight="bold"
					message={message}
					messageContent={<Trans>{username} is now a speaker.</Trans>}
					data-flx="voice.stage-system-message.stage-speaker"
				/>
			);
		case MessageTypes.STAGE_RAISE_HAND:
			return (
				<SystemMessage
					icon={HandPalmIcon}
					iconWeight="bold"
					message={message}
					messageContent={<Trans>{username} requested to speak.</Trans>}
					data-flx="voice.stage-system-message.stage-raise-hand"
				/>
			);
		case MessageTypes.STAGE_TOPIC:
			return (
				<SystemMessage
					icon={PencilSimpleIcon}
					iconWeight="bold"
					message={message}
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
