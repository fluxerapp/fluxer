// SPDX-License-Identifier: AGPL-3.0-or-later

import {ReactionEmojiIcon} from '@app/features/app/components/shared/MessageReactionsContent';
import styles from '@app/features/channel/components/PollResultMessage.module.css';
import {SystemMessage} from '@app/features/channel/components/SystemMessage';
import {SystemMessageUsername} from '@app/features/channel/components/SystemMessageUsername';
import {PollText} from '@app/features/messaging/components/poll/PollText';
import {useSystemMessageData} from '@app/features/messaging/hooks/useSystemMessageData';
import type {Message} from '@app/features/messaging/models/MessagingMessage';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import {readPollResult} from '@app/features/messaging/utils/PollUtils';
import messageStyles from '@app/features/theme/styles/Message.module.css';
import {Button} from '@app/features/ui/button/Button';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {formatRoundedPercentage} from '@app/features/ui/utils/PercentageFormatting';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {ChartBarHorizontalIcon, TrophyIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {type ReactNode, useCallback} from 'react';

const WINNING_ANSWER_DESCRIPTOR = msg({
	message: 'Winning answer',
	comment:
		'Label under the winning answer in the message posted when a poll ends. Its share of the votes is shown next to it.',
});
const RESULTS_TIED_DESCRIPTOR = msg({
	message: 'The results were tied',
	comment: 'Shown in the message posted when a poll ends and more than one answer got the most votes.',
});
const TIED_ANSWERS_DESCRIPTOR = msg({
	message: 'Tied answers',
	comment:
		'Label under "The results were tied" in the message posted when a poll ends. The share of the votes each tied answer got is shown next to it.',
});
const TIED_PERCENT_DESCRIPTOR = msg({
	message: '{percent} each',
	comment:
		'Shown next to "Tied answers" in the message posted when a poll ends with a tie. {percent} is the share of the votes each tied answer got.',
});
const NO_VOTES_DESCRIPTOR = msg({
	message: 'There were no votes',
	comment: 'Shown in the message posted when a poll ends without any votes.',
});
const VIEW_POLL_DESCRIPTOR = msg({
	message: 'View poll',
	comment: 'Button that jumps to the poll from the message posted when the poll ends.',
});

interface PollResultMessageProps {
	message: Message;
}

export const PollResultMessage = observer(({message}: PollResultMessageProps) => {
	const {i18n} = useLingui();
	const {author, channel, guild} = useSystemMessageData(message);
	const result = readPollResult(message.embeds);
	const pollMessageId = message.messageReference?.message_id;
	const pollChannelId = message.messageReference?.channel_id ?? message.channelId;
	const jumpToPoll = useCallback(() => {
		if (!pollMessageId) return;
		goToMessage(pollChannelId, pollMessageId, {returnToMessageId: message.id, returnChannelId: message.channelId});
	}, [message.channelId, message.id, pollChannelId, pollMessageId]);
	if (!channel) {
		return null;
	}
	const victor = result?.victor ?? null;
	const total = result?.total ?? 0;
	let title: ReactNode;
	if (victor) {
		title = <PollText text={victor.text} channelId={pollChannelId} data-flx="channel.poll-result-message.poll-text" />;
	} else if (total > 0) {
		title = i18n._(RESULTS_TIED_DESCRIPTOR);
	} else {
		title = i18n._(NO_VOTES_DESCRIPTOR);
	}
	const percent =
		total > 0 ? formatRoundedPercentage(getFormattingLocale(), ((result?.victorVotes ?? 0) / total) * 100) : null;
	return (
		<SystemMessage
			icon={ChartBarHorizontalIcon}
			iconWeight="fill"
			message={message}
			messageContent={
				<Trans>
					<SystemMessageUsername
						key={author.id}
						author={author}
						guild={guild}
						message={message}
						data-flx="channel.poll-result-message.system-message-username"
					/>
					's poll{' '}
					<FocusRing key={`poll-${message.id}`} offset={-2} data-flx="channel.poll-result-message.question-focus-ring">
						<button
							type="button"
							className={messageStyles.systemMessageLink}
							onClick={jumpToPoll}
							disabled={!pollMessageId}
							data-flx="channel.poll-result-message.question.jump-to-poll"
						>
							<PollText
								text={result?.question ?? ''}
								channelId={pollChannelId}
								data-flx="channel.poll-result-message.poll-text--2"
							/>
						</button>
					</FocusRing>{' '}
					has closed.
				</Trans>
			}
			additionalContent={
				result && (
					<div className={styles.card} data-flx="channel.poll-result-message.card">
						<div className={styles.summary} data-flx="channel.poll-result-message.summary">
							{victor?.emoji ? (
								<ReactionEmojiIcon
									emoji={victor.emoji}
									isHovering={false}
									className={styles.emoji}
									data-flx="channel.poll-result-message.reaction-emoji-icon"
								/>
							) : (
								total > 0 && (
									<TrophyIcon
										weight="fill"
										className={styles.trophy}
										aria-hidden={true}
										data-flx="channel.poll-result-message.trophy-icon"
									/>
								)
							)}
							<div className={styles.text} data-flx="channel.poll-result-message.text">
								<span className={styles.title} data-flx="channel.poll-result-message.title">
									{title}
								</span>
								{percent && (
									<span className={styles.subtitle} data-flx="channel.poll-result-message.subtitle">
										<span data-flx="channel.poll-result-message.subtitle-label">
											{i18n._(victor ? WINNING_ANSWER_DESCRIPTOR : TIED_ANSWERS_DESCRIPTOR)}
										</span>
										<span
											className={styles.separator}
											aria-hidden={true}
											data-flx="channel.poll-result-message.separator"
										/>
										<span data-flx="channel.poll-result-message.subtitle-percent">
											{victor ? percent : i18n._(TIED_PERCENT_DESCRIPTOR, {percent})}
										</span>
									</span>
								)}
							</div>
						</div>
						{pollMessageId && (
							<Button
								variant="secondary"
								small
								onClick={jumpToPoll}
								data-flx="channel.poll-result-message.button.jump-to-poll"
							>
								{i18n._(VIEW_POLL_DESCRIPTOR)}
							</Button>
						)}
					</div>
				)
			}
			data-flx="channel.poll-result-message.system-message"
		/>
	);
});
