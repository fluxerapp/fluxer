// SPDX-License-Identifier: AGPL-3.0-or-later

import {ReactionEmojiIcon} from '@app/features/app/components/shared/MessageReactionsContent';
import styles from '@app/features/channel/components/Poll.module.css';
import {PollVotersSheet} from '@app/features/channel/components/PollVotersSheet';
import Channels from '@app/features/channel/state/Channels';
import * as PollCommands from '@app/features/messaging/commands/PollCommands';
import {PollVotersModal} from '@app/features/messaging/components/modals/PollVotersModal';
import {useCountedSetItems} from '@app/features/messaging/hooks/useCountedSetStore';
import type {Message, MessagePoll} from '@app/features/messaging/models/MessagingMessage';
import MessagePollVotes from '@app/features/messaging/state/MessagePollVotes';
import {
	formatPollTimeLeft,
	getPollRemainingMs,
	getPollState,
	getPollTimerDelay,
	POLL_VOTE_COUNT_DESCRIPTOR,
	type PollAnswerState,
} from '@app/features/messaging/utils/PollUtils';
import Permission from '@app/features/permissions/state/Permission';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {formatRoundedPercentage} from '@app/features/ui/utils/PercentageFormatting';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon, TrophyIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {type KeyboardEvent, type ReactNode, useCallback, useEffect, useId, useMemo, useRef, useState} from 'react';

const SELECT_ONE_ANSWER_DESCRIPTOR = msg({
	message: 'Select one answer',
	comment: 'Hint under a poll question when only one answer can be picked.',
});
const SELECT_ONE_OR_MORE_ANSWERS_DESCRIPTOR = msg({
	message: 'Select one or more answers',
	comment: 'Hint under a poll question when more than one answer can be picked.',
});
const POLL_CLOSED_DESCRIPTOR = msg({
	message: 'Poll closed',
	comment: 'Footer text on a poll that no longer takes votes.',
});
const VOTE_DESCRIPTOR = msg({
	message: 'Vote',
	comment: 'Button that sends the selected poll answers.',
});
const REMOVE_VOTE_DESCRIPTOR = msg({
	message: 'Remove vote',
	comment: 'Button that removes your vote from a poll so you can vote again.',
});
const SHOW_RESULTS_DESCRIPTOR = msg({
	message: 'Show results',
	comment: 'Button that shows the poll results before you vote.',
});
const GO_BACK_DESCRIPTOR = msg({
	message: 'Go back',
	comment: 'Button that leaves the poll results and returns to voting.',
});
const SHOW_VOTERS_DESCRIPTOR = msg({
	message: 'Show voters for {answer}',
	comment: 'Accessible label of the vote count button on a poll answer. {answer} is the answer text.',
});
const YOUR_VOTE_DESCRIPTOR = msg({
	message: 'Your vote',
	comment: 'Accessible label for the check mark on the poll answer you voted for.',
});
const WINNING_ANSWER_DESCRIPTOR = msg({
	message: 'Winning answer',
	comment: 'Accessible label for an answer that got the most votes when the poll closed.',
});

const TIED_FOR_MOST_VOTES_DESCRIPTOR = msg({
	message: 'Tied for most votes',
	comment: 'Accessible label for an answer that shares the most votes with another answer when the poll closed.',
});

const THIS_POLL_IS_ANONYMOUS_DESCRIPTOR = msg({
	message: 'This poll is anonymous.',
	comment:
		'Note on an anonymous poll in a direct message or group chat. Nobody can see who voted, only the vote counts.',
});
const THIS_POLL_IS_ANONYMOUS_MODERATORS_DESCRIPTOR = msg({
	message: 'This poll is anonymous. Moderators can still see who voted.',
	comment:
		'Note on an anonymous poll in a community, shown to members who cannot see who voted. Members with the permission to see votes on anonymous polls can.',
});
const THIS_POLL_IS_ANONYMOUS_BUT_YOU_CAN_SEE_VOTES_DESCRIPTOR = msg({
	message: 'This poll is anonymous, but you can see who voted.',
	comment:
		'Note on an anonymous poll in a community, shown to members who can see who voted because they have the permission for it.',
});

const ARROW_STEPS: Readonly<Record<string, number>> = {
	ArrowDown: 1,
	ArrowRight: 1,
	ArrowUp: -1,
	ArrowLeft: -1,
};

function usePollClock(poll: MessagePoll, finalized: boolean): number {
	const [now, setNow] = useState(() => Date.now());
	const remaining = getPollRemainingMs(poll, now);
	useEffect(() => {
		if (finalized || remaining <= 0) return;
		const timer = window.setTimeout(() => setNow(Date.now()), getPollTimerDelay(remaining));
		return () => window.clearTimeout(timer);
	}, [finalized, remaining]);
	return remaining;
}

interface PollAnswerEmojiProps {
	answer: PollAnswerState;
}

const PollAnswerEmoji = ({answer}: PollAnswerEmojiProps) =>
	answer.emoji ? (
		<ReactionEmojiIcon
			emoji={answer.emoji}
			isHovering={false}
			className={styles.answerEmoji}
			data-flx="channel.poll.answer-emoji"
		/>
	) : null;

interface PollProps {
	message: Message;
	poll: MessagePoll;
}

export const Poll = observer(({message, poll}: PollProps) => {
	const {i18n} = useLingui();
	const questionId = useId();
	const counts = useCountedSetItems(MessagePollVotes, message.id);
	const remaining = usePollClock(poll, message.pollFinalized);
	const closed = message.pollFinalized || remaining <= 0;
	const {answers, total, hasVoted} = useMemo(() => getPollState(poll, counts, closed), [poll, counts, closed]);
	const myVotes = useMemo(() => answers.filter((answer) => answer.me).map((answer) => answer.answerId), [answers]);
	const [selection, setSelection] = useState<ReadonlyArray<number>>(myVotes);
	const [dirty, setDirty] = useState(false);
	const [viewingResults, setViewingResults] = useState(false);
	const [votersAnswerId, setVotersAnswerId] = useState<number | null>(null);
	const rowRefs = useRef<Array<HTMLButtonElement | null>>([]);
	useEffect(() => {
		if (!dirty) setSelection(myVotes);
	}, [dirty, myVotes]);
	const pending = message.isSending || message.hasFailed;
	const showResults = closed || hasVoted || viewingResults;
	const canVote = !closed && !pending;
	const locale = getFormattingLocale();
	const isMobile = MobileLayout.isMobileLayout();
	const inGuild = Channels.getChannel(message.channelId)?.guildId != null;
	const canSeeAnonymousVotes =
		inGuild &&
		(Permission.can(Permissions.MANAGE_MESSAGES, {channelId: message.channelId}) ||
			Permission.can(Permissions.SEE_VOTES_ON_ANONYMOUS_POLLS, {channelId: message.channelId}));
	const canSeeVoters = !poll.anonymous_voting || canSeeAnonymousVotes;
	let anonymousNotice: string | null = null;
	if (poll.anonymous_voting) {
		if (canSeeAnonymousVotes) anonymousNotice = i18n._(THIS_POLL_IS_ANONYMOUS_BUT_YOU_CAN_SEE_VOTES_DESCRIPTOR);
		else if (inGuild) anonymousNotice = i18n._(THIS_POLL_IS_ANONYMOUS_MODERATORS_DESCRIPTOR);
		else anonymousNotice = i18n._(THIS_POLL_IS_ANONYMOUS_DESCRIPTOR);
	}

	const toggleAnswer = useCallback(
		(answerId: number) => {
			if (!canVote) return;
			setDirty(true);
			setSelection((current) => {
				if (!poll.allow_multiselect) return [answerId];
				return current.includes(answerId) ? current.filter((id) => id !== answerId) : [...current, answerId];
			});
		},
		[canVote, poll.allow_multiselect],
	);
	const submitVote = useCallback(() => {
		if (!canVote || selection.length === 0) return;
		PollCommands.setVotes(i18n, message.channelId, message.id, selection, poll.anonymous_voting);
		setDirty(false);
		setViewingResults(false);
	}, [canVote, i18n, message.channelId, message.id, poll.anonymous_voting, selection]);
	const removeVote = useCallback(() => {
		if (!canVote) return;
		PollCommands.setVotes(i18n, message.channelId, message.id, [], poll.anonymous_voting);
		setSelection([]);
		setDirty(false);
		setViewingResults(false);
	}, [canVote, i18n, message.channelId, message.id, poll.anonymous_voting]);
	const openVoters = useCallback(
		(answerId: number) => {
			if (!canSeeVoters) return;
			if (isMobile) {
				setVotersAnswerId(answerId);
				return;
			}
			ModalCommands.push(
				modal(() => (
					<PollVotersModal
						channelId={message.channelId}
						messageId={message.id}
						message={message}
						openToAnswerId={answerId}
						data-flx="channel.poll.open-voters.poll-voters-modal"
					/>
				)),
			);
		},
		[canSeeVoters, isMobile, message],
	);
	const handleRowKeyDown = useCallback(
		(event: KeyboardEvent<HTMLButtonElement>, index: number) => {
			const step = ARROW_STEPS[event.key] ?? 0;
			if (step === 0) return;
			event.preventDefault();
			const next = (index + step + answers.length) % answers.length;
			rowRefs.current[next]?.focus();
			if (!poll.allow_multiselect) toggleAnswer(answers[next].answerId);
		},
		[answers, poll.allow_multiselect, toggleAnswer],
	);

	const focusableIndex = Math.max(
		0,
		answers.findIndex((answer) => selection.includes(answer.answerId)),
	);
	const reserveVoteMark = answers.some((answer) => answer.me);
	const tied = answers.filter((answer) => answer.winner).length > 1;
	const firstVotedAnswer = canSeeVoters ? answers.find((answer) => answer.count > 0) : undefined;

	const choiceRows = answers.map((answer, index) => {
		const selected = selection.includes(answer.answerId);
		const rowProps = {
			ref: (element: HTMLButtonElement | null) => {
				rowRefs.current[index] = element;
			},
			type: 'button' as const,
			'aria-disabled': !canVote,
			className: clsx(styles.choiceRow, selected && styles.choiceRowSelected),
			onClick: () => toggleAnswer(answer.answerId),
		};
		const content = (
			<>
				<PollAnswerEmoji answer={answer} data-flx="channel.poll.choice-emoji" />
				<span className={styles.answerText} data-flx="channel.poll.choice-text">
					{answer.text}
				</span>
				<span
					className={clsx(
						styles.choiceMark,
						poll.allow_multiselect && styles.choiceMarkSquare,
						selected && styles.choiceMarkChecked,
					)}
					aria-hidden={true}
					data-flx="channel.poll.choice-indicator"
				>
					<CheckIcon weight="bold" data-flx="channel.poll.choice-indicator-icon" />
				</span>
			</>
		);
		return (
			<FocusRing key={answer.answerId} offset={-2} data-flx="channel.poll.choice-focus-ring">
				{poll.allow_multiselect ? (
					<button
						{...rowProps}
						role="checkbox"
						aria-checked={selected}
						tabIndex={canVote ? 0 : -1}
						data-flx="channel.poll.choice-checkbox.toggle-answer"
					>
						{content}
					</button>
				) : (
					<button
						{...rowProps}
						role="radio"
						aria-checked={selected}
						tabIndex={canVote && index === focusableIndex ? 0 : -1}
						onKeyDown={(event) => handleRowKeyDown(event, index)}
						data-flx="channel.poll.choice-radio.toggle-answer"
					>
						{content}
					</button>
				)}
			</FocusRing>
		);
	});

	let answersBlock: ReactNode;
	if (showResults) {
		answersBlock = (
			<div className={styles.answers} data-flx="channel.poll.results">
				{answers.map((answer) => {
					const percent = formatRoundedPercentage(locale, answer.percent);
					const votes = i18n._(POLL_VOTE_COUNT_DESCRIPTOR, {count: answer.count});
					const canOpenVoters = canSeeVoters && answer.count > 0;
					return (
						<div
							key={answer.answerId}
							className={clsx(
								styles.resultRow,
								answer.me && styles.resultRowMine,
								answer.winner && styles.resultRowWinner,
							)}
							data-flx="channel.poll.result-row"
						>
							<div
								className={styles.resultFill}
								style={{inlineSize: `${answer.percent}%`}}
								aria-hidden={true}
								data-flx="channel.poll.result-fill"
							/>
							<PollAnswerEmoji answer={answer} data-flx="channel.poll.result-emoji" />
							<div className={styles.resultMain} data-flx="channel.poll.result-main">
								<span className={styles.answerText} data-flx="channel.poll.result-text">
									{answer.text}
								</span>
								<div className={styles.resultStats} data-flx="channel.poll.result-stats">
									{answer.winner && (
										<TrophyIcon
											weight="fill"
											className={styles.trophy}
											aria-hidden={true}
											data-flx="channel.poll.winner-icon"
										/>
									)}
									{canOpenVoters ? (
										<FocusRing offset={-2} data-flx="channel.poll.voters-focus-ring">
											<button
												type="button"
												className={styles.votesButton}
												onClick={() => openVoters(answer.answerId)}
												aria-label={`${i18n._(SHOW_VOTERS_DESCRIPTOR, {answer: answer.text})}, ${votes}`}
												data-flx="channel.poll.votes-button.open-voters"
											>
												{votes}
											</button>
										</FocusRing>
									) : (
										<span className={styles.votesLabel} data-flx="channel.poll.votes-label">
											{votes}
										</span>
									)}
									<span className={styles.percent} data-flx="channel.poll.percent">
										{percent}
									</span>
								</div>
							</div>
							{!answer.me && reserveVoteMark && (
								<span className={styles.voteMarkSpacer} aria-hidden={true} data-flx="channel.poll.vote-mark-spacer" />
							)}
							{answer.me && (
								<>
									<span className={styles.voteMark} aria-hidden={true} data-flx="channel.poll.my-vote-mark">
										<CheckIcon weight="bold" data-flx="channel.poll.my-vote-icon" />
									</span>
									<span className={styles.srOnly} data-flx="channel.poll.my-vote-label">
										{i18n._(YOUR_VOTE_DESCRIPTOR)}
									</span>
								</>
							)}
							{answer.winner && (
								<span className={styles.srOnly} data-flx="channel.poll.winner-label">
									{i18n._(tied ? TIED_FOR_MOST_VOTES_DESCRIPTOR : WINNING_ANSWER_DESCRIPTOR)}
								</span>
							)}
						</div>
					);
				})}
			</div>
		);
	} else if (poll.allow_multiselect) {
		answersBlock = (
			<div className={styles.answers} role="group" aria-labelledby={questionId} data-flx="channel.poll.choices">
				{choiceRows}
			</div>
		);
	} else {
		answersBlock = (
			<div className={styles.answers} role="radiogroup" aria-labelledby={questionId} data-flx="channel.poll.choices--2">
				{choiceRows}
			</div>
		);
	}

	return (
		<div
			className={styles.poll}
			role="group"
			aria-labelledby={questionId}
			data-closed={closed}
			data-flx="channel.poll.container"
		>
			<div className={styles.header} data-flx="channel.poll.header">
				<div id={questionId} className={styles.question} data-flx="channel.poll.question">
					{poll.question.text}
				</div>
				{!closed && (
					<div className={styles.hint} data-flx="channel.poll.hint">
						{i18n._(poll.allow_multiselect ? SELECT_ONE_OR_MORE_ANSWERS_DESCRIPTOR : SELECT_ONE_ANSWER_DESCRIPTOR)}
					</div>
				)}
				{anonymousNotice && (
					<div className={styles.hint} data-flx="channel.poll.anonymous-notice">
						{anonymousNotice}
					</div>
				)}
			</div>
			{answersBlock}
			<div className={styles.footer} data-flx="channel.poll.footer">
				<div className={styles.footerMeta} data-flx="channel.poll.footer-meta">
					{firstVotedAnswer ? (
						<FocusRing offset={-2} data-flx="channel.poll.total-focus-ring">
							<button
								type="button"
								className={styles.votesButton}
								onClick={() => openVoters(firstVotedAnswer.answerId)}
								data-flx="channel.poll.total-votes-button.open-voters"
							>
								{i18n._(POLL_VOTE_COUNT_DESCRIPTOR, {count: total})}
							</button>
						</FocusRing>
					) : (
						<span data-flx="channel.poll.total-votes">{i18n._(POLL_VOTE_COUNT_DESCRIPTOR, {count: total})}</span>
					)}
					<span className={styles.separator} aria-hidden={true} data-flx="channel.poll.separator" />
					<span data-flx="channel.poll.status">
						{closed ? i18n._(POLL_CLOSED_DESCRIPTOR) : formatPollTimeLeft(i18n, remaining)}
					</span>
				</div>
				{canVote && (
					<div className={styles.footerActions} data-flx="channel.poll.footer-actions">
						{hasVoted ? (
							<Button
								variant="secondary"
								small
								onClick={removeVote}
								data-flx="channel.poll.remove-vote-button.remove-vote"
							>
								{i18n._(REMOVE_VOTE_DESCRIPTOR)}
							</Button>
						) : (
							<>
								<Button
									variant="secondary"
									small
									onClick={() => setViewingResults((current) => !current)}
									data-flx="channel.poll.results-button.toggle-results"
								>
									{i18n._(viewingResults ? GO_BACK_DESCRIPTOR : SHOW_RESULTS_DESCRIPTOR)}
								</Button>
								{!viewingResults && (
									<Button
										variant="primary"
										small
										disabled={selection.length === 0}
										onClick={submitVote}
										className={styles.voteButton}
										data-flx="channel.poll.vote-button.submit-vote"
									>
										{i18n._(VOTE_DESCRIPTOR)}
									</Button>
								)}
							</>
						)}
					</div>
				)}
			</div>
			{isMobile && canSeeVoters && (
				<PollVotersSheet
					isOpen={votersAnswerId !== null}
					onClose={() => setVotersAnswerId(null)}
					channelId={message.channelId}
					messageId={message.id}
					message={message}
					openToAnswerId={votersAnswerId ?? undefined}
					data-flx="channel.poll.poll-voters-sheet"
				/>
			)}
		</div>
	);
});
