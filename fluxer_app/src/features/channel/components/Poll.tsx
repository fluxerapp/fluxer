// SPDX-License-Identifier: AGPL-3.0-or-later

import {ReactionEmojiIcon} from '@app/features/app/components/shared/MessageReactionsContent';
import styles from '@app/features/channel/components/Poll.module.css';
import {PollVotersSheet} from '@app/features/channel/components/PollVotersSheet';
import * as PollCommands from '@app/features/messaging/commands/PollCommands';
import {PollVotersModal} from '@app/features/messaging/components/modals/PollVotersModal';
import {
	getPollPrivacy,
	PollPrivacyLine,
	PollResultsLine,
} from '@app/features/messaging/components/poll/PollPrivacyLine';
import {PollText} from '@app/features/messaging/components/poll/PollText';
import {useCountedSetItems} from '@app/features/messaging/hooks/useCountedSetStore';
import type {Message, MessagePoll} from '@app/features/messaging/models/MessagingMessage';
import MessagePollVotes, {type PollStatus} from '@app/features/messaging/state/MessagePollVotes';
import {
	formatPollTimeLeft,
	getPollState,
	getPollTimerDelay,
	isGroupDmChannel,
	isSmallGroupChannel,
	POLL_VOTE_COUNT_DESCRIPTOR,
	type PollAnswerState,
	pollTextToPlaintext,
} from '@app/features/messaging/utils/PollUtils';
import Permission from '@app/features/permissions/state/Permission';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {formatRoundedPercentage} from '@app/features/ui/utils/PercentageFormatting';
import {getFormattedDateTimeWithSeconds} from '@app/features/user/utils/DateFormatting';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {PollResultsVisibility, pollResultsVisible} from '@fluxer/constants/src/PollConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {CheckIcon, TrophyIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {
	type KeyboardEvent,
	type MouseEvent,
	type PointerEvent,
	type ReactNode,
	useCallback,
	useEffect,
	useId,
	useMemo,
	useRef,
	useState,
	useSyncExternalStore,
} from 'react';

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
const POLL_CLOSES_AT_DESCRIPTOR = msg({
	message: 'Closes {dateTime}',
	comment:
		'Tooltip on the time left of an open poll. {dateTime} is the full end date and time, for example Friday, 18 December 2026 17:53:00.',
});
const POLL_CLOSED_AT_DESCRIPTOR = msg({
	message: 'Closed {dateTime}',
	comment:
		'Tooltip on the closed text of a poll. {dateTime} is the full date and time the poll closed, for example Friday, 18 December 2026 17:53:00.',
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

const RESULTS_REFRESH_INTERVAL_MS = 10_000;

const TEXT_SELECT_DRAG_PX = 4;
const TOGGLE_KEYS = new Set([' ', 'Enter']);

function targetsInnerControl(row: HTMLElement, target: EventTarget): boolean {
	if (!(target instanceof Element)) return false;
	const control = target.closest('[role="button"], button, a');
	return control !== null && control !== row && row.contains(control);
}

function selectsTextIn(row: HTMLElement): boolean {
	const selection = window.getSelection();
	if (!selection || selection.isCollapsed || selection.rangeCount === 0) return false;
	return row.contains(selection.getRangeAt(0).commonAncestorContainer);
}

const ARROW_STEPS: Readonly<Record<string, number>> = {
	ArrowDown: 1,
	ArrowRight: 1,
	ArrowUp: -1,
	ArrowLeft: -1,
};

function usePollStatus(messageId: string): PollStatus | undefined {
	const subscribe = useCallback(
		(listener: () => void) => MessagePollVotes.subscribeMessage(messageId, listener),
		[messageId],
	);
	const getSnapshot = useCallback(() => MessagePollVotes.getStatus(messageId), [messageId]);
	return useSyncExternalStore(subscribe, getSnapshot, getSnapshot);
}

interface PollClock {
	closed: boolean;
	endsAt: number | null;
	remaining: number;
	sync: () => void;
}

function usePollClock(status: PollStatus | undefined): PollClock {
	const [now, setNow] = useState(() => Date.now());
	const remaining = status ? status.expiresAt - now : 0;
	const closed = status === undefined || status.finalized || remaining <= 0;
	useEffect(() => {
		if (closed) return;
		const timer = window.setTimeout(() => setNow(Date.now()), getPollTimerDelay(remaining));
		return () => window.clearTimeout(timer);
	}, [closed, remaining]);
	const sync = useCallback(() => setNow(Date.now()), []);
	return {closed, endsAt: status?.expiresAt ?? null, remaining, sync};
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

interface PollEndTimeProps {
	endsAt: number;
	label: string;
	description: string;
	descriptionId: string;
	focusable: boolean;
}

const PollEndTime = ({endsAt, label, description, descriptionId, focusable}: PollEndTimeProps) => {
	const time = (
		<time
			dateTime={new Date(endsAt).toISOString()}
			tabIndex={focusable ? 0 : undefined}
			aria-describedby={descriptionId}
			className={styles.status}
			data-flx="channel.poll.status"
		>
			{label}
		</time>
	);
	return (
		<>
			{focusable ? (
				<FocusRing offset={-2} data-flx="channel.poll.status-focus-ring">
					<Tooltip text={description} delay={750} maxWidth="none" ariaHidden data-flx="channel.poll.status-tooltip">
						{time}
					</Tooltip>
				</FocusRing>
			) : (
				time
			)}
			<span id={descriptionId} className={styles.srOnly} data-flx="channel.poll.status-end-time">
				{description}
			</span>
		</>
	);
};

interface PollProps {
	message: Message;
	poll: MessagePoll;
}

export const Poll = observer(({message, poll}: PollProps) => {
	const {i18n} = useLingui();
	const questionId = useId();
	const endTimeId = useId();
	const counts = useCountedSetItems(MessagePollVotes, message.id);
	const {closed, endsAt, remaining, sync: syncClock} = usePollClock(usePollStatus(message.id));
	const {answers, total, hasVoted} = useMemo(() => getPollState(poll, counts, closed), [poll, counts, closed]);
	const myVotes = useMemo(() => answers.filter((answer) => answer.me).map((answer) => answer.answerId), [answers]);
	const [selection, setSelection] = useState<ReadonlyArray<number>>(myVotes);
	const [dirty, setDirty] = useState(false);
	const [viewingResults, setViewingResults] = useState(false);
	const [votersAnswerId, setVotersAnswerId] = useState<number | null>(null);
	const rowRefs = useRef<Array<HTMLDivElement | null>>([]);
	const pointerStart = useRef<{x: number; y: number} | null>(null);
	useEffect(() => {
		if (!dirty) setSelection(myVotes);
	}, [dirty, myVotes]);
	const pending = message.isSending || message.hasFailed;
	const countsHidden = MessagePollVotes.areCountsHidden(message.id);
	const countsVisible = pollResultsVisible(poll.results_visibility, closed, hasVoted) && !countsHidden;
	const canPreviewResults = poll.results_visibility === PollResultsVisibility.ALWAYS;
	const showResults = countsVisible && (closed || hasVoted || viewingResults);
	const canVote = !closed && !pending;
	const canChoose = canVote && !hasVoted;
	const locale = getFormattingLocale();
	const isMobile = MobileLayout.isMobileLayout();
	const privacy = getPollPrivacy(poll.anonymous_voting, poll.moderators_see_votes);
	const canSeeVoters =
		countsVisible &&
		(privacy === 'public' ||
			(privacy === 'moderators' &&
				Permission.can(Permissions.SEE_VOTES_ON_ANONYMOUS_POLLS, {channelId: message.channelId})));
	const smallGroupWarning =
		privacy === 'anonymous' && canPreviewResults && !closed && isSmallGroupChannel(message.channelId);
	const waitingForEnd = !countsVisible && !closed && poll.results_visibility === PollResultsVisibility.AFTER_END;
	const waitingForVote =
		!countsVisible && !closed && poll.results_visibility === PollResultsVisibility.AFTER_VOTING && !hasVoted;
	const refreshesResults =
		!pending &&
		((poll.results_visibility === PollResultsVisibility.AFTER_VOTING && hasVoted && !closed) ||
			(closed && countsHidden));
	useEffect(() => {
		if (!refreshesResults) return;
		const timer = window.setInterval(
			() => PollCommands.refreshResults(message.channelId, message.id),
			RESULTS_REFRESH_INTERVAL_MS,
		);
		return () => window.clearInterval(timer);
	}, [refreshesResults, message.channelId, message.id]);

	const toggleAnswer = useCallback(
		(answerId: number) => {
			if (!canChoose) return;
			setDirty(true);
			setSelection((current) => {
				if (current.includes(answerId)) return current.filter((id) => id !== answerId);
				return poll.allow_multiselect ? [...current, answerId] : [answerId];
			});
		},
		[canChoose, poll.allow_multiselect],
	);
	const selectAnswer = useCallback(
		(answerId: number) => {
			if (!canChoose) return;
			setDirty(true);
			setSelection([answerId]);
		},
		[canChoose],
	);
	const handleRowPointerDown = useCallback((event: PointerEvent<HTMLDivElement>) => {
		pointerStart.current = {x: event.clientX, y: event.clientY};
	}, []);
	const handleRowClick = useCallback(
		(event: MouseEvent<HTMLDivElement>, answerId: number) => {
			const start = pointerStart.current;
			pointerStart.current = null;
			const dragged =
				start !== null && Math.hypot(event.clientX - start.x, event.clientY - start.y) > TEXT_SELECT_DRAG_PX;
			if (dragged || targetsInnerControl(event.currentTarget, event.target) || selectsTextIn(event.currentTarget)) {
				return;
			}
			toggleAnswer(answerId);
		},
		[toggleAnswer],
	);
	const submitVote = useCallback(() => {
		if (!canChoose || selection.length === 0) return;
		if (!MessagePollVotes.isOpen(message.id, Date.now())) {
			syncClock();
			return;
		}
		PollCommands.setVotes(i18n, message.channelId, message.id, selection, poll);
		setDirty(false);
		setViewingResults(false);
	}, [canChoose, i18n, message.channelId, message.id, poll, selection, syncClock]);
	const removeVote = useCallback(() => {
		if (!canVote) return;
		if (!MessagePollVotes.isOpen(message.id, Date.now())) {
			syncClock();
			return;
		}
		PollCommands.setVotes(i18n, message.channelId, message.id, [], poll);
		setSelection([]);
		setDirty(false);
		setViewingResults(false);
	}, [canVote, i18n, message.channelId, message.id, poll, syncClock]);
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
		(event: KeyboardEvent<HTMLDivElement>, index: number) => {
			if (event.target !== event.currentTarget) return;
			if (TOGGLE_KEYS.has(event.key)) {
				event.preventDefault();
				toggleAnswer(answers[index].answerId);
				return;
			}
			if (poll.allow_multiselect) return;
			const step = ARROW_STEPS[event.key] ?? 0;
			if (step === 0) return;
			event.preventDefault();
			const next = (index + step + answers.length) % answers.length;
			rowRefs.current[next]?.focus();
			selectAnswer(answers[next].answerId);
		},
		[answers, poll.allow_multiselect, selectAnswer, toggleAnswer],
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
			ref: (element: HTMLDivElement | null) => {
				rowRefs.current[index] = element;
			},
			'aria-disabled': !canChoose,
			className: clsx(styles.choiceRow, selected && styles.choiceRowSelected),
			onPointerDown: handleRowPointerDown,
			onClick: (event: MouseEvent<HTMLDivElement>) => handleRowClick(event, answer.answerId),
			onKeyDown: (event: KeyboardEvent<HTMLDivElement>) => handleRowKeyDown(event, index),
		};
		const content = (
			<>
				<PollAnswerEmoji answer={answer} data-flx="channel.poll.choice-emoji" />
				<span className={styles.answerText} data-flx="channel.poll.choice-text">
					<PollText
						text={answer.text}
						channelId={message.channelId}
						messageId={message.id}
						data-flx="channel.poll.choice-rows.poll-text"
					/>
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
					<div
						{...rowProps}
						role="checkbox"
						aria-checked={selected}
						tabIndex={canChoose ? 0 : -1}
						data-flx="channel.poll.choice-checkbox.toggle-answer"
					>
						{content}
					</div>
				) : (
					<div
						{...rowProps}
						role="radio"
						aria-checked={selected}
						tabIndex={canChoose && index === focusableIndex ? 0 : -1}
						data-flx="channel.poll.choice-radio.toggle-answer"
					>
						{content}
					</div>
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
									<PollText
										text={answer.text}
										channelId={message.channelId}
										messageId={message.id}
										data-flx="channel.poll.poll-text"
									/>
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
												aria-label={`${i18n._(SHOW_VOTERS_DESCRIPTOR, {answer: pollTextToPlaintext(i18n, answer.text, message.channelId)})}, ${votes}`}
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
				<PollPrivacyLine
					privacy={privacy}
					resultsVisibility={poll.results_visibility}
					ended={closed}
					groupDm={isGroupDmChannel(message.channelId)}
					smallGroupWarning={smallGroupWarning}
					className={styles.privacyLine}
					data-flx="channel.poll.privacy-line"
				/>
				<div id={questionId} className={styles.question} data-flx="channel.poll.question">
					<PollText
						text={poll.question.text}
						channelId={message.channelId}
						messageId={message.id}
						interactive
						data-flx="channel.poll.poll-text--2"
					/>
				</div>
				{!closed && (
					<div className={styles.hint} data-flx="channel.poll.hint">
						{i18n._(poll.allow_multiselect ? SELECT_ONE_OR_MORE_ANSWERS_DESCRIPTOR : SELECT_ONE_ANSWER_DESCRIPTOR)}
					</div>
				)}
			</div>
			{answersBlock}
			<div className={styles.footer} data-flx="channel.poll.footer">
				{(waitingForEnd || waitingForVote) && (
					<PollResultsLine
						afterEnd={waitingForEnd}
						className={styles.resultsLine}
						data-flx="channel.poll.results-line"
					/>
				)}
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
					{endsAt === null ? (
						<span data-flx="channel.poll.status">{i18n._(POLL_CLOSED_DESCRIPTOR)}</span>
					) : (
						<PollEndTime
							endsAt={endsAt}
							label={closed ? i18n._(POLL_CLOSED_DESCRIPTOR) : formatPollTimeLeft(i18n, remaining)}
							description={i18n._(closed ? POLL_CLOSED_AT_DESCRIPTOR : POLL_CLOSES_AT_DESCRIPTOR, {
								dateTime: getFormattedDateTimeWithSeconds(endsAt),
							})}
							descriptionId={endTimeId}
							focusable={!isMobile}
							data-flx="channel.poll.poll-end-time"
						/>
					)}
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
								{canPreviewResults && (
									<Button
										variant="secondary"
										small
										onClick={() => setViewingResults((current) => !current)}
										data-flx="channel.poll.results-button.toggle-results"
									>
										{i18n._(viewingResults ? GO_BACK_DESCRIPTOR : SHOW_RESULTS_DESCRIPTOR)}
									</Button>
								)}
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
