// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import * as PollCommands from '@app/features/messaging/commands/PollCommands';
import {
	type CountedSetUsersPage,
	useCountedSetItems,
	useCountedSetUsersPage,
} from '@app/features/messaging/hooks/useCountedSetStore';
import type {Message, MessagePoll} from '@app/features/messaging/models/MessagingMessage';
import MessagePollVotes from '@app/features/messaging/state/MessagePollVotes';
import Messages from '@app/features/messaging/state/MessagingMessages';
import {useCallback, useEffect, useMemo, useState} from 'react';

export interface PollVoterAnswer {
	answerId: number;
	answer: MessagePoll['answers'][number];
	count: number;
}

interface UsePollVotersStateOptions {
	channelId: string;
	messageId: string;
	message?: Message | null;
	openToAnswerId?: number;
	isOpen: boolean;
	onMissingMessage?: () => void;
}

interface PollVotersState extends CountedSetUsersPage {
	message: Message | undefined;
	poll: MessagePoll | null;
	answers: ReadonlyArray<PollVoterAnswer>;
	selectedAnswer: PollVoterAnswer | null;
	setSelectedAnswerId: (answerId: number) => void;
	guildId?: string;
	scrollerKey: string;
}

export function usePollVotersState({
	channelId,
	messageId,
	message: messageFallback,
	openToAnswerId,
	isOpen,
	onMissingMessage,
}: UsePollVotersStateOptions): PollVotersState {
	const fallback =
		messageFallback?.id === messageId && messageFallback.channelId === channelId ? messageFallback : undefined;
	const message = Messages.getMessage(channelId, messageId) ?? fallback;
	const poll = message?.poll ?? null;
	const counts = useCountedSetItems(MessagePollVotes, messageId);
	const answers = useMemo<ReadonlyArray<PollVoterAnswer>>(
		() =>
			(poll?.answers ?? []).map((answer) => ({
				answerId: answer.answer_id,
				answer,
				count: counts.find((entry) => entry.id === answer.answer_id)?.count ?? 0,
			})),
		[counts, poll],
	);
	const [selectedAnswerId, setSelectedAnswerId] = useState<number | null>(openToAnswerId ?? null);
	useEffect(() => {
		if (openToAnswerId !== undefined) setSelectedAnswerId(openToAnswerId);
	}, [openToAnswerId]);
	useEffect(() => {
		if (!isOpen) return;
		if (!poll || answers.length === 0) {
			onMissingMessage?.();
			return;
		}
		if (selectedAnswerId === null || !answers.some((answer) => answer.answerId === selectedAnswerId)) {
			setSelectedAnswerId(answers[0].answerId);
		}
	}, [answers, isOpen, onMissingMessage, poll, selectedAnswerId]);
	const selectedAnswer = answers.find((answer) => answer.answerId === selectedAnswerId) ?? null;
	const fetchFirstPage = useCallback(
		(answerId: number) => PollCommands.getVoters(channelId, messageId, answerId, {totalCount: selectedAnswer?.count}),
		[channelId, messageId, selectedAnswer?.count],
	);
	const fetchNextPage = useCallback(
		(answerId: number) => {
			PollCommands.loadMoreVoters(channelId, messageId, answerId, {totalCount: selectedAnswer?.count});
		},
		[channelId, messageId, selectedAnswer?.count],
	);
	const page = useCountedSetUsersPage({
		store: MessagePollVotes,
		messageId,
		item: selectedAnswer?.answerId ?? null,
		totalCount: selectedAnswer?.count ?? 0,
		initialLimit: 25,
		isOpen,
		fetchFirstPage,
		fetchNextPage,
	});
	return {
		...page,
		message,
		poll,
		answers,
		selectedAnswer,
		setSelectedAnswerId,
		guildId: Channels.getChannel(channelId)?.guildId,
		scrollerKey: `poll-voters-scroller-${messageId}-${selectedAnswer?.answerId ?? 'none'}`,
	};
}
