// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import Authentication from '@app/features/auth/state/Authentication';
import type {Message, MessagePoll} from '@app/features/messaging/models/MessagingMessage';
import MessagePollVotes from '@app/features/messaging/state/MessagePollVotes';
import Messages from '@app/features/messaging/state/MessagingMessages';
import {
	type CountedSetUsersRequest,
	fetchCountedSetUsers,
	loadMoreCountedSetUsers,
} from '@app/features/messaging/utils/CountedSetUsersFetch';
import {handleInteractionAccessError} from '@app/features/messaging/utils/InteractionErrorHandling';
import {retryWithExponentialBackoff, sessionQuery} from '@app/features/messaging/utils/InteractionRequestUtils';
import {http} from '@app/features/platform/transport/RestTransport';
import {HttpError} from '@app/features/platform/types/EndpointError';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {failureCode} from '@app/features/platform/utils/ResponseInspection';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {blockIfAccountLimited} from '@app/features/user/utils/AccountLimitUtils';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {PollResultsVisibility} from '@fluxer/constants/src/PollConstants';
import type {
	PollAnswerVotersResponse,
	Message as WireMessage,
} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const logger = new Logger('PollCommands');

const VOTERS_FIRST_PAGE = 25;
const VOTERS_PAGE = 100;

const TIMED_OUT_DESCRIPTOR = msg({
	message: "You can't vote in polls while you're timed out.",
	comment: 'Toast shown when someone who is timed out tries to vote in a poll.',
});
const POLL_ENDED_DESCRIPTOR = msg({
	message: 'This poll has ended.',
	comment: 'Toast shown when someone votes on a poll that closed before the server got the vote.',
});
const UNKNOWN_ANSWER_DESCRIPTOR = msg({
	message: "That answer isn't part of this poll.",
	comment: 'Toast shown when a vote is for an answer the poll does not have.',
});
const MULTIPLE_ANSWERS_DESCRIPTOR = msg({
	message: 'This poll only allows one answer.',
	comment: 'Toast shown when someone picks more than one answer on a poll that allows one.',
});
const VOTE_LIMIT_DESCRIPTOR = msg({
	message: 'That answer already has the most votes it can get.',
	comment: 'Toast shown when an answer already has the most votes a poll answer can hold.',
});
const VOTE_FAILED_DESCRIPTOR = msg({
	message: "Your vote didn't go through. Try again.",
	comment: 'Toast shown when a poll vote fails for an unexpected reason.',
});
const END_POLL_TITLE_DESCRIPTOR = msg({
	message: 'End poll now?',
	comment: 'Title of the dialog that asks the poll author to confirm ending their poll early.',
});
const END_POLL_BODY_DESCRIPTOR = msg({
	message: 'Voting stops right away and everyone sees the final results.',
	comment: 'Body of the dialog that asks the poll author to confirm ending their poll early.',
});
const END_POLL_DESCRIPTOR = msg({
	message: 'End poll',
	comment: 'Confirm button in the dialog that ends a poll early.',
});
const END_POLL_FAILED_DESCRIPTOR = msg({
	message: "The poll couldn't be ended. Try again.",
	comment: 'Toast shown when ending a poll early fails.',
});

type VoteOutcome = 'sent' | 'failed' | 'expired';

const voteSerials = new Map<string, number>();
const voteQueues = new Map<string, Promise<unknown>>();

const VOTE_ERROR_DESCRIPTORS: Readonly<Record<string, MessageDescriptor>> = {
	[APIErrorCodes.POLL_EXPIRED]: POLL_ENDED_DESCRIPTOR,
	[APIErrorCodes.UNKNOWN_POLL_ANSWER]: UNKNOWN_ANSWER_DESCRIPTOR,
	[APIErrorCodes.CANNOT_SELECT_MULTIPLE_ANSWERS]: MULTIPLE_ANSWERS_DESCRIPTOR,
	[APIErrorCodes.MAX_POLL_VOTES]: VOTE_LIMIT_DESCRIPTOR,
};

function showErrorToast(i18n: I18n, descriptor: MessageDescriptor): void {
	ToastCommands.createToast({type: 'error', children: i18n._(descriptor)});
}

function checkPollResponse(i18n: I18n, error: unknown): void {
	if (
		error instanceof HttpError &&
		handleInteractionAccessError(error, {
			timedOutMessage: i18n._(TIMED_OUT_DESCRIPTOR),
			dataFlx: 'messaging.poll-commands.check-poll-response.feature-temporarily-disabled-modal',
		})
	) {
		return;
	}
	const code = failureCode(error);
	showErrorToast(i18n, (code && VOTE_ERROR_DESCRIPTORS[code]) || VOTE_FAILED_DESCRIPTOR);
}

interface VoteTarget {
	channelId: string;
	messageId: string;
	userId: string;
	echo: OwnVoteEcho;
}

type OwnVoteEcho = 'voters' | 'answers' | 'answerless-shown' | 'answerless-hidden';

function ownVoteEcho(poll: MessagePoll, messageId: string): OwnVoteEcho {
	if (poll.results_visibility !== PollResultsVisibility.ALWAYS) {
		return MessagePollVotes.areCountsHidden(messageId) ? 'answerless-hidden' : 'answerless-shown';
	}
	return poll.anonymous_voting ? 'answers' : 'voters';
}

function applyVotes(target: VoteTarget, from: ReadonlyArray<number>, to: ReadonlyArray<number>): void {
	const {channelId, messageId, userId, echo} = target;
	const removed = from.filter((answerId) => !to.includes(answerId));
	const added = to.filter((answerId) => !from.includes(answerId));
	MessagePollVotes.batch(() => {
		if (echo === 'voters') {
			for (const answerId of removed) MessagePollVotes.handleRemove(messageId, userId, answerId, true);
			for (const answerId of added) MessagePollVotes.handleAdd(messageId, userId, answerId, true);
			return;
		}
		if (echo === 'answerless-shown') {
			for (const answerId of removed) MessagePollVotes.handleRemove(messageId, null, answerId);
			for (const answerId of added) MessagePollVotes.handleAdd(messageId, null, answerId);
		}
		MessagePollVotes.setMine(messageId, to);
	});
	Messages.handlePollVote({channelId, messageId});
}

function expectOwnEcho(target: VoteTarget, added: number, removed: number): void {
	if (target.echo === 'answerless-shown') MessagePollVotes.expectOwnAnswerlessVotes(target.messageId, added, removed);
}

export function setVotes(
	i18n: I18n,
	channelId: string,
	messageId: string,
	answerIds: ReadonlyArray<number>,
	poll: MessagePoll,
): void {
	const userId = Authentication.currentUserId;
	if (!userId || !MessagePollVotes.isOpen(messageId, Date.now())) return;
	if (answerIds.length > 0 && blockIfAccountLimited()) return;
	const requested = [...new Set(answerIds)];
	const current = MessagePollVotes.getVotedAnswerIds(messageId);
	const removed = current.filter((answerId) => !requested.includes(answerId));
	const added = requested.filter((answerId) => !current.includes(answerId));
	if (removed.length === 0 && added.length === 0) return;
	const serial = (voteSerials.get(messageId) ?? 0) + 1;
	voteSerials.set(messageId, serial);
	const target: VoteTarget = {channelId, messageId, userId, echo: ownVoteEcho(poll, messageId)};
	applyVotes(target, current, requested);
	expectOwnEcho(target, added.length, removed.length);
	MessagePollVotes.beginOwnVote(messageId);
	const request = (voteQueues.get(messageId) ?? Promise.resolve())
		.catch(() => undefined)
		.then(() =>
			retryWithExponentialBackoff(() =>
				http.put(Endpoints.CHANNEL_POLL_MY_ANSWERS(channelId, messageId), {
					body: {answer_ids: requested},
					query: sessionQuery(),
				}),
			),
		);
	voteQueues.set(messageId, request);
	request
		.then(
			(): VoteOutcome => 'sent',
			(error): VoteOutcome => {
				logger.warn(`Vote on poll ${messageId} failed`, error);
				expectOwnEcho(target, -added.length, -removed.length);
				if (voteSerials.get(messageId) === serial) applyVotes(target, requested, current);
				checkPollResponse(i18n, error);
				if (failureCode(error) !== APIErrorCodes.POLL_EXPIRED) return 'failed';
				MessagePollVotes.expire(messageId, Date.now());
				return 'expired';
			},
		)
		.then((outcome) => {
			MessagePollVotes.endOwnVote(messageId);
			if (voteSerials.get(messageId) !== serial) return;
			voteSerials.delete(messageId);
			voteQueues.delete(messageId);
			if (
				outcome === 'expired' ||
				(outcome === 'sent' && poll.results_visibility === PollResultsVisibility.AFTER_VOTING)
			) {
				refreshResults(channelId, messageId);
			}
		});
}

const resultRefreshes = new Map<string, Promise<void>>();

async function requestResults(channelId: string, messageId: string): Promise<void> {
	const response = await http.get<WireMessage>(Endpoints.CHANNEL_MESSAGE(channelId, messageId));
	if (!response.body || voteQueues.has(messageId)) return;
	MessagePollVotes.handlePollMessage(response.body);
	Messages.handleMessageUpdate({message: response.body});
}

export function refreshResults(channelId: string, messageId: string): void {
	if (resultRefreshes.has(messageId) || voteQueues.has(messageId)) return;
	const refresh = requestResults(channelId, messageId)
		.catch((error) => logger.warn(`Refreshing poll results of ${messageId} failed`, error))
		.finally(() => resultRefreshes.delete(messageId));
	resultRefreshes.set(messageId, refresh);
}

function votersRequest(channelId: string, messageId: string, answerId: number): CountedSetUsersRequest {
	return async ({limit, after}) => {
		const query: Record<string, number | string> = {};
		if (limit !== undefined) query['limit'] = limit;
		if (after !== undefined) query['after'] = after;
		const response = await http.get<PollAnswerVotersResponse>(
			Endpoints.CHANNEL_POLL_ANSWER_VOTERS(channelId, messageId, answerId),
			{query},
		);
		const users = response.body?.users ?? [];
		return {
			items: users,
			hasMore: limit !== undefined && users.length === limit,
			nextAfter: users.length > 0 ? users[users.length - 1].id : null,
		};
	};
}

export function getVoters(
	channelId: string,
	messageId: string,
	answerId: number,
	options: {totalCount?: number} = {},
): Promise<unknown> {
	return fetchCountedSetUsers(
		MessagePollVotes,
		messageId,
		answerId,
		{limit: VOTERS_FIRST_PAGE, totalCount: options.totalCount},
		votersRequest(channelId, messageId, answerId),
	);
}

export function loadMoreVoters(
	channelId: string,
	messageId: string,
	answerId: number,
	options: {totalCount?: number} = {},
): Promise<void> {
	return loadMoreCountedSetUsers(
		MessagePollVotes,
		messageId,
		answerId,
		{limit: VOTERS_PAGE, totalCount: options.totalCount},
		votersRequest(channelId, messageId, answerId),
	);
}

async function endPoll(i18n: I18n, message: Message): Promise<void> {
	try {
		const response = await http.post<WireMessage>(Endpoints.CHANNEL_POLL_EXPIRE(message.channelId, message.id));
		if (response.body) {
			MessagePollVotes.handlePollMessage(response.body);
			Messages.handleMessageUpdate({message: response.body});
		}
	} catch (error) {
		logger.warn(`Ending poll ${message.id} failed`, error);
		if (
			error instanceof HttpError &&
			handleInteractionAccessError(error, {
				timedOutMessage: i18n._(END_POLL_FAILED_DESCRIPTOR),
				dataFlx: 'messaging.poll-commands.end-poll.feature-temporarily-disabled-modal',
			})
		) {
			return;
		}
		showErrorToast(i18n, END_POLL_FAILED_DESCRIPTOR);
	}
}

export function confirmEndPoll(i18n: I18n, message: Message): void {
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title={i18n._(END_POLL_TITLE_DESCRIPTOR)}
				description={i18n._(END_POLL_BODY_DESCRIPTOR)}
				primaryText={i18n._(END_POLL_DESCRIPTOR)}
				primaryVariant="primary"
				onPrimary={() => endPoll(i18n, message)}
				data-flx="messaging.poll-commands.confirm-end-poll.confirm-modal"
			/>
		)),
	);
}
