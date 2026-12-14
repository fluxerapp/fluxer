// SPDX-License-Identifier: AGPL-3.0-or-later

import ChannelPins from '@app/features/channel/state/ChannelPins';
import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import MessagePollVotes, {type PollVoteChange} from '@app/features/messaging/state/MessagePollVotes';
import Messages from '@app/features/messaging/state/MessagingMessages';
import SavedMessages from '@app/features/messaging/state/SavedMessages';
import MentionFeed from '@app/features/notification/state/MentionFeed';

interface PollVote {
	user_id?: string;
	answer_id?: number;
}

interface MessagePollVotePayload extends PollVote {
	channel_id: string;
	message_id: string;
	guild_id?: string;
}

interface MessagePollVoteManyPayload {
	channel_id: string;
	message_id: string;
	guild_id?: string;
	votes: Array<PollVote>;
}

interface MessagePollOwnVotesPayload {
	channel_id: string;
	message_id: string;
	guild_id?: string;
	answer_ids: Array<number>;
}

function applyVotes(
	change: PollVoteChange,
	channelId: string,
	messageId: string,
	votes: ReadonlyArray<PollVote>,
): void {
	MessagePollVotes.batch(() => {
		for (const vote of votes) {
			if (vote.answer_id === undefined) {
				MessagePollVotes.handleAnswerlessVote(messageId, change);
				continue;
			}
			const userId = vote.user_id ?? null;
			if (change === 'add') MessagePollVotes.handleAdd(messageId, userId, vote.answer_id);
			else MessagePollVotes.handleRemove(messageId, userId, vote.answer_id);
		}
	});
	SavedMessages.handleMessageReactionChange(messageId);
	ChannelPins.handleMessageReactionAdd(channelId, messageId);
	MentionFeed.handleMessageReactionChange(messageId);
	Messages.handlePollVote({channelId, messageId});
}

export function handleMessagePollVoteAdd(data: MessagePollVotePayload, _context: GatewayHandlerContext): void {
	applyVotes('add', data.channel_id, data.message_id, [data]);
}

export function handleMessagePollVoteRemove(data: MessagePollVotePayload, _context: GatewayHandlerContext): void {
	applyVotes('remove', data.channel_id, data.message_id, [data]);
}

export function handleMessagePollVoteAddMany(data: MessagePollVoteManyPayload, _context: GatewayHandlerContext): void {
	applyVotes('add', data.channel_id, data.message_id, data.votes);
}

export function handleMessagePollVoteRemoveMany(
	data: MessagePollVoteManyPayload,
	_context: GatewayHandlerContext,
): void {
	applyVotes('remove', data.channel_id, data.message_id, data.votes);
}

export function handleMessagePollOwnVotesUpdate(
	data: MessagePollOwnVotesPayload,
	_context: GatewayHandlerContext,
): void {
	MessagePollVotes.handleOwnVotesUpdate(data.message_id, data.answer_ids);
	Messages.handlePollVote({channelId: data.channel_id, messageId: data.message_id});
}
