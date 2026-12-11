// SPDX-License-Identifier: AGPL-3.0-or-later

import ChannelPins from '@app/features/channel/state/ChannelPins';
import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import MessagePollVotes from '@app/features/messaging/state/MessagePollVotes';
import Messages from '@app/features/messaging/state/MessagingMessages';
import SavedMessages from '@app/features/messaging/state/SavedMessages';
import MentionFeed from '@app/features/notification/state/MentionFeed';

interface PollVote {
	user_id?: string;
	answer_id: number;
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

type VoteChange = 'add' | 'remove';

function applyVotes(change: VoteChange, channelId: string, messageId: string, votes: ReadonlyArray<PollVote>): void {
	MessagePollVotes.batch(() => {
		for (const vote of votes) {
			if (change === 'add') MessagePollVotes.handleAdd(messageId, vote.user_id ?? null, vote.answer_id);
			else MessagePollVotes.handleRemove(messageId, vote.user_id ?? null, vote.answer_id);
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
