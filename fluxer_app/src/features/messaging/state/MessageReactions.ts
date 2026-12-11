// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import Authentication from '@app/features/auth/state/Authentication';
import {CountedSetManager, type FetchStatus} from '@app/features/messaging/state/CountedSetManager';
import {getReactionKey, type ReactionEmoji} from '@app/features/messaging/utils/ReactionUtils';
import type {User} from '@app/features/user/models/User';
import type {MessageReaction} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

export type {FetchStatus};

class MessageReactionsManager extends CountedSetManager<ReactionEmoji, MessageReaction> {
	constructor() {
		super({
			keyOf: (emoji) => `${emoji.id ?? ''}:${emoji.name}`,
			same: (left, right) => (left.id ?? null) === (right.id ?? null) && left.name === right.name,
			entryKey: getReactionKey,
			toWire: (record) =>
				({emoji: record.item, count: record.count, me: record.me ? true : undefined}) as MessageReaction,
		});
	}

	getMessageReactions(messageId: string): ReadonlyArray<MessageReaction> {
		return this.getItems(messageId);
	}

	hydrateMessageReactions(messageId: string, reactions: ReadonlyArray<MessageReaction> | null | undefined): void {
		this.hydrate(
			messageId,
			reactions?.map((reaction) => ({item: reaction.emoji, count: reaction.count, me: reaction.me || undefined})),
		);
	}

	handleReactionAdd(
		messageId: string,
		userId: string,
		emoji: ReactionEmoji,
		isCurrentUser = Authentication.currentUserId === userId,
	): void {
		this.handleAdd(messageId, userId, emoji, isCurrentUser);
	}

	handleReactionRemove(
		messageId: string,
		userId: string,
		emoji: ReactionEmoji,
		isCurrentUser = Authentication.currentUserId === userId,
	): void {
		this.handleRemove(messageId, userId, emoji, isCurrentUser);
	}

	handleReactionRemoveAll(messageId: string): void {
		this.handleRemoveAll(messageId);
	}

	handleReactionRemoveEmoji(messageId: string, emoji: ReactionEmoji): void {
		this.handleRemoveItem(messageId, emoji);
	}

	getReactions(messageId: string, emoji: ReactionEmoji): ReadonlyArray<User> {
		return this.getUsers(messageId, emoji);
	}

	getReactionVersion(messageId: string, emoji: ReactionEmoji): number {
		return this.getUsersVersion(messageId, emoji);
	}

	subscribeReaction(messageId: string, emoji: ReactionEmoji, listener: () => void): () => void {
		return this.subscribeItem(messageId, emoji, listener);
	}
}

const messageReactions = new MessageReactionsManager();
ResettableStates.register(messageReactions, () => messageReactions.handleGatewayReady());
export default messageReactions;
