// SPDX-License-Identifier: AGPL-3.0-or-later

import type {EmojiID, UserID} from '@app/api/BrandedTypes';
import {
	type CountedMessageKey,
	type CountedSetFamily,
	CountedSetStore,
	type CountState,
} from '@app/api/channel/repositories/CountedSetStore';
import {fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {PreparedQuery} from '@app/api/database/CassandraTypes';
import {
	MessageReactionCountState,
	MessageReactionCounts,
	MessageReactionEmojis,
	MessageReactions,
} from '@app/api/Tables';

interface ReactionGroup {
	emojiId: EmojiID;
	emojiName: string;
	animated?: boolean;
}

const FETCH_COUNT_STATE = MessageReactionCountState.selectCql({
	columns: ['cutoff', 'backfilled', 'base', 'removed', 'removed_version'],
	where: [
		MessageReactionCountState.where.eq('channel_id'),
		MessageReactionCountState.where.eq('bucket'),
		MessageReactionCountState.where.eq('message_id'),
	],
	limit: 1,
});
const FETCH_ANY_REACTOR_FOR_EMOJI = MessageReactions.selectCql({
	columns: ['user_id'],
	where: [
		MessageReactions.where.eq('channel_id'),
		MessageReactions.where.eq('bucket'),
		MessageReactions.where.eq('message_id'),
		MessageReactions.where.eq('emoji_id'),
		MessageReactions.where.eq('emoji_name'),
	],
	limit: 1,
});
const FETCH_EMOJI_COUNTER = MessageReactionCounts.selectCql({
	columns: ['delta'],
	where: [
		MessageReactionCounts.where.eq('channel_id'),
		MessageReactionCounts.where.eq('bucket'),
		MessageReactionCounts.where.eq('message_id'),
		MessageReactionCounts.where.eq('cutoff'),
		MessageReactionCounts.where.eq('emoji_id'),
		MessageReactionCounts.where.eq('emoji_name'),
	],
	limit: 1,
});
const DELETE_MESSAGE_COUNTERS = MessageReactionCounts.delete({
	where: [
		MessageReactionCounts.where.eq('channel_id'),
		MessageReactionCounts.where.eq('bucket'),
		MessageReactionCounts.where.eq('message_id'),
	],
});
const DELETE_MESSAGE_EMOJIS = MessageReactionEmojis.delete({
	where: [
		MessageReactionEmojis.where.eq('channel_id'),
		MessageReactionEmojis.where.eq('bucket'),
		MessageReactionEmojis.where.eq('message_id'),
	],
});

const reactionFamily: CountedSetFamily<ReactionGroup> = {
	recountKeyPrefix: 'reaction-recount-mark',
	readState: (message) => fetchOne<CountState>(FETCH_COUNT_STATE, message),
	implicitState: () => null,
	createState: () => null,
	patchState: (message, patch, expected) => MessageReactionCountState.conditionalPatchByPk(message, patch, expected),
	readCounter: async (message, cutoff, group) =>
		(
			await fetchOne<{delta: bigint}>(FETCH_EMOJI_COUNTER, {
				...message,
				cutoff,
				emoji_id: group.emojiId,
				emoji_name: group.emojiName,
			})
		)?.delta ?? null,
	incrementCounter: (message, cutoff, group, amount) =>
		MessageReactionCounts.incrementByPk(
			{...message, cutoff, emoji_id: group.emojiId, emoji_name: group.emojiName},
			'delta',
			amount,
		),
	deleteCounters: (message) => DELETE_MESSAGE_COUNTERS.bind({...message}),
	deletionQueries: (message) => [
		MessageReactionCountState.deleteByPk(message),
		DELETE_MESSAGE_EMOJIS.bind({...message}),
	],
	groupKeyText: (group) => `${group.emojiId}:${group.emojiName}`,
	removedKey: (group, userId, createdAt) => `${group.emojiId}:${userId}:${createdAt.getTime()}:${group.emojiName}`,
	prepareWrite: async (message, group) => {
		const firstForEmoji =
			(await fetchOne(FETCH_ANY_REACTOR_FOR_EMOJI, {
				...message,
				emoji_id: group.emojiId,
				emoji_name: group.emojiName,
			})) === null;
		if (!firstForEmoji) return null;
		return async (createdAt) => {
			await upsertOne(
				MessageReactionEmojis.upsertAll({
					...message,
					emoji_id: group.emojiId,
					emoji_name: group.emojiName,
					emoji_animated: group.animated ?? false,
					first_reacted_at: createdAt,
				}),
			);
		};
	},
};

const reactionCounts = new CountedSetStore(reactionFamily);

export async function countEmojiReactions(
	message: CountedMessageKey,
	emojiId: EmojiID,
	emojiNames: ReadonlyArray<string>,
): Promise<number | null> {
	return reactionCounts.countGroup(
		message,
		emojiNames.map((emojiName) => ({emojiId, emojiName})),
	);
}

export async function writeReactionCounted(
	message: CountedMessageKey,
	reaction: ReactionGroup & {userId: UserID; animated: boolean},
	insertRow: (createdAt: Date) => Promise<void>,
): Promise<void> {
	await reactionCounts.writeCounted(message, {group: reaction, userId: reaction.userId}, insertRow);
}

export async function deleteReactionCounted(
	message: CountedMessageKey,
	reaction: ReactionGroup & {userId: UserID; createdAt: Date | null},
	deleteRow: () => Promise<void>,
): Promise<void> {
	await reactionCounts.deleteCounted(
		message,
		{group: reaction, userId: reaction.userId, createdAt: reaction.createdAt},
		deleteRow,
	);
}

export async function recountReactions(message: CountedMessageKey): Promise<void> {
	await reactionCounts.recount(message);
}

export function markReactionsForRecount(message: CountedMessageKey): Promise<Date | null> {
	return reactionCounts.markForRecount(message);
}

export function reactionCountDeletionQueries(message: CountedMessageKey): Array<PreparedQuery> {
	return reactionCounts.deletionQueries(message);
}

export async function deleteReactionCounters(messages: ReadonlyArray<CountedMessageKey>): Promise<void> {
	await reactionCounts.deleteCounters(messages);
}
