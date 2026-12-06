// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, EmojiID, MessageID, UserID} from '@app/api/BrandedTypes';
import {deleteOneOrMany, executeConditional, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import {Db, type PreparedQuery} from '@app/api/database/CassandraTypes';
import type {MessageReactionCountStateRow} from '@app/api/database/types/MessageTypes';
import {
	MessageReactionCountState,
	MessageReactionCounts,
	MessageReactionEmojis,
	MessageReactions,
} from '@app/api/Tables';

const CUTOFF_LEAD_MS = 5_000;
const ROWS_WITHOUT_CREATED_AT = new Date(0);

type MessageKey = {
	channel_id: ChannelID;
	bucket: number;
	message_id: MessageID;
};

interface ReactionKey {
	emojiId: EmojiID;
	emojiName: string;
	userId: UserID;
}

type CountState = Pick<MessageReactionCountStateRow, 'cutoff' | 'backfilled' | 'base' | 'removed' | 'removed_version'>;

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

function removedReactionKey({emojiId, emojiName, userId}: ReactionKey, createdAt: Date): string {
	return `${emojiId}:${userId}:${createdAt.getTime()}:${emojiName}`;
}

async function readCountState(message: MessageKey): Promise<CountState | null> {
	return fetchOne<CountState>(FETCH_COUNT_STATE, message);
}

async function addToCounter(message: MessageKey, cutoff: Date, reaction: ReactionKey, amount: bigint): Promise<void> {
	await upsertOne(
		MessageReactionCounts.incrementByPk(
			{...message, cutoff, emoji_id: reaction.emojiId, emoji_name: reaction.emojiName},
			'delta',
			amount,
		),
	);
}

export async function countEmojiReactions(
	message: MessageKey,
	emojiId: EmojiID,
	emojiNames: ReadonlyArray<string>,
): Promise<number | null> {
	const state = await readCountState(message);
	if (!state?.backfilled) return null;
	let total = 0;
	for (const emojiName of emojiNames) {
		const counter = await fetchOne<{delta: bigint}>(FETCH_EMOJI_COUNTER, {
			...message,
			cutoff: state.cutoff,
			emoji_id: emojiId,
			emoji_name: emojiName,
		});
		total += (state.base?.get(`${emojiId}:${emojiName}`) ?? 0) + Number(counter?.delta ?? 0n);
	}
	return total;
}

export async function writeReactionCounted(
	message: MessageKey,
	reaction: ReactionKey & {animated: boolean},
	insertRow: (createdAt: Date) => Promise<void>,
): Promise<void> {
	const createdAt = new Date();
	const state = await readCountState(message);
	const firstForEmoji =
		(await fetchOne(FETCH_ANY_REACTOR_FOR_EMOJI, {
			...message,
			emoji_id: reaction.emojiId,
			emoji_name: reaction.emojiName,
		})) === null;
	await insertRow(createdAt);
	if (firstForEmoji) {
		await upsertOne(
			MessageReactionEmojis.upsertAll({
				...message,
				emoji_id: reaction.emojiId,
				emoji_name: reaction.emojiName,
				emoji_animated: reaction.animated,
				first_reacted_at: createdAt,
			}),
		);
	}
	if (state && createdAt.getTime() >= state.cutoff.getTime()) {
		await addToCounter(message, state.cutoff, reaction, 1n);
	}
}

export async function deleteReactionCounted(
	message: MessageKey,
	reaction: ReactionKey & {createdAt: Date | null},
	deleteRow: () => Promise<void>,
): Promise<void> {
	const createdAt = reaction.createdAt ?? ROWS_WITHOUT_CREATED_AT;
	for (;;) {
		const state = await readCountState(message);
		if (!state) {
			await deleteRow();
			return;
		}
		if (state.backfilled || createdAt.getTime() >= state.cutoff.getTime()) {
			await deleteRow();
			await addToCounter(message, state.cutoff, reaction, -1n);
			return;
		}
		const removed = new Set(state.removed ?? []);
		removed.add(removedReactionKey(reaction, createdAt));
		const recorded = await executeConditional(
			MessageReactionCountState.conditionalPatchByPk(
				message,
				{removed: Db.set(removed), removed_version: Db.set(state.removed_version + 1)},
				{cutoff: state.cutoff, backfilled: false, removed_version: state.removed_version},
			),
		);
		if (recorded) {
			await deleteRow();
			return;
		}
	}
}

async function restartCount(message: MessageKey, keepPendingRestart: boolean): Promise<Date | null> {
	for (;;) {
		const state = await readCountState(message);
		if (!state) return null;
		if (keepPendingRestart && !state.backfilled && state.cutoff.getTime() > Date.now()) return state.cutoff;
		const cutoff = new Date(Math.max(Date.now() + CUTOFF_LEAD_MS, state.cutoff.getTime() + 1));
		const restarted = await executeConditional(
			MessageReactionCountState.conditionalPatchByPk(
				message,
				{
					cutoff: Db.set(cutoff),
					backfilled: Db.set(false),
					base: Db.clear(),
					removed: Db.clear(),
					removed_version: Db.set(0),
				},
				{cutoff: state.cutoff},
			),
		);
		if (restarted) return cutoff;
	}
}

export async function recountReactions(message: MessageKey): Promise<void> {
	await restartCount(message, false);
}

const queuedRecountMarks = new Map<string, Promise<Date | null>>();
const runningRecountMarks = new Map<string, Promise<Date | null>>();

export function markReactionsForRecount(message: MessageKey): Promise<Date | null> {
	const key = `${message.channel_id}:${message.bucket}:${message.message_id}`;
	const queued = queuedRecountMarks.get(key);
	if (queued) return queued;
	const mark: Promise<Date | null> = (runningRecountMarks.get(key) ?? Promise.resolve(null))
		.catch(() => null)
		.then(async () => {
			queuedRecountMarks.delete(key);
			runningRecountMarks.set(key, mark);
			try {
				return await restartCount(message, true);
			} finally {
				if (runningRecountMarks.get(key) === mark) runningRecountMarks.delete(key);
			}
		});
	queuedRecountMarks.set(key, mark);
	return mark;
}

export function reactionCountDeletionQueries(message: MessageKey): Array<PreparedQuery> {
	return [MessageReactionCountState.deleteByPk(message), DELETE_MESSAGE_EMOJIS.bind({...message})];
}

export async function deleteReactionCounters(messages: ReadonlyArray<MessageKey>): Promise<void> {
	await Promise.all(messages.map((message) => deleteOneOrMany(DELETE_MESSAGE_COUNTERS.bind({...message}))));
}
