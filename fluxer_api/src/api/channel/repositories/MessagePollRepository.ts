// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, MessageID, UserID} from '@app/api/BrandedTypes';
import {
	type CountedMessageKey,
	type CountedSetFamily,
	CountedSetStore,
	type CountState,
} from '@app/api/channel/repositories/CountedSetStore';
import {
	deleteOneOrMany,
	executeConditional,
	fetchMany,
	fetchOne,
	upsertOne,
} from '@app/api/database/CassandraQueryExecution';
import {Db, type PreparedQuery} from '@app/api/database/CassandraTypes';
import type {
	MessagePollStateRow,
	MessagePollVoteRow,
	PollExpiryRow,
	PollVoteByUserRow,
} from '@app/api/database/types/MessageTypes';
import {
	MessagePollState,
	MessagePollVoteCounts,
	MessagePollVotes,
	PollExpiries,
	PollVotesByUser,
} from '@app/api/Tables';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import * as BucketUtils from '@fluxer/snowflake/src/SnowflakeBuckets';

const MINUTE_MS = 60_000;

export interface PollFinalState {
	finalized: boolean;
	finalCounts: Map<number, number>;
	resultMessageId: MessageID | null;
}

export interface PollVote {
	answerId: number;
	createdAt: Date | null;
}

const FETCH_POLL_STATE = MessagePollState.selectCql({
	columns: [
		'cutoff',
		'backfilled',
		'base',
		'removed',
		'removed_version',
		'finalized',
		'final_counts',
		'result_message_id',
	],
	where: [
		MessagePollState.where.eq('channel_id'),
		MessagePollState.where.eq('bucket'),
		MessagePollState.where.eq('message_id'),
	],
	limit: 1,
});
const FETCH_ANSWER_COUNTER = MessagePollVoteCounts.selectCql({
	columns: ['delta'],
	where: [
		MessagePollVoteCounts.where.eq('channel_id'),
		MessagePollVoteCounts.where.eq('bucket'),
		MessagePollVoteCounts.where.eq('message_id'),
		MessagePollVoteCounts.where.eq('cutoff'),
		MessagePollVoteCounts.where.eq('answer_id'),
	],
	limit: 1,
});
const DELETE_MESSAGE_COUNTERS = MessagePollVoteCounts.delete({
	where: [
		MessagePollVoteCounts.where.eq('channel_id'),
		MessagePollVoteCounts.where.eq('bucket'),
		MessagePollVoteCounts.where.eq('message_id'),
	],
});
const DELETE_MESSAGE_VOTES = MessagePollVotes.delete({
	where: [
		MessagePollVotes.where.eq('channel_id'),
		MessagePollVotes.where.eq('bucket'),
		MessagePollVotes.where.eq('message_id'),
	],
});
const FETCH_USER_VOTE = MessagePollVotes.selectCql({
	columns: ['answer_id', 'created_at'],
	where: [
		MessagePollVotes.where.eq('channel_id'),
		MessagePollVotes.where.eq('bucket'),
		MessagePollVotes.where.eq('message_id'),
		MessagePollVotes.where.eq('answer_id'),
		MessagePollVotes.where.eq('user_id'),
	],
	limit: 1,
});
const createFetchVotersQuery = (limit: number, hasAfter: boolean) =>
	MessagePollVotes.select({
		columns: ['user_id'],
		where: [
			MessagePollVotes.where.eq('channel_id'),
			MessagePollVotes.where.eq('bucket'),
			MessagePollVotes.where.eq('message_id'),
			MessagePollVotes.where.eq('answer_id'),
			...(hasAfter ? [MessagePollVotes.where.gt('user_id', 'after_user_id')] : []),
		],
		limit,
	});
const FETCH_MESSAGE_VOTERS = MessagePollVotes.selectCql({
	columns: ['user_id'],
	where: [
		MessagePollVotes.where.eq('channel_id'),
		MessagePollVotes.where.eq('bucket'),
		MessagePollVotes.where.eq('message_id'),
	],
});
const FETCH_USER_POLL_VOTES = PollVotesByUser.selectCql({
	columns: ['user_id', 'channel_id', 'message_id', 'guild_id'],
	where: [PollVotesByUser.where.eq('user_id')],
});
const FETCH_EXPIRY = PollExpiries.selectCql({
	columns: ['message_id'],
	where: [
		PollExpiries.where.eq('minute_bucket'),
		PollExpiries.where.eq('expires_at'),
		PollExpiries.where.eq('message_id'),
	],
	limit: 1,
});
const createFetchExpiriesQuery = (limit: number) =>
	PollExpiries.select({
		where: [PollExpiries.where.eq('minute_bucket'), PollExpiries.where.lte('expires_at', 'due_at')],
		limit,
	});
const createFetchExpiriesAfterQuery = (limit: number) =>
	PollExpiries.select({
		where: [
			PollExpiries.where.eq('minute_bucket'),
			PollExpiries.where.gt('expires_at', 'after_expires_at'),
			PollExpiries.where.lte('expires_at', 'due_at'),
		],
		limit,
	});
const createFetchExpiriesAtQuery = (limit: number) =>
	PollExpiries.select({
		where: [
			PollExpiries.where.eq('minute_bucket'),
			PollExpiries.where.eq('expires_at'),
			PollExpiries.where.gt('message_id', 'after_message_id'),
		],
		limit,
	});

function implicitPollState(message: CountedMessageKey): CountState {
	return {
		cutoff: snowflakeToDate(message.message_id),
		backfilled: true,
		base: null,
		removed: null,
		removed_version: 0,
	};
}

function newStateRow(message: CountedMessageKey, state: CountState): MessagePollStateRow {
	return {
		...message,
		cutoff: state.cutoff,
		backfilled: state.backfilled,
		base: state.base,
		removed: state.removed,
		removed_version: state.removed_version,
		finalized: false,
		final_counts: null,
		result_message_id: null,
	};
}

const pollVoteFamily: CountedSetFamily<number> = {
	recountKeyPrefix: 'poll-recount-mark',
	readState: (message) => fetchOne<CountState>(FETCH_POLL_STATE, message),
	implicitState: implicitPollState,
	createState: (message, cutoff) =>
		MessagePollState.insertIfNotExists(
			newStateRow(message, {cutoff, backfilled: false, base: null, removed: null, removed_version: 0}),
		),
	patchState: (message, patch, expected) => MessagePollState.conditionalPatchByPk(message, patch, expected),
	readCounter: async (message, cutoff, answerId) =>
		(await fetchOne<{delta: bigint}>(FETCH_ANSWER_COUNTER, {...message, cutoff, answer_id: answerId}))?.delta ?? null,
	incrementCounter: (message, cutoff, answerId, amount) =>
		MessagePollVoteCounts.incrementByPk({...message, cutoff, answer_id: answerId}, 'delta', amount),
	deleteCounters: (message) => DELETE_MESSAGE_COUNTERS.bind({...message}),
	deletionQueries: (message) => [MessagePollState.deleteByPk(message), DELETE_MESSAGE_VOTES.bind({...message})],
	groupKeyText: (answerId) => `${answerId}`,
	removedKey: (answerId, userId, createdAt) => `${answerId}:${userId}:${createdAt.getTime()}`,
};

const pollVoteCounts = new CountedSetStore(pollVoteFamily);

export function pollDeletionQueries(message: CountedMessageKey, expiry: Date | null): Array<PreparedQuery> {
	const queries = pollVoteCounts.deletionQueries(message);
	if (expiry) {
		queries.push(PollExpiries.deleteByPk(pollExpiryRow(message.channel_id, message.message_id, expiry)));
	}
	return queries;
}

export async function deletePollCounters(messages: ReadonlyArray<CountedMessageKey>): Promise<void> {
	await pollVoteCounts.deleteCounters(messages);
}

function pollMessageKey(channelId: ChannelID, messageId: MessageID): CountedMessageKey {
	return {channel_id: channelId, bucket: BucketUtils.makeBucket(messageId), message_id: messageId};
}

export interface PollExpiryCursor {
	expiresAt: Date;
	messageId: MessageID;
}

export function pollExpiryMinuteBucket(expiresAt: Date): number {
	return Math.floor(expiresAt.getTime() / MINUTE_MS);
}

function pollExpiryRow(channelId: ChannelID, messageId: MessageID, expiresAt: Date): PollExpiryRow {
	return {
		minute_bucket: pollExpiryMinuteBucket(expiresAt),
		expires_at: expiresAt,
		message_id: messageId,
		channel_id: channelId,
	};
}

export class MessagePollRepository {
	async getUserVotes(
		channelId: ChannelID,
		messageId: MessageID,
		userId: UserID,
		answerIds: ReadonlyArray<number>,
	): Promise<Array<PollVote>> {
		const key = pollMessageKey(channelId, messageId);
		const rows = await Promise.all(
			answerIds.map((answerId) =>
				fetchOne<Pick<MessagePollVoteRow, 'answer_id' | 'created_at'>>(FETCH_USER_VOTE, {
					...key,
					answer_id: answerId,
					user_id: userId,
				}),
			),
		);
		return rows.flatMap((row) => (row ? [{answerId: row.answer_id, createdAt: row.created_at ?? null}] : []));
	}

	async addVote(
		channelId: ChannelID,
		messageId: MessageID,
		userId: UserID,
		answerId: number,
		ttlSeconds?: number,
	): Promise<void> {
		const key = pollMessageKey(channelId, messageId);
		await pollVoteCounts.writeCounted(key, {group: answerId, userId}, (createdAt) => {
			const row = {...key, answer_id: answerId, user_id: userId, created_at: createdAt};
			return upsertOne(
				ttlSeconds === undefined ? MessagePollVotes.upsertAll(row) : MessagePollVotes.upsertAllWithTtl(row, ttlSeconds),
			);
		});
	}

	async indexVoter(
		channelId: ChannelID,
		messageId: MessageID,
		userId: UserID,
		guildId: GuildID | null,
		ttlSeconds: number,
	): Promise<void> {
		await upsertOne(
			PollVotesByUser.upsertAllWithTtl(
				{user_id: userId, channel_id: channelId, message_id: messageId, guild_id: guildId},
				ttlSeconds,
			),
		);
	}

	async unindexVoter(channelId: ChannelID, messageId: MessageID, userId: UserID): Promise<void> {
		await deleteOneOrMany(PollVotesByUser.deleteByPk({user_id: userId, channel_id: channelId, message_id: messageId}));
	}

	listIndexedVotes(userId: UserID): Promise<Array<PollVoteByUserRow>> {
		return fetchMany<PollVoteByUserRow>(FETCH_USER_POLL_VOTES, {user_id: userId});
	}

	async deleteVoterRecords(channelId: ChannelID, messageId: MessageID): Promise<void> {
		const key = pollMessageKey(channelId, messageId);
		const voters = await fetchMany<Pick<MessagePollVoteRow, 'user_id'>>(FETCH_MESSAGE_VOTERS, key);
		await Promise.all(
			[...new Set(voters.map((voter) => voter.user_id))].map((userId) =>
				this.unindexVoter(channelId, messageId, userId),
			),
		);
		await deleteOneOrMany(DELETE_MESSAGE_VOTES.bind({...key}));
		const state = await fetchOne<MessagePollStateRow>(FETCH_POLL_STATE, key);
		if (state && (state.removed?.size ?? 0) > 0) {
			await upsertOne(MessagePollState.patchByPk(key, {removed: Db.clear()}));
		}
	}

	async removeVote(channelId: ChannelID, messageId: MessageID, userId: UserID, vote: PollVote): Promise<void> {
		const key = pollMessageKey(channelId, messageId);
		await pollVoteCounts.deleteCounted(key, {group: vote.answerId, userId, createdAt: vote.createdAt}, () =>
			deleteOneOrMany(MessagePollVotes.deleteByPk({...key, answer_id: vote.answerId, user_id: userId})),
		);
	}

	async listVoters(
		channelId: ChannelID,
		messageId: MessageID,
		answerId: number,
		limit: number,
		after?: UserID,
	): Promise<Array<UserID>> {
		const key = pollMessageKey(channelId, messageId);
		const rows = await fetchMany<Pick<MessagePollVoteRow, 'user_id'>>(
			createFetchVotersQuery(limit, after !== undefined).bind({
				...key,
				answer_id: answerId,
				...(after !== undefined ? {after_user_id: after} : {}),
			}),
		);
		return rows.map((row) => row.user_id);
	}

	countAnswers(
		channelId: ChannelID,
		messageId: MessageID,
		answerIds: ReadonlyArray<number>,
	): Promise<Map<number, number> | null> {
		return pollVoteCounts.countGroups(pollMessageKey(channelId, messageId), answerIds);
	}

	markForRecount(channelId: ChannelID, messageId: MessageID): Promise<Date | null> {
		return pollVoteCounts.markForRecount(pollMessageKey(channelId, messageId));
	}

	recountKey(channelId: ChannelID, messageId: MessageID): string {
		return pollVoteCounts.recountKey(pollMessageKey(channelId, messageId));
	}

	async getFinalState(channelId: ChannelID, messageId: MessageID): Promise<PollFinalState> {
		const row = await fetchOne<MessagePollStateRow>(FETCH_POLL_STATE, pollMessageKey(channelId, messageId));
		return {
			finalized: row?.finalized === true,
			finalCounts: row?.final_counts ?? new Map(),
			resultMessageId: row?.result_message_id ?? null,
		};
	}

	async finalize(
		channelId: ChannelID,
		messageId: MessageID,
		finalCounts: Map<number, number>,
		resultMessageId: MessageID,
	): Promise<boolean> {
		const key = pollMessageKey(channelId, messageId);
		for (;;) {
			const row = await fetchOne<MessagePollStateRow>(FETCH_POLL_STATE, key);
			if (row?.finalized === true) return false;
			if (!row) {
				const created = await executeConditional(
					MessagePollState.insertIfNotExists({
						...newStateRow(key, implicitPollState(key)),
						finalized: true,
						final_counts: finalCounts,
						result_message_id: resultMessageId,
					}),
				);
				if (created) return true;
				continue;
			}
			return executeConditional(
				MessagePollState.conditionalPatchByPk(
					key,
					{
						finalized: Db.set(true),
						final_counts: Db.set(finalCounts),
						result_message_id: Db.set(resultMessageId),
					},
					{finalized: row.finalized ?? false},
				),
			);
		}
	}

	expiryInsert(channelId: ChannelID, messageId: MessageID, expiresAt: Date): PreparedQuery {
		return PollExpiries.upsertAll(pollExpiryRow(channelId, messageId, expiresAt));
	}

	async addExpiry(channelId: ChannelID, messageId: MessageID, expiresAt: Date): Promise<void> {
		await upsertOne(this.expiryInsert(channelId, messageId, expiresAt));
	}

	async hasExpiry(channelId: ChannelID, messageId: MessageID, expiresAt: Date): Promise<boolean> {
		const {minute_bucket, expires_at, message_id} = pollExpiryRow(channelId, messageId, expiresAt);
		return (
			(await fetchOne<Pick<PollExpiryRow, 'message_id'>>(FETCH_EXPIRY, {minute_bucket, expires_at, message_id})) !==
			null
		);
	}

	async deleteExpiry(channelId: ChannelID, messageId: MessageID, expiresAt: Date): Promise<void> {
		await deleteOneOrMany(PollExpiries.deleteByPk(pollExpiryRow(channelId, messageId, expiresAt)));
	}

	async listDueExpiries(
		minuteBucket: number,
		dueAt: Date,
		limit: number,
		after: PollExpiryCursor | null,
	): Promise<Array<PollExpiryRow>> {
		if (!after) {
			return fetchMany<PollExpiryRow>(
				createFetchExpiriesQuery(limit).bind({minute_bucket: minuteBucket, due_at: dueAt}),
			);
		}
		const sameInstant =
			after.expiresAt.getTime() <= dueAt.getTime()
				? await fetchMany<PollExpiryRow>(
						createFetchExpiriesAtQuery(limit).bind({
							minute_bucket: minuteBucket,
							expires_at: after.expiresAt,
							after_message_id: after.messageId,
						}),
					)
				: [];
		if (sameInstant.length >= limit) return sameInstant;
		const later = await fetchMany<PollExpiryRow>(
			createFetchExpiriesAfterQuery(limit).bind({
				minute_bucket: minuteBucket,
				after_expires_at: after.expiresAt,
				due_at: dueAt,
			}),
		);
		return [...sameInstant, ...later].slice(0, limit);
	}
}
