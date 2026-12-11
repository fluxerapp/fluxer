// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, MessageID, UserID} from '@app/api/BrandedTypes';
import type {CountedMessageKey} from '@app/api/channel/repositories/CountedSetStore';
import {deletePollCounters, pollDeletionQueries} from '@app/api/channel/repositories/MessagePollRepository';
import {
	deleteReactionCounters,
	reactionCountDeletionQueries,
} from '@app/api/channel/repositories/MessageReactionCountStore';
import {type MessageDataRepository, replyIndexRow} from '@app/api/channel/repositories/message/MessageDataRepository';
import {BatchBuilder, deleteOneOrMany, fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import type {ChannelMessageBucketRow, ChannelStateRow} from '@app/api/database/types/MessageTypes';
import type {Message} from '@app/api/models/Message';
import {
	AttachmentLookup,
	ChannelEmptyBuckets,
	ChannelMessageBuckets,
	ChannelPins,
	ChannelState,
	MessageReactions,
	Messages,
	MessagesByAuthorV2,
	RepliesByReferencedMessage,
} from '@app/api/Tables';
import * as BucketUtils from '@fluxer/snowflake/src/SnowflakeBuckets';

const BULK_DELETE_BATCH_SIZE = 100;
const BULK_DELETE_BATCH_QUERY_LIMIT = 30;
const POST_DELETE_BUCKET_CHECK_LIMIT = 25;

export interface DeletedAuthoredMessage {
	messageId: MessageID;
	authorId: UserID;
}

function authoredMessages(messages: ReadonlyArray<Message | null>): Array<DeletedAuthoredMessage> {
	return messages.flatMap((message) =>
		message?.authorId != null && message.authorId !== 0n ? [{messageId: message.id, authorId: message.authorId}] : [],
	);
}

const HAS_ANY_MESSAGE_IN_BUCKET = Messages.select({
	columns: ['message_id'],
	where: [Messages.where.eq('channel_id'), Messages.where.eq('bucket')],
	limit: 1,
});
const FETCH_CHANNEL_STATE = ChannelState.select({
	where: ChannelState.where.eq('channel_id'),
	limit: 1,
});
const LIST_BUCKETS_DESC = ChannelMessageBuckets.select({
	columns: ['bucket'],
	where: ChannelMessageBuckets.where.eq('channel_id'),
	orderBy: {col: 'bucket', direction: 'DESC'},
	limit: POST_DELETE_BUCKET_CHECK_LIMIT,
});
const FETCH_LATEST_MESSAGE_ID_IN_BUCKET = Messages.select({
	columns: ['message_id'],
	where: [Messages.where.eq('channel_id'), Messages.where.eq('bucket')],
	orderBy: {col: 'message_id', direction: 'DESC'},
	limit: 1,
});

export class MessageDeletionRepository {
	constructor(private messageDataRepo: MessageDataRepository) {}

	private addMessageDeletionBatchQueries(
		batch: BatchBuilder,
		channelId: ChannelID,
		messageId: MessageID,
		bucket: number,
		message: Message | null,
		authorId?: UserID,
		pinnedTimestamp?: Date,
	): {hadReactions: boolean; hadPoll: boolean} {
		batch.addPrepared(
			Messages.deleteByPk({
				channel_id: channelId,
				bucket,
				message_id: messageId,
			}),
		);
		const effectiveAuthorId = authorId ?? message?.authorId ?? null;
		if (effectiveAuthorId) {
			batch.addPrepared(
				MessagesByAuthorV2.deleteByPk({
					author_id: effectiveAuthorId,
					message_id: messageId,
				}),
			);
		}
		const effectivePinned = pinnedTimestamp ?? message?.pinnedTimestamp ?? null;
		if (effectivePinned) {
			batch.addPrepared(
				ChannelPins.deleteByPk({
					channel_id: channelId,
					message_id: messageId,
					pinned_timestamp: effectivePinned,
				}),
			);
		}
		if (message?.hasReaction !== false) {
			batch.addPrepared(
				MessageReactions.delete({
					where: [
						MessageReactions.where.eq('channel_id'),
						MessageReactions.where.eq('bucket'),
						MessageReactions.where.eq('message_id'),
					],
				}).bind({
					channel_id: channelId,
					bucket,
					message_id: messageId,
				}),
			);
			for (const query of reactionCountDeletionQueries({channel_id: channelId, bucket, message_id: messageId})) {
				batch.addPrepared(query);
			}
		}
		const replyIndex = message ? replyIndexRow(message.toRow()) : null;
		if (replyIndex) {
			batch.addPrepared(RepliesByReferencedMessage.deleteByPk(replyIndex));
		}
		if (message?.attachments) {
			for (const attachment of message.attachments) {
				batch.addPrepared(
					AttachmentLookup.deleteByPk({
						channel_id: channelId,
						attachment_id: attachment.id,
						filename: attachment.filename,
					}),
				);
			}
		}
		if (message?.poll) {
			for (const query of pollDeletionQueries(
				{channel_id: channelId, bucket, message_id: messageId},
				message.poll.expiry,
			)) {
				batch.addPrepared(query);
			}
		}
		return {hadReactions: message?.hasReaction !== false, hadPoll: message?.poll != null};
	}

	private async markBucketEmpty(channelId: ChannelID, bucket: number): Promise<void> {
		const batch = new BatchBuilder();
		batch.addPrepared(
			ChannelMessageBuckets.deleteByPk({
				channel_id: channelId,
				bucket,
			}),
		);
		batch.addPrepared(
			ChannelEmptyBuckets.upsertAll({
				channel_id: channelId,
				bucket,
				updated_at: new Date(),
			}),
		);
		await batch.execute(true);
	}

	private async isBucketEmpty(channelId: ChannelID, bucket: number): Promise<boolean> {
		const row = await fetchOne<{
			message_id: bigint;
		}>(
			HAS_ANY_MESSAGE_IN_BUCKET.bind({
				channel_id: channelId,
				bucket,
			}),
		);
		return row == null;
	}

	private async reconcileChannelStateIfNeeded(
		channelId: ChannelID,
		deletedMessageIds: Array<MessageID>,
		emptiedBuckets: Set<number>,
	): Promise<void> {
		const state = await fetchOne<ChannelStateRow>(FETCH_CHANNEL_STATE.bind({channel_id: channelId}));
		if (!state) return;
		const lastBucket = state.last_message_bucket as number | null | undefined;
		const lastId = state.last_message_id as MessageID | null | undefined;
		const touchedLast =
			(lastBucket != null && emptiedBuckets.has(lastBucket)) || (lastId != null && deletedMessageIds.includes(lastId));
		if (!touchedLast) return;
		const bucketRows = await fetchMany<Pick<ChannelMessageBucketRow, 'bucket'>>(
			LIST_BUCKETS_DESC.bind({channel_id: channelId}),
		);
		for (const {bucket} of bucketRows) {
			const latest = await fetchOne<{
				message_id: bigint;
			}>(FETCH_LATEST_MESSAGE_ID_IN_BUCKET.bind({channel_id: channelId, bucket}));
			if (!latest) {
				await this.markBucketEmpty(channelId, bucket);
				continue;
			}
			await upsertOne(
				ChannelState.patchByPk(
					{channel_id: channelId},
					{
						has_messages: Db.set(true),
						last_message_bucket: Db.set(bucket),
						last_message_id: Db.set(latest.message_id as MessageID),
						updated_at: Db.set(new Date()),
					},
				),
			);
			return;
		}
		await upsertOne(
			ChannelState.patchByPk(
				{channel_id: channelId},
				{
					has_messages: Db.set(false),
					last_message_bucket: Db.clear(),
					last_message_id: Db.clear(),
					updated_at: Db.set(new Date()),
				},
			),
		);
	}

	private async postDeleteMaintenance(
		channelId: ChannelID,
		affectedBuckets: Set<number>,
		deletedMessageIds: Array<MessageID>,
	): Promise<void> {
		const emptiedBuckets = new Set<number>();
		for (const bucket of affectedBuckets) {
			const empty = await this.isBucketEmpty(channelId, bucket);
			if (!empty) continue;
			emptiedBuckets.add(bucket);
			await this.markBucketEmpty(channelId, bucket);
		}
		if (emptiedBuckets.size > 0 || deletedMessageIds.length > 0) {
			await this.reconcileChannelStateIfNeeded(channelId, deletedMessageIds, emptiedBuckets);
		}
	}

	async deleteMessage(
		channelId: ChannelID,
		messageId: MessageID,
		authorId: UserID,
		pinnedTimestamp?: Date,
	): Promise<Array<DeletedAuthoredMessage>> {
		const bucket = BucketUtils.makeBucket(messageId);
		const message = await this.messageDataRepo.getMessage(channelId, messageId);
		const batch = new BatchBuilder();
		const {hadReactions, hadPoll} = this.addMessageDeletionBatchQueries(
			batch,
			channelId,
			messageId,
			bucket,
			message,
			authorId,
			pinnedTimestamp,
		);
		await batch.execute();
		const key = {channel_id: channelId, bucket, message_id: messageId};
		if (hadReactions) await deleteReactionCounters([key]);
		if (hadPoll) await deletePollCounters([key]);
		await this.postDeleteMaintenance(channelId, new Set([bucket]), [messageId]);
		return authoredMessages([message]);
	}

	async bulkDeleteMessages(channelId: ChannelID, messageIds: Array<MessageID>): Promise<Array<DeletedAuthoredMessage>> {
		const deleted: Array<DeletedAuthoredMessage> = [];
		for (let i = 0; i < messageIds.length; i += BULK_DELETE_BATCH_SIZE) {
			const chunk = messageIds.slice(i, i + BULK_DELETE_BATCH_SIZE);
			const messages = await Promise.all(chunk.map((id) => this.messageDataRepo.getMessage(channelId, id)));
			const affectedBuckets = new Set<number>();
			const reacted: Array<CountedMessageKey> = [];
			const polled: Array<CountedMessageKey> = [];
			const batch = new BatchBuilder();
			for (let j = 0; j < chunk.length; j++) {
				const messageId = chunk[j];
				const message = messages[j];
				const bucket = BucketUtils.makeBucket(messageId);
				affectedBuckets.add(bucket);
				const {hadReactions, hadPoll} = this.addMessageDeletionBatchQueries(
					batch,
					channelId,
					messageId,
					bucket,
					message,
				);
				const key = {channel_id: channelId, bucket, message_id: messageId};
				if (hadReactions) reacted.push(key);
				if (hadPoll) polled.push(key);
			}
			await batch.executeChunked(BULK_DELETE_BATCH_QUERY_LIMIT, false);
			await deleteReactionCounters(reacted);
			await deletePollCounters(polled);
			await this.postDeleteMaintenance(channelId, affectedBuckets, chunk);
			deleted.push(...authoredMessages(messages));
		}
		return deleted;
	}

	async deleteAllChannelMessages(channelId: ChannelID): Promise<void> {
		const BATCH_SIZE = 50;
		let hasMore = true;
		let beforeMessageId: MessageID | undefined;
		const allDeleted: Array<MessageID> = [];
		const affectedBuckets = new Set<number>();
		while (hasMore) {
			const messages = await this.messageDataRepo.listMessages(channelId, beforeMessageId, 100);
			if (messages.length === 0) {
				hasMore = false;
				break;
			}
			for (let i = 0; i < messages.length; i += BATCH_SIZE) {
				const batch = new BatchBuilder();
				const reacted: Array<CountedMessageKey> = [];
				const polled: Array<CountedMessageKey> = [];
				const messageBatch = messages.slice(i, i + BATCH_SIZE);
				for (const message of messageBatch) {
					const bucket = BucketUtils.makeBucket(message.id);
					affectedBuckets.add(bucket);
					allDeleted.push(message.id);
					const {hadReactions, hadPoll} = this.addMessageDeletionBatchQueries(
						batch,
						channelId,
						message.id,
						bucket,
						message,
						message.authorId ?? undefined,
						message.pinnedTimestamp || undefined,
					);
					const key = {channel_id: channelId, bucket, message_id: message.id};
					if (hadReactions) reacted.push(key);
					if (hadPoll) polled.push(key);
				}
				await batch.executeChunked(BULK_DELETE_BATCH_QUERY_LIMIT, false);
				await deleteReactionCounters(reacted);
				await deletePollCounters(polled);
			}
			if (messages.length < 100) {
				hasMore = false;
			} else {
				beforeMessageId = messages[messages.length - 1].id;
			}
		}
		await this.postDeleteMaintenance(channelId, affectedBuckets, allDeleted);
		await deleteOneOrMany(
			ChannelMessageBuckets.deletePartition({
				channel_id: channelId,
			}),
		);
		await deleteOneOrMany(
			ChannelEmptyBuckets.deletePartition({
				channel_id: channelId,
			}),
		);
	}
}
