// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AttachmentID, ChannelID, MessageID, UserID} from '@app/api/BrandedTypes';
import type {ChannelDataRepository} from '@app/api/channel/repositories/ChannelDataRepository';
import {MessageAuthorRepository} from '@app/api/channel/repositories/message/MessageAuthorRepository';
import {MessageDataRepository} from '@app/api/channel/repositories/message/MessageDataRepository';
import {
	type DeletedAuthoredMessage,
	MessageDeletionRepository,
} from '@app/api/channel/repositories/message/MessageDeletionRepository';
import {fetchOne} from '@app/api/database/CassandraQueryExecution';
import type {AttachmentLookupRow, MessageRow} from '@app/api/database/types/MessageTypes';
import {Logger} from '@app/api/Logger';
import {getWorkerService} from '@app/api/middleware/ServiceRegistry';
import type {Message} from '@app/api/models/Message';
import {AttachmentLookup} from '@app/api/Tables';

export interface UpsertMessageOptions {
	isInsert?: boolean;
	skipParentLastMessageId?: boolean;
}

const REPLY_PING_CLEANUP_BATCH_SIZE = 100;
const LOOKUP_ATTACHMENT_BY_CHANNEL_AND_FILENAME_QUERY = AttachmentLookup.selectCql({
	where: [
		AttachmentLookup.where.eq('channel_id'),
		AttachmentLookup.where.eq('attachment_id'),
		AttachmentLookup.where.eq('filename'),
	],
	limit: 1,
});

async function enqueueReplyPingCleanup(channelId: ChannelID, deleted: Array<DeletedAuthoredMessage>): Promise<void> {
	for (let i = 0; i < deleted.length; i += REPLY_PING_CLEANUP_BATCH_SIZE) {
		const targets = deleted.slice(i, i + REPLY_PING_CLEANUP_BATCH_SIZE);
		try {
			await getWorkerService().addJob(
				'dropDeletedReplyPings',
				{
					channelId: channelId.toString(),
					targets: targets.map(({messageId, authorId}) => ({
						messageId: messageId.toString(),
						authorId: authorId.toString(),
					})),
				},
				{skipLedger: true},
			);
		} catch (error) {
			Logger.error(
				{error, channelId: channelId.toString(), messageIds: targets.map(({messageId}) => messageId.toString())},
				'Could not queue the reply ping cleanup of deleted messages',
			);
		}
	}
}

export class MessageRepository {
	private dataRepo: MessageDataRepository;
	private deletionRepo: MessageDeletionRepository;
	private authorRepo: MessageAuthorRepository;
	private channelDataRepo: ChannelDataRepository;

	constructor(channelDataRepo: ChannelDataRepository) {
		this.dataRepo = new MessageDataRepository();
		this.deletionRepo = new MessageDeletionRepository(this.dataRepo);
		this.authorRepo = new MessageAuthorRepository(this.dataRepo);
		this.channelDataRepo = channelDataRepo;
	}

	async listMessages(
		channelId: ChannelID,
		beforeMessageId?: MessageID,
		limit?: number,
		afterMessageId?: MessageID,
	): Promise<Array<Message>> {
		return this.dataRepo.listMessages(channelId, beforeMessageId, limit, afterMessageId);
	}

	async getMessage(channelId: ChannelID, messageId: MessageID): Promise<Message | null> {
		return this.dataRepo.getMessage(channelId, messageId);
	}

	async upsertMessage(data: MessageRow, oldData?: MessageRow | null, opts?: UpsertMessageOptions): Promise<Message> {
		if (oldData || opts?.skipParentLastMessageId) {
			return this.dataRepo.upsertMessage(data, oldData);
		}
		return this.dataRepo.upsertMessage(data, oldData, () =>
			this.channelDataRepo.updateLastMessageId(
				data.channel_id,
				data.message_id,
				opts?.isInsert ? {isInsert: true} : undefined,
			),
		);
	}

	async deleteMessage(
		channelId: ChannelID,
		messageId: MessageID,
		authorId: UserID,
		pinnedTimestamp?: Date,
	): Promise<void> {
		const deleted = await this.deletionRepo.deleteMessage(channelId, messageId, authorId, pinnedTimestamp);
		await enqueueReplyPingCleanup(channelId, deleted);
	}

	async bulkDeleteMessages(channelId: ChannelID, messageIds: Array<MessageID>): Promise<void> {
		const deleted = await this.deletionRepo.bulkDeleteMessages(channelId, messageIds);
		await enqueueReplyPingCleanup(channelId, deleted);
	}

	async listReplyIds(
		channelId: ChannelID,
		referencedMessageId: MessageID,
		afterReplyId: MessageID | undefined,
		limit: number,
	): Promise<Array<MessageID>> {
		return this.dataRepo.listReplyIds(channelId, referencedMessageId, afterReplyId, limit);
	}

	async deleteReplyIndex(channelId: ChannelID, referencedMessageId: MessageID): Promise<void> {
		return this.dataRepo.deleteReplyIndex(channelId, referencedMessageId);
	}

	async deleteAllChannelMessages(channelId: ChannelID): Promise<void> {
		return this.deletionRepo.deleteAllChannelMessages(channelId);
	}

	async listMessagesByAuthor(
		authorId: UserID,
		limit?: number,
		lastMessageId?: MessageID,
	): Promise<
		Array<{
			channelId: ChannelID;
			messageId: MessageID;
		}>
	> {
		return this.authorRepo.listMessagesByAuthor(authorId, limit, lastMessageId);
	}

	async anonymizeMessage(channelId: ChannelID, messageId: MessageID, newAuthorId: UserID): Promise<void> {
		return this.authorRepo.anonymizeMessage(channelId, messageId, newAuthorId);
	}

	async lookupAttachmentByChannelAndFilename(
		channelId: ChannelID,
		attachmentId: AttachmentID,
		filename: string,
	): Promise<MessageID | null> {
		const result = await fetchOne<AttachmentLookupRow>(LOOKUP_ATTACHMENT_BY_CHANNEL_AND_FILENAME_QUERY, {
			channel_id: channelId,
			attachment_id: attachmentId,
			filename,
		});
		return result ? result.message_id : null;
	}

	async updateEmbeds(message: Message): Promise<void> {
		return this.dataRepo.updateEmbeds(message);
	}
}
