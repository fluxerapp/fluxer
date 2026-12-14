// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, MessageID} from '@app/api/BrandedTypes';
import {createChannelID, createMessageID, createUserID} from '@app/api/BrandedTypes';
import {dispatchChannelEvent} from '@app/api/channel/services/ChannelGatewayDispatch';
import {enqueueCrosspostSourceRemoval} from '@app/api/channel/services/message/CrosspostPropagation';
import {decrementThreadMessageCount, purgeMessageAttachments} from '@app/api/channel/services/message/MessageHelpers';
import type {Message} from '@app/api/models/Message';
import {deleteMessageSearchDocuments} from '@app/api/search/MessageSearchIndexCleanup';
import {chunkArray} from '@app/api/utils/ArrayUtils';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {seconds} from 'itty-time';
import {z} from 'zod';

const PayloadSchema = z.object({
	job_id: z.string().min(1),
	admin_user_id: z.string().min(1),
	target_user_id: z.string().min(1),
	entries: z.array(
		z.object({
			channel_id: z.string(),
			message_id: z.string(),
		}),
	),
});
const INPUT_SLICE_SIZE = 500;
const VALIDATION_CHUNK_SIZE = 25;
const DELETION_CHUNK_SIZE = 10;
const STATUS_TTL_SECONDS = seconds('1 hour');
const FAILED_IDS_SHOWN = 20;
const messageShredTask: WorkerTaskHandler = async (payload, helpers) => {
	const data = PayloadSchema.parse(payload);
	helpers.logger.debug({payload: data}, 'Processing messageShred task');
	const {kvClient, channelRepository, gatewayService, storageService, purgeQueue, workerService} =
		getWorkerDependencies();
	const progressKey = `message_shred_status:${data.job_id}`;
	const requestedEntries = data.entries.length;
	const startedAt = new Date().toISOString();
	let skippedCount = 0;
	let processedCount = 0;
	let totalValidCount = 0;
	const failed: Array<string> = [];
	const persistStatus = async (
		status: 'in_progress' | 'completed' | 'failed',
		extra?: {
			completed_at?: string;
			failed_at?: string;
			error?: string;
		},
	) => {
		await kvClient.set(
			progressKey,
			JSON.stringify({
				status,
				requested: requestedEntries,
				total: totalValidCount,
				processed: processedCount,
				skipped: skippedCount,
				started_at: startedAt,
				...extra,
			}),
			'EX',
			STATUS_TTL_SECONDS,
		);
	};
	await persistStatus('in_progress');
	const authorId = createUserID(BigInt(data.target_user_id));
	const seen = new Set<string>();
	const processSlice = async (
		entriesSlice: Array<{
			channel_id: string;
			message_id: string;
		}>,
	) => {
		const typedSlice: Array<{
			channelId: ChannelID;
			messageId: MessageID;
		}> = [];
		for (const entry of entriesSlice) {
			const key = `${entry.channel_id}:${entry.message_id}`;
			if (seen.has(key)) {
				skippedCount += 1;
				continue;
			}
			seen.add(key);
			try {
				typedSlice.push({
					channelId: createChannelID(BigInt(entry.channel_id)),
					messageId: createMessageID(BigInt(entry.message_id)),
				});
			} catch (error) {
				skippedCount += 1;
				helpers.logger.warn({error, entry}, 'Skipping malformed entry in message shred job');
			}
		}
		if (typedSlice.length === 0) {
			return;
		}
		for (const validationChunk of chunkArray(typedSlice, VALIDATION_CHUNK_SIZE)) {
			const messageFetches = validationChunk.map(
				({channelId, messageId}: {channelId: ChannelID; messageId: MessageID}) =>
					channelRepository.messages.getMessage(channelId, messageId),
			);
			const fetchedMessages = await Promise.all(messageFetches);
			const deletableChunk: Array<{
				channelId: ChannelID;
				messageId: MessageID;
				message: Message;
			}> = [];
			for (let i = 0; i < validationChunk.length; i++) {
				const message = fetchedMessages[i];
				if (message && String(message.authorId) === data.target_user_id) {
					deletableChunk.push({...validationChunk[i]!, message});
				} else {
					skippedCount += 1;
				}
			}
			if (deletableChunk.length === 0) {
				await persistStatus('in_progress');
				continue;
			}
			totalValidCount += deletableChunk.length;
			await persistStatus('in_progress');
			for (const deletionChunk of chunkArray(deletableChunk, DELETION_CHUNK_SIZE)) {
				const results = await Promise.allSettled(
					deletionChunk.map(
						async ({channelId, messageId, message}: {channelId: ChannelID; messageId: MessageID; message: Message}) => {
							await purgeMessageAttachments(message, storageService, purgeQueue);
							return channelRepository.messages.deleteMessage(channelId, messageId, authorId);
						},
					),
				);
				const deleted = deletionChunk.filter((entry, index) => {
					const result = results[index]!;
					if (result.status === 'fulfilled') {
						return true;
					}
					failed.push(`${entry.channelId}/${entry.messageId}`);
					helpers.logger.error(
						{error: result.reason, jobId: data.job_id, channelId: entry.channelId, messageId: entry.messageId},
						'Failed to delete a message in a message shred job',
					);
					return false;
				});
				processedCount += deleted.length;
				if (deleted.length === 0) {
					await persistStatus('in_progress');
					continue;
				}
				await deleteMessageSearchDocuments(
					deleted.map(({messageId}) => messageId),
					{context: {source: 'message_shred', jobId: data.job_id}},
				);
				const messagesByChannel = new Map<ChannelID, Array<Message>>();
				for (const {channelId, message} of deleted) {
					const channelMessages = messagesByChannel.get(channelId) ?? [];
					channelMessages.push(message);
					messagesByChannel.set(channelId, channelMessages);
				}
				for (const [channelId, channelMessages] of messagesByChannel) {
					const channel = await channelRepository.channelData.findUnique(channelId);
					await enqueueCrosspostSourceRemoval(workerService, {messages: channelMessages, mode: 'purge', channel});
					if (!channel) continue;
					const messageIds = channelMessages.map((message) => message.id);
					await decrementThreadMessageCount(channelRepository, channel, messageIds);
					await dispatchChannelEvent({
						gatewayService,
						channel,
						event: 'MESSAGE_DELETE_BULK',
						data: {channel_id: channelId.toString(), ids: messageIds.map((id) => id.toString())},
					});
				}
				await persistStatus('in_progress');
			}
		}
	};
	try {
		for (const entriesSlice of chunkArray(data.entries, INPUT_SLICE_SIZE)) {
			await processSlice(entriesSlice);
		}
	} catch (error) {
		const reason = error instanceof Error ? error.message : String(error);
		await persistStatus('failed', {
			failed_at: new Date().toISOString(),
			error: `Stopped after deleting ${processedCount} of ${totalValidCount} messages: ${reason}`.slice(0, 4000),
		});
		throw error;
	}
	if (failed.length > 0) {
		const shown = failed.slice(0, FAILED_IDS_SHOWN).join(', ');
		const more = failed.length > FAILED_IDS_SHOWN ? ` and ${failed.length - FAILED_IDS_SHOWN} more` : '';
		await persistStatus('failed', {
			failed_at: new Date().toISOString(),
			error: `Could not delete ${failed.length} of ${totalValidCount} messages (channel/message): ${shown}${more}`,
		});
		return;
	}
	await persistStatus('completed', {
		completed_at: new Date().toISOString(),
	});
};

export default messageShredTask;
