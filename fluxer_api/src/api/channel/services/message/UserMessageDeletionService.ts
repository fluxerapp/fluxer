// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, MessageID, UserID} from '@app/api/BrandedTypes';
import {createChannelID} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {dispatchChannelEvent} from '@app/api/channel/services/ChannelGatewayDispatch';
import {
	type CrosspostWorkerService,
	enqueueCrosspostSourceRemoval,
} from '@app/api/channel/services/message/CrosspostPropagation';
import {decrementThreadMessageCount, purgeMessageAttachments} from '@app/api/channel/services/message/MessageHelpers';
import {
	isChannelEligible,
	isTimestampInWindow,
	type SelfMessageEligibilityContext,
	type SelfMessageFilter,
} from '@app/api/channel/services/message/SelfMessageFilter';
import {assertMutableUserId} from '@app/api/constants/Core';
import type {GuildAuditLogService} from '@app/api/guild/GuildAuditLogService';
import type {IPurgeQueue} from '@app/api/infrastructure/CachePurgeQueue';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {IStorageService} from '@app/api/infrastructure/IStorageService';
import {Logger} from '@app/api/Logger';
import type {Channel} from '@app/api/models/Channel';
import type {Message} from '@app/api/models/Message';
import {queueMessageSearchDocumentDeletion} from '@app/api/search/MessageSearchIndexCleanup';
import {chunkArray} from '@app/api/utils/ArrayUtils';
import {AuditLogActionType} from '@fluxer/constants/src/AuditLogActionType';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';

interface UserMessageDeletionServiceDeps {
	channelRepository: ChannelRepository;
	gatewayService: IGatewayService;
	storageService: IStorageService;
	purgeQueue: IPurgeQueue;
	workerService: CrosspostWorkerService;
	guildAuditLogService: GuildAuditLogService;
}

interface DeleteUserMessagesScope {
	channelIds?: ReadonlyArray<ChannelID>;
	guildId?: GuildID;
}

interface BulkDeleteUserMessagesOptions {
	beforeTimestamp?: number;
	channelIdAllowlist?: ReadonlySet<string>;
	onProgress?: (deleted: number) => void;
}
type DeleteSelfMessagesFilter = SelfMessageFilter;
type DeleteSelfMessagesEligibilityContext = SelfMessageEligibilityContext;

interface DeleteSelfMessagesResult {
	totalDeleted: number;
	channelCount: number;
}

interface MessageWithChannel {
	channelId: ChannelID;
	messageId: MessageID;
	message: Message;
}

export class UserMessageDeletionService {
	private readonly FETCH_BATCH_SIZE = 100;
	private readonly DELETE_BATCH_SIZE = 100;

	constructor(private readonly deps: UserMessageDeletionServiceDeps) {}

	async enqueueDeleteUserMessagesInScope(userId: UserID, scope: DeleteUserMessagesScope): Promise<void> {
		const channelIds = scope.channelIds?.map((channelId) => channelId.toString());
		const guildId = scope.guildId?.toString();
		await this.deps.workerService.addJob('deleteUserMessagesInScope', {
			userId: userId.toString(),
			...(channelIds && {channelIds}),
			...(guildId && {guildId}),
		});
	}

	async deleteUserMessagesInScope(userId: UserID, scope: DeleteUserMessagesScope): Promise<number> {
		const channelIdAllowlist = await this.resolveChannelAllowlist(scope);
		if (channelIdAllowlist.size === 0) {
			Logger.debug({userId: userId.toString()}, 'No channels in scope for bulk user message deletion');
			return 0;
		}
		if (scope.guildId === undefined) {
			return this.deleteUserMessagesInChannels(userId, channelIdAllowlist);
		}
		return this.deleteUserMessagesBulk(userId, {channelIdAllowlist});
	}

	private async deleteUserMessagesInChannels(userId: UserID, channelIds: ReadonlySet<string>): Promise<number> {
		assertMutableUserId(userId);
		let totalDeleted = 0;
		for (const channelIdStr of channelIds) {
			const channelId = createChannelID(BigInt(channelIdStr));
			const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
			if (!channel) {
				continue;
			}
			let deletedInChannel = 0;
			let beforeMessageId: MessageID | undefined;
			while (true) {
				const messages = await this.deps.channelRepository.messages.listMessages(
					channelId,
					beforeMessageId,
					this.FETCH_BATCH_SIZE,
				);
				const authored = messages
					.filter((message) => message.authorId === userId)
					.map((message) => ({channelId, messageId: message.id, message}));
				if (authored.length > 0) {
					await this.deleteMessageBatches(channel, authored);
					deletedInChannel += authored.length;
				}
				if (messages.length < this.FETCH_BATCH_SIZE) {
					break;
				}
				beforeMessageId = messages[messages.length - 1]!.id;
			}
			if (deletedInChannel > 0) {
				totalDeleted += deletedInChannel;
				await this.recordBulkDeleteAuditLog(userId, channel, deletedInChannel);
			}
		}
		Logger.debug({userId, totalDeleted}, 'Channel scoped user message deletion completed');
		return totalDeleted;
	}

	async deleteUserMessagesBulk(userId: UserID, options: BulkDeleteUserMessagesOptions = {}): Promise<number> {
		assertMutableUserId(userId);
		const {beforeTimestamp = Number.POSITIVE_INFINITY, channelIdAllowlist, onProgress} = options;
		Logger.debug({userId, beforeTimestamp}, 'Starting bulk user message deletion');
		const {totalDeleted} = await this.deleteMatchingMessages(
			userId,
			async (channelId, messageId) => {
				if (channelIdAllowlist && !channelIdAllowlist.has(channelId.toString())) {
					return false;
				}
				return snowflakeToDate(messageId).getTime() <= beforeTimestamp;
			},
			onProgress,
		);
		Logger.debug({userId, totalDeleted}, 'Bulk user message deletion completed');
		return totalDeleted;
	}

	async deleteUserMessagesFiltered(
		userId: UserID,
		filter: DeleteSelfMessagesFilter,
		context: DeleteSelfMessagesEligibilityContext,
		onProgress?: (deleted: number) => void,
	): Promise<DeleteSelfMessagesResult> {
		Logger.debug({userId, filter}, 'Starting filtered user message deletion');
		const channelEligibility = new Map<string, boolean>();
		const result = await this.deleteMatchingMessages(
			userId,
			async (channelId, messageId) => {
				if (!isTimestampInWindow(snowflakeToDate(messageId).getTime(), filter)) {
					return false;
				}
				const channelIdStr = channelId.toString();
				let eligible = channelEligibility.get(channelIdStr);
				if (eligible === undefined) {
					const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
					eligible = channel ? isChannelEligible(channel, userId, filter, context) : false;
					channelEligibility.set(channelIdStr, eligible);
				}
				return eligible;
			},
			onProgress,
		);
		Logger.debug(
			{userId, totalDeleted: result.totalDeleted, channelCount: result.channelCount},
			'Filtered user message deletion completed',
		);
		return result;
	}

	private async deleteMatchingMessages(
		userId: UserID,
		matches: (channelId: ChannelID, messageId: MessageID) => Promise<boolean>,
		onProgress?: (deleted: number) => void,
	): Promise<DeleteSelfMessagesResult> {
		const pendingByChannel = new Map<string, Array<MessageWithChannel>>();
		const deletedByChannel = new Map<string, {channel: Channel; count: number}>();
		let totalDeleted = 0;
		let lastMessageId: MessageID | undefined;
		while (true) {
			const messageRefs = await this.deps.channelRepository.messages.listMessagesByAuthor(
				userId,
				this.FETCH_BATCH_SIZE,
				lastMessageId,
			);
			if (messageRefs.length === 0) {
				break;
			}
			for (const {channelId, messageId} of messageRefs) {
				if (!(await matches(channelId, messageId))) {
					continue;
				}
				const message = await this.deps.channelRepository.messages.getMessage(channelId, messageId);
				if (!message || message.authorId !== userId) {
					continue;
				}
				const channelIdStr = channelId.toString();
				let pending = pendingByChannel.get(channelIdStr);
				if (!pending) {
					pending = [];
					pendingByChannel.set(channelIdStr, pending);
				}
				pending.push({channelId, messageId, message});
			}
			lastMessageId = messageRefs[messageRefs.length - 1]!.messageId;
			for (const [channelIdStr, messages] of pendingByChannel) {
				const channel = await this.deleteMessagesInChannel(channelIdStr, messages);
				if (channel) {
					const count = (deletedByChannel.get(channelIdStr)?.count ?? 0) + messages.length;
					deletedByChannel.set(channelIdStr, {channel, count});
					totalDeleted += messages.length;
				}
				onProgress?.(totalDeleted);
			}
			pendingByChannel.clear();
		}
		for (const {channel, count} of deletedByChannel.values()) {
			await this.recordBulkDeleteAuditLog(userId, channel, count);
		}
		return {totalDeleted, channelCount: deletedByChannel.size};
	}

	private async recordBulkDeleteAuditLog(userId: UserID, channel: Channel, count: number): Promise<void> {
		if (!channel.guildId) {
			return;
		}
		await this.deps.guildAuditLogService
			.createBuilder(channel.guildId, userId)
			.withAction(AuditLogActionType.MESSAGE_BULK_DELETE, null)
			.withMetadata({channel_id: channel.id.toString(), count: count.toString()})
			.withThreadScope(channel.isThread())
			.commit();
	}

	private async resolveChannelAllowlist(scope: DeleteUserMessagesScope): Promise<ReadonlySet<string>> {
		const allowlist = new Set<string>();
		if (scope.channelIds) {
			for (const channelId of scope.channelIds) {
				allowlist.add(channelId.toString());
			}
			const channels = await this.deps.channelRepository.channelData.listChannels([...scope.channelIds]);
			for (const channel of channels) {
				if (!channel.guildId) continue;
				const threadIds = await this.deps.channelRepository.threads.listGuildThreadIds(channel.guildId, {
					parents: [channel],
				});
				for (const threadId of threadIds) {
					allowlist.add(threadId.toString());
				}
			}
		}
		if (scope.guildId) {
			const channels = await this.deps.channelRepository.channelData.listGuildChannels(scope.guildId, 'complete');
			for (const channel of channels) {
				allowlist.add(channel.id.toString());
			}
			const threadIds = await this.deps.channelRepository.threads.listGuildThreadIds(scope.guildId, {
				parents: channels,
			});
			for (const threadId of threadIds) {
				allowlist.add(threadId.toString());
			}
		}
		return allowlist;
	}

	private async deleteMessagesInChannel(
		channelIdStr: string,
		messages: Array<MessageWithChannel>,
	): Promise<Channel | null> {
		const channelId = createChannelID(BigInt(channelIdStr));
		const channel = await this.deps.channelRepository.channelData.findUnique(channelId);
		if (!channel) {
			Logger.debug({channelId: channelIdStr}, 'Channel not found, skipping messages');
			return null;
		}
		await this.deleteMessageBatches(channel, messages);
		return channel;
	}

	private async deleteMessageBatches(channel: Channel, messages: Array<MessageWithChannel>): Promise<void> {
		const channelId = channel.id;
		const batches = chunkArray(messages, this.DELETE_BATCH_SIZE);
		for (const batch of batches) {
			const messageIds = batch.map((m: MessageWithChannel) => m.messageId);
			const messageObjects = batch.map((m: MessageWithChannel) => m.message);
			await Promise.all(
				messageObjects.map((message: Message) =>
					purgeMessageAttachments(message, this.deps.storageService, this.deps.purgeQueue),
				),
			);
			await this.deps.channelRepository.messages.bulkDeleteMessages(channelId, messageIds);
			await decrementThreadMessageCount(this.deps.channelRepository, channel, messageIds);
			await dispatchChannelEvent({
				gatewayService: this.deps.gatewayService,
				channel,
				event: 'MESSAGE_DELETE_BULK',
				data: {channel_id: channel.id.toString(), ids: messageIds.map((id) => id.toString())},
			});
			await enqueueCrosspostSourceRemoval(this.deps.workerService, {
				messages: messageObjects,
				mode: 'source_deleted',
				channel,
			});
			queueMessageSearchDocumentDeletion(messageIds, {context: {source: 'bulk_user_message_delete'}});
		}
	}
}
