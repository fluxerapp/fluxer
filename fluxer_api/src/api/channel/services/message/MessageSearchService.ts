// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, MessageID} from '@app/api/BrandedTypes';
import type {Message} from '@app/api/models/Message';
import {getMessageSearchService} from '@app/api/SearchFactory';
import {deleteMessageSearchDocuments} from '@app/api/search/MessageSearchIndexCleanup';
import {runSearchWrite} from '@app/api/search/SearchBackgroundWrite';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';

export function isMessageSearchIndexable(message: Message): boolean {
	return message.type !== MessageTypes.THREAD_CREATED && message.type !== MessageTypes.THREAD_STARTER_MESSAGE;
}

export class MessageSearchService {
	constructor(
		private userRepository: UserRepository,
		private workerService: IWorkerService<WorkerTaskName>,
	) {}

	indexMessage(message: Message, authorIsBot: boolean): void {
		if (!isMessageSearchIndexable(message)) return;
		const searchService = getMessageSearchService();
		if (!searchService) return;
		runSearchWrite('Failed to index message in search', () => searchService.indexMessage(message, authorIsBot), {
			key: `message:${message.id}`,
			context: {
				messageId: message.id,
				channelId: message.channelId,
				authorId: message.authorId,
				authorIsBot,
			},
		});
	}

	updateMessageIndex(message: Message): void {
		if (!isMessageSearchIndexable(message)) return;
		const searchService = getMessageSearchService();
		if (!searchService) return;
		runSearchWrite(
			'Failed to update message in search index',
			async () => {
				let authorIsBot = false;
				if (message.authorId != null) {
					const user = await this.userRepository.findUnique(message.authorId);
					authorIsBot = user?.isBot ?? false;
				}
				await searchService.updateMessage(message, authorIsBot);
			},
			{
				key: `message:${message.id}`,
				context: {messageId: message.id, channelId: message.channelId, authorId: message.authorId},
			},
		);
	}

	deleteMessageIndex(messageId: MessageID): void {
		this.deleteMessagesIndex([messageId]);
	}

	deleteMessagesIndex(messageIds: Array<MessageID>): void {
		if (messageIds.length === 0) return;
		const key = messageIds.length === 1 ? `message:${messageIds[0]}` : undefined;
		runSearchWrite(
			'Failed to delete message documents from search index',
			() => deleteMessageSearchDocuments(messageIds),
			{key, context: {messageIds: messageIds.map(String)}},
		);
	}

	async triggerChannelIndexing(channelId: ChannelID): Promise<void> {
		await this.workerService.addJob('indexChannelMessages', {
			channelId: channelId.toString(),
		});
	}
}
