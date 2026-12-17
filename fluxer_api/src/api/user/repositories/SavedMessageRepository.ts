// SPDX-License-Identifier: AGPL-3.0-or-later

import {type ChannelID, createMessageID, type MessageID, type UserID} from '@app/api/BrandedTypes';
import {fetchMany, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {SavedMessageRow} from '@app/api/database/types/UserTypes';
import {SavedMessage} from '@app/api/models/SavedMessage';
import {SavedMessages} from '@app/api/Tables';
import {generateSnowflake} from '@fluxer/snowflake/src/Snowflake';

const createFetchSavedMessagesQuery = (limit: number) =>
	SavedMessages.select({
		where: [SavedMessages.where.eq('user_id'), SavedMessages.where.lt('message_id', 'before_message_id')],
		orderBy: {col: 'message_id', direction: 'DESC'},
		limit,
	});

export class SavedMessageRepository {
	async listSavedMessages(
		userId: UserID,
		limit: number = 25,
		before: MessageID = createMessageID(generateSnowflake()),
	): Promise<Array<SavedMessage>> {
		const fetchLimit = Math.max(limit * 2, 50);
		const savedMessageRows = await fetchMany<SavedMessageRow>(
			createFetchSavedMessagesQuery(fetchLimit).bind({
				user_id: userId,
				before_message_id: before,
			}),
		);
		const savedMessages: Array<SavedMessage> = [];
		for (const savedMessageRow of savedMessageRows) {
			if (savedMessages.length >= limit) break;
			savedMessages.push(new SavedMessage(savedMessageRow));
		}
		return savedMessages;
	}

	async createSavedMessage(userId: UserID, channelId: ChannelID, messageId: MessageID): Promise<SavedMessage> {
		const savedMessageRow: SavedMessageRow = {
			user_id: userId,
			channel_id: channelId,
			message_id: messageId,
			saved_at: new Date(),
		};
		await upsertOne(SavedMessages.upsertAll(savedMessageRow));
		return new SavedMessage(savedMessageRow);
	}
}
