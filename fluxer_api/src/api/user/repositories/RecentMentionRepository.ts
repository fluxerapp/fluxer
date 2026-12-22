// SPDX-License-Identifier: AGPL-3.0-or-later

import {createMessageID, type GuildID, type MessageID, type UserID} from '@app/api/BrandedTypes';
import {
	BatchBuilder,
	deleteOneOrMany,
	executeEach,
	fetchMany,
	fetchOne,
} from '@app/api/database/CassandraQueryExecution';
import type {RecentMentionRow} from '@app/api/database/types/UserTypes';
import {RecentMention} from '@app/api/models/RecentMention';
import {RecentMentions} from '@app/api/Tables';
import {generateSnowflake} from '@fluxer/snowflake/src/Snowflake';

const FETCH_RECENT_MENTION_CQL = RecentMentions.selectCql({
	where: [RecentMentions.where.eq('user_id'), RecentMentions.where.eq('message_id')],
	limit: 1,
});
const createFetchRecentMentionsQuery = (limit: number) =>
	RecentMentions.select({
		where: [RecentMentions.where.eq('user_id'), RecentMentions.where.lt('message_id', 'before_message_id')],
		orderBy: {col: 'message_id', direction: 'DESC'},
		limit,
	});
const BULK_RECENT_MENTION_BATCH_QUERY_LIMIT = 50;
const MAX_RECENT_MENTION_SCAN_PAGES = 20;
const RECENT_MENTION_WRITE_CONCURRENCY = 16;

export class RecentMentionRepository {
	async getRecentMention(userId: UserID, messageId: MessageID): Promise<RecentMention | null> {
		const mention = await fetchOne<RecentMentionRow>(FETCH_RECENT_MENTION_CQL, {
			user_id: userId,
			message_id: messageId,
		});
		return mention ? new RecentMention(mention) : null;
	}

	async listRecentMentions(
		userId: UserID,
		includeEveryone: boolean = true,
		includeRole: boolean = true,
		includeGuilds: boolean = true,
		limit: number = 25,
		before?: MessageID,
		guildId?: GuildID,
	): Promise<Array<RecentMention>> {
		const scopedGuildId = includeGuilds ? null : (guildId ?? null);
		if (!includeGuilds && scopedGuildId == null) return [];
		const fetchLimit = Math.max(limit * 2, 50);
		const query = createFetchRecentMentionsQuery(fetchLimit);
		let beforeMessageId = before || createMessageID(generateSnowflake());
		const filteredMentions: Array<RecentMentionRow> = [];
		for (let page = 0; page < MAX_RECENT_MENTION_SCAN_PAGES && filteredMentions.length < limit; page++) {
			const allMentions = await fetchMany<RecentMentionRow>(
				query.bind({
					user_id: userId,
					before_message_id: beforeMessageId,
				}),
			);
			if (allMentions.length === 0) break;
			filteredMentions.push(
				...allMentions.filter((mention) => this.matchesFilters(mention, includeEveryone, includeRole, scopedGuildId)),
			);
			beforeMessageId = allMentions[allMentions.length - 1].message_id;
			if (allMentions.length < fetchLimit) break;
		}
		return filteredMentions.slice(0, limit).map((mention) => new RecentMention(mention));
	}

	private matchesFilters(
		mention: RecentMentionRow,
		includeEveryone: boolean,
		includeRole: boolean,
		scopedGuildId: GuildID | null,
	): boolean {
		if (scopedGuildId != null && mention.guild_id !== scopedGuildId) return false;
		if (!includeEveryone && mention.is_everyone) return false;
		if (!includeRole && mention.is_role) return false;
		return true;
	}

	async createRecentMentions(mentions: Array<RecentMentionRow>): Promise<void> {
		await executeEach(
			mentions.map((mention) => RecentMentions.upsertAll(mention)),
			RECENT_MENTION_WRITE_CONCURRENCY,
		);
	}

	async deleteRecentMention(mention: RecentMention): Promise<void> {
		await deleteOneOrMany(RecentMentions.deleteByPk({user_id: mention.userId, message_id: mention.messageId}));
	}

	async deleteRecentMentions(mentions: Array<RecentMention>): Promise<void> {
		const batch = new BatchBuilder();
		for (const mention of mentions) {
			batch.addPrepared(RecentMentions.deleteByPk({user_id: mention.userId, message_id: mention.messageId}));
		}
		await batch.executeChunked(BULK_RECENT_MENTION_BATCH_QUERY_LIMIT, false);
	}

	async deleteAllRecentMentions(userId: UserID): Promise<void> {
		await deleteOneOrMany(RecentMentions.delete({where: RecentMentions.where.eq('user_id')}).bind({user_id: userId}));
	}
}
