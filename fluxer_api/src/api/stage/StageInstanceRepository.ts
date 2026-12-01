// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID} from '@app/api/BrandedTypes';
import {executeConditional, fetchMany, fetchOne} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import type {StageInstanceRow} from '@app/api/database/types/StageTypes';
import {StageInstances} from '@app/api/Tables';

const FETCH_STAGE_INSTANCE_CQL = StageInstances.selectCql({
	where: [StageInstances.where.eq('guild_id'), StageInstances.where.eq('channel_id')],
	limit: 1,
});

const FETCH_GUILD_STAGE_INSTANCES_CQL = StageInstances.selectCql({
	where: StageInstances.where.eq('guild_id'),
});

export class StageInstanceRepository {
	async get(guildId: GuildID, channelId: ChannelID): Promise<StageInstanceRow | null> {
		return fetchOne<StageInstanceRow>(FETCH_STAGE_INSTANCE_CQL, {guild_id: guildId, channel_id: channelId});
	}

	async listByGuild(guildId: GuildID): Promise<Array<StageInstanceRow>> {
		return fetchMany<StageInstanceRow>(FETCH_GUILD_STAGE_INSTANCES_CQL, {guild_id: guildId});
	}

	async create(row: StageInstanceRow): Promise<boolean> {
		return executeConditional(StageInstances.insertIfNotExists(row));
	}

	async update(row: StageInstanceRow, patch: {topic: string; privacyLevel: number}): Promise<StageInstanceRow | null> {
		const applied = await executeConditional(
			StageInstances.conditionalPatchByPk(
				{guild_id: row.guild_id, channel_id: row.channel_id},
				{topic: Db.set(patch.topic), privacy_level: Db.set(patch.privacyLevel)},
				{id: row.id},
			),
		);
		return applied ? {...row, topic: patch.topic, privacy_level: patch.privacyLevel} : null;
	}

	async deleteIfId(guildId: GuildID, channelId: ChannelID, id: bigint): Promise<boolean> {
		return executeConditional(StageInstances.conditionalDeleteByPk({guild_id: guildId, channel_id: channelId}, {id}));
	}
}
