// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChannelID, createGuildID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import {
	backfillThreadSearch as backfillGuildThreadSearch,
	reconcileThreadSearch as reconcileParentThreadSearch,
	syncThreadSearchDocument as syncDocument,
} from '@app/api/search/thread/ThreadSearchService';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const SnowflakeString = z.string().regex(/^\d{1,20}$/);
const ThreadPayload = z.object({threadId: SnowflakeString});
const GuildPayload = z.object({guildId: SnowflakeString});
const ParentPayload = z.object({guildId: SnowflakeString, parentId: SnowflakeString});

export const syncThreadSearchDocument: WorkerTaskHandler = async (payload) => {
	const threadId = createChannelID(BigInt(ThreadPayload.parse(payload).threadId));
	await syncDocument(getWorkerDependencies().channelRepository, threadId);
};

export const backfillThreadSearch: WorkerTaskHandler = async (payload) => {
	const validated = GuildPayload.parse(payload);
	const guildId = createGuildID(BigInt(validated.guildId));

	const {channelRepository} = getWorkerDependencies();
	if ((await channelRepository.threads.getGuildMarker(guildId))?.search_backfilled_at) return;
	const indexed = await backfillGuildThreadSearch(channelRepository, guildId);
	Logger.info({guildId: guildId.toString(), indexed}, 'Backfilled thread search index');
};

export const reconcileThreadSearch: WorkerTaskHandler = async (payload) => {
	const validated = ParentPayload.parse(payload);
	const guildId = createGuildID(BigInt(validated.guildId));
	const parentId = createChannelID(BigInt(validated.parentId));
	const indexed = await reconcileParentThreadSearch(getWorkerDependencies().channelRepository, guildId, parentId);
	if (indexed > 0) {
		Logger.info(
			{guildId: validated.guildId, parentId: validated.parentId, indexed},
			'Reindexed missing thread search documents',
		);
	}
};
