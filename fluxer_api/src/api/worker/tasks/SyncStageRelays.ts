// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {createChannelID, createGuildID} from '@app/api/BrandedTypes';
import {recordStageRelayPass} from '@app/api/stage/StageRelayMetrics';
import {runStageRelaySync} from '@app/api/stage/StageRelaySync';
import {getStageRelayClient, getStageRoomAssigner} from '@app/api/stage/StageSingletons';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';

const LOCK_KEY = 'stage:relay_sync:lock';
const LOCK_TTL_SECONDS = 30;
const STAGE_CONCURRENCY = 8;

const syncStageRelaysTask: WorkerTaskHandler = async (_payload, helpers) => {
	const assigner = getStageRoomAssigner();
	const relayClient = getStageRelayClient();
	if (!assigner || !relayClient.isConfigured()) return;
	const {kvClient, gatewayService} = getWorkerDependencies();
	const lockToken = randomUUID();
	if (!(await kvClient.acquireLock(LOCK_KEY, lockToken, LOCK_TTL_SECONDS))) {
		helpers.logger.debug('Stage relay sync already running elsewhere');
		return;
	}
	try {
		const channels = await assigner.listChannelsWithRooms();
		const outcomes = await mapWithConcurrency(channels, STAGE_CONCURRENCY, (found) =>
			runStageRelaySync({
				guildId: createGuildID(BigInt(found.guildId)),
				channelId: createChannelID(BigInt(found.channelId)),
				gatewayService,
				assigner,
				relayClient,
			}),
		);
		const synced = outcomes.filter((outcome) => outcome !== null);
		recordStageRelayPass({
			stages: synced.length,
			shards: synced.reduce((sum, outcome) => sum + outcome.shards, 0),
			listeners: synced.reduce((sum, outcome) => sum + outcome.listeners, 0),
			speakers: synced.reduce((sum, outcome) => sum + outcome.speakers, 0),
			mirrors: synced.reduce((sum, outcome) => sum + outcome.mirrors, 0),
			maxShardListeners: Math.max(0, ...synced.map((outcome) => outcome.maxShardListeners)),
		});
		const unsent = synced.filter((outcome) => !outcome.sent).length;
		if (unsent > 0) {
			helpers.logger.warn({stages: synced.length, unsent}, 'Stage relay sync could not send every stage');
		}
	} finally {
		await kvClient.releaseLock(LOCK_KEY, lockToken);
	}
};

export default syncStageRelaysTask;
