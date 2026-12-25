// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import {grantRolePermissions} from '@app/api/guild/RolePermissionGrant';
import {Logger} from '@app/api/Logger';
import type {GuildRole} from '@app/api/models/GuildRole';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {WorkerQueueOverflowError} from '@app/api/worker/WorkerQueueOverflowError';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';
import {z} from 'zod';

const BACKFILL_DONE_KEY = 'backfill:send_polls:done';
const BACKFILL_CLAIM_KEY = 'backfill:send_polls:queued';
const BACKFILL_CLAIM_TTL_SECONDS = ms('6 hours') / 1000;
const PAGE_SIZE = 200;

const PayloadSchema = z.object({after: z.string().regex(/^\d+$/).optional()});

function sendPollsGrant(role: GuildRole): bigint {
	return (role.permissions & Permissions.SEND_MESSAGES) !== 0n ? Permissions.SEND_POLLS : 0n;
}

export async function queueSendPollsBackfill(
	kvClient: Pick<IKVProvider, 'get' | 'setnx' | 'del'>,
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
): Promise<void> {
	if ((await kvClient.get(BACKFILL_DONE_KEY)) !== null) return;
	if (!(await kvClient.setnx(BACKFILL_CLAIM_KEY, '1', BACKFILL_CLAIM_TTL_SECONDS))) return;
	try {
		await workerService.addJob('backfillSendPolls', {});
	} catch (error) {
		await kvClient.del(BACKFILL_CLAIM_KEY);
		if (!(error instanceof WorkerQueueOverflowError)) throw error;
		Logger.warn('Dropped the send polls backfill job, jobs stream is at its limit');
	}
}

const backfillSendPolls: WorkerTaskHandler = async (payload) => {
	const {after} = PayloadSchema.parse(payload ?? {});
	const {guildRepository, gatewayService, cacheService, kvClient, workerService} = getWorkerDependencies();
	if ((await kvClient.get(BACKFILL_DONE_KEY)) !== null) return;
	const page = await guildRepository.listAllGuildsPaginated(
		PAGE_SIZE,
		after !== undefined ? (BigInt(after) as GuildID) : undefined,
	);
	let roles = 0;
	for (const guild of page) {
		try {
			roles += await grantRolePermissions({
				guildId: guild.id,
				guildRepository,
				gatewayService,
				locks: cacheService,
				grant: sendPollsGrant,
			});
		} catch (error) {
			Logger.error({error, guildId: guild.id.toString()}, 'Failed to backfill SEND_POLLS');
		}
	}
	Logger.info({guilds: page.length, roles}, 'Backfilled SEND_POLLS for a page of guilds');
	const last = page[page.length - 1];
	if (page.length < PAGE_SIZE || !last) {
		await kvClient.set(BACKFILL_DONE_KEY, new Date().toISOString());
		await kvClient.del(BACKFILL_CLAIM_KEY);
		return;
	}
	await workerService.addJob('backfillSendPolls', {after: last.id.toString()});
};

export default backfillSendPolls;
