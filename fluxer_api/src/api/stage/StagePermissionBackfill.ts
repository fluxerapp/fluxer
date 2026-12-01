// SPDX-License-Identifier: AGPL-3.0-or-later

import {type GuildID, guildIdToRoleId} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import {mapGuildRoleToResponse} from '@app/api/guild/GuildModel';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {WorkerQueueOverflowError} from '@app/api/worker/WorkerQueueOverflowError';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';
import {z} from 'zod';

const BACKFILL_DONE_KEY = 'backfill:stage_request_to_speak:done';
const BACKFILL_CLAIM_KEY = 'backfill:stage_request_to_speak:queued';
const BACKFILL_CLAIM_TTL_SECONDS = ms('6 hours') / 1000;
const PAGE_SIZE = 200;

const PayloadSchema = z.object({after: z.string().regex(/^\d+$/).optional()});

export async function backfillGuildRequestToSpeak(params: {
	guildId: GuildID;
	guildRepository: GuildRepository;
	channelRepository: ChannelRepository;
	gatewayService: IGatewayService;
}): Promise<boolean> {
	const {guildId, guildRepository, channelRepository, gatewayService} = params;
	const everyoneId = guildIdToRoleId(guildId);
	const everyone = await guildRepository.getRole(everyoneId, guildId);
	if (!everyone || (everyone.permissions & Permissions.REQUEST_TO_SPEAK) !== 0n) return false;
	const channels = await channelRepository.channelData.listGuildChannels(guildId, 'complete');
	const denied = channels.some(
		(channel) => ((channel.permissionOverwrites.get(everyoneId)?.deny ?? 0n) & Permissions.REQUEST_TO_SPEAK) !== 0n,
	);
	if (denied) return false;
	const updated = await guildRepository.upsertRole({
		...everyone.toRow(),
		permissions: everyone.permissions | Permissions.REQUEST_TO_SPEAK,
	});
	await gatewayService.dispatchGuild({
		guildId,
		event: 'GUILD_ROLE_UPDATE_BULK',
		data: {roles: [mapGuildRoleToResponse(updated)]},
	});
	return true;
}

export async function queueStageRequestToSpeakBackfill(
	kvClient: Pick<IKVProvider, 'get' | 'setnx' | 'del'>,
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
): Promise<void> {
	if ((await kvClient.get(BACKFILL_DONE_KEY)) !== null) return;
	if (!(await kvClient.setnx(BACKFILL_CLAIM_KEY, '1', BACKFILL_CLAIM_TTL_SECONDS))) return;
	try {
		await workerService.addJob('backfillStageRequestToSpeak', {});
	} catch (error) {
		await kvClient.del(BACKFILL_CLAIM_KEY);
		if (!(error instanceof WorkerQueueOverflowError)) throw error;
		Logger.warn('Dropped the stage request to speak backfill job, jobs stream is at its limit');
	}
}

const backfillStageRequestToSpeak: WorkerTaskHandler = async (payload) => {
	const {after} = PayloadSchema.parse(payload ?? {});
	const {guildRepository, channelRepository, gatewayService, kvClient, workerService} = getWorkerDependencies();
	const page = await guildRepository.listAllGuildsPaginated(
		PAGE_SIZE,
		after !== undefined ? (BigInt(after) as GuildID) : undefined,
	);
	let updated = 0;
	for (const guild of page) {
		if (guild.features.has(GuildFeatures.STAGE_CHANNELS_DISABLED)) continue;
		try {
			if (await backfillGuildRequestToSpeak({guildId: guild.id, guildRepository, channelRepository, gatewayService})) {
				updated += 1;
			}
		} catch (error) {
			Logger.error({error, guildId: guild.id.toString()}, 'Failed to backfill REQUEST_TO_SPEAK');
		}
	}
	Logger.info({guilds: page.length, updated}, 'Backfilled REQUEST_TO_SPEAK for a page of guilds');
	const last = page[page.length - 1];
	if (page.length < PAGE_SIZE || !last) {
		await kvClient.set(BACKFILL_DONE_KEY, new Date().toISOString());
		await kvClient.del(BACKFILL_CLAIM_KEY);
		return;
	}
	await workerService.addJob('backfillStageRequestToSpeak', {after: last.id.toString()});
};

export default backfillStageRequestToSpeak;
