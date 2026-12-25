// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {type GuildID, guildIdToRoleId} from '@app/api/BrandedTypes';
import type {ChannelRepository} from '@app/api/channel/ChannelRepository';
import type {GuildUpdateLocks} from '@app/api/guild/GuildUpdateLock';
import {grantRolePermissions} from '@app/api/guild/RolePermissionGrant';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {ISnowflakeService} from '@app/api/infrastructure/ISnowflakeService';
import {Logger} from '@app/api/Logger';
import {isSoundboardEnabled} from '@app/api/voice/soundboard/SoundboardSwitch';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {WorkerQueueOverflowError} from '@app/api/worker/WorkerQueueOverflowError';
import {SOUNDBOARD_DEFAULT_PERMISSIONS} from '@fluxer/constants/src/ChannelConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';
import {z} from 'zod';

const BACKFILL_DONE_KEY = 'backfill:soundboard_permissions:done';
const BACKFILL_CLAIM_KEY = 'backfill:soundboard_permissions:queued';
const BACKFILL_STATE_KEY = 'backfill:soundboard_permissions:state';
const BACKFILL_PAGE_LOCK_KEY = 'backfill:soundboard_permissions:page';
const BACKFILL_CUTOFF_KEY = 'backfill:soundboard_permissions:cutoff';
const BACKFILL_PAGE_LOCK_TTL_SECONDS = ms('15 minutes') / 1000;
const BACKFILL_CLAIM_TTL_SECONDS = BACKFILL_PAGE_LOCK_TTL_SECONDS;
const BACKFILL_PAGE_BUSY_RETRY_MS = ms('30 seconds');
const PAGE_SIZE = 200;

const SOUNDBOARD_EVERYONE_PERMISSIONS = SOUNDBOARD_DEFAULT_PERMISSIONS;

const SnowflakeString = z.string().regex(/^\d+$/);
const JobSchema = z.object({cutoff: SnowflakeString, after: SnowflakeString.optional()});
const StateSchema = JobSchema.extend({queuedBy: z.object({after: SnowflakeString.optional()}).optional()});

type BackfillJob = z.infer<typeof JobSchema>;
type BackfillState = z.infer<typeof StateSchema>;

interface CutoffDependencies {
	kvClient: Pick<IKVProvider, 'get' | 'setnx'>;
	snowflakeService: Pick<ISnowflakeService, 'generate'>;
}

async function readState(kvClient: Pick<IKVProvider, 'get'>): Promise<BackfillState | null> {
	const raw = await kvClient.get(BACKFILL_STATE_KEY);
	return raw === null ? null : StateSchema.parse(JSON.parse(raw));
}

async function writeState(kvClient: Pick<IKVProvider, 'set'>, state: BackfillState): Promise<void> {
	await kvClient.set(BACKFILL_STATE_KEY, JSON.stringify(state));
}

async function backfillGuildSoundboardPermissions(params: {
	guildId: GuildID;
	guildRepository: GuildRepository;
	channelRepository: ChannelRepository;
	gatewayService: IGatewayService;
	locks: GuildUpdateLocks;
}): Promise<boolean> {
	const {guildId, guildRepository, channelRepository, gatewayService, locks} = params;
	const everyoneId = guildIdToRoleId(guildId);
	const everyone = await guildRepository.getRole(everyoneId, guildId);
	if (!everyone || (SOUNDBOARD_EVERYONE_PERMISSIONS & ~everyone.permissions) === 0n) return false;
	const channels = await channelRepository.channelData.listGuildChannels(guildId, 'complete');
	const denied = channels.reduce(
		(bits, channel) => bits | (channel.permissionOverwrites.get(everyoneId)?.deny ?? 0n),
		0n,
	);
	const grant = SOUNDBOARD_EVERYONE_PERMISSIONS & ~denied;
	if (grant === 0n) return false;
	const updated = await grantRolePermissions({
		guildId,
		guildRepository,
		gatewayService,
		locks,
		grant: (role) => (role.id === everyoneId ? grant : 0n),
	});
	return updated > 0;
}

function jobFor(state: BackfillState): BackfillJob {
	return state.after === undefined ? {cutoff: state.cutoff} : {cutoff: state.cutoff, after: state.after};
}

function enqueue(
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
	job: BackfillJob,
	runAt?: Date,
): Promise<unknown> {
	return workerService.addJob('backfillSoundboardPermissions', job, runAt ? {runAt} : undefined);
}

async function recordSoundboardPermissionBackfillCutoff(dependencies: CutoffDependencies): Promise<void> {
	const {kvClient, snowflakeService} = dependencies;
	if ((await kvClient.get(BACKFILL_DONE_KEY)) !== null) return;
	if ((await kvClient.get(BACKFILL_CUTOFF_KEY)) !== null) return;
	await kvClient.setnx(BACKFILL_CUTOFF_KEY, (await snowflakeService.generate()).toString());
}

async function readCutoff(dependencies: CutoffDependencies): Promise<string> {
	await recordSoundboardPermissionBackfillCutoff(dependencies);
	return SnowflakeString.parse(await dependencies.kvClient.get(BACKFILL_CUTOFF_KEY));
}

export async function queueSoundboardPermissionBackfill(
	dependencies: {
		kvClient: Pick<IKVProvider, 'get' | 'set' | 'setnx' | 'del'>;
		snowflakeService: Pick<ISnowflakeService, 'generate'>;
	},
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
): Promise<void> {
	const {kvClient} = dependencies;
	if (!(await isSoundboardEnabled())) return;
	if ((await kvClient.get(BACKFILL_DONE_KEY)) !== null) return;
	if (!(await kvClient.setnx(BACKFILL_CLAIM_KEY, '1', BACKFILL_CLAIM_TTL_SECONDS))) return;
	let state: BackfillState | null;
	try {
		if ((await kvClient.get(BACKFILL_DONE_KEY)) !== null) {
			await kvClient.del(BACKFILL_CLAIM_KEY);
			return;
		}
		state = await readState(kvClient);
		if (state === null) {
			state = {cutoff: await readCutoff(dependencies)};
			await writeState(kvClient, state);
		}
	} catch (error) {
		await kvClient.del(BACKFILL_CLAIM_KEY);
		throw error;
	}
	try {
		await enqueue(workerService, jobFor(state));
	} catch (error) {
		await kvClient.del(BACKFILL_CLAIM_KEY);
		if (!(error instanceof WorkerQueueOverflowError)) throw error;
		Logger.warn('Dropped the soundboard permission backfill job, jobs stream is at its limit');
	}
}

async function queueNextPage(
	kvClient: Pick<IKVProvider, 'set' | 'setex'>,
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
	state: BackfillState,
): Promise<void> {
	await holdClaim(kvClient);
	const next = jobFor(state);
	await enqueue(workerService, next);
	await writeState(kvClient, next);
}

function holdClaim(kvClient: Pick<IKVProvider, 'setex'>): Promise<void> {
	return kvClient.setex(BACKFILL_CLAIM_KEY, BACKFILL_CLAIM_TTL_SECONDS, '1');
}

async function backfillPage(job: BackfillJob, pageSize: number, lock: string): Promise<void> {
	const {guildRepository, channelRepository, gatewayService, cacheService, kvClient, workerService} =
		getWorkerDependencies();
	const state = await readState(kvClient);
	if (
		state !== null &&
		state.cutoff === job.cutoff &&
		state.queuedBy !== undefined &&
		state.queuedBy.after === job.after
	) {
		await queueNextPage(kvClient, workerService, state);
		return;
	}
	if (state === null || state.cutoff !== job.cutoff || state.after !== job.after) {
		Logger.info(job, 'Skipped a stale soundboard permission backfill job');
		return;
	}
	await holdClaim(kvClient);
	const cutoff = BigInt(state.cutoff);
	const page = await guildRepository.listAllGuildsPaginated(
		pageSize,
		state.after !== undefined ? (BigInt(state.after) as GuildID) : undefined,
	);
	let updated = 0;
	for (const guild of page) {
		if (guild.id >= cutoff) continue;
		if (!(await kvClient.extendLock(BACKFILL_PAGE_LOCK_KEY, lock, BACKFILL_PAGE_LOCK_TTL_SECONDS))) {
			throw new Error('Lost the soundboard permission backfill page lock');
		}
		try {
			if (
				await backfillGuildSoundboardPermissions({
					guildId: guild.id,
					guildRepository,
					channelRepository,
					gatewayService,
					locks: cacheService,
				})
			) {
				updated += 1;
			}
		} catch (error) {
			Logger.error({error, guildId: guild.id.toString()}, 'Failed to backfill soundboard permissions');
		}
	}
	Logger.info({guilds: page.length, updated}, 'Backfilled soundboard permissions for a page of guilds');
	const last = page[page.length - 1];
	if (page.length < pageSize || !last) {
		await kvClient.set(BACKFILL_DONE_KEY, new Date().toISOString());
		await kvClient.del(BACKFILL_STATE_KEY, BACKFILL_CLAIM_KEY);
		return;
	}
	const next: BackfillState = {
		cutoff: state.cutoff,
		after: last.id.toString(),
		queuedBy: job.after === undefined ? {} : {after: job.after},
	};
	await writeState(kvClient, next);
	await queueNextPage(kvClient, workerService, next);
}

async function backfillSoundboardPermissionsPage(payload: unknown, pageSize: number): Promise<void> {
	const job = JobSchema.parse(payload);
	if (!(await isSoundboardEnabled())) {
		Logger.info(job, 'Deferred a soundboard permission backfill job while the soundboard is off');
		return;
	}
	const {kvClient, workerService} = getWorkerDependencies();
	const lock = randomUUID();
	if (!(await kvClient.acquireLock(BACKFILL_PAGE_LOCK_KEY, lock, BACKFILL_PAGE_LOCK_TTL_SECONDS))) {
		await enqueue(workerService, job, new Date(Date.now() + BACKFILL_PAGE_BUSY_RETRY_MS));
		return;
	}
	try {
		await backfillPage(job, pageSize, lock);
	} finally {
		await kvClient.releaseLock(BACKFILL_PAGE_LOCK_KEY, lock);
	}
}

export const rearmSoundboardPermissionBackfill: WorkerTaskHandler = async () => {
	const dependencies = getWorkerDependencies();
	await queueSoundboardPermissionBackfill(dependencies, dependencies.workerService);
};

const backfillSoundboardPermissions: WorkerTaskHandler = (payload) =>
	backfillSoundboardPermissionsPage(payload, PAGE_SIZE);

export default backfillSoundboardPermissions;
