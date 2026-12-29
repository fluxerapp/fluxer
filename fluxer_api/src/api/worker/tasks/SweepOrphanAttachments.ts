// SPDX-License-Identifier: AGPL-3.0-or-later

import {setTimeout as sleep} from 'node:timers/promises';
import {type ChannelID, channelIdToUserId, createChannelID, type MessageID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {purgeStorageObjects} from '@app/api/channel/services/message/MessageHelpers';
import {Logger} from '@app/api/Logger';
import {deleteChannelMessageSearchDocuments} from '@app/api/search/MessageSearchIndexCleanup';
import {schedulePurgeChannelMessages} from '@app/api/worker/tasks/PurgeChannelMessages';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {WorkerQueueOverflowError} from '@app/api/worker/WorkerQueueOverflowError';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import type {WorkerTaskHandler, WorkerTaskHelpers} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';
import {z} from 'zod';

const ATTACHMENTS_PREFIX = 'attachments/';
const PREFIXES_PER_CHUNK = 50;
const MAX_OBJECTS_PER_CHANNEL = 10_000;
const MESSAGE_COUNT_PAGE = 100;
const MESSAGE_COUNT_CAP = 5000;
const ORPHAN_PAUSE_MS = 250;
const NEXT_CHUNK_DELAY_MS = 1000;
const AUTO_RUN_ID = 'auto-v1';
const SWEEP_DONE_KEY = 'sweep:orphan_attachments:v1:done';
const SWEEP_CLAIM_KEY = 'sweep:orphan_attachments:v1:queued';
const SWEEP_CLAIM_TTL_SECONDS = ms('7 days') / 1000;

const TotalsSchema = z.object({
	prefixes: z.number().int().nonnegative(),
	orphans: z.number().int().nonnegative(),
	objects: z.number().int().nonnegative(),
	channelsWithMessages: z.number().int().nonnegative(),
	messages: z.number().int().nonnegative(),
	excluded: z.number().int().nonnegative(),
	skippedUserIds: z.number().int().nonnegative(),
});

const PayloadSchema = z.object({
	dry_run: z.boolean(),
	run_id: z.string().min(1),
	chunk: z.number().int().nonnegative().default(0),
	cursor: z.string().nullable().default(null),
	exclude_channel_ids: z.array(z.string().regex(/^\d{1,20}$/)).default([]),
	totals: TotalsSchema.default({
		prefixes: 0,
		orphans: 0,
		objects: 0,
		channelsWithMessages: 0,
		messages: 0,
		excluded: 0,
		skippedUserIds: 0,
	}),
});

type Payload = z.infer<typeof PayloadSchema>;
type Totals = z.infer<typeof TotalsSchema>;

function sweepJobKey(runId: string, chunk: number): string {
	return `sweep-orphan-attachments:${runId}:${chunk}`;
}

export async function queueOrphanAttachmentSweep(
	kvClient: Pick<IKVProvider, 'get' | 'setnx' | 'del'>,
	workerService: Pick<IWorkerService<WorkerTaskName>, 'addJob'>,
): Promise<void> {
	if ((await kvClient.get(SWEEP_DONE_KEY)) !== null) return;
	if (!(await kvClient.setnx(SWEEP_CLAIM_KEY, '1', SWEEP_CLAIM_TTL_SECONDS))) return;
	try {
		await workerService.addJob(
			'sweepOrphanAttachments',
			{dry_run: false, run_id: AUTO_RUN_ID},
			{jobKey: sweepJobKey(AUTO_RUN_ID, 0), skipLedger: true},
		);
	} catch (error) {
		await kvClient.del(SWEEP_CLAIM_KEY);
		if (!(error instanceof WorkerQueueOverflowError)) throw error;
		Logger.warn('Dropped the orphan attachment sweep job, jobs stream is at its limit');
	}
}

function channelIdOfPrefix(prefix: string): ChannelID | null {
	const segment = prefix.slice(ATTACHMENTS_PREFIX.length, -1);
	return /^\d{1,20}$/.test(segment) ? createChannelID(BigInt(segment)) : null;
}

async function countMessages(channelId: ChannelID): Promise<number> {
	const {channelRepository} = getWorkerDependencies();
	let count = 0;
	let before: MessageID | undefined;
	while (count < MESSAGE_COUNT_CAP) {
		const messages = await channelRepository.messages.listMessages(channelId, before, MESSAGE_COUNT_PAGE);
		count += messages.length;
		if (messages.length < MESSAGE_COUNT_PAGE) break;
		before = messages[messages.length - 1]!.id;
	}
	return count;
}

async function isOrphan(channelId: ChannelID): Promise<'orphan' | 'live' | 'user'> {
	const {channelRepository, userRepository} = getWorkerDependencies();
	if (await channelRepository.channelData.findUnique(channelId)) return 'live';
	if (await userRepository.findUnique(channelIdToUserId(channelId))) return 'user';
	return 'orphan';
}

async function sweepPrefix(
	payload: Payload,
	prefix: string,
	totals: Totals,
	logger: WorkerTaskHelpers['logger'],
): Promise<boolean> {
	const channelId = channelIdOfPrefix(prefix);
	if (channelId === null) return false;
	if (payload.exclude_channel_ids.includes(channelId.toString())) {
		totals.excluded++;
		return false;
	}
	const state = await isOrphan(channelId);
	if (state === 'user') totals.skippedUserIds++;
	if (state !== 'orphan') return false;
	const {storageService, purgeQueue, workerService} = getWorkerDependencies();
	const objects = await storageService.listObjects({
		bucket: Config.s3.buckets.cdn,
		prefix,
		maxObjects: MAX_OBJECTS_PER_CHANNEL,
	});
	const messages = await countMessages(channelId);
	totals.orphans++;
	totals.objects += objects.length;
	totals.messages += messages;
	if (messages > 0) totals.channelsWithMessages++;
	logger.info(
		{
			runId: payload.run_id,
			dryRun: payload.dry_run,
			channelId: channelId.toString(),
			objects: objects.length,
			messages,
		},
		payload.dry_run ? 'Found attachments of a deleted channel' : 'Purging attachments of a deleted channel',
	);
	if (payload.dry_run) return false;
	if (messages > 0) {
		await schedulePurgeChannelMessages(workerService, channelId);
		await deleteChannelMessageSearchDocuments(channelId, {context: {source: 'orphan_attachment_sweep'}});
	}
	await purgeStorageObjects(
		new Map(objects.map(({key}) => [key, `${Config.endpoints.media}/${key}`])),
		storageService,
		purgeQueue,
	);
	return true;
}

const sweepOrphanAttachments: WorkerTaskHandler = async (rawPayload, helpers) => {
	const payload = PayloadSchema.parse(rawPayload);
	if (await helpers.shouldCancel()) {
		helpers.logger.info({runId: payload.run_id, chunk: payload.chunk}, 'Orphan attachment sweep cancelled');
		return;
	}
	const {storageService, kvClient} = getWorkerDependencies();
	if (payload.run_id === AUTO_RUN_ID && (await kvClient.get(SWEEP_DONE_KEY)) !== null) return;
	const page = await storageService.listPrefixes({
		bucket: Config.s3.buckets.cdn,
		prefix: ATTACHMENTS_PREFIX,
		startAfter: payload.cursor ?? undefined,
		limit: PREFIXES_PER_CHUNK,
	});
	const totals = {...payload.totals};
	for (const prefix of page.prefixes) {
		totals.prefixes++;
		if (await sweepPrefix(payload, prefix, totals, helpers.logger)) await sleep(ORPHAN_PAUSE_MS);
	}
	const cursor = page.prefixes.at(-1) ?? null;
	const summary = {runId: payload.run_id, dryRun: payload.dry_run, chunk: payload.chunk, cursor, ...totals};
	if (page.truncated && cursor !== null) {
		helpers.logger.info(summary, 'Swept a chunk of attachment folders');
		const chunk = payload.chunk + 1;
		await helpers.addJob(
			'sweepOrphanAttachments',
			{...payload, chunk, cursor, totals},
			{
				jobKey: sweepJobKey(payload.run_id, chunk),
				runAt: new Date(Date.now() + NEXT_CHUNK_DELAY_MS),
				skipLedger: true,
			},
		);
		return;
	}
	if (!payload.dry_run) await kvClient.set(SWEEP_DONE_KEY, new Date().toISOString());
	helpers.logger.info(summary, 'Orphan attachment sweep finished');
};

export default sweepOrphanAttachments;
