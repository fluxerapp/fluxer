// SPDX-License-Identifier: AGPL-3.0-or-later

import {createGuildID, createMessageID} from '@app/api/BrandedTypes';
import type {GatewayMentionSourceEntry} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {mentionFanoutBudget, writeCost} from '@app/api/worker/tasks/MentionFanoutBudget';
import {
	AUDIENCE_ENTRY_BYTES,
	type MentionFanoutEvent,
	MentionFanoutRegistry,
} from '@app/api/worker/tasks/MentionFanoutRegistry';
import {enqueueMentionGuildRunner, Lease, LeaseLostError} from '@app/api/worker/tasks/MentionGuildRunner';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';
import type {WorkerTaskHandler, WorkerTaskHelpers} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const CHUNK_ENTRIES = 5000;
const BYTES_PER_WRITE_OP = 1024;
const JOB_BUDGET_MS = 5000;

const PayloadSchema = z.object({guildId: z.string(), messageId: z.string()});

const snapshotEntries = registerCounter(
	'fluxer_api_mention_fanout_snapshot_entries_total',
	'Members stored in bulk mention audience snapshots',
);

export async function enqueueMentionFanoutSnapshot(
	addJob: WorkerTaskHelpers['addJob'],
	event: Pick<MentionFanoutEvent, 'guildId' | 'messageId'>,
): Promise<void> {
	await addJob(
		'mentionFanoutSnapshot',
		{guildId: event.guildId.toString(), messageId: event.messageId.toString()},
		{skipLedger: true},
	);
}

async function takeSnapshot(event: MentionFanoutEvent, helpers: WorkerTaskHelpers, lease: Lease): Promise<void> {
	const {gatewayService, kvClient} = getWorkerDependencies();
	const registry = new MentionFanoutRegistry();
	const budget = mentionFanoutBudget(kvClient);
	const deadline = Date.now() + JOB_BUDGET_MS;
	const chunkEnds = [...event.chunkEnds];
	let audience = event.audience;
	let cursor = event.snapshotCursor;
	let pending: Array<GatewayMentionSourceEntry> = [];
	const flush = async () => {
		if (pending.length === 0) return;
		await budget.take(writeCost(Math.ceil((pending.length * AUDIENCE_ENTRY_BYTES) / BYTES_PER_WRITE_OP)), 'direct');
		lease.assertHeld();
		await registry.writeChunk(event.guildId, event.messageId, chunkEnds.length, pending);
		chunkEnds.push(BigInt(pending.at(-1)!.userId));
		audience += pending.length;
		snapshotEntries.inc('', pending.length);
		pending = [];
	};
	for (;;) {
		const page = await gatewayService.resolveMentionSourcesPage({
			guildId: event.guildId,
			channelId: event.channelId,
			authorId: event.authorId,
			mentionEveryone: event.mentionEveryone,
			mentionHere: event.mentionHere,
			roleIds: [...event.roleIds],
			userIds: [...event.userIds],
			limit: CHUNK_ENTRIES - pending.length,
			maxJoinedAtMs: snowflakeToDate(event.messageId).getTime(),
			...(cursor !== null && {cursor: cursor.toString()}),
		});
		pending.push(...page.mentions);
		if (pending.length >= CHUNK_ENTRIES || page.nextCursor === null) await flush();
		if (page.nextCursor === null) {
			lease.assertHeld();
			await registry.saveProgress(event, {status: 'ready', audience, chunkEnds});
			await enqueueMentionGuildRunner(helpers.addJob, event.guildId);
			return;
		}
		const next = BigInt(page.nextCursor);
		if (cursor !== null && next <= cursor) throw new Error('Gateway mention source page cursor did not advance');
		cursor = next;
		if (Date.now() > deadline) {
			await flush();
			lease.assertHeld();
			await registry.saveProgress(event, {audience, chunkEnds, snapshotCursor: cursor});
			await enqueueMentionFanoutSnapshot(helpers.addJob, event);
			return;
		}
	}
}

const mentionFanoutSnapshot: WorkerTaskHandler = async (payload, helpers) => {
	const validated = PayloadSchema.parse(payload);
	const guildId = createGuildID(BigInt(validated.guildId));
	const messageId = createMessageID(BigInt(validated.messageId));
	const {kvClient} = getWorkerDependencies();
	const lease = await Lease.acquire(kvClient, `mention_fanout:snapshot:${messageId}`);
	if (lease === null) return;
	try {
		const event = await new MentionFanoutRegistry().getEvent(guildId, messageId);
		if (event?.status === 'snapshot') await takeSnapshot(event, helpers, lease);
	} catch (error) {
		if (!(error instanceof LeaseLostError)) throw error;
		Logger.warn({guildId: guildId.toString(), messageId: messageId.toString()}, 'Bulk mention snapshot lost its lease');
	} finally {
		await lease.release();
	}
};

export default mentionFanoutSnapshot;
