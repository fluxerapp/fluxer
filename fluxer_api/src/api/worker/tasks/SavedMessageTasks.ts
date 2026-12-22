// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {FAVORITES_BACKFILL_USERS_PER_SECOND} from '@app/api/favorites/FavoritesConfig';
import {Logger} from '@app/api/Logger';
import {
	type BackfillCounts,
	backfillSavedMessagesForUser,
	summarizeBackfill,
} from '@app/api/saved_messages/SavedMessageBackfill';
import {enqueueSavedMessagesBackfillSweep} from '@app/api/saved_messages/SavedMessageJobs';
import {getSavedMessages} from '@app/api/saved_messages/SavedMessageModule';
import {indexSavedMessageItems, itemIdsOf} from '@app/api/saved_messages/SavedMessageSearch';
import {SavedMessageStore} from '@app/api/saved_messages/SavedMessageStore';
import {JOBS_STREAM_MAX_AGE_SECONDS} from '@app/api/worker/JetStreamWorkerQueue';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const SnowflakeString = z.string().regex(/^\d{1,20}$/);
const IndexPayload = z.object({
	userId: SnowflakeString,
	itemIds: z.array(SnowflakeString).max(1000),
	removeItemIds: z.array(SnowflakeString).max(1000).optional(),
});
const SweepPayload = z.object({cursor: z.string().max(32).optional()});

const SWEEP_RUN_MS = 60_000;
const SWEEP_DONE_KEY = 'saved_messages:backfill_sweep:done';

function savedMessages() {
	return getSavedMessages(getWorkerDependencies().channelService);
}

export const savedMessageIndex: WorkerTaskHandler = async (payload) => {
	const parsed = IndexPayload.parse(payload);
	await indexSavedMessageItems(
		createUserID(BigInt(parsed.userId)),
		itemIdsOf(parsed.itemIds),
		parsed.removeItemIds ?? [],
	);
};

export const savedMessagesBackfillSweep: WorkerTaskHandler = async (payload) => {
	const {kvClient} = getWorkerDependencies();
	if ((await kvClient.exists(SWEEP_DONE_KEY)) > 0) return;
	const startedAt = Date.now();
	const cursor = SweepPayload.parse(payload).cursor;
	let after: UserID | null = cursor ? createUserID(BigInt(cursor)) : null;
	const service = savedMessages();
	let counts: BackfillCounts | undefined;
	while (Date.now() - startedAt < SWEEP_RUN_MS) {
		const users = await SavedMessageStore.pageIndexUsers(after);
		if (users.length === 0) {
			await kvClient.set(SWEEP_DONE_KEY, '1', 'EX', JOBS_STREAM_MAX_AGE_SECONDS);
			Logger.info(counts ? summarizeBackfill(counts) : {}, 'Bookmark backfill sweep finished');
			return;
		}
		for (const userId of users) {
			const slot = Date.now();
			counts = await backfillSavedMessagesForUser(service, userId, {dryRun: false}, counts).catch((error) => {
				Logger.warn({error, userId: userId.toString()}, 'Bookmark backfill sweep could not bring a user in');
				return counts;
			});
			const wait = 1000 / FAVORITES_BACKFILL_USERS_PER_SECOND - (Date.now() - slot);
			if (wait > 0) await new Promise((resolve) => setTimeout(resolve, wait));
		}
		after = users.at(-1)!;
	}
	Logger.info(counts ? summarizeBackfill(counts) : {}, 'Bookmark backfill sweep continues');
	await enqueueSavedMessagesBackfillSweep(after?.toString());
};
