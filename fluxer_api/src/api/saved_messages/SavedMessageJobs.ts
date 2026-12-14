// SPDX-License-Identifier: AGPL-3.0-or-later

import type {SavedMessageItemID, UserID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {WorkerJobOptions} from '@pkgs/worker/src/contracts/WorkerTypes';

async function workerService() {
	const {getWorkerService} = await import('@app/api/middleware/ServiceRegistry');
	return getWorkerService();
}

function enqueue(task: WorkerTaskName, payload: Record<string, unknown>, options?: WorkerJobOptions): Promise<void> {
	return workerService()
		.then((service) => service.addJob(task, payload, options))
		.then(() => undefined);
}

function enqueueQuietly(task: WorkerTaskName, payload: Record<string, unknown>, options?: WorkerJobOptions): void {
	enqueue(task, payload, options).catch((error) => Logger.warn({error, task}, 'Failed to enqueue a bookmark job'));
}

export function enqueueSavedMessageIndex(userId: UserID, itemIds: ReadonlyArray<SavedMessageItemID>): void {
	if (itemIds.length === 0) return;
	enqueueQuietly('savedMessageIndex', {userId: userId.toString(), itemIds: itemIds.map(String)}, {skipLedger: true});
}

export function enqueueSavedMessageUnindex(userId: UserID, itemIds: ReadonlyArray<SavedMessageItemID>): void {
	if (itemIds.length === 0) return;
	enqueueQuietly(
		'savedMessageIndex',
		{userId: userId.toString(), itemIds: [], removeItemIds: itemIds.map(String)},
		{skipLedger: true},
	);
}

export function enqueueSavedMessagesBackfillSweep(cursor?: string): Promise<void> {
	return enqueue('savedMessagesBackfillSweep', cursor ? {cursor} : {}, {
		jobKey: `saved-messages-backfill-sweep-${cursor ?? 'start'}`,
		runAt: cursor ? new Date(Date.now() + 1000) : undefined,
	});
}
