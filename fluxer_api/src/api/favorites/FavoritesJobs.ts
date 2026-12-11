// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FavoriteItemID, UserID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {WorkerJobOptions} from '@pkgs/worker/src/contracts/WorkerTypes';

const GIF_MIRROR_DEBOUNCE_MS = 1000;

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
	enqueue(task, payload, options).catch((error) => Logger.warn({error, task}, 'Failed to enqueue a favorites job'));
}

function debounced(prefix: string, userId: UserID, windowMs: number): WorkerJobOptions {
	const window = Math.floor(Date.now() / windowMs);
	return {
		jobKey: `${prefix}-${userId}-${window}`,
		runAt: new Date((window + 1) * windowMs),
		skipLedger: true,
	};
}

export function enqueueFavoritesBackfillUser(userId: UserID, delayMs = 0): Promise<void> {
	return enqueue(
		'favoritesBackfillUser',
		{userId: userId.toString()},
		{
			jobKey: `favorites-backfill-${userId}`,
			skipLedger: true,
			...(delayMs > 0 && {runAt: new Date(Date.now() + delayMs)}),
		},
	);
}

export function enqueueFavoritesBackfillSweep(cursor?: string): Promise<void> {
	return enqueue('favoritesBackfillSweep', cursor ? {cursor} : {}, {
		jobKey: `favorites-backfill-sweep-${cursor ?? 'start'}`,
		runAt: cursor ? new Date(Date.now() + 1000) : undefined,
	});
}

export function enqueueFavoritesGifMirror(userId: UserID): void {
	enqueueQuietly(
		'favoritesGifMirror',
		{userId: userId.toString()},
		debounced('favorites-gif-mirror', userId, GIF_MIRROR_DEBOUNCE_MS),
	);
}

export function enqueueFavoritesGifSync(userId: UserID, allowRemovals: boolean): Promise<void> {
	return enqueue(
		'favoritesApplyGifSync',
		{userId: userId.toString(), allowRemovals},
		{jobKey: `favorites-gifsync-${userId}`, skipLedger: true},
	);
}

export function enqueueFavoritesReindex(userId: UserID): void {
	enqueueQuietly(
		'favoritesReindexUser',
		{userId: userId.toString()},
		{jobKey: `favorites-reindex-${userId}`, skipLedger: true},
	);
}

export function enqueueFavoritesResolve(userId: UserID, itemId: FavoriteItemID): void {
	enqueueQuietly(
		'favoritesResolveItem',
		{userId: userId.toString(), itemId: itemId.toString()},
		{jobKey: `favorites-resolve-${itemId}`, skipLedger: true},
	);
}
