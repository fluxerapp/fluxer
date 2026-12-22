// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID} from '@app/api/BrandedTypes';
import {favoriteCopyGraceFloor} from '@app/api/favorites/FavoritesCopyDecay';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import {Logger} from '@app/api/Logger';
import {JOBS_STREAM_MAX_AGE_SECONDS} from '@app/api/worker/JetStreamWorkerQueue';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const PayloadSchema = z.object({
	chunk: z.number().int().nonnegative(),
	after: z.string().nullable().optional(),
	floor: z.iso.datetime().optional(),
});

type BackfillFavoriteCopyDecayPayload = z.infer<typeof PayloadSchema>;

function finishedFloorKey(floor: Date): string {
	return `favorite_copy_decay:done:${floor.toISOString()}`;
}

async function backfillFavoriteCopyDecayChunk(
	payload: BackfillFavoriteCopyDecayPayload,
): Promise<BackfillFavoriteCopyDecayPayload | null> {
	const {instanceConfigRepository, kvClient} = getWorkerDependencies();
	if (payload.floor && (await kvClient.exists(finishedFloorKey(new Date(payload.floor)))) > 0) {
		Logger.info({chunk: payload.chunk}, 'Favorite copy decay backfill already finished for this floor; stopping');
		return null;
	}
	const config = await instanceConfigRepository.getEffectiveAttachmentDecayConfig();
	if (!config.enabled) {
		Logger.info({chunk: payload.chunk}, 'Attachment decay off; stopping backfillFavoriteCopyDecay task');
		return null;
	}
	const floor = payload.floor ? new Date(payload.floor) : favoriteCopyGraceFloor();
	const favorites = getFavorites().service;
	const userIds = await favorites.repository.stateUsersAfter(
		payload.after ? createUserID(BigInt(payload.after)) : null,
	);
	if (userIds.length === 0) {
		await kvClient.set(finishedFloorKey(floor), '1', 'EX', JOBS_STREAM_MAX_AGE_SECONDS);
		Logger.info({chunk: payload.chunk}, 'Backfilled decay for every kept favorite copy');
		return null;
	}
	let tracked = 0;
	for (const userId of userIds) {
		for await (const page of favorites.repository.walkItems(userId))
			tracked += await favorites.trackCopies(page, floor);
	}
	Logger.info(
		{chunk: payload.chunk, users: userIds.length, tracked},
		'Backfilled decay for a chunk of favorite copies',
	);
	return {chunk: payload.chunk + 1, after: userIds.at(-1)!.toString(), floor: floor.toISOString()};
}

const backfillFavoriteCopyDecay: WorkerTaskHandler = async (payload, helpers) => {
	const next = await backfillFavoriteCopyDecayChunk(PayloadSchema.parse(payload));
	if (next === null) return;
	await helpers.addJob('backfillFavoriteCopyDecay', next, {
		jobKey: `favorite-copy-decay:${next.floor}:${next.chunk}`,
		skipLedger: true,
	});
};

export default backfillFavoriteCopyDecay;
