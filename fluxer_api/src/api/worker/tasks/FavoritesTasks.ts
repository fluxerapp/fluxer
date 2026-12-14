// SPDX-License-Identifier: AGPL-3.0-or-later

import {createAttachmentID, createFavoriteItemID, createUserID, type UserID} from '@app/api/BrandedTypes';
import {fetchMany, hasDatabaseQueryExecutor} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import {favoritesIsTruth, favoritesIsWritten, getFavoritesConfig} from '@app/api/favorites/FavoritesConfig';
import {favoriteGifEntries} from '@app/api/favorites/FavoritesGifSync';
import {enqueueFavoritesBackfillSweep} from '@app/api/favorites/FavoritesJobs';
import {getFavorites} from '@app/api/favorites/FavoritesModule';
import {favoritesSearchDocument} from '@app/api/favorites/FavoritesSearch';
import {FavoritesLeaseBusyError, isBackfilled} from '@app/api/favorites/FavoritesStateStore';
import {Logger} from '@app/api/Logger';
import {getFavoritesSearchService} from '@app/api/SearchFactory';
import {FavoriteMemes, UserSettings} from '@app/api/Tables';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {z} from 'zod';

const SnowflakeString = z.string().regex(/^\d{1,20}$/);
const UserPayload = z.object({userId: SnowflakeString});
const ItemPayload = z.object({userId: SnowflakeString, itemId: SnowflakeString});
const GifSyncPayload = z.object({userId: SnowflakeString, allowRemovals: z.boolean()});
const SweepPayload = z.object({cursor: z.string().max(64).optional()});
const SourcesGonePayload = z.object({attachmentIds: z.array(SnowflakeString).min(1).max(1000)});

const LEASE_RETRY_MS = 2000;
const SWEEP_PAGE = 200;
const SWEEP_RUN_MS = 60_000;
const REINDEX_CHUNK = 500;

function favorites() {
	return getFavorites(getWorkerDependencies().channelService);
}

async function retryLater(task: 'favoritesBackfillUser', userId: UserID): Promise<void> {
	const service = getWorkerDependencies().workerService;
	await service.addJob(
		task,
		{userId: userId.toString()},
		{
			jobKey: `${task}-${userId}-retry-${Math.floor(Date.now() / LEASE_RETRY_MS)}`,
			runAt: new Date(Date.now() + LEASE_RETRY_MS),
			skipLedger: true,
		},
	);
}

export const favoritesBackfillUser: WorkerTaskHandler = async (payload) => {
	if (!favoritesIsWritten()) return;
	const userId = createUserID(BigInt(UserPayload.parse(payload).userId));
	try {
		await favorites().backfill.run(userId);
	} catch (error) {
		if (error instanceof FavoritesLeaseBusyError) return retryLater('favoritesBackfillUser', userId);
		throw error;
	}
};

const MEME_USERS_FIRST = FavoriteMemes.select({columns: ['user_id'], limit: SWEEP_PAGE});
const MEME_USERS_AFTER = FavoriteMemes.select({
	columns: ['user_id'],
	where: FavoriteMemes.where.tokenGt('user_id', 'after_user_id'),
	limit: SWEEP_PAGE,
});
const MEME_USERS_FIRST_CQL = `SELECT DISTINCT user_id FROM favorite_memes LIMIT ${SWEEP_PAGE};`;
const MEME_USERS_AFTER_CQL = `SELECT DISTINCT user_id FROM favorite_memes WHERE token(user_id) > token(:after_user_id) LIMIT ${SWEEP_PAGE};`;
const SETTINGS_USERS_FIRST = UserSettings.select({columns: ['user_id', 'synced_preferences'], limit: SWEEP_PAGE});
const SETTINGS_USERS_AFTER = UserSettings.select({
	columns: ['user_id', 'synced_preferences'],
	where: UserSettings.where.tokenGt('user_id', 'after_user_id'),
	limit: SWEEP_PAGE,
});

function fetchMemeUsers(after: bigint | null): Promise<Array<{user_id: bigint}>> {
	if (hasDatabaseQueryExecutor()) {
		return fetchMany(after === null ? MEME_USERS_FIRST.bind({}) : MEME_USERS_AFTER.bind({after_user_id: after}));
	}
	return fetchMany(
		after === null ? MEME_USERS_FIRST_CQL : MEME_USERS_AFTER_CQL,
		after === null ? {} : {after_user_id: after},
	);
}

async function sweepPage(
	source: 'm' | 's',
	after: string | null,
): Promise<{users: Array<UserID>; last: string | null}> {
	if (source === 'm') {
		const rows = await fetchMemeUsers(after === null ? null : BigInt(after));
		const users = [...new Set(rows.map((row) => row.user_id.toString()))].map((id) => createUserID(BigInt(id)));
		return {users, last: rows.at(-1)?.user_id.toString() ?? null};
	}
	const rows = await fetchMany<{user_id: bigint; synced_preferences: string | null}>(
		after ? SETTINGS_USERS_AFTER.bind({after_user_id: BigInt(after)}) : SETTINGS_USERS_FIRST.bind({}),
	);
	const users = rows
		.filter((row) => favoriteGifEntries(row.synced_preferences).length > 0)
		.map((row) => createUserID(BigInt(row.user_id)));
	return {users, last: rows.at(-1)?.user_id.toString() ?? null};
}

export const favoritesBackfillSweep: WorkerTaskHandler = async (payload) => {
	await getWorkerDependencies().instanceConfigRepository.refreshFavoritesConfig();
	if (!favoritesIsWritten()) return;
	const startedAt = Date.now();
	const [sourceRaw, afterRaw] = (SweepPayload.parse(payload).cursor ?? 'm:').split(':');
	let source: 'm' | 's' = sourceRaw === 's' ? 's' : 'm';
	let after: string | null = afterRaw || null;
	const perSecond = getFavoritesConfig().backfill_users_per_second;
	const module = favorites();
	while (Date.now() - startedAt < SWEEP_RUN_MS) {
		const page = await sweepPage(source, after);
		for (const userId of page.users) {
			const slot = Date.now();
			const state = await module.service.stateStore.read(userId);
			if (!isBackfilled(state)) {
				await module.backfill.run(userId).catch((error) => {
					if (!(error instanceof FavoritesLeaseBusyError)) {
						Logger.warn({error, userId: userId.toString()}, 'Favorites backfill sweep could not bring a user in');
					}
				});
			}
			const wait = 1000 / perSecond - (Date.now() - slot);
			if (wait > 0) await new Promise((resolve) => setTimeout(resolve, wait));
		}
		if (page.last === null) {
			if (source === 's') {
				Logger.info('Favorites backfill sweep finished');
				return;
			}
			source = 's';
			after = null;
			continue;
		}
		after = page.last;
	}
	await enqueueFavoritesBackfillSweep(`${source}:${after ?? ''}`);
};

export const favoritesGifMirror: WorkerTaskHandler = async (payload) => {
	if (!favoritesIsTruth()) return;
	const userId = createUserID(BigInt(UserPayload.parse(payload).userId));
	await favorites().gifSync.mirror(userId);
};

export const favoritesApplyGifSync: WorkerTaskHandler = async (payload) => {
	if (!favoritesIsWritten()) return;
	const parsed = GifSyncPayload.parse(payload);
	await favorites().gifSync.reconcile(createUserID(BigInt(parsed.userId)), parsed.allowRemovals);
};

export const favoritesResolveItem: WorkerTaskHandler = async (payload) => {
	if (!favoritesIsWritten()) return;
	const parsed = ItemPayload.parse(payload);
	await favorites().service.resolveItem(
		createUserID(BigInt(parsed.userId)),
		createFavoriteItemID(BigInt(parsed.itemId)),
	);
};

export const favoritesReindexUser: WorkerTaskHandler = async (payload) => {
	if (!favoritesIsWritten()) return;
	const userId = createUserID(BigInt(UserPayload.parse(payload).userId));
	const search = getFavoritesSearchService();
	if (!search) return;
	await search.ready();
	const module = favorites();
	await search.deleteUserDocuments(userId.toString());
	for await (const rows of module.service.repository.walkItems(userId, REINDEX_CHUNK)) {
		await search.bulkIndexDocuments(rows.map(favoritesSearchDocument));
	}
	await module.service.stateStore.update(userId, () => ({search_dirty: Db.set(false)}));
};

export const favoritesCheckSources: WorkerTaskHandler = async (payload) => {
	const userId = createUserID(BigInt(UserPayload.parse(payload).userId));
	await favorites().service.checkSources(userId);
};

export const favoritesSourcesGone: WorkerTaskHandler = async (payload) => {
	const {attachmentIds} = SourcesGonePayload.parse(payload);
	await favorites().service.markSourcesGone(attachmentIds.map((id) => createAttachmentID(BigInt(id))));
};
