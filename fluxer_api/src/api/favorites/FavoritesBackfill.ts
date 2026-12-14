// SPDX-License-Identifier: AGPL-3.0-or-later

import {createFavoriteItemID, createMemeID, type FavoriteItemID, type UserID} from '@app/api/BrandedTypes';
import {fetchMany, hasDatabaseQueryExecutor} from '@app/api/database/CassandraQueryExecution';
import {Db, type PreparedQuery} from '@app/api/database/CassandraTypes';
import type {FavoriteItemRow, FavoritesStateRow} from '@app/api/database/types/FavoritesTypes';
import type {FavoriteMemeRepository} from '@app/api/favorite_meme/FavoriteMemeRepository';
import {FavoritesSurface, kindFor} from '@app/api/favorites/FavoriteItem';
import {
	favoritesIsTruth,
	favoritesIsWritten,
	favoritesShadowsLegacy,
	getFavoritesConfig,
} from '@app/api/favorites/FavoritesConfig';
import {favoriteCopyGraceFloor} from '@app/api/favorites/FavoritesCopyDecay';
import {
	diffGifEntries,
	type FavoritesGifSync,
	favoriteGifEntries,
	gifEntryToRowFields,
	hashGifEntries,
} from '@app/api/favorites/FavoritesGifSync';
import {
	enqueueFavoritesBackfillUser,
	enqueueFavoritesGifMirror,
	enqueueFavoritesResolve,
} from '@app/api/favorites/FavoritesJobs';
import {
	compareBigInt,
	filenameFromUrl,
	keysForSource,
	legacyGifItemId,
	nameFromFilename,
	slugWords,
} from '@app/api/favorites/FavoritesKeys';
import type {FavoritesLegacyBridge} from '@app/api/favorites/FavoritesLegacy';
import {emptyItemRow, type FavoritesService} from '@app/api/favorites/FavoritesService';
import {
	currentBackfillVersion,
	FavoritesLeaseBusyError,
	isBackfilled,
	nextMode,
} from '@app/api/favorites/FavoritesStateStore';
import type {NatsGifProvider} from '@app/api/gif/NatsGifProvider';
import {Logger} from '@app/api/Logger';
import type {FavoriteMeme} from '@app/api/models/FavoriteMeme';
import type {User} from '@app/api/models/User';
import {snowflakeToDate} from '@fluxer/snowflake/src/Snowflake';

const MEME_WRITE_TIMES_CQL =
	'SELECT meme_id, WRITETIME(name) AS written_at FROM favorite_memes WHERE user_id = :user_id;';
const SETTINGS_WRITE_TIME_CQL =
	'SELECT WRITETIME(synced_preferences) AS written_at FROM user_settings WHERE user_id = :user_id;';
const INDEX_CHUNK = 500;
const WRITE_CHUNK = 256;
const CATCH_UP_ROUNDS = 3;

export interface FavoritesBackfillDeps {
	service: FavoritesService;
	gifSync: FavoritesGifSync;
	legacy: FavoritesLegacyBridge;
	favoriteMemeRepository: FavoriteMemeRepository;
	gifService: NatsGifProvider;
	findUser: (userId: UserID) => Promise<User | null>;
}

function micros(date: Date): bigint {
	return BigInt(date.getTime()) * 1000n;
}

async function memeWriteTimes(userId: UserID): Promise<Map<bigint, bigint>> {
	if (hasDatabaseQueryExecutor()) return new Map();
	const rows = await fetchMany<{meme_id: bigint; written_at: bigint | null}>(MEME_WRITE_TIMES_CQL, {user_id: userId});
	return new Map(
		rows.filter((row) => row.written_at != null).map((row) => [BigInt(row.meme_id), BigInt(row.written_at!)]),
	);
}

async function settingsWriteTime(userId: UserID): Promise<bigint | null> {
	if (hasDatabaseQueryExecutor()) return null;
	const rows = await fetchMany<{written_at: bigint | null}>(SETTINGS_WRITE_TIME_CQL, {user_id: userId});
	return rows[0]?.written_at != null ? BigInt(rows[0].written_at) : null;
}

function neverProbed(row: FavoriteItemRow): boolean {
	return (
		row.source_type === 'url' &&
		row.status === 'ready' &&
		row.kind !== 'link' &&
		row.content_type === null &&
		row.size === null &&
		row.stored_attachment_id === null
	);
}

export function memeToFavoritesRow(meme: FavoriteMeme): FavoriteItemRow {
	const itemId = createFavoriteItemID(BigInt(meme.id));
	const favoritedAt = snowflakeToDate(BigInt(meme.id));
	const row: FavoriteItemRow = {
		...emptyItemRow(meme.userId, itemId, favoritedAt),
		surfaces: FavoritesSurface.MEMES,
		status: 'ready',
		source_type: meme.gifProvider ? 'provider' : 'url',
		provider: meme.gifProvider,
		provider_slug: meme.gifSlug,
		name: meme.name,
		alt_text: meme.altText,
		tags: meme.tags,
		search_terms: slugWords(meme.gifSlug),
		filename: meme.filename,
		content_type: meme.contentType,
		content_hash: meme.contentHash,
		size: meme.size,
		width: meme.width,
		height: meme.height,
		duration: meme.duration,
		is_gifv: meme.isGifv || meme.gifProvider !== null,
		nsfw: meme.nsfw === true,
		placeholder: meme.placeholder,
		media_formats: meme.mediaFormats ? JSON.stringify(meme.mediaFormats) : null,
		stored_attachment_id: meme.attachmentId,
		stored_filename: meme.filename,
		stored_size: meme.size,
	};
	row.kind = kindFor({contentType: row.content_type, isGifv: row.is_gifv, provider: row.provider});
	row.dedupe_keys = new Set(
		keysForSource({provider: meme.gifProvider, slug: meme.gifSlug, contentHash: meme.contentHash}),
	);
	return row;
}

export class FavoritesBackfillRunner {
	constructor(private readonly deps: FavoritesBackfillDeps) {}

	private get service() {
		return this.deps.service;
	}

	async ensureReady(userId: UserID): Promise<FavoritesStateRow> {
		const existing = await this.service.repository.getState(userId);
		if (existing && (isBackfilled(existing) || !favoritesIsWritten())) return existing;
		if (!favoritesIsWritten()) return this.service.stateStore.read(userId);
		const [memeCount, settings] = await Promise.all([
			this.deps.favoriteMemeRepository.count(userId),
			this.service.repository.readSettings(userId),
		]);
		const legacyCount = memeCount + favoriteGifEntries(settings?.synced_preferences).length;
		if (legacyCount === 0 && existing === null) {
			return (await this.service.stateStore.createBackfilled(userId)) ?? this.ensureReady(userId);
		}
		if (legacyCount <= getFavoritesConfig().inline_backfill_limit) {
			try {
				return await this.run(userId);
			} catch (error) {
				if (!(error instanceof FavoritesLeaseBusyError)) throw error;
				return this.service.stateStore.read(userId);
			}
		}
		await enqueueFavoritesBackfillUser(userId);
		return existing ?? this.service.stateStore.read(userId);
	}

	async run(userId: UserID): Promise<FavoritesStateRow> {
		let consumedHash: string | null = null;
		let consumed: ReturnType<typeof favoriteGifEntries> = [];
		let consumedMemes: Array<FavoriteMeme> = [];
		let unprobed: Array<FavoriteItemID> = [];
		const finished = await this.service.stateStore.withLease(userId, async (lease) => {
			const state = await this.service.stateStore.read(userId);
			if (isBackfilled(state)) return state;
			const [memes, writeTimes, settings, blobWrittenAt] = await Promise.all([
				this.deps.favoriteMemeRepository.findByUserId(userId),
				memeWriteTimes(userId),
				this.service.repository.readSettings(userId),
				settingsWriteTime(userId),
			]);
			const held = new Map<FavoriteItemID, FavoriteItemRow>();
			for await (const rows of this.service.repository.walkItems(userId)) {
				for (const row of rows) held.set(row.item_id, row);
			}
			const keyIndex = await this.service.repository.keyIndex(userId, held.values());
			const findExisting = (keys: Iterable<string>): FavoriteItemRow | null => {
				for (const key of keys) {
					const itemId = keyIndex.get(key);
					const row = itemId === undefined ? undefined : held.get(itemId);
					if (row) return row;
				}
				return null;
			};
			consumedMemes = memes;
			consumed = favoriteGifEntries(settings?.synced_preferences);
			consumedHash = hashGifEntries(consumed);
			const blobMicros = blobWrittenAt ?? micros(new Date());
			const byKey = new Map<string, FavoriteItemRow>();
			const writeAt = new Map<FavoriteItemID, bigint>();
			const fresh: Array<FavoriteItemRow> = [];
			const wanted = new Map<FavoriteItemID, number>();
			const want = (row: FavoriteItemRow, surface: number) => {
				wanted.set(row.item_id, (wanted.get(row.item_id) ?? 0) | surface);
			};
			for (const meme of memes) {
				const row = memeToFavoritesRow(meme);
				const existing = findExisting(row.dedupe_keys!);
				if (existing) {
					want(existing, FavoritesSurface.MEMES);
					continue;
				}
				fresh.push(row);
				writeAt.set(row.item_id, writeTimes.get(BigInt(meme.id)) ?? micros(row.favorited_at));
				for (const key of row.dedupe_keys!) byKey.set(key, row);
			}
			for (const [index, entry] of consumed.entries()) {
				if (!entry.url) continue;
				const slug = this.deps.gifService.extractSlugFromUrl(entry.url)?.trim() || null;
				const keys = keysForSource({
					provider: slug ? this.deps.gifService.meta.name : null,
					slug,
					urls: [entry.url],
				});
				const inMemory = keys.map((key) => byKey.get(key)).find((row) => row !== undefined);
				if (inMemory) {
					inMemory.surfaces |= FavoritesSurface.GIFS;
					for (const key of keys) {
						inMemory.dedupe_keys!.add(key);
						byKey.set(key, inMemory);
					}
					const current = writeAt.get(inMemory.item_id) ?? blobMicros;
					writeAt.set(inMemory.item_id, compareBigInt(current, blobMicros) >= 0 ? current : blobMicros);
					continue;
				}
				const existing = findExisting(keys);
				if (existing) {
					want(existing, FavoritesSurface.GIFS);
					continue;
				}
				const writtenAtMs = Number(blobMicros / 1000n);
				const itemId = legacyGifItemId(userId, writtenAtMs, index, consumed.length, entry.url);
				const words = slug ? slugWords(slug) : [];
				const row: FavoriteItemRow = {
					...emptyItemRow(userId, itemId, snowflakeToDate(BigInt(itemId))),
					...gifEntryToRowFields(entry),
					surfaces: FavoritesSurface.GIFS,
					status: slug || entry.contentType ? 'ready' : 'resolving',
					source_type: slug ? 'provider' : 'url',
					provider: slug ? this.deps.gifService.meta.name : null,
					provider_slug: slug,
					name: (words.length > 0 ? words.join(' ') : nameFromFilename(filenameFromUrl(entry.url))) ?? 'GIF',
					search_terms: words,
					dedupe_keys: new Set(keys),
				};
				fresh.push(row);
				writeAt.set(row.item_id, blobMicros);
				for (const key of keys) byKey.set(key, row);
			}
			const reconcile = state.backfill_version !== null && favoritesShadowsLegacy();
			const queries: Array<PreparedQuery> = [];
			const gone: Array<FavoriteItemRow> = [];
			for (const row of held.values()) {
				const surfaces = wanted.get(row.item_id) ?? 0;
				const next = reconcile ? surfaces : row.surfaces | surfaces;
				if (reconcile && next === 0) {
					gone.push(row);
				} else if (next !== row.surfaces) {
					queries.push(this.service.repository.patchItemQuery(userId, row.item_id, {surfaces: Db.set(next)}));
				}
			}
			for (const row of fresh) {
				const at = writeAt.get(row.item_id)!;
				queries.push(...this.service.repository.itemWrites(row, [...row.dedupe_keys!], at));
				if (row.stored_attachment_id !== null && row.stored_filename) {
					queries.push(
						...this.service.repository.storedFileWrites(
							{
								user_id: userId,
								item_id: row.item_id,
								attachment_id: row.stored_attachment_id,
								filename: row.stored_filename,
							},
							at,
						),
					);
				}
			}
			for (let i = 0; i < queries.length; i += WRITE_CHUNK) {
				await lease.assertHeld();
				await this.service.repository.writeMany(queries.slice(i, i + WRITE_CHUNK));
			}
			await this.service.trackCopies(fresh, favoriteCopyGraceFloor());
			for (const row of gone) {
				await lease.assertHeld();
				await this.service.repository.deleteItem(row);
			}
			this.service.unindex(gone);
			for (let i = 0; i < fresh.length; i += INDEX_CHUNK) {
				await this.service.indexMany(fresh.slice(i, i + INDEX_CHUNK)).catch((error) => {
					Logger.warn({error, userId: userId.toString()}, 'Favorites backfill could not index, marking for a reindex');
				});
			}
			const removed = new Set(gone.map((row) => row.item_id));
			unprobed = [...fresh, ...held.values()]
				.filter((row) => !removed.has(row.item_id) && (row.status === 'resolving' || neverProbed(row)))
				.map((row) => row.item_id);
			const added = fresh.filter((row) => !held.has(row.item_id)).length;
			const version = await this.service.newVersion();
			return lease.finish((current) => {
				const count = (current.item_count ?? 0n) + BigInt(added - gone.length);
				const itemCount = count < 0n ? 0n : count;
				return {
					backfill_version: Db.set(currentBackfillVersion()),
					backfilled_at: Db.set(new Date()),
					item_count: Db.set(itemCount),
					mode: Db.set(nextMode(itemCount, current.mode)),
					collection_version: Db.set(version),
					gif_mirror_hash: Db.set(consumedHash),
				};
			});
		});
		for (const itemId of unprobed) enqueueFavoritesResolve(userId, itemId);
		await this.catchUpMemeChanges(userId, consumedMemes);
		await this.catchUpGifChanges(userId, consumed, consumedHash);
		if (favoritesIsTruth()) enqueueFavoritesGifMirror(userId);
		await this.service.dispatchState(userId, finished, true);
		return finished;
	}

	private async catchUpMemeChanges(userId: UserID, consumed: ReadonlyArray<FavoriteMeme>): Promise<void> {
		if (!favoritesShadowsLegacy()) return;
		let known = new Set(consumed.map((meme) => meme.id));
		for (let round = 0; round < CATCH_UP_ROUNDS; round++) {
			const memes = await this.deps.favoriteMemeRepository.findByUserId(userId);
			const current = new Set(memes.map((meme) => meme.id));
			const added = memes.filter((meme) => !known.has(meme.id));
			const removed = [...known].filter((memeId) => !current.has(memeId));
			if (added.length === 0 && removed.length === 0) return;
			for (const meme of added) await this.deps.legacy.mirrorCreated(meme);
			for (const memeId of removed) await this.deps.legacy.mirrorDeleted(userId, createMemeID(BigInt(memeId)));
			known = current;
		}
	}

	private async catchUpGifChanges(
		userId: UserID,
		consumed: ReturnType<typeof favoriteGifEntries>,
		consumedHash: string | null,
	): Promise<void> {
		if (consumedHash === null) return;
		for (let round = 0; round < CATCH_UP_ROUNDS; round++) {
			const settings = await this.service.repository.readSettings(userId);
			const current = favoriteGifEntries(settings?.synced_preferences);
			if (hashGifEntries(current) === consumedHash) return;
			const user = await this.deps.findUser(userId);
			if (!user) return;
			await this.deps.gifSync.applyDiff(user, diffGifEntries(consumed, current, true));
			consumed = current;
			consumedHash = hashGifEntries(current);
		}
	}
}
