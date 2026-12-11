// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import type {UserID} from '@app/api/BrandedTypes';
import {upsertOne} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import type {FavoriteItemRow} from '@app/api/database/types/FavoritesTypes';
import {FavoritesSurface, hasSurface, parseMediaFormats} from '@app/api/favorites/FavoriteItem';
import {keysForSource, normalizeMediaUrl} from '@app/api/favorites/FavoritesKeys';
import type {FavoritesService} from '@app/api/favorites/FavoritesService';
import {isBackfilled} from '@app/api/favorites/FavoritesStateStore';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
import {UserSettings} from '@app/api/Tables';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {create, toBinary} from '@bufbuild/protobuf';
import {decodeSyncedPreferences, encodeSyncedPreferences} from '@fluxer/schema/src/domains/user/SyncedPreferencesCodec';
import {
	type FavoriteGifEntry,
	FavoriteGifEntrySchema,
	FavoriteGifMediaFormatSchema,
	FavoriteGifSettingsSchema,
} from '@fluxer/schema/src/gen/fluxer/user/preferences/v1/pickers_pb';

const GIF_MIRROR_MAX_BYTES = 256 * 1024;
const DIFF_CONCURRENCY = 8;

export function favoriteGifEntries(encoded: string | null | undefined): Array<FavoriteGifEntry> {
	try {
		return decodeSyncedPreferences(encoded).favoriteGifs?.entries ?? [];
	} catch {
		return [];
	}
}

function gifEntryKey(entry: Pick<FavoriteGifEntry, 'url'>): string {
	return normalizeMediaUrl(entry.url);
}

export function hashGifEntries(entries: ReadonlyArray<FavoriteGifEntry>): string {
	const hash = createHash('sha256');
	for (const entry of entries) hash.update(toBinary(FavoriteGifEntrySchema, entry));
	return hash.digest('hex');
}

export function gifEntryToRowFields(entry: FavoriteGifEntry): Partial<FavoriteItemRow> {
	const media: Record<string, {src: string; proxy_src: string; width: number; height: number}> = {};
	for (const [key, format] of Object.entries(entry.media)) {
		media[key] = {src: format.src, proxy_src: format.proxySrc, width: format.width, height: format.height};
	}
	return {
		source_type: 'url',
		source_url: entry.url,
		proxy_url: entry.proxyUrl || null,
		width: entry.width || null,
		height: entry.height || null,
		content_type: entry.contentType || null,
		placeholder: entry.placeholder || null,
		media_formats: Object.keys(media).length > 0 ? JSON.stringify(media) : null,
		is_gifv: true,
		kind: 'gif',
		status: 'ready',
	};
}

function rowToGifEntry(row: FavoriteItemRow): FavoriteGifEntry {
	const entry = create(FavoriteGifEntrySchema, {
		url: row.source_url ?? '',
		proxyUrl: row.proxy_url ?? row.source_url ?? '',
		width: row.width ?? 0,
		height: row.height ?? 0,
		contentType: row.content_type ?? '',
		placeholder: row.placeholder ?? '',
	});
	for (const [key, format] of Object.entries(parseMediaFormats(row.media_formats) ?? {})) {
		entry.media[key] = create(FavoriteGifMediaFormatSchema, {
			src: format.src,
			proxySrc: format.proxy_src,
			width: format.width,
			height: format.height,
		});
	}
	return entry;
}

export interface GifDiff {
	added: Array<FavoriteGifEntry>;
	removed: Array<FavoriteGifEntry>;
}

export function diffGifEntries(
	stored: ReadonlyArray<FavoriteGifEntry>,
	next: ReadonlyArray<FavoriteGifEntry>,
	allowRemovals: boolean,
): GifDiff {
	const storedKeys = new Set(stored.map(gifEntryKey));
	const nextKeys = new Set(next.map(gifEntryKey));
	const seen = new Set<string>();
	const added: Array<FavoriteGifEntry> = [];
	for (const entry of next) {
		const key = gifEntryKey(entry);
		if (storedKeys.has(key) || seen.has(key) || !entry.url) continue;
		seen.add(key);
		added.push(entry);
	}
	const removed = allowRemovals ? stored.filter((entry) => !nextKeys.has(gifEntryKey(entry))) : [];
	return {added, removed};
}

export class FavoritesGifSync {
	constructor(
		private readonly service: FavoritesService,
		private readonly findUser: (userId: UserID) => Promise<User | null>,
		private readonly onSettingsWritten: (userId: UserID) => Promise<void>,
	) {}

	async applyDiff(user: User, diff: GifDiff, batched = false): Promise<void> {
		const count = diff.added.length;
		const baseTimeMs = Date.now();
		const created = await mapWithConcurrency(diff.added, DIFF_CONCURRENCY, (entry, index) =>
			this.favoriteEntry(user, entry, new Date(baseTimeMs - (count - index)), batched).catch((error) => {
				Logger.warn({error}, 'Failed to favorite a GIF from synced preferences');
				return false;
			}),
		);
		const deleted = await mapWithConcurrency(diff.removed, DIFF_CONCURRENCY, (entry) =>
			this.unfavoriteEntry(user, entry, batched),
		);
		if (!batched || count + diff.removed.length === 0) return;
		const itemDelta = created.filter(Boolean).length - deleted.filter(Boolean).length;
		const state = await this.service.stateStore.touchCollection(user.id, {itemDelta});
		await this.service.dispatchState(user.id, state, true);
	}

	private async unfavoriteEntry(user: User, entry: FavoriteGifEntry, batched: boolean): Promise<boolean> {
		const existing = await this.service.repository.findByKeys(user.id, keysForSource({urls: [entry.url]}));
		if (!existing || !hasSurface(existing, FavoritesSurface.GIFS)) return false;
		await this.service.unfavorite(user.id, existing.item_id, {surface: FavoritesSurface.GIFS, batched});
		return existing.surfaces === FavoritesSurface.GIFS;
	}

	async reconcile(userId: UserID, allowRemovals: boolean): Promise<void> {
		const user = await this.findUser(userId);
		if (!user) return;
		const settings = await this.service.repository.readSettings(userId);
		const current = favoriteGifEntries(settings?.synced_preferences);
		await this.applyDiff(user, diffGifEntries(await this.mirrorEntries(userId), current, allowRemovals), true);
	}

	private async favoriteEntry(
		user: User,
		entry: FavoriteGifEntry,
		favoritedAt: Date,
		batched: boolean,
	): Promise<boolean> {
		const fields = gifEntryToRowFields(entry);
		const media = parseMediaFormats(fields.media_formats);
		const result = await this.service.favorite(user, {
			source: {type: 'url', url: entry.url},
			surfaces: FavoritesSurface.GIFS,
			favoritedAt,
			batched,
			preview: {
				width: fields.width,
				height: fields.height,
				content_type: fields.content_type,
				proxy_url: fields.proxy_url,
				placeholder: fields.placeholder,
				media,
			},
		});
		return result.created;
	}

	private async mirrorEntries(userId: UserID): Promise<Array<FavoriteGifEntry>> {
		const entries: Array<FavoriteGifEntry> = [];
		let bytes = 0;
		let full = false;
		for await (const rows of this.service.repository.walkItems(userId)) {
			for (const row of rows) {
				if (!hasSurface(row, FavoritesSurface.GIFS) || !row.source_url) continue;
				const entry = rowToGifEntry(row);
				const size = toBinary(FavoriteGifEntrySchema, entry).byteLength + 4;
				if (bytes + size > GIF_MIRROR_MAX_BYTES) {
					full = true;
					break;
				}
				bytes += size;
				entries.push(entry);
			}
			if (full) break;
		}
		return entries.reverse();
	}

	async mirror(userId: UserID): Promise<boolean> {
		if (!isBackfilled(await this.service.stateStore.read(userId))) return false;
		const user = await this.findUser(userId);
		if (!user) return false;
		const entries = await this.mirrorEntries(userId);
		for (let attempt = 0; attempt < 3; attempt++) {
			const settings = await this.service.repository.readSettings(userId);
			const current = settings?.synced_preferences ?? null;
			const preferences = decodeSyncedPreferences(current);
			const existing = preferences.favoriteGifs?.entries ?? [];
			if (hashGifEntries(existing) === hashGifEntries(entries)) return false;
			preferences.favoriteGifs = create(FavoriteGifSettingsSchema, {
				entries,
				saveAsSavedMedia: preferences.favoriteGifs?.saveAsSavedMedia ?? false,
				seenFirstTimePrompt: preferences.favoriteGifs?.seenFirstTimePrompt ?? false,
			});
			const encoded = encodeSyncedPreferences(preferences);
			const latest = await this.service.repository.readSettings(userId);
			if ((latest?.synced_preferences ?? null) !== current) continue;
			await upsertOne(
				UserSettings.patchByPk(
					{user_id: userId},
					{
						synced_preferences: encoded === '' ? Db.clear() : Db.set(encoded),
						version: Db.set((latest?.version ?? 0) + 1),
					},
				),
			);
			await this.onSettingsWritten(userId);
			return true;
		}
		return false;
	}
}
