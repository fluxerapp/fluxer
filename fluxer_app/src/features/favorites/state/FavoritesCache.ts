// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FavoriteItemWire} from '@app/features/favorites/models/FavoriteItem';
import {getProtectedIndexedDB} from '@app/features/platform/state/ProtectedWebStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';

const DB_NAME = 'FluxerFavorites';
const DB_VERSION = 1;
const STORE_NAME = 'collections';
const logger = new Logger('FavoritesCache');

interface FavoritesCacheRecord {
	userId: string;
	version: string;
	items: Array<FavoriteItemWire>;
}

let dbPromise: Promise<IDBDatabase> | null = null;

function openDB(): Promise<IDBDatabase> {
	if (dbPromise) return dbPromise;
	const indexedDB = getProtectedIndexedDB();
	if (!indexedDB) return Promise.reject(new Error('IndexedDB unavailable'));
	dbPromise = new Promise((resolve, reject) => {
		const request = indexedDB.open(DB_NAME, DB_VERSION);
		request.onerror = () => {
			dbPromise = null;
			reject(request.error ?? new Error('Failed to open the favorites cache'));
		};
		request.onsuccess = () => resolve(request.result);
		request.onupgradeneeded = () => {
			const db = request.result;
			if (!db.objectStoreNames.contains(STORE_NAME)) db.createObjectStore(STORE_NAME, {keyPath: 'userId'});
		};
	});
	return dbPromise;
}

function run<T>(mode: IDBTransactionMode, body: (store: IDBObjectStore) => IDBRequest<T>): Promise<T> {
	return openDB().then(
		(db) =>
			new Promise<T>((resolve, reject) => {
				const request = body(db.transaction([STORE_NAME], mode).objectStore(STORE_NAME));
				request.onsuccess = () => resolve(request.result);
				request.onerror = () => reject(request.error ?? new Error('Favorites cache request failed'));
			}),
	);
}

export async function readFavoritesCache(userId: string): Promise<FavoritesCacheRecord | null> {
	try {
		const record = await run<FavoritesCacheRecord | undefined>('readonly', (store) => store.get(userId));
		return record ?? null;
	} catch (error) {
		logger.warn('Failed to read the favorites cache:', error);
		return null;
	}
}

export async function writeFavoritesCache(record: FavoritesCacheRecord): Promise<void> {
	try {
		await run('readwrite', (store) => store.put(record));
	} catch (error) {
		logger.warn('Failed to write the favorites cache:', error);
	}
}

export async function clearFavoritesCache(userId: string): Promise<void> {
	try {
		await run('readwrite', (store) => store.delete(userId));
	} catch (error) {
		logger.warn('Failed to clear the favorites cache:', error);
	}
}
