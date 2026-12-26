// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Mod, ModAsset, ModAssetId, ModTrack} from '@app/features/mods/ModTypes';
import {getProtectedIndexedDB} from '@app/features/platform/state/ProtectedWebStorage';

const DB_NAME = 'FluxerMods';
const DB_VERSION = 2;
const MODS_STORE = 'mods';
const TRACKS_STORE = 'tracks';
const ASSETS_STORE = 'assets';
type StoreName = typeof MODS_STORE | typeof TRACKS_STORE | typeof ASSETS_STORE;
const indexedDb = getProtectedIndexedDB();

let opening: Promise<IDBDatabase> | null = null;

function openDb(): Promise<IDBDatabase> {
	opening ??= new Promise<IDBDatabase>((resolve, reject) => {
		if (!indexedDb) {
			reject(new Error('IndexedDB unavailable'));
			return;
		}
		const request = indexedDb.open(DB_NAME, DB_VERSION);
		request.onupgradeneeded = () => {
			for (const store of [MODS_STORE, TRACKS_STORE, ASSETS_STORE]) {
				if (!request.result.objectStoreNames.contains(store)) request.result.createObjectStore(store, {keyPath: 'id'});
			}
		};
		request.onsuccess = () => {
			const db = request.result;
			db.onversionchange = () => {
				db.close();
				opening = null;
			};
			resolve(db);
		};
		request.onerror = () => reject(request.error ?? new Error('Failed to open the mods database'));
	}).catch((error: unknown) => {
		opening = null;
		throw error;
	});
	return opening;
}

async function run<T>(
	store: StoreName,
	mode: IDBTransactionMode,
	work: (store: IDBObjectStore) => IDBRequest<T>,
): Promise<T> {
	const db = await openDb();
	return new Promise((resolve, reject) => {
		const transaction = db.transaction([store], mode);
		const request = work(transaction.objectStore(store));
		transaction.oncomplete = () => resolve(request.result);
		transaction.onerror = () => reject(transaction.error ?? new Error('Mods database request failed'));
		transaction.onabort = () => reject(transaction.error ?? new Error('Mods database request was aborted'));
	});
}

export const listMods = (): Promise<Array<Mod>> => run(MODS_STORE, 'readonly', (store) => store.getAll());
export const saveMod = (mod: Mod): Promise<unknown> => run(MODS_STORE, 'readwrite', (store) => store.put(mod));
export const deleteMod = (id: string): Promise<unknown> => run(MODS_STORE, 'readwrite', (store) => store.delete(id));
export const listTracks = (): Promise<Array<ModTrack>> => run(TRACKS_STORE, 'readonly', (store) => store.getAll());
export const saveTrack = (track: ModTrack): Promise<unknown> =>
	run(TRACKS_STORE, 'readwrite', (store) => store.put(track));
export const deleteTrack = (id: string): Promise<unknown> =>
	run(TRACKS_STORE, 'readwrite', (store) => store.delete(id));
export const listAssets = (): Promise<Array<ModAsset>> => run(ASSETS_STORE, 'readonly', (store) => store.getAll());
export const saveAsset = (asset: ModAsset): Promise<unknown> =>
	run(ASSETS_STORE, 'readwrite', (store) => store.put(asset));
export const deleteAsset = (id: ModAssetId): Promise<unknown> =>
	run(ASSETS_STORE, 'readwrite', (store) => store.delete(id));
