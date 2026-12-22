// SPDX-License-Identifier: AGPL-3.0-or-later

import {notifyAccountEngineAccountsChanged} from '@electron/main/AccountEngineHost';
import {retainBootStateForAccounts} from '@electron/main/BootState';
import type {DesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {dropSearchDirectoriesOfRemovedAccounts} from '@electron/main/DesktopTabsSearch';
import {DESKTOP_ACCOUNT_CHANNELS} from '@fluxer/desktop_ipc/src/AccountContract';
import {DESKTOP_KNOWN_INSTANCE_CHANNELS} from '@fluxer/desktop_ipc/src/KnownInstanceContract';
import {DESKTOP_STORAGE_CHANNELS, SHELL_STORAGE_SCOPE_PREFIX} from '@fluxer/desktop_ipc/src/StorageContract';

type DesktopAppStorageIpcRoutes = Readonly<Record<string, (...args: Array<unknown>) => Promise<unknown>>>;

class ShellStorageScopeRefusedError extends Error {
	public constructor() {
		super('Shell storage scopes are only written by the main process');
		this.name = 'ShellStorageScopeRefusedError';
	}
}

function requireRendererScope(scope: unknown): unknown {
	if (typeof scope === 'string' && scope.startsWith(SHELL_STORAGE_SCOPE_PREFIX)) {
		throw new ShellStorageScopeRefusedError();
	}
	return scope;
}

function requireRendererScopedWrites(writes: unknown): unknown {
	if (Array.isArray(writes)) {
		for (const write of writes) {
			if (typeof write === 'object' && write !== null) requireRendererScope((write as {scope?: unknown}).scope);
		}
	}
	return writes;
}

function requireRendererImport(request: unknown): unknown {
	if (typeof request === 'object' && request !== null) {
		requireRendererScopedWrites((request as {entries?: unknown}).entries);
	}
	return request;
}

async function afterAccountWrite<T>(write: Promise<T>, onAccountsChanged: () => void): Promise<T> {
	const result = await write;
	onAccountsChanged();
	return result;
}

async function afterAccountRemoval<T>(
	write: Promise<T>,
	storage: DesktopAppStorage,
	onAccountsChanged: () => void,
): Promise<T> {
	const result = await afterAccountWrite(write, onAccountsChanged);
	await retainStoredAccountData(storage);
	return result;
}

export async function retainStoredAccountData(storage: DesktopAppStorage): Promise<void> {
	const status = await storage.getStoreStatus();
	if (!status.available) {
		return;
	}
	await dropSearchDirectoriesOfRemovedAccounts(storage).catch(() => undefined);
	const accounts = await storage.getAllAccounts().catch(() => null);
	if (accounts !== null) {
		await retainBootStateForAccounts(accounts.map((account) => account.storageKey));
	}
}

export function createDesktopAppStorageIpcRoutes(
	storage: DesktopAppStorage,
	onAccountsChanged: () => void = notifyAccountEngineAccountsChanged,
): DesktopAppStorageIpcRoutes {
	return Object.freeze({
		[DESKTOP_ACCOUNT_CHANNELS.getAll]: () => storage.getAllAccounts(),
		[DESKTOP_ACCOUNT_CHANNELS.get]: (storageKey: unknown) => storage.getAccount(storageKey),
		[DESKTOP_ACCOUNT_CHANNELS.upsert]: (account: unknown) =>
			afterAccountWrite(storage.upsertAccount(account), onAccountsChanged),
		[DESKTOP_ACCOUNT_CHANNELS.compareAndSwap]: (request: unknown) =>
			afterAccountWrite(storage.compareAndSwapAccount(request), onAccountsChanged),
		[DESKTOP_ACCOUNT_CHANNELS.delete]: (storageKey: unknown) =>
			afterAccountRemoval(storage.deleteAccount(storageKey), storage, onAccountsChanged),
		[DESKTOP_ACCOUNT_CHANNELS.import]: (request: unknown) =>
			afterAccountRemoval(storage.importAccounts(request), storage, onAccountsChanged),
		[DESKTOP_ACCOUNT_CHANNELS.prune]: (request: unknown) =>
			afterAccountRemoval(storage.pruneAccounts(request), storage, onAccountsChanged),
		[DESKTOP_STORAGE_CHANNELS.getStatus]: () => storage.getStoreStatus(),
		[DESKTOP_STORAGE_CHANNELS.load]: (scope: unknown) => storage.loadEntries(requireRendererScope(scope)),
		[DESKTOP_STORAGE_CHANNELS.get]: (scope: unknown, key: unknown) =>
			storage.getEntry(requireRendererScope(scope), key),
		[DESKTOP_STORAGE_CHANNELS.set]: (scope: unknown, key: unknown, value: unknown) =>
			storage.setEntry(requireRendererScope(scope), key, value),
		[DESKTOP_STORAGE_CHANNELS.delete]: (scope: unknown, key: unknown) =>
			storage.deleteEntry(requireRendererScope(scope), key),
		[DESKTOP_STORAGE_CHANNELS.clearAllForScope]: (scope: unknown) =>
			storage.clearAllForScope(requireRendererScope(scope)),
		[DESKTOP_STORAGE_CHANNELS.clearAllExcept]: (keysToKeep: unknown) => storage.clearAllExcept(keysToKeep),
		[DESKTOP_STORAGE_CHANNELS.setMany]: (writes: unknown) =>
			storage.setManyEntries(requireRendererScopedWrites(writes)),
		[DESKTOP_STORAGE_CHANNELS.import]: (request: unknown) => storage.importEntries(requireRendererImport(request)),
		[DESKTOP_STORAGE_CHANNELS.getMarker]: (key: unknown) => storage.getMarker(key),
		[DESKTOP_STORAGE_CHANNELS.setMarker]: (key: unknown, value: unknown) =>
			afterAccountWrite(storage.setMarker(key, value), onAccountsChanged),
		[DESKTOP_KNOWN_INSTANCE_CHANNELS.getAll]: () => storage.getAllKnownInstances(),
		[DESKTOP_KNOWN_INSTANCE_CHANNELS.upsert]: (instance: unknown) => storage.upsertKnownInstance(instance),
		[DESKTOP_KNOWN_INSTANCE_CHANNELS.delete]: (instanceKey: unknown) => storage.deleteKnownInstance(instanceKey),
	});
}
