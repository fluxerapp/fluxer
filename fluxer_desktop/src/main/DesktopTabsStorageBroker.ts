// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChildLogger} from '@electron/common/Logger';
import {accountKeyInstance, accountRecordMatchesPlan} from '@electron/main/AccountBinding';
import {notifyAccountEngineAccountsChanged} from '@electron/main/AccountEngineHost';
import type {AccountViewRegistry} from '@electron/main/AccountViewRegistry';
import type {DesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import type {TabsViewBinding} from '@electron/main/TabsViewLookup';
import {
	DESKTOP_ACCOUNT_CHANNELS,
	type DesktopAccountCompareAndSwapRequest,
	type DesktopAccountRecord,
} from '@fluxer/desktop_ipc/src/AccountContract';
import {DESKTOP_KNOWN_INSTANCE_CHANNELS} from '@fluxer/desktop_ipc/src/KnownInstanceContract';
import {
	ACTIVE_ACCOUNT_STORAGE_KEY,
	DESKTOP_STORAGE_CHANNELS,
	type DesktopStorageEntry,
	GLOBAL_STORAGE_SCOPE,
	SHELL_STORAGE_SCOPE_PREFIX,
	SSO_PENDING_CONTEXT_STORAGE_KEY_PREFIX,
	shellTabsPrivateGlobalScope,
	TABS_GLOBAL_STORAGE_DENIED_KEYS,
	TABS_LIVE_SHARED_GLOBAL_STORAGE_KEYS,
	TABS_SHARED_GLOBAL_STORAGE_KEYS,
	UNAUTHENTICATED_STORAGE_SCOPE,
} from '@fluxer/desktop_ipc/src/StorageContract';
import {isOfficialInstanceHost} from '@fluxer/instance_bootstrap/src/OfficialInstance';

const log = createChildLogger('DesktopTabsStorageBroker');

class TabsStorageRefusedError extends Error {
	public constructor(operation: string) {
		super(`${operation} is not available to an account view in tabs mode`);
		this.name = 'TabsStorageRefusedError';
	}
}

type TabsStorageRoute = (event: Electron.IpcMainInvokeEvent, ...args: Array<unknown>) => Promise<unknown>;

type ScopeAccess = 'allowed' | 'global' | 'denied';

type GlobalKeyHome =
	| {readonly kind: 'denied'}
	| {readonly kind: 'overlay'}
	| {readonly kind: 'scope'; readonly scope: string};

const KNOWN_INSTANCE_TEXT_MAX_LENGTH = 512;
const PRIVATE_SEED_MARKER_KEY = 'fluxer:tabs:private-seeded';
const PRIVATE_SEED_MARKER_VALUE = '1';
const PRIVATE_SEED_SKIPPED_KEYS: ReadonlySet<string> = new Set(['VoiceSessionRestore', 'LocalVoiceState']);

function isPlainRecord(value: unknown): value is Record<string, unknown> {
	return typeof value === 'object' && value !== null && !Array.isArray(value);
}

function readAccountRecord(value: unknown): DesktopAccountRecord | null {
	if (!isPlainRecord(value) || typeof value.storageKey !== 'string' || !isPlainRecord(value.record)) return null;
	return value as unknown as DesktopAccountRecord;
}

function isSsoKey(key: string): boolean {
	return key.startsWith(SSO_PENDING_CONTEXT_STORAGE_KEY_PREFIX);
}

function globalKeyHome(binding: TabsViewBinding, key: string): GlobalKeyHome {
	if (TABS_GLOBAL_STORAGE_DENIED_KEYS.has(key) || key === PRIVATE_SEED_MARKER_KEY) return {kind: 'denied'};
	if (isSsoKey(key)) return {kind: 'overlay'};
	if (TABS_SHARED_GLOBAL_STORAGE_KEYS.has(key)) return {kind: 'scope', scope: GLOBAL_STORAGE_SCOPE};
	if (binding.state === 'bound' && binding.accountKey !== null) {
		return {kind: 'scope', scope: shellTabsPrivateGlobalScope(binding.accountKey)};
	}
	return {kind: 'overlay'};
}

function isPrivateSettingKey(key: string): boolean {
	return (
		key !== PRIVATE_SEED_MARKER_KEY &&
		!TABS_SHARED_GLOBAL_STORAGE_KEYS.has(key) &&
		!TABS_GLOBAL_STORAGE_DENIED_KEYS.has(key) &&
		!isSsoKey(key)
	);
}

export async function handBackPrivateSettings(
	storage: DesktopAppStorage,
	accountKey: string | null,
	accountKeys: ReadonlyArray<string>,
): Promise<void> {
	if (accountKey !== null) {
		const writes = (await storage.loadEntries(shellTabsPrivateGlobalScope(accountKey)))
			.filter((entry) => isPrivateSettingKey(entry.key))
			.map((entry) => ({scope: GLOBAL_STORAGE_SCOPE, key: entry.key, value: entry.value}));
		if (writes.length > 0) await storage.setManyEntries(writes);
	}
	const markers = [];
	for (const key of accountKeys) {
		const scope = shellTabsPrivateGlobalScope(key);
		if ((await storage.getEntry(scope, PRIVATE_SEED_MARKER_KEY)) !== null) {
			markers.push({scope, key: PRIVATE_SEED_MARKER_KEY, value: PRIVATE_SEED_MARKER_VALUE});
		}
	}
	if (markers.length > 0) await storage.setManyEntries(markers);
}

function hostOf(value: string): string | null {
	try {
		return new URL(value.includes('://') ? value : `https://${value}`).hostname.toLowerCase();
	} catch {
		return null;
	}
}

function readKnownInstanceText(value: unknown): string | null {
	return typeof value === 'string' && value.length > 0 && value.length <= KNOWN_INSTANCE_TEXT_MAX_LENGTH ? value : null;
}

function knownInstanceDomainMatchesPlan(instanceKey: string, domain: string): boolean {
	const plan = getDesktopLocalAppProtocol().findPlanForRoute(instanceKey);
	const domainHost = hostOf(domain);
	if (plan === null || domainHost === null) return false;
	const endpoints = [plan.endpoints.apiEndpoint, plan.endpoints.apiPublicEndpoint, plan.endpoints.webAppEndpoint];
	return endpoints.some((endpoint) => {
		const endpointHost = endpoint === null ? null : hostOf(endpoint);
		return endpointHost !== null && (endpointHost === domainHost || endpointHost.endsWith(`.${domainHost}`));
	});
}

export class DesktopTabsStorageBroker {
	public constructor(
		private readonly storage: DesktopAppStorage,
		private readonly registry: AccountViewRegistry,
	) {}

	public routes(): Readonly<Record<string, TabsStorageRoute>> {
		return Object.freeze({
			[DESKTOP_ACCOUNT_CHANNELS.getAll]: async (event) => {
				const binding = this.requireBinding(event);
				if (binding.accountKey === null) return [];
				const record = await this.storage.getAccount(binding.accountKey);
				return record === null ? [] : [record];
			},
			[DESKTOP_ACCOUNT_CHANNELS.get]: async (event, storageKey) => {
				const binding = this.requireBinding(event);
				if (binding.accountKey === null || storageKey !== binding.accountKey) return null;
				return this.storage.getAccount(storageKey);
			},
			[DESKTOP_ACCOUNT_CHANNELS.upsert]: async (event, value) => {
				const binding = this.requireBinding(event);
				const account = readAccountRecord(value);
				if (account === null) throw new TabsStorageRefusedError('An unreadable account write');
				if (binding.state === 'pending') {
					const outcome = await this.registry.completeSignIn(event.sender, account);
					if (outcome !== 'bound') throw new TabsStorageRefusedError(`Signing in (${outcome})`);
					return;
				}
				if (account.storageKey !== binding.accountKey) {
					this.registry.noticeSender(event.sender, 'wrong_account');
					throw new TabsStorageRefusedError('Writing another account');
				}
				this.requireRecordMatchesPlan(binding, account);
				await this.storage.upsertAccount(account);
				notifyAccountEngineAccountsChanged();
				this.registry.accountRecordChanged(account.storageKey);
			},
			[DESKTOP_ACCOUNT_CHANNELS.compareAndSwap]: async (event, value) => {
				const binding = this.requireBinding(event);
				if (!isPlainRecord(value) || binding.accountKey === null) return false;
				const request = value as unknown as DesktopAccountCompareAndSwapRequest;
				if (
					request.expected?.storageKey !== binding.accountKey ||
					request.replacement?.storageKey !== binding.accountKey
				) {
					return false;
				}
				this.requireRecordMatchesPlan(binding, request.replacement);
				const swapped = await this.storage.compareAndSwapAccount(request);
				if (swapped) {
					notifyAccountEngineAccountsChanged();
					this.registry.accountRecordChanged(binding.accountKey);
				}
				return swapped;
			},
			[DESKTOP_ACCOUNT_CHANNELS.delete]: async (event, storageKey) => {
				const binding = this.requireBinding(event);
				if (binding.accountKey === null || storageKey !== binding.accountKey) {
					throw new TabsStorageRefusedError('Deleting another account');
				}
				await this.storage.deleteAccount(storageKey);
				notifyAccountEngineAccountsChanged();
				this.registry.signOutFromView(event.sender);
			},
			[DESKTOP_ACCOUNT_CHANNELS.import]: async () => {
				throw new TabsStorageRefusedError('Importing accounts');
			},
			[DESKTOP_ACCOUNT_CHANNELS.prune]: async () => {
				throw new TabsStorageRefusedError('Pruning accounts');
			},
			[DESKTOP_STORAGE_CHANNELS.getStatus]: async (event) => {
				this.requireBinding(event);
				return this.storage.getStoreStatus();
			},
			[DESKTOP_STORAGE_CHANNELS.load]: async (event, scope) => {
				const binding = this.requireBinding(event);
				const access = await this.scopeAccess(event, binding, scope);
				if (access === 'denied') return [];
				if (access === 'allowed') return this.storage.loadEntries(scope);
				return this.loadGlobalEntries(event, binding);
			},
			[DESKTOP_STORAGE_CHANNELS.get]: async (event, scope, key) => {
				const binding = this.requireBinding(event);
				const access = await this.scopeAccess(event, binding, scope);
				if (access === 'denied' || typeof key !== 'string') return null;
				if (access === 'allowed') return this.storage.getEntry(scope, key);
				return this.readGlobalEntry(event, binding, key);
			},
			[DESKTOP_STORAGE_CHANNELS.set]: async (event, scope, key, value) => {
				const binding = this.requireBinding(event);
				const access = await this.scopeAccess(event, binding, scope);
				if (access === 'denied' || typeof key !== 'string' || typeof value !== 'string') return;
				const target = access === 'global' ? this.globalWriteScope(event, binding, key, value) : scope;
				if (target === null) return;
				await this.seedPrivateScope(binding);
				await this.storage.setEntry(target, key, value);
				this.announceSharedWrite(event, target, key);
			},
			[DESKTOP_STORAGE_CHANNELS.delete]: async (event, scope, key) => {
				const binding = this.requireBinding(event);
				const access = await this.scopeAccess(event, binding, scope);
				if (access === 'denied' || typeof key !== 'string') return;
				const target = access === 'global' ? this.globalDeleteScope(event, binding, key) : scope;
				if (target === null) return;
				await this.seedPrivateScope(binding);
				await this.storage.deleteEntry(target, key);
				this.announceSharedWrite(event, target, key);
			},
			[DESKTOP_STORAGE_CHANNELS.clearAllForScope]: async (event, scope) => {
				const binding = this.requireBinding(event);
				if ((await this.scopeAccess(event, binding, scope)) !== 'allowed') return;
				await this.storage.clearAllForScope(scope);
			},
			[DESKTOP_STORAGE_CHANNELS.clearAllExcept]: async (event, keysToKeep) => {
				const binding = this.requireBinding(event);
				if (!Array.isArray(keysToKeep)) return;
				const keep = new Set(keysToKeep.filter((key): key is string => typeof key === 'string'));
				const scopes =
					binding.accountKey === null
						? [UNAUTHENTICATED_STORAGE_SCOPE, ...(this.registry.pendingScopesFor(event.sender) ?? [])]
						: [binding.accountKey, shellTabsPrivateGlobalScope(binding.accountKey)];
				await this.seedPrivateScope(binding);
				for (const scope of scopes) {
					for (const entry of await this.storage.loadEntries(scope)) {
						if (keep.has(entry.key) || entry.key === PRIVATE_SEED_MARKER_KEY) continue;
						await this.storage.deleteEntry(scope, entry.key);
					}
				}
				this.registry.globalOverlayFor(event.sender)?.clear();
			},
			[DESKTOP_STORAGE_CHANNELS.setMany]: async (event, writes) => {
				const binding = this.requireBinding(event);
				if (!Array.isArray(writes)) return;
				const accepted: Array<unknown> = [];
				const globalTargets: Array<{readonly scope: string; readonly key: string}> = [];
				for (const write of writes) {
					if (!isPlainRecord(write) || typeof write.key !== 'string' || typeof write.value !== 'string') continue;
					const access = await this.scopeAccess(event, binding, write.scope);
					if (access === 'denied') continue;
					if (access === 'allowed') {
						accepted.push(write);
						continue;
					}
					const target = this.globalWriteScope(event, binding, write.key, write.value);
					if (target === null) continue;
					accepted.push({...write, scope: target});
					globalTargets.push({scope: target, key: write.key});
				}
				if (accepted.length === 0) return;
				await this.seedPrivateScope(binding);
				await this.storage.setManyEntries(accepted);
				for (const write of globalTargets) this.announceSharedWrite(event, write.scope, write.key);
			},
			[DESKTOP_STORAGE_CHANNELS.import]: async () => {
				throw new TabsStorageRefusedError('Importing storage');
			},
			[DESKTOP_STORAGE_CHANNELS.getMarker]: async (event, key) => {
				this.requireBinding(event);
				return this.storage.getMarker(key);
			},
			[DESKTOP_STORAGE_CHANNELS.setMarker]: async (event) => {
				this.requireBinding(event);
				log.info('Ignored a store marker write from an account view');
			},
			[DESKTOP_KNOWN_INSTANCE_CHANNELS.getAll]: async (event) => {
				const binding = this.requireBinding(event);
				const instances = await this.storage.getAllKnownInstances();
				if (binding.state === 'pending') return instances;
				return instances.filter((instance) => instance.instanceKey === binding.instanceKey);
			},
			[DESKTOP_KNOWN_INSTANCE_CHANNELS.upsert]: async (event, instance) => {
				const binding = this.requireBinding(event);
				if (!this.acceptKnownInstance(binding, instance)) {
					log.warn('Refused a known instance write that does not match a resolved instance');
					return;
				}
				await this.storage.upsertKnownInstance(instance);
			},
			[DESKTOP_KNOWN_INSTANCE_CHANNELS.delete]: async (event, instanceKey) => {
				const binding = this.requireBinding(event);
				if (binding.state === 'pending' || instanceKey !== binding.instanceKey) return;
				await this.storage.deleteKnownInstance(instanceKey);
			},
		});
	}

	private announceSharedWrite(event: Electron.IpcMainInvokeEvent, scope: unknown, key: string): void {
		if (scope !== GLOBAL_STORAGE_SCOPE || !TABS_LIVE_SHARED_GLOBAL_STORAGE_KEYS.has(key)) return;
		this.registry.notifySharedStorageChanged(event.sender, key);
	}

	private requireBinding(event: Electron.IpcMainInvokeEvent): TabsViewBinding {
		const binding = this.registry.bindingFor(event.sender);
		if (binding === null) throw new TabsStorageRefusedError('Storage');
		return binding;
	}

	private requireRecordMatchesPlan(binding: TabsViewBinding, account: unknown): void {
		const record = readAccountRecord(account);
		const plan =
			binding.instanceKey === null ? null : getDesktopLocalAppProtocol().findPlanForRoute(binding.instanceKey);
		if (record === null || plan === null || !accountRecordMatchesPlan(record, plan)) {
			throw new TabsStorageRefusedError('Saving an account whose instance does not match the one it signed in to');
		}
	}

	private async scopeAccess(
		event: Electron.IpcMainInvokeEvent,
		binding: TabsViewBinding,
		scope: unknown,
	): Promise<ScopeAccess> {
		if (typeof scope !== 'string' || scope.startsWith(SHELL_STORAGE_SCOPE_PREFIX)) return 'denied';
		if (scope === GLOBAL_STORAGE_SCOPE) return 'global';
		if (binding.state === 'bound') {
			return scope === binding.accountKey ? 'allowed' : 'denied';
		}
		if (scope === UNAUTHENTICATED_STORAGE_SCOPE) return 'allowed';
		if (binding.instanceKey === null || accountKeyInstance(scope) !== binding.instanceKey) return 'denied';
		if (this.registry.isStoredAccountKey(scope) || (await this.storage.getAccount(scope)) !== null) return 'denied';
		this.registry.pendingScopesFor(event.sender)?.add(scope);
		return 'allowed';
	}

	private acceptKnownInstance(binding: TabsViewBinding, value: unknown): boolean {
		if (!isPlainRecord(value)) return false;
		const instanceKey = readKnownInstanceText(value.instanceKey);
		const domain = readKnownInstanceText(value.domain);
		if (instanceKey === null || domain === null || readKnownInstanceText(value.displayName) === null) return false;
		if (typeof value.lastUsed !== 'number' || !Number.isFinite(value.lastUsed)) return false;
		if (binding.state === 'bound' && instanceKey !== binding.instanceKey) return false;
		if (binding.state === 'pending' && isOfficialInstanceHost(instanceKey)) return false;
		return knownInstanceDomainMatchesPlan(instanceKey, domain);
	}

	private seedPrivateScope(binding: TabsViewBinding): Promise<void> {
		if (binding.state !== 'bound' || binding.accountKey === null) return Promise.resolve();
		const accountKey = binding.accountKey;
		return this.registry.seedPrivateScopeOnce(accountKey, () =>
			this.copyGlobalIntoPrivateScope(shellTabsPrivateGlobalScope(accountKey)),
		);
	}

	private async copyGlobalIntoPrivateScope(scope: string): Promise<void> {
		const marker = await this.storage.getEntry(scope, PRIVATE_SEED_MARKER_KEY);
		const writes = (await this.storage.loadEntries(GLOBAL_STORAGE_SCOPE))
			.filter(
				(entry) =>
					isPrivateSettingKey(entry.key) &&
					!PRIVATE_SEED_SKIPPED_KEYS.has(entry.key) &&
					(marker === null || entry.updatedAt > marker.updatedAt),
			)
			.map((entry) => ({scope, key: entry.key, value: entry.value, ifAbsent: marker === null}));
		if (marker !== null && writes.length === 0) return;
		writes.push({scope, key: PRIVATE_SEED_MARKER_KEY, value: PRIVATE_SEED_MARKER_VALUE, ifAbsent: false});
		await this.storage.setManyEntries(writes);
		log.info('Copied the single window settings into an account view', {count: writes.length - 1});
	}

	private async loadGlobalEntries(
		event: Electron.IpcMainInvokeEvent,
		binding: TabsViewBinding,
	): Promise<Array<DesktopStorageEntry>> {
		const visible = (await this.storage.loadEntries(GLOBAL_STORAGE_SCOPE)).filter((entry) =>
			TABS_SHARED_GLOBAL_STORAGE_KEYS.has(entry.key),
		);
		if (binding.state === 'bound' && binding.accountKey !== null) {
			await this.seedPrivateScope(binding);
			const privateEntries = await this.storage.loadEntries(shellTabsPrivateGlobalScope(binding.accountKey));
			visible.push(...privateEntries.filter((entry) => isPrivateSettingKey(entry.key)));
			visible.push({key: ACTIVE_ACCOUNT_STORAGE_KEY, value: binding.accountKey, updatedAt: 0});
		}
		for (const [key, value] of this.registry.globalOverlayFor(event.sender) ?? []) {
			visible.push({key, value, updatedAt: 0});
		}
		return visible;
	}

	private async readGlobalEntry(
		event: Electron.IpcMainInvokeEvent,
		binding: TabsViewBinding,
		key: string,
	): Promise<DesktopStorageEntry | null> {
		if (key === ACTIVE_ACCOUNT_STORAGE_KEY) {
			return binding.accountKey === null ? null : {key, value: binding.accountKey, updatedAt: 0};
		}
		const home = globalKeyHome(binding, key);
		switch (home.kind) {
			case 'denied':
				return null;
			case 'overlay': {
				const value = this.registry.globalOverlayFor(event.sender)?.get(key);
				return value === undefined ? null : {key, value, updatedAt: 0};
			}
			case 'scope':
				await this.seedPrivateScope(binding);
				return this.storage.getEntry(home.scope, key);
		}
	}

	private globalWriteScope(
		event: Electron.IpcMainInvokeEvent,
		binding: TabsViewBinding,
		key: string,
		value: string,
	): string | null {
		const home = globalKeyHome(binding, key);
		if (home.kind === 'overlay') this.registry.globalOverlayFor(event.sender)?.set(key, value);
		return home.kind === 'scope' ? home.scope : null;
	}

	private globalDeleteScope(event: Electron.IpcMainInvokeEvent, binding: TabsViewBinding, key: string): string | null {
		const home = globalKeyHome(binding, key);
		if (home.kind === 'overlay') this.registry.globalOverlayFor(event.sender)?.delete(key);
		return home.kind === 'scope' ? home.scope : null;
	}
}
