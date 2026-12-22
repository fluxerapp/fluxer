// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import {LimitResolver} from '@app/features/app/utils/LimitResolverAdapter';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {
	COPY_EXPIRED_HINT_DESCRIPTOR,
	RESTORE_EXPIRED_FAILED_DESCRIPTOR,
} from '@app/features/favorites/components/FavoritesMessages';
import type {FavoriteItem, FavoriteItemWire} from '@app/features/favorites/models/FavoriteItem';
import FavoriteItems from '@app/features/favorites/state/FavoriteItems';
import {archivePathFor, fetchableFileUrl, manifestItemFor} from '@app/features/favorites/utils/FavoritesFiles';
import {openFilePicker} from '@app/features/messaging/utils/FilePickerUtils';
import {favoritesLocalCopiesKey} from '@app/features/platform/state/AppStorageKeys';
import SessionManager from '@app/features/platform/state/AuthSession';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import {ATTACHMENT_MAX_SIZE_NON_PREMIUM} from '@fluxer/constants/src/LimitConstants';
import {
	type DesktopFavoritesCopiesAPI,
	type FavoritesCopiesConfig,
	type FavoritesCopiesStatus,
	type FavoritesCopiesSyncItem,
	OFF_STATUS,
} from '@fluxer/desktop_ipc/src/FavoritesCopiesContract';
import {type I18n, i18n} from '@lingui/core';
import {computed, makeAutoObservable, reaction, runInAction} from 'mobx';

const SYNC_DELAY_MS = 1500;
const PREVIEW_CACHE_SIZE = 200;
const logger = new Logger('FavoritesCopies');

interface StoredConfig {
	enabled: boolean;
	folder: string | null;
	paused: boolean;
}

const DEFAULT_CONFIG: StoredConfig = {enabled: false, folder: null, paused: false};

export function maxUploadBytes(): number {
	return LimitResolver.resolve({key: 'max_attachment_file_size', fallback: ATTACHMENT_MAX_SIZE_NON_PREMIUM});
}

function bridge(): DesktopFavoritesCopiesAPI | null {
	return getElectronAPI()?.favoritesCopies ?? null;
}

function hasFileAgain(outcome: FavoriteItemCommands.RestoreOutcome): boolean {
	return outcome === 'restored' || outcome === 'unchanged';
}

class FavoritesCopiesState {
	config: StoredConfig = DEFAULT_CONFIG;
	status: FavoritesCopiesStatus = OFF_STATUS;
	defaultFolder: string | null = null;
	restoring: {done: number; total: number} | null = null;
	sendingIds: Set<string> = new Set();
	restoreFailedIds: Set<string> = new Set();
	private configuredFor: string | null = null;
	private syncTimer: ReturnType<typeof setTimeout> | null = null;
	private syncGeneration = 0;
	private accountGeneration = 0;
	private restoreGeneration = 0;
	private previews = new Map<string, string>();
	private started = false;

	constructor() {
		makeAutoObservable<
			this,
			| 'configuredFor'
			| 'syncTimer'
			| 'syncGeneration'
			| 'accountGeneration'
			| 'restoreGeneration'
			| 'previews'
			| 'started'
		>(
			this,
			{
				configuredFor: false,
				syncTimer: false,
				syncGeneration: false,
				accountGeneration: false,
				restoreGeneration: false,
				previews: false,
				started: false,
				localIds: computed({keepAlive: true}),
				failedIds: computed({keepAlive: true}),
				missingWithCopy: computed({keepAlive: true}),
			},
			{autoBind: true},
		);
	}

	get available(): boolean {
		return bridge() !== null;
	}

	get localIds(): ReadonlySet<string> {
		return new Set(this.status.localIds);
	}

	get failedIds(): ReadonlySet<string> {
		return new Set(this.status.failedIds);
	}

	get missingWithCopy(): Array<FavoriteItem> {
		return FavoriteItems.items.filter((item) => this.canRestore(item));
	}

	get showsStatus(): boolean {
		return this.config.enabled && this.status.state !== 'off';
	}

	get hasRestoreWork(): boolean {
		return this.missingWithCopy.length > 0 || this.restoring !== null;
	}

	hasLocalCopy(itemId: string): boolean {
		return this.localIds.has(itemId);
	}

	canRestore(item: FavoriteItem): boolean {
		return item.isUnavailable && this.hasLocalCopy(item.id) && !this.restoreFailedIds.has(item.id);
	}

	sendsFromLocalCopy(item: FavoriteItem): boolean {
		return item.copyExpired && this.hasLocalCopy(item.id) && !this.restoreFailedIds.has(item.id);
	}

	canUploadAgain(item: FavoriteItem): boolean {
		return (
			item.isUnavailable && item.kind !== 'link' && (!this.hasLocalCopy(item.id) || this.restoreFailedIds.has(item.id))
		);
	}

	isSending(itemId: string): boolean {
		return this.sendingIds.has(itemId);
	}

	sendItem(item: FavoriteItem, options: {shiftKey: boolean; autoSend?: boolean; onClose?: () => void}): void {
		if (!item.isUnavailable) {
			FavoriteItemCommands.send(item, options);
			return;
		}
		if (this.sendsFromLocalCopy(item)) {
			void this.restoreAndSend(item, options);
			return;
		}
		if (item.copyExpired) ToastCommands.error(i18n._(COPY_EXPIRED_HINT_DESCRIPTOR));
	}

	async uploadAgain(item: FavoriteItem): Promise<void> {
		const [file] = await openFilePicker({accept: item.contentType || undefined});
		if (!file) return;
		const outcome = await FavoriteItemCommands.restoreFile(
			i18n,
			item,
			{data: new Uint8Array(await file.arrayBuffer()), name: file.name, contentType: file.type},
			{maxBytes: maxUploadBytes()},
		);
		if (hasFileAgain(outcome)) runInAction(() => this.restoreFailedIds.delete(item.id));
	}

	private async restoreAndSend(
		item: FavoriteItem,
		options: {shiftKey: boolean; autoSend?: boolean; onClose?: () => void},
	): Promise<void> {
		if (this.sendingIds.has(item.id)) return;
		this.sendingIds.add(item.id);
		try {
			const outcome = await this.restore(i18n, item, true);
			const restored = FavoriteItems.get(item.id);
			if (hasFileAgain(outcome) && restored && !restored.isUnavailable) {
				FavoriteItemCommands.send(restored, options);
				return;
			}
			runInAction(() => this.restoreFailedIds.add(item.id));
			ToastCommands.error(i18n._(RESTORE_EXPIRED_FAILED_DESCRIPTOR, {name: item.name}));
		} finally {
			runInAction(() => this.sendingIds.delete(item.id));
		}
	}

	start(): void {
		const api = bridge();
		if (this.started || api === null) return;
		this.started = true;
		this.attach(api);
	}

	private attach(api: DesktopFavoritesCopiesAPI): void {
		api.onStatus((status) => runInAction(() => (this.status = status)));
		window.addEventListener('online', () => api.setOnline(true));
		window.addEventListener('offline', () => api.setOnline(false));
		reaction(
			() => SessionManager.userId,
			(userId) => void this.loadFor(userId),
			{fireImmediately: true},
		);
		reaction(
			() => [this.config.enabled, FavoriteItems.status, FavoriteItems.items, FavoriteItems.heldVersion] as const,
			([enabled, status]) => {
				if (enabled && status === 'loaded') this.scheduleSync();
			},
		);
	}

	private async loadFor(userId: string | null): Promise<void> {
		const api = bridge();
		if (api === null) return;
		this.clearPreviews();
		this.forgetAccount();
		if (userId === null) {
			await this.send({accountId: '', enabled: false, folder: null, paused: false});
			return;
		}
		const stored = AppStorage.getJSON<StoredConfig>(favoritesLocalCopiesKey(userId), DEFAULT_CONFIG) ?? DEFAULT_CONFIG;
		const defaultFolder = await api.defaultFolder(userId).catch(() => null);
		if (SessionManager.userId !== userId) return;
		runInAction(() => {
			this.config = {...DEFAULT_CONFIG, ...stored};
			this.defaultFolder = defaultFolder;
		});
		this.configuredFor = userId;
		await this.send({accountId: userId, ...this.config});
		api.setOnline(navigator.onLine);
	}

	private async send(config: FavoritesCopiesConfig): Promise<void> {
		const api = bridge();
		if (api === null) return;
		try {
			const status = await api.configure(config);
			runInAction(() => (this.status = status));
		} catch (error) {
			logger.error('Failed to configure copies on this computer:', error);
		}
	}

	private update(patch: Partial<StoredConfig>): void {
		const userId = this.configuredFor;
		if (userId === null) return;
		this.config = {...this.config, ...patch};
		AppStorage.setJSON(favoritesLocalCopiesKey(userId), this.config);
		void this.send({accountId: userId, ...this.config});
	}

	setEnabled(enabled: boolean): void {
		this.update({enabled, paused: false});
	}

	setPaused(paused: boolean): void {
		this.update({paused});
	}

	async chooseFolder(): Promise<void> {
		const folder = await bridge()?.chooseFolder();
		if (folder) this.update({folder});
	}

	async retry(): Promise<void> {
		const status = await bridge()?.retry();
		if (status) runInAction(() => (this.status = status));
	}

	openFolder(): void {
		void bridge()?.openFolder();
	}

	reveal(itemId: string): void {
		void bridge()?.reveal(itemId);
	}

	private scheduleSync(): void {
		if (this.syncTimer !== null) clearTimeout(this.syncTimer);
		this.syncTimer = setTimeout(() => {
			this.syncTimer = null;
			void this.sync();
		}, SYNC_DELAY_MS);
	}

	private async sync(): Promise<void> {
		const api = bridge();
		if (api === null || !this.config.enabled || this.configuredFor === null) return;
		const generation = ++this.syncGeneration;
		const account = this.configuredFor;
		let wires: Array<FavoriteItemWire>;
		try {
			wires = await FavoriteItemCommands.fetchAllWires();
		} catch (error) {
			logger.warn('Could not list favorites for copies on this computer:', error);
			return;
		}
		const local = this.localIds;
		const fetchUrls = await Promise.all(
			wires.map((wire) =>
				wire.kind !== 'link' && !local.has(wire.id) && wire.status !== 'unavailable'
					? fetchableFileUrl(wire).catch(() => null)
					: Promise.resolve(null),
			),
		);
		if (generation !== this.syncGeneration || account !== this.configuredFor) return;
		const items: Array<FavoritesCopiesSyncItem> = wires.map((wire, index) => {
			const path = wire.kind === 'link' ? null : archivePathFor(wire);
			return {
				item: manifestItemFor(wire, path ? {path, sha256: wire.content_hash, size: wire.size} : null),
				fetchUrl: fetchUrls[index] ?? null,
			};
		});
		api.sync(items);
	}

	async readLocal(wire: FavoriteItemWire): Promise<Uint8Array | null> {
		if (!this.hasLocalCopy(wire.id)) return null;
		const file = await bridge()?.readFile(wire.id);
		return file?.data ?? null;
	}

	async previewUrl(itemId: string): Promise<string | null> {
		const cached = this.previews.get(itemId);
		if (cached) {
			this.previews.delete(itemId);
			this.previews.set(itemId, cached);
			return cached;
		}
		if (!this.hasLocalCopy(itemId)) return null;
		const generation = this.accountGeneration;
		const file = await bridge()?.readFile(itemId);
		if (!file) return null;
		const url = URL.createObjectURL(new Blob([file.data as Uint8Array<ArrayBuffer>], {type: file.contentType}));
		if (generation !== this.accountGeneration) {
			URL.revokeObjectURL(url);
			return null;
		}
		if (this.previews.size >= PREVIEW_CACHE_SIZE) {
			const [oldestId, oldestUrl] = this.previews.entries().next().value!;
			URL.revokeObjectURL(oldestUrl);
			this.previews.delete(oldestId);
		}
		this.previews.set(itemId, url);
		return url;
	}

	async restore(i18n: I18n, item: FavoriteItem, quiet = false): Promise<FavoriteItemCommands.RestoreOutcome> {
		const file = await bridge()?.readFile(item.id);
		const outcome = file
			? await FavoriteItemCommands.restoreFile(i18n, item, file, {maxBytes: maxUploadBytes(), quiet})
			: 'failed';
		runInAction(() => {
			if (hasFileAgain(outcome)) this.restoreFailedIds.delete(item.id);
			else if (!file || outcome === 'mismatch') this.restoreFailedIds.add(item.id);
		});
		return outcome;
	}

	async restoreAll(i18n: I18n): Promise<number> {
		const queue = this.missingWithCopy;
		if (queue.length === 0 || this.restoring !== null) return 0;
		const generation = ++this.restoreGeneration;
		this.restoring = {done: 0, total: queue.length};
		let restored = 0;
		try {
			for (const item of queue) {
				if (generation !== this.restoreGeneration) break;
				const outcome = await this.restore(i18n, item, true);
				if (hasFileAgain(outcome)) restored++;
				runInAction(() => {
					if (this.restoring) this.restoring = {...this.restoring, done: this.restoring.done + 1};
				});
			}
		} finally {
			runInAction(() => {
				if (generation === this.restoreGeneration) this.restoring = null;
			});
		}
		return restored;
	}

	private forgetAccount(): void {
		this.syncGeneration++;
		this.accountGeneration++;
		this.config = DEFAULT_CONFIG;
		this.configuredFor = null;
		this.defaultFolder = null;
	}

	private clearPreviews(): void {
		for (const url of this.previews.values()) URL.revokeObjectURL(url);
		this.previews.clear();
	}

	reset(): void {
		if (this.syncTimer !== null) clearTimeout(this.syncTimer);
		this.syncTimer = null;
		this.forgetAccount();
		this.restoreGeneration++;
		this.clearPreviews();
		this.restoring = null;
		this.sendingIds = new Set();
		this.restoreFailedIds = new Set();
		this.status = OFF_STATUS;
	}
}

const FavoritesCopies = new FavoritesCopiesState();

ResettableStates.register(FavoritesCopies, () => FavoritesCopies.reset());

export default FavoritesCopies;
