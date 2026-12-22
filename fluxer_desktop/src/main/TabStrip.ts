// SPDX-License-Identifier: AGPL-3.0-or-later

import {getTabsFeaturesSetting} from '@electron/common/DesktopConfig';
import type {DownloadEntryEvent} from '@electron/common/Types';
import {railDirection, railTheme} from '@electron/main/AccountRail';
import {getNativeLocale, t} from '@electron/main/MainI18n';
import {closeWindowFromUser, getActiveUseNativeTitleBar} from '@electron/main/Window';
import {
	DESKTOP_STRIP_BLOB_MAX_BYTES,
	DESKTOP_STRIP_CHANNELS,
	DESKTOP_STRIP_MIRROR_MAX_BYTES,
	DESKTOP_TAB_COMMANDS,
	DESKTOP_TAB_DESCRIPTOR_LIMITS,
	DESKTOP_TABS_MAX_GLOBAL_TABS,
	type DesktopStripAccount,
	type DesktopStripAccountFocus,
	type DesktopStripCommand,
	type DesktopStripDescriptors,
	type DesktopStripDownloadAction,
	type DesktopStripFront,
	type DesktopStripLegacy,
	type DesktopStripLoadResult,
	type DesktopStripShowRequest,
	type DesktopStripState,
	type DesktopStripTabRoute,
	type DesktopStripTabShown,
	type DesktopTabCommand,
	type DesktopTabDescriptor,
	type DesktopTabDescriptorBatch,
	type DesktopTabsRouteCause,
	type DesktopTabsSplitArea,
	type DesktopTabsSplitPair,
	type DesktopTabsTabList,
	type DesktopTabsTabListEntry,
	type DesktopTabsTabRoute,
	isDesktopTabsNewTabTarget,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {ipcMain} from 'electron';

const ICON_KIND_PATTERN = /^[a-z0-9_]+$/u;
const ICON_DATA_URL_PREFIX = 'data:image/';
const SPLIT_RATIO_MIN = 0.1;
const SPLIT_RATIO_MAX = 0.9;
const DOWNLOAD_ACTIONS: ReadonlySet<string> = new Set(['cancel', 'open', 'reveal', 'dismiss', 'clear']);
const TAB_COMMANDS: ReadonlySet<string> = new Set(DESKTOP_TAB_COMMANDS);
const ROUTE_CAUSES: ReadonlySet<string> = new Set(['expected', 'pop', 'push']);

function readId(value: unknown): string | null {
	return typeof value === 'string' && value.length > 0 && value.length <= DESKTOP_TAB_DESCRIPTOR_LIMITS.idMaxLength
		? value
		: null;
}

function readRoute(value: unknown): string | null {
	return typeof value === 'string' &&
		value.startsWith('/') &&
		!value.startsWith('//') &&
		value.length <= DESKTOP_TAB_DESCRIPTOR_LIMITS.routeMaxLength
		? value
		: null;
}

function readSplitPair(value: unknown): DesktopTabsSplitPair | null | undefined {
	if (value === null) return null;
	if (typeof value !== 'object') return undefined;
	const record = value as Record<string, unknown>;
	const rightTabId = readId(record.rightTabId);
	const rightRoute = readRoute(record.rightRoute);
	if (
		rightTabId === null ||
		rightRoute === null ||
		typeof record.ratio !== 'number' ||
		!Number.isFinite(record.ratio) ||
		(record.focus !== 'left' && record.focus !== 'right')
	) {
		return undefined;
	}
	const ratio = Math.max(SPLIT_RATIO_MIN, Math.min(SPLIT_RATIO_MAX, record.ratio));
	return {rightTabId, rightRoute, ratio, focus: record.focus};
}

function readStripShowRequest(value: unknown): DesktopStripShowRequest | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	const accountRef = readId(record.accountRef);
	const tabId = readId(record.tabId);
	const route = readRoute(record.route);
	const split = readSplitPair(record.split);
	const focus = readCount(record.focus);
	if (accountRef === null || tabId === null || route === null || split === undefined || focus === null) return null;
	return {accountRef, tabId, route, split, focus, adopt: record.adopt === true};
}

export function readTabRoute(value: unknown): DesktopTabsTabRoute | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	const tabId = readId(record.tabId);
	const path = readRoute(record.path);
	if (tabId === null || path === null || typeof record.cause !== 'string' || !ROUTE_CAUSES.has(record.cause)) {
		return null;
	}
	return {tabId, path, cause: record.cause as DesktopTabsRouteCause};
}

function readCount(value: unknown): number | null {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= 0 ? value : null;
}

function readIconKind(value: unknown): string | null {
	return typeof value === 'string' &&
		value.length <= DESKTOP_TAB_DESCRIPTOR_LIMITS.iconKindMaxLength &&
		ICON_KIND_PATTERN.test(value)
		? value
		: null;
}

function readDescriptor(value: unknown): DesktopTabDescriptor | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	const tabId = readId(record.tabId);
	const mentions = readCount(record.mentions);
	const iconKind = readIconKind(record.iconKind);
	const badgeKind = record.badgeKind === undefined ? undefined : readIconKind(record.badgeKind);
	const iconName = record.iconName;
	const iconUrl = record.iconUrl;
	if (
		tabId === null ||
		mentions === null ||
		typeof record.label !== 'string' ||
		record.label.length > DESKTOP_TAB_DESCRIPTOR_LIMITS.labelMaxLength ||
		iconKind === null ||
		badgeKind === null ||
		(iconName !== undefined &&
			(typeof iconName !== 'string' || iconName.length > DESKTOP_TAB_DESCRIPTOR_LIMITS.labelMaxLength)) ||
		(iconUrl !== null &&
			(typeof iconUrl !== 'string' ||
				!iconUrl.startsWith(ICON_DATA_URL_PREFIX) ||
				iconUrl.length > DESKTOP_TAB_DESCRIPTOR_LIMITS.iconUrlMaxLength)) ||
		typeof record.unread !== 'boolean' ||
		typeof record.conversation !== 'boolean' ||
		(record.voiceSince !== null && (typeof record.voiceSince !== 'number' || !Number.isFinite(record.voiceSince)))
	) {
		return null;
	}
	return {
		tabId,
		label: record.label,
		iconKind,
		iconUrl: iconUrl as string | null,
		...(iconName === undefined ? {} : {iconName}),
		...(badgeKind === undefined ? {} : {badgeKind}),
		mentions,
		unread: record.unread,
		voiceSince: record.voiceSince as number | null,
		conversation: record.conversation,
	};
}

function readSplitSide(value: unknown): DesktopTabsSplitPair['focus'] | null {
	return value === 'left' || value === 'right' ? value : null;
}

function readFraction(value: unknown): number | null {
	return typeof value === 'number' && Number.isFinite(value) && value >= 0 && value <= 1 ? value : null;
}

function readSplitArea(value: unknown): DesktopTabsSplitArea | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	const left = readFraction(record.left);
	const top = readFraction(record.top);
	const right = readFraction(record.right);
	const bottom = readFraction(record.bottom);
	if (left === null || top === null || right === null || bottom === null || left >= right || top >= bottom) return null;
	return {left, top, right, bottom};
}

export function readTabDescriptorBatch(value: unknown): DesktopTabDescriptorBatch | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (
		!Array.isArray(record.tabs) ||
		record.tabs.length > DESKTOP_TAB_DESCRIPTOR_LIMITS.tabsMax ||
		typeof record.offline !== 'boolean'
	) {
		return null;
	}
	const tabs: Array<DesktopTabDescriptor> = [];
	for (const entry of record.tabs) {
		const descriptor = readDescriptor(entry);
		if (descriptor === null) return null;
		tabs.push(descriptor);
	}
	return {tabs, offline: record.offline, splitArea: readSplitArea(record.splitArea)};
}

export function readTabCommand(value: unknown): DesktopTabCommand | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (typeof record.name !== 'string' || !TAB_COMMANDS.has(record.name)) return null;
	const name = record.name as DesktopTabCommand['name'];
	switch (name) {
		case 'tabs_slot': {
			const slot = record.slot;
			if (typeof slot !== 'number' || !Number.isSafeInteger(slot) || slot < 1 || slot > DESKTOP_TABS_MAX_GLOBAL_TABS) {
				return null;
			}
			return {name, slot};
		}
		case 'tabs_open': {
			const route = readRoute(record.route);
			return route === null || typeof record.background !== 'boolean'
				? null
				: {name, route, background: record.background};
		}
		case 'tabs_new_tab_target':
			return isDesktopTabsNewTabTarget(record.target) ? {name, target: record.target} : null;
		case 'tabs_split_focus':
			return record.side === 'left' || record.side === 'right' ? {name, side: record.side} : null;
		case 'tabs_split_ratio':
			return typeof record.ratio === 'number' && Number.isFinite(record.ratio)
				? {name, ratio: Math.max(SPLIT_RATIO_MIN, Math.min(SPLIT_RATIO_MAX, record.ratio))}
				: null;
		default:
			return {name};
	}
}

function readTabListEntry(value: unknown): DesktopTabsTabListEntry | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	const tabId = readId(record.tabId);
	const route = readRoute(record.route);
	return tabId === null || route === null ? null : {tabId, route};
}

function readTabList(value: unknown): DesktopTabsTabList | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (
		!Array.isArray(record.tabs) ||
		record.tabs.length > DESKTOP_TAB_DESCRIPTOR_LIMITS.tabsMax ||
		!isDesktopTabsNewTabTarget(record.newTabTarget)
	) {
		return null;
	}
	const tabs: Array<DesktopTabsTabListEntry> = [];
	for (const entry of record.tabs) {
		const tab = readTabListEntry(entry);
		if (tab === null) return null;
		tabs.push(tab);
	}
	return {tabs, newTabTarget: record.newTabTarget, atCap: record.atCap === true};
}

function readBlob(value: unknown, maxBytes: number): string | null {
	if (typeof value !== 'string' || Buffer.byteLength(value, 'utf8') > maxBytes) return null;
	try {
		JSON.parse(value);
	} catch {
		return null;
	}
	return value;
}

function stripPlatform(): DesktopStripState['platform'] {
	if (process.platform === 'darwin' || process.platform === 'win32') return process.platform;
	return 'linux';
}

export function readTabShown(tabId: unknown, path: unknown): {readonly tabId: string; readonly path: string} | null {
	const id = readId(tabId);
	const route = readRoute(path);
	return id === null || route === null ? null : {tabId: id, path: route};
}

export interface TabStripActions {
	readonly contents: () => Electron.WebContents | null;
	readonly accounts: () => ReadonlyArray<DesktopStripAccount>;
	readonly theme: () => string;
	readonly railVisible: () => boolean;
	readonly uiScale: () => number;
	readonly hostWindow: () => Electron.BrowserWindow | null;
	readonly show: (request: DesktopStripShowRequest) => void;
	readonly front: () => DesktopStripFront;
	readonly returnFocus: () => void;
	readonly setOverlayHeight: (height: number) => void;
	readonly confirmOverlayHeight: (height: number) => void;
	readonly loadBlob: () => Promise<DesktopStripLoadResult>;
	readonly saveBlob: (blob: string) => void;
	readonly readLegacy: () => Promise<DesktopStripLegacy>;
	readonly mirror: (accountRef: string, value: string) => Promise<boolean>;
	readonly noteClosable: (closable: boolean) => void;
	readonly focusAccount: (railId: string) => void;
	readonly addAccount: () => void;
	readonly cancelSignIn: () => void;
	readonly downloads: () => ReadonlyArray<DownloadEntryEvent>;
	readonly downloadAction: (action: DesktopStripDownloadAction, id: string | null) => void;
	readonly setTabList: (accountRef: string, list: DesktopTabsTabList) => void;
	readonly openQuickSwitcher: (accountRef: string) => void;
	readonly showSplitDrop: (accountRef: string, side: DesktopTabsSplitPair['focus'] | null) => void;
	readonly loadFailed: () => void;
	readonly capReached: () => void;
}

type StripListener = (event: Electron.IpcMainEvent, ...args: Array<unknown>) => void;

export class TabStrip {
	private readonly listeners: ReadonlyArray<readonly [string, StripListener]>;
	private readonly onLoad = async (event: Electron.IpcMainInvokeEvent): Promise<DesktopStripLoadResult> => {
		if (!this.isStripSender(event)) return {status: 'failed'};
		return this.actions.loadBlob();
	};
	private readonly onReadLegacy = async (event: Electron.IpcMainInvokeEvent): Promise<DesktopStripLegacy> => {
		if (!this.isStripSender(event)) return {sets: [], lastFocused: null};
		return this.actions.readLegacy();
	};
	private readonly onMirror = async (
		event: Electron.IpcMainInvokeEvent,
		accountRef: unknown,
		value: unknown,
	): Promise<boolean> => {
		if (!this.isStripSender(event)) return false;
		const ref = readId(accountRef);
		const blob = readBlob(value, DESKTOP_STRIP_MIRROR_MAX_BYTES);
		return ref !== null && blob !== null && this.actions.mirror(ref, blob);
	};

	public constructor(private readonly actions: TabStripActions) {
		this.listeners = this.routes().map(([channel, listener]) => [
			channel,
			(event: Electron.IpcMainEvent, ...args: Array<unknown>): void => {
				if (this.isStripSender(event)) listener(event, ...args);
			},
		]);
		for (const [channel, listener] of this.listeners) ipcMain.on(channel, listener);
		ipcMain.handle(DESKTOP_STRIP_CHANNELS.load, this.onLoad);
		ipcMain.handle(DESKTOP_STRIP_CHANNELS.readLegacy, this.onReadLegacy);
		ipcMain.handle(DESKTOP_STRIP_CHANNELS.mirror, this.onMirror);
	}

	private routes(): ReadonlyArray<readonly [string, StripListener]> {
		return [
			[
				DESKTOP_STRIP_CHANNELS.ready,
				() => {
					this.publish();
					this.sendFront();
				},
			],
			[
				DESKTOP_STRIP_CHANNELS.show,
				(_event, value) => {
					const request = readStripShowRequest(value);
					if (request !== null) this.actions.show(request);
				},
			],
			[DESKTOP_STRIP_CHANNELS.returnFocus, () => this.actions.returnFocus()],
			[
				DESKTOP_STRIP_CHANNELS.overlay,
				(_event, height) => {
					if (typeof height !== 'number' || !Number.isFinite(height)) return;
					this.actions.setOverlayHeight(Math.max(0, Math.ceil(height)));
				},
			],
			[
				DESKTOP_STRIP_CHANNELS.overlayShown,
				(_event, height) => {
					if (typeof height !== 'number' || !Number.isFinite(height)) return;
					this.actions.confirmOverlayHeight(Math.max(0, Math.ceil(height)));
				},
			],
			[
				DESKTOP_STRIP_CHANNELS.save,
				(_event, value) => {
					const blob = readBlob(value, DESKTOP_STRIP_BLOB_MAX_BYTES);
					if (blob !== null) this.actions.saveBlob(blob);
				},
			],
			[DESKTOP_STRIP_CHANNELS.closable, (_event, closable) => this.actions.noteClosable(closable === true)],
			[
				DESKTOP_STRIP_CHANNELS.windowControl,
				(_event, control) => {
					const window = this.actions.hostWindow();
					if (window === null || window.isDestroyed()) return;
					if (control === 'minimize') window.minimize();
					else if (control === 'maximize') {
						if (window.isMaximized()) window.unmaximize();
						else window.maximize();
					} else if (control === 'close') closeWindowFromUser(window);
				},
			],
			[
				DESKTOP_STRIP_CHANNELS.focusAccount,
				(_event, railId) => {
					if (typeof railId === 'string') this.actions.focusAccount(railId);
				},
			],
			[DESKTOP_STRIP_CHANNELS.addAccount, () => this.actions.addAccount()],
			[DESKTOP_STRIP_CHANNELS.cancelSignIn, () => this.actions.cancelSignIn()],
			[
				DESKTOP_STRIP_CHANNELS.downloadAction,
				(_event, action, id) => {
					if (typeof action !== 'string' || !DOWNLOAD_ACTIONS.has(action)) return;
					if (id !== null && typeof id !== 'string') return;
					this.actions.downloadAction(action as DesktopStripDownloadAction, id);
				},
			],
			[
				DESKTOP_STRIP_CHANNELS.tabList,
				(_event, accountRef, value) => {
					const ref = readId(accountRef);
					const list = readTabList(value);
					if (ref !== null && list !== null) this.actions.setTabList(ref, list);
				},
			],
			[DESKTOP_STRIP_CHANNELS.loadFailed, () => this.actions.loadFailed()],
			[DESKTOP_STRIP_CHANNELS.capReached, () => this.actions.capReached()],
			[
				DESKTOP_STRIP_CHANNELS.quickSwitcher,
				(_event, accountRef) => {
					const ref = readId(accountRef);
					if (ref !== null) this.actions.openQuickSwitcher(ref);
				},
			],
			[
				DESKTOP_STRIP_CHANNELS.splitDrop,
				(_event, accountRef, side) => {
					const ref = readId(accountRef);
					const drop = readSplitSide(side);
					if (ref !== null && (side === null || drop !== null)) this.actions.showSplitDrop(ref, drop);
				},
			],
		];
	}

	public contents(): Electron.WebContents | null {
		return this.actions.contents();
	}

	public publish(): void {
		const window = this.actions.hostWindow();
		const state: DesktopStripState = {
			accounts: this.actions.accounts(),
			theme: railTheme(this.actions.theme()),
			direction: railDirection(),
			locale: getNativeLocale(),
			platform: stripPlatform(),
			windowControls: process.platform !== 'darwin' && !getActiveUseNativeTitleBar(),
			maximized: window !== null && !window.isDestroyed() && window.isMaximized(),
			railVisible: this.actions.railVisible(),
			uiScale: this.actions.uiScale(),
			instanceIcons: getTabsFeaturesSetting().railInstanceIcons === true,
			navigationBar: getTabsFeaturesSetting().navigationBar,
			labels: {
				usernameOnHost: t('desktop.tabs.usernameOnHost'),
				signIn: t('desktop.tabs.signIn'),
				addAccount: t('desktop.tabs.addAccount'),
				windowMinimize: t('desktop.tabs.windowMinimize'),
				windowMaximize: t('desktop.tabs.windowMaximize'),
				windowRestore: t('desktop.tabs.windowRestore'),
				windowClose: t('desktop.tabs.windowClose'),
			},
		};
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.state, state);
	}

	public publishDownloads(): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.downloads, this.actions.downloads());
	}

	public accountFocused(focus: DesktopStripAccountFocus): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.accountFocused, focus);
	}

	public sendFront(adopt = false): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.front, {...this.actions.front(), adopt});
	}

	public accountAdded(accountRef: string): void {
		this.publish();
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.accountAdded, accountRef);
	}

	public accountRemoved(accountRef: string): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.accountRemoved, accountRef);
	}

	public descriptors(descriptors: DesktopStripDescriptors): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.descriptors, descriptors);
	}

	public tabRoute(route: DesktopStripTabRoute): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.tabRoute, route);
	}

	public tabShown(shown: DesktopStripTabShown): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.tabShown, shown);
	}

	public command(command: DesktopStripCommand): boolean {
		const contents = this.contents();
		if (contents === null) return false;
		contents.send(DESKTOP_STRIP_CHANNELS.command, command);
		return true;
	}

	public keyboardFocus(): void {
		this.contents()?.send(DESKTOP_STRIP_CHANNELS.keyboardFocus);
	}

	public dispose(): void {
		for (const [channel, listener] of this.listeners) ipcMain.removeListener(channel, listener);
		ipcMain.removeHandler(DESKTOP_STRIP_CHANNELS.load);
		ipcMain.removeHandler(DESKTOP_STRIP_CHANNELS.readLegacy);
		ipcMain.removeHandler(DESKTOP_STRIP_CHANNELS.mirror);
	}

	private isStripSender(event: Pick<Electron.IpcMainEvent, 'sender' | 'senderFrame'>): boolean {
		const contents = this.contents();
		return contents !== null && event.sender === contents && event.senderFrame?.parent == null;
	}
}
