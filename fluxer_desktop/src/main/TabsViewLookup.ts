// SPDX-License-Identifier: AGPL-3.0-or-later

import type {TrayRuntimeStatePayload} from '@electron/common/Types';

export interface TabsViewBinding {
	readonly viewId: string;
	readonly state: 'pending' | 'bound';
	readonly accountKey: string | null;
	readonly instanceKey: string | null;
	readonly generation: number;
	readonly partition: string;
}

export interface TabsViewLookup {
	bindingFor(contents: Electron.WebContents): TabsViewBinding | null;
	activeContents(): Electron.WebContents | null;
	loadedContents(): ReadonlyArray<Electron.WebContents>;
	boundInstanceKeys(): ReadonlyArray<string>;
	isLeaseHolder(contents: Electron.WebContents): boolean;
	leaseHolderContents(): Electron.WebContents | null;
	hostWindow(): Electron.BrowserWindow | null;
	focusAccountByKey(accountKey: string): void;
	focusRail(): void;
	focusDeepLinkReceiver(): Electron.WebContents | null;
	isDeepLinkReceiver(contents: Electron.WebContents): boolean;
	deliverToAccount(accountKey: string, channel: string, ...args: Array<unknown>): void;
	reportTrayState(contents: Electron.WebContents, update: Partial<TrayRuntimeStatePayload>): void;
	reportDirectMessagesAvailable(contents: Electron.WebContents, available: boolean): void;
	noteSignInInstance(contents: Electron.WebContents, instanceKey: string): void;
}

let lookup: TabsViewLookup | null = null;

export function installTabsViewLookup(next: TabsViewLookup | null): void {
	lookup = next;
}

export function getTabsViewLookup(): TabsViewLookup | null {
	return lookup;
}

export function tabsBindingFor(contents: Electron.WebContents): TabsViewBinding | null {
	return lookup?.bindingFor(contents) ?? null;
}

export function isTabsModeActive(): boolean {
	return lookup !== null;
}

export function loadedAppContentsOf(window: Electron.BrowserWindow): ReadonlyArray<Electron.WebContents> {
	if (lookup !== null && lookup.hostWindow() === window) {
		return lookup.loadedContents();
	}
	return [window.webContents];
}

export function sendToAppContentsOf(window: Electron.BrowserWindow, channel: string, ...args: Array<unknown>): void {
	for (const contents of loadedAppContentsOf(window)) {
		if (!contents.isDestroyed()) {
			contents.send(channel, ...args);
		}
	}
}

export function isForegroundTabContents(contents: Electron.WebContents): boolean {
	if (lookup === null) return true;
	return isSameView(contents, lookup.leaseHolderContents() ?? lookup.activeContents());
}

function isSameView(contents: Electron.WebContents, target: Electron.WebContents | null): boolean {
	if (lookup === null || target === null) return false;
	if (target === contents) return true;
	const own = lookup.bindingFor(contents);
	return own !== null && own.viewId === lookup.bindingFor(target)?.viewId;
}

export function isActiveOrLeaseHolderContents(contents: Electron.WebContents): boolean {
	if (lookup === null) return true;
	return isSameView(contents, lookup.activeContents()) || isSameView(contents, lookup.leaseHolderContents());
}

export function isActiveTabContents(contents: Electron.WebContents): boolean {
	return lookup === null || isSameView(contents, lookup.activeContents());
}
