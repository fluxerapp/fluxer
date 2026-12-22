// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	DESKTOP_STRIP_CHANNELS,
	type DesktopStripAccountFocus,
	type DesktopStripAPI,
	type DesktopStripCommand,
	type DesktopStripDescriptors,
	type DesktopStripDownload,
	type DesktopStripDownloadAction,
	type DesktopStripFront,
	type DesktopStripLegacy,
	type DesktopStripLoadResult,
	type DesktopStripShowRequest,
	type DesktopStripState,
	type DesktopStripTabRoute,
	type DesktopStripTabShown,
	type DesktopStripWindowControl,
	type DesktopTabsSplitPair,
	type DesktopTabsTabList,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {contextBridge, type IpcRendererEvent, ipcRenderer} from 'electron';

function subscribe<T>(channel: string, callback: (value: T) => void): () => void {
	const handler = (_event: IpcRendererEvent, value: T): void => callback(value);
	ipcRenderer.on(channel, handler);
	return () => {
		ipcRenderer.removeListener(channel, handler);
	};
}

const api: DesktopStripAPI = {
	onState: (callback: (state: DesktopStripState) => void): (() => void) => {
		const unsubscribe = subscribe(DESKTOP_STRIP_CHANNELS.state, callback);
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.ready);
		return unsubscribe;
	},
	onAccountFocused: (callback: (focus: DesktopStripAccountFocus) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.accountFocused, callback),
	onFront: (callback: (front: DesktopStripFront) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.front, callback),
	onAccountAdded: (callback: (accountRef: string) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.accountAdded, callback),
	onAccountRemoved: (callback: (accountRef: string) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.accountRemoved, callback),
	onDescriptors: (callback: (descriptors: DesktopStripDescriptors) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.descriptors, callback),
	onTabRoute: (callback: (route: DesktopStripTabRoute) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.tabRoute, callback),
	onTabShown: (callback: (shown: DesktopStripTabShown) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.tabShown, callback),
	onCommand: (callback: (command: DesktopStripCommand) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.command, callback),
	onKeyboardFocus: (callback: () => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.keyboardFocus, () => callback()),
	onOverlayDismissed: (callback: () => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.overlayDismissed, () => callback()),
	onDownloads: (callback: (downloads: ReadonlyArray<DesktopStripDownload>) => void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.downloads, callback),
	onFlush: (callback: () => Promise<void> | void): (() => void) =>
		subscribe(DESKTOP_STRIP_CHANNELS.flush, (id: unknown) => {
			if (typeof id !== 'number' || !Number.isSafeInteger(id)) return;
			void Promise.resolve()
				.then(callback)
				.catch(() => undefined)
				.finally(() => ipcRenderer.send(DESKTOP_STRIP_CHANNELS.flushDone, id));
		}),
	show: (request: DesktopStripShowRequest): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.show, request);
	},
	returnFocus: (): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.returnFocus);
	},
	setOverlayHeight: (height: number): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.overlay, height);
	},
	confirmOverlayHeight: (height: number): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.overlayShown, height);
	},
	load: async (): Promise<DesktopStripLoadResult> =>
		(await ipcRenderer.invoke(DESKTOP_STRIP_CHANNELS.load)) as DesktopStripLoadResult,
	save: (blob: string): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.save, blob);
	},
	readLegacy: async (): Promise<DesktopStripLegacy> =>
		(await ipcRenderer.invoke(DESKTOP_STRIP_CHANNELS.readLegacy)) as DesktopStripLegacy,
	mirror: async (accountRef: string, value: string): Promise<boolean> =>
		(await ipcRenderer.invoke(DESKTOP_STRIP_CHANNELS.mirror, accountRef, value)) === true,
	reportClosable: (closable: boolean): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.closable, closable === true);
	},
	windowControl: (control: DesktopStripWindowControl): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.windowControl, control);
	},
	focusAccount: (railId: string): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.focusAccount, railId);
	},
	addAccount: (): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.addAccount);
	},
	cancelSignIn: (): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.cancelSignIn);
	},
	downloadAction: (action: DesktopStripDownloadAction, id: string | null): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.downloadAction, action, id);
	},
	setTabList: (accountRef: string, list: DesktopTabsTabList): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.tabList, accountRef, list);
	},
	openQuickSwitcher: (accountRef: string): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.quickSwitcher, accountRef);
	},
	showSplitDrop: (accountRef: string, side: DesktopTabsSplitPair['focus'] | null): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.splitDrop, accountRef, side);
	},
	reportLoadFailed: (): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.loadFailed);
	},
	reportCapReached: (): void => {
		ipcRenderer.send(DESKTOP_STRIP_CHANNELS.capReached);
	},
};

contextBridge.exposeInMainWorld('fluxerStrip', api);
