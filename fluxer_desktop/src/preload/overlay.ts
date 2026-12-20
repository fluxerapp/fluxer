// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	DESKTOP_OVERLAY_CHANNELS,
	type DesktopOverlayAPI,
	type DesktopOverlayMenu,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {contextBridge, type IpcRendererEvent, ipcRenderer} from 'electron';

const api: DesktopOverlayAPI = {
	onMenu: (callback: (menu: DesktopOverlayMenu | null) => void): (() => void) => {
		const handler = (_event: IpcRendererEvent, menu: DesktopOverlayMenu | null): void => callback(menu);
		ipcRenderer.on(DESKTOP_OVERLAY_CHANNELS.menu, handler);
		ipcRenderer.send(DESKTOP_OVERLAY_CHANNELS.ready);
		return () => {
			ipcRenderer.removeListener(DESKTOP_OVERLAY_CHANNELS.menu, handler);
		};
	},
	shown: (menuId: number): void => {
		ipcRenderer.send(DESKTOP_OVERLAY_CHANNELS.shown, menuId);
	},
	select: (menuId: number, itemId: string): void => {
		ipcRenderer.send(DESKTOP_OVERLAY_CHANNELS.select, menuId, itemId);
	},
	dismiss: (menuId: number): void => {
		ipcRenderer.send(DESKTOP_OVERLAY_CHANNELS.dismiss, menuId);
	},
	cleared: (): void => {
		ipcRenderer.send(DESKTOP_OVERLAY_CHANNELS.cleared);
	},
};

contextBridge.exposeInMainWorld('fluxerOverlay', api);
