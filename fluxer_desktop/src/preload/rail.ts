// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	DESKTOP_RAIL_CHANNELS,
	type DesktopRailAPI,
	type DesktopRailState,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {contextBridge, type IpcRendererEvent, ipcRenderer} from 'electron';

const api: DesktopRailAPI = {
	onState: (callback: (state: DesktopRailState) => void): (() => void) => {
		const handler = (_event: IpcRendererEvent, state: DesktopRailState): void => callback(state);
		ipcRenderer.on(DESKTOP_RAIL_CHANNELS.state, handler);
		ipcRenderer.send(DESKTOP_RAIL_CHANNELS.ready);
		return () => {
			ipcRenderer.removeListener(DESKTOP_RAIL_CHANNELS.state, handler);
		};
	},
	onKeyboardFocus: (callback: () => void): (() => void) => {
		const handler = (): void => callback();
		ipcRenderer.on(DESKTOP_RAIL_CHANNELS.keyboardFocus, handler);
		return () => {
			ipcRenderer.removeListener(DESKTOP_RAIL_CHANNELS.keyboardFocus, handler);
		};
	},
	focus: (railId: string): void => {
		ipcRenderer.send(DESKTOP_RAIL_CHANNELS.focus, railId);
	},
	add: (): void => {
		ipcRenderer.send(DESKTOP_RAIL_CHANNELS.add);
	},
	menu: (railId: string, anchorY: number | null): void => {
		ipcRenderer.send(DESKTOP_RAIL_CHANNELS.menu, railId, anchorY);
	},
	reorder: (railId: string, toIndex: number): void => {
		ipcRenderer.send(DESKTOP_RAIL_CHANNELS.reorder, railId, toIndex);
	},
	setOverlayWidth: (width: number): void => {
		ipcRenderer.send(DESKTOP_RAIL_CHANNELS.overlay, width);
	},
};

contextBridge.exposeInMainWorld('fluxerRail', api);
