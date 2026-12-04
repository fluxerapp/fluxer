// SPDX-License-Identifier: AGPL-3.0-or-later

import {WINDOW_SHOWN_CHANGE_CHANNEL} from '@electron/common/Constants';
import type {BrowserWindow} from 'electron';

export function isWindowShown(window: BrowserWindow): boolean {
	return window.isVisible() && !window.isMinimized();
}

export function forwardWindowShownChanges(window: BrowserWindow): void {
	const send = (shown: boolean): void => {
		if (window.isDestroyed() || window.webContents.isDestroyed()) return;
		window.webContents.send(WINDOW_SHOWN_CHANGE_CHANNEL, shown);
	};
	window.on('show', () => send(!window.isMinimized()));
	window.on('restore', () => send(window.isVisible()));
	window.on('hide', () => send(false));
	window.on('minimize', () => send(false));
}
