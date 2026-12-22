// SPDX-License-Identifier: AGPL-3.0-or-later

import {WINDOW_SHOWN_CHANGE_CHANNEL} from '@electron/common/Constants';
import {isActiveTabContents, loadedAppContentsOf, tabsBindingFor} from '@electron/main/TabsViewLookup';
import type {BrowserWindow} from 'electron';

export function isWindowShown(window: BrowserWindow): boolean {
	return window.isVisible() && !window.isMinimized();
}

function isBackgroundTab(contents: Electron.WebContents): boolean {
	return tabsBindingFor(contents) !== null && !isActiveTabContents(contents);
}

export function isShownTo(window: BrowserWindow, contents: Electron.WebContents): boolean {
	return !isBackgroundTab(contents) && isWindowShown(window);
}

export function forwardWindowShownChanges(window: BrowserWindow): void {
	const send = (shown: boolean): void => {
		if (window.isDestroyed()) return;
		for (const contents of loadedAppContentsOf(window)) {
			if (!contents.isDestroyed()) contents.send(WINDOW_SHOWN_CHANGE_CHANNEL, shown && !isBackgroundTab(contents));
		}
	};
	window.on('show', () => send(!window.isMinimized()));
	window.on('restore', () => send(window.isVisible()));
	window.on('hide', () => send(false));
	window.on('minimize', () => send(false));
}
