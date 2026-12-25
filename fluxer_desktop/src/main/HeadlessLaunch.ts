// SPDX-License-Identifier: AGPL-3.0-or-later

import {HEADLESS_WEB_PREFERENCES, HEADLESS_WINDOW_OPTIONS, isHeadlessLaunch} from '@electron/main/LaunchOptions';
import {app} from 'electron';

let headless: boolean | null = null;

export function isHeadless(): boolean {
	headless ??= isHeadlessLaunch(process.argv, app.isPackaged);
	return headless;
}

export function withHeadlessWindowOptions(
	options: Electron.BrowserWindowConstructorOptions,
	headlessLaunch: boolean,
): Electron.BrowserWindowConstructorOptions {
	if (!headlessLaunch) return options;
	return {
		...options,
		...HEADLESS_WINDOW_OPTIONS,
		webPreferences: {...options.webPreferences, ...HEADLESS_WEB_PREFERENCES},
	};
}

export function hideDockWhenHeadless(): void {
	if (!isHeadless() || process.platform !== 'darwin') return;
	app.dock?.hide();
}
