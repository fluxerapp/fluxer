// SPDX-License-Identifier: AGPL-3.0-or-later

import {RELEASE_RENDERER_MEMORY_CHANNEL} from '@electron/common/Constants';
import {sendToAppContentsOf} from '@electron/main/TabsViewLookup';
import {isWindowShown} from '@electron/main/WindowShown';
import type {BrowserWindow} from 'electron';

const HIDDEN_MEMORY_RELEASE_DELAY_MS = 30_000;

export function armHiddenWindowMemoryRelease(window: BrowserWindow): void {
	let timer: NodeJS.Timeout | null = null;
	const cancel = (): void => {
		if (timer == null) return;
		clearTimeout(timer);
		timer = null;
	};
	const schedule = (): void => {
		cancel();
		timer = setTimeout(() => {
			timer = null;
			if (window.isDestroyed() || isWindowShown(window)) return;
			sendToAppContentsOf(window, RELEASE_RENDERER_MEMORY_CHANNEL);
		}, HIDDEN_MEMORY_RELEASE_DELAY_MS);
		timer.unref();
	};
	window.on('hide', schedule);
	window.on('minimize', schedule);
	window.on('show', cancel);
	window.on('restore', cancel);
	window.on('closed', cancel);
}
