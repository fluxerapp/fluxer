// SPDX-License-Identifier: AGPL-3.0-or-later

import {BrowserWindow, powerSaveBlocker} from 'electron';
import log from 'electron-log';

const WINDOW_STATE_EVENTS = ['show', 'hide', 'minimize', 'restore'] as const;

interface ViewerHold {
	count: number;
	detach: () => void;
}

const holds = new Map<Electron.WebContents, ViewerHold>();
const viewerWindows = new Set<BrowserWindow>();
let blockerId: number | null = null;

function isWindowShown(window: BrowserWindow | null): boolean {
	return window !== null && !window.isDestroyed() && window.isVisible() && !window.isMinimized();
}

function isShown(webContents: Electron.WebContents): boolean {
	if (webContents.isDestroyed()) return false;
	return isWindowShown(BrowserWindow.fromWebContents(webContents));
}

function sync(): void {
	const wanted = holds.size > 0 && ([...holds.keys()].some(isShown) || [...viewerWindows].some(isWindowShown));
	if (wanted && blockerId === null) {
		try {
			blockerId = powerSaveBlocker.start('prevent-display-sleep');
			log.info('[ViewerDisplayAwake] Display kept awake');
		} catch (error) {
			log.warn('[ViewerDisplayAwake] Failed to start power save blocker', {error});
		}
		return;
	}
	if (!wanted && blockerId !== null) {
		try {
			powerSaveBlocker.stop(blockerId);
		} catch (error) {
			log.warn('[ViewerDisplayAwake] Failed to stop power save blocker', {error});
		}
		blockerId = null;
		log.info('[ViewerDisplayAwake] Display allowed to sleep');
	}
}

function drop(webContents: Electron.WebContents): void {
	const hold = holds.get(webContents);
	if (!hold) return;
	holds.delete(webContents);
	hold.detach();
}

function attach(webContents: Electron.WebContents): () => void {
	const window = BrowserWindow.fromWebContents(webContents);
	const onDestroyed = (): void => {
		drop(webContents);
		sync();
	};
	webContents.once('destroyed', onDestroyed);
	for (const event of WINDOW_STATE_EVENTS) window?.on(event as 'show', sync);
	return () => {
		if (!webContents.isDestroyed()) webContents.removeListener('destroyed', onDestroyed);
		if (!window || window.isDestroyed()) return;
		for (const event of WINDOW_STATE_EVENTS) window.removeListener(event as 'show', sync);
	};
}

export function trackViewerDisplayWindow(window: BrowserWindow): void {
	if (window.isDestroyed() || viewerWindows.has(window)) return;
	viewerWindows.add(window);
	for (const event of WINDOW_STATE_EVENTS) window.on(event as 'show', sync);
	window.once('closed', () => {
		viewerWindows.delete(window);
		sync();
	});
	sync();
}

export function acquireViewerDisplayAwake(webContents: Electron.WebContents): void {
	if (webContents.isDestroyed()) return;
	const hold = holds.get(webContents);
	if (hold) {
		hold.count += 1;
	} else {
		holds.set(webContents, {count: 1, detach: attach(webContents)});
	}
	sync();
}

export function releaseViewerDisplayAwake(webContents: Electron.WebContents): void {
	const hold = holds.get(webContents);
	if (!hold) return;
	if (hold.count > 1) {
		hold.count -= 1;
		return;
	}
	drop(webContents);
	sync();
}

export function resetViewerDisplayAwake(): void {
	for (const webContents of [...holds.keys()]) drop(webContents);
	sync();
}
