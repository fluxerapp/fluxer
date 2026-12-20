// SPDX-License-Identifier: AGPL-3.0-or-later

import {createChildLogger} from '@electron/common/Logger';
import {createShellDocumentView} from '@electron/main/AccountViewSession';
import {
	DESKTOP_OVERLAY_CHANNELS,
	DESKTOP_SHELL_OVERLAY_DOCUMENT,
	type DesktopOverlayMenu,
	type DesktopOverlayMenuEntry,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {type BrowserWindow, ipcMain, screen, type WebContentsView} from 'electron';

const log = createChildLogger('ShellOverlay');

const OVERLAY_PARTITION = 'fluxer-shell-overlay';
const OVERLAY_SHOWN_TIMEOUT_MS = 2000;
const OVERLAY_CRASH_WINDOW_MS = 60_000;
const OVERLAY_CRASH_RELOAD_LIMIT = 3;

export interface ShellOverlayMenuRequest {
	readonly label: string;
	readonly entries: ReadonlyArray<DesktopOverlayMenuEntry>;
	readonly anchor: {readonly x: number; readonly y: number} | null;
	readonly keyboard: boolean;
	readonly theme: string;
	readonly direction: 'ltr' | 'rtl';
	readonly onSelect: (itemId: string) => void;
	readonly onClose: () => void;
}

interface OpenMenu {
	readonly menuId: number;
	readonly onSelect: (itemId: string) => void;
	readonly onClose: () => void;
	readonly timer: NodeJS.Timeout;
}

export class ShellOverlay {
	private view: WebContentsView | null = null;
	private ready = false;
	private supported = false;
	private open: OpenMenu | null = null;
	private nextMenuId = 0;
	private scale = 1;
	private crashTimes: Array<number> = [];
	private readonly onReady = (event: Electron.IpcMainEvent): void => {
		if (!this.isOverlaySender(event)) return;
		this.ready = true;
	};
	private readonly onShown = (event: Electron.IpcMainEvent, menuId: unknown): void => {
		const open = this.open;
		if (!this.isOverlaySender(event) || open === null || open.menuId !== menuId) return;
		clearTimeout(open.timer);
	};
	private readonly onSelect = (event: Electron.IpcMainEvent, menuId: unknown, itemId: unknown): void => {
		const open = this.open;
		if (!this.isOverlaySender(event) || open === null || open.menuId !== menuId || typeof itemId !== 'string') return;
		this.close();
		open.onSelect(itemId);
	};
	private readonly onDismiss = (event: Electron.IpcMainEvent, menuId: unknown): void => {
		if (!this.isOverlaySender(event) || this.open?.menuId !== menuId) return;
		this.close();
	};

	public constructor(private readonly window: BrowserWindow) {
		ipcMain.on(DESKTOP_OVERLAY_CHANNELS.ready, this.onReady);
		ipcMain.on(DESKTOP_OVERLAY_CHANNELS.shown, this.onShown);
		ipcMain.on(DESKTOP_OVERLAY_CHANNELS.select, this.onSelect);
		ipcMain.on(DESKTOP_OVERLAY_CHANNELS.dismiss, this.onDismiss);
	}

	public setSupported(supported: boolean): void {
		if (this.supported === supported) return;
		this.supported = supported;
		if (supported) {
			this.load();
			return;
		}
		this.close();
		this.release();
	}

	public reload(): void {
		this.close();
		this.crashTimes = [];
		this.ready = false;
		const contents = this.view?.webContents;
		if (contents !== undefined && !contents.isDestroyed()) contents.reload();
	}

	public setUiScale(scale: number): void {
		this.scale = scale;
		const contents = this.view?.webContents;
		if (contents !== undefined && !contents.isDestroyed()) contents.setZoomFactor(scale);
	}

	public showMenu(request: ShellOverlayMenuRequest): boolean {
		const view = this.view;
		if (
			!this.supported ||
			!this.ready ||
			view === null ||
			view.webContents.isDestroyed() ||
			this.window.isDestroyed()
		) {
			return false;
		}
		this.close();
		this.nextMenuId += 1;
		const menuId = this.nextMenuId;
		const point = request.anchor ?? this.cursorPoint();
		const menu: DesktopOverlayMenu = {
			menuId,
			x: point.x / this.scale,
			y: point.y / this.scale,
			align: request.anchor === null ? 'pointer' : 'side',
			theme: request.theme,
			direction: request.direction,
			keyboard: request.keyboard,
			label: request.label,
			entries: request.entries,
		};
		const timer = setTimeout(() => {
			if (this.open?.menuId !== menuId) return;
			log.warn('The overlay did not show a menu in time, closing it');
			this.close();
		}, OVERLAY_SHOWN_TIMEOUT_MS);
		this.open = {menuId, onSelect: request.onSelect, onClose: request.onClose, timer};
		const {width, height} = this.window.contentView.getBounds();
		view.setBounds({x: 0, y: 0, width, height});
		this.window.contentView.addChildView(view);
		view.webContents.send(DESKTOP_OVERLAY_CHANNELS.menu, menu);
		view.webContents.focus();
		return true;
	}

	public close(): void {
		const open = this.open;
		if (open === null) return;
		this.open = null;
		clearTimeout(open.timer);
		const view = this.view;
		if (view !== null && !this.window.isDestroyed()) {
			this.window.contentView.removeChildView(view);
			if (!view.webContents.isDestroyed()) view.webContents.send(DESKTOP_OVERLAY_CHANNELS.menu, null);
		}
		open.onClose();
	}

	public dispose(): void {
		this.close();
		this.release();
		ipcMain.removeListener(DESKTOP_OVERLAY_CHANNELS.ready, this.onReady);
		ipcMain.removeListener(DESKTOP_OVERLAY_CHANNELS.shown, this.onShown);
		ipcMain.removeListener(DESKTOP_OVERLAY_CHANNELS.select, this.onSelect);
		ipcMain.removeListener(DESKTOP_OVERLAY_CHANNELS.dismiss, this.onDismiss);
	}

	private cursorPoint(): {readonly x: number; readonly y: number} {
		const cursor = screen.getCursorScreenPoint();
		const bounds = this.window.getContentBounds();
		return {x: cursor.x - bounds.x, y: cursor.y - bounds.y};
	}

	private load(): void {
		if (this.view !== null) return;
		const view = createShellDocumentView(OVERLAY_PARTITION, 'overlay.cjs', DESKTOP_SHELL_OVERLAY_DOCUMENT);
		const contents = view.webContents;
		contents.on('render-process-gone', (_event, details) => {
			this.ready = false;
			this.close();
			const now = Date.now();
			this.crashTimes = [...this.crashTimes.filter((at) => now - at < OVERLAY_CRASH_WINDOW_MS), now];
			if (this.crashTimes.length > OVERLAY_CRASH_RELOAD_LIMIT) {
				log.error('The shell overlay renderer keeps stopping, leaving it unloaded', {reason: details.reason});
				return;
			}
			log.warn('The shell overlay renderer stopped, reloading it', {reason: details.reason});
			if (!contents.isDestroyed()) contents.reload();
		});
		contents.on('did-start-loading', () => {
			this.ready = false;
		});
		contents.on('did-finish-load', () => contents.setZoomFactor(this.scale));
		this.view = view;
	}

	private release(): void {
		const view = this.view;
		this.view = null;
		this.ready = false;
		if (view !== null && !view.webContents.isDestroyed()) view.webContents.close();
	}

	private isOverlaySender(event: Electron.IpcMainEvent): boolean {
		const contents = this.view?.webContents;
		return (
			contents !== undefined &&
			!contents.isDestroyed() &&
			event.sender === contents &&
			event.senderFrame?.parent == null
		);
	}
}
