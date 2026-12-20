// SPDX-License-Identifier: AGPL-3.0-or-later

import {isolateBidiText} from '@electron/common/BidiIsolation';
import {getTabsFeaturesSetting} from '@electron/common/DesktopConfig';
import {createChildLogger} from '@electron/common/Logger';
import {RAIL_WIDTH, TITLEBAR_HEIGHT} from '@electron/main/AccountViewFrame';
import {getNativeLocale, t} from '@electron/main/MainI18n';
import type {ShellOverlayMenuRequest} from '@electron/main/ShellOverlay';
import {
	DESKTOP_RAIL_CHANNELS,
	DESKTOP_RAIL_OVERLAY_MAX_WIDTH,
	type DesktopOverlayMenuEntry,
	type DesktopRailEntry,
	type DesktopRailState,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {ipcMain, Menu} from 'electron';

const log = createChildLogger('AccountRail');

const RTL_LANGUAGES: ReadonlySet<string> = new Set(['ar', 'fa', 'he', 'ur']);

export interface AccountRailActions {
	readonly entries: () => ReadonlyArray<DesktopRailEntry>;
	readonly focus: (railId: string) => void;
	readonly add: () => void;
	readonly unload: (railId: string) => void;
	readonly signOut: (railId: string) => void;
	readonly move: (railId: string, toIndex: number) => void;
	readonly canUnload: (railId: string) => boolean;
	readonly canMarkRead: (railId: string) => boolean;
	readonly markRead: (railId: string) => void;
	readonly railHidden: () => boolean;
	readonly toggleRail: () => void;
	readonly setOverlayWidth: (width: number) => void;
	readonly uiScale: () => number;
	readonly theme: () => string;
	readonly hostWindow: () => Electron.BrowserWindow | null;
	readonly overlayMenu: (request: ShellOverlayMenuRequest) => boolean;
	readonly menuClosed: (restoreFocus: boolean) => void;
}

interface RailMenuItem {
	readonly id: string;
	readonly label: string;
	readonly enabled: boolean;
	readonly danger: boolean;
	readonly run: () => void;
}

type RailMenuEntry = RailMenuItem | {readonly separator: true};

const RAIL_THEMES: ReadonlySet<string> = new Set(['dark', 'light', 'coal', 'dark_legacy']);

export function railTheme(theme: string): string {
	return RAIL_THEMES.has(theme) ? theme : 'dark';
}

function menuItem(
	id: string,
	label: string,
	run: () => void,
	options: {readonly enabled?: boolean; readonly danger?: boolean} = {},
): RailMenuItem {
	return {id, label, run, enabled: options.enabled ?? true, danger: options.danger ?? false};
}

const SEPARATOR = Object.freeze({separator: true as const});

export function railDirection(): 'ltr' | 'rtl' {
	const language = getNativeLocale().split('-')[0]?.toLowerCase() ?? '';
	return RTL_LANGUAGES.has(language) ? 'rtl' : 'ltr';
}

function nativeMenuItem(item: RailMenuEntry): Electron.MenuItemConstructorOptions {
	if ('separator' in item) return {type: 'separator'};
	return {label: item.label, enabled: item.enabled, click: item.run};
}

export class AccountRail {
	private railContents: Electron.WebContents | null = null;
	private readonly onFocus = (event: Electron.IpcMainEvent, railId: unknown): void => {
		if (!this.isRailSender(event) || typeof railId !== 'string') return;
		this.actions.focus(railId);
	};
	private readonly onAdd = (event: Electron.IpcMainEvent): void => {
		if (!this.isRailSender(event)) return;
		this.actions.add();
	};
	private readonly onMenu = (event: Electron.IpcMainEvent, railId: unknown, anchorY: unknown): void => {
		if (!this.isRailSender(event) || typeof railId !== 'string') return;
		this.showMenu(railId, typeof anchorY === 'number' && Number.isFinite(anchorY) ? anchorY : null);
	};
	private readonly onReorder = (event: Electron.IpcMainEvent, railId: unknown, toIndex: unknown): void => {
		if (!this.isRailSender(event) || typeof railId !== 'string') return;
		if (typeof toIndex !== 'number' || !Number.isSafeInteger(toIndex)) return;
		this.actions.move(railId, toIndex);
	};
	private readonly onOverlay = (event: Electron.IpcMainEvent, width: unknown): void => {
		if (!this.isRailSender(event) || typeof width !== 'number' || !Number.isFinite(width)) return;
		this.actions.setOverlayWidth(Math.max(0, Math.min(DESKTOP_RAIL_OVERLAY_MAX_WIDTH, Math.ceil(width))));
	};
	private readonly onReady = (event: Electron.IpcMainEvent): void => {
		if (!this.isRailSender(event)) return;
		this.publish();
	};

	public constructor(private readonly actions: AccountRailActions) {
		ipcMain.on(DESKTOP_RAIL_CHANNELS.focus, this.onFocus);
		ipcMain.on(DESKTOP_RAIL_CHANNELS.add, this.onAdd);
		ipcMain.on(DESKTOP_RAIL_CHANNELS.menu, this.onMenu);
		ipcMain.on(DESKTOP_RAIL_CHANNELS.reorder, this.onReorder);
		ipcMain.on(DESKTOP_RAIL_CHANNELS.ready, this.onReady);
		ipcMain.on(DESKTOP_RAIL_CHANNELS.overlay, this.onOverlay);
	}

	public attach(contents: Electron.WebContents): void {
		this.railContents = contents;
		this.publish();
	}

	public publish(): void {
		const contents = this.railContents;
		if (contents === null || contents.isDestroyed()) return;
		const state: DesktopRailState = {
			entries: this.actions.entries(),
			theme: railTheme(this.actions.theme()),
			direction: railDirection(),
			instanceIcons: getTabsFeaturesSetting().railInstanceIcons === true,
			labels: {
				addAccount: t('desktop.tabs.addAccount'),
				signIn: t('desktop.tabs.signIn'),
				notLoaded: t('desktop.tabs.notLoaded'),
				inCallFor: t('desktop.tabs.inCallFor'),
				accessibleName: t('desktop.tabs.accessibleName'),
				usernameOnHost: t('desktop.tabs.usernameOnHost'),
				accounts: t('desktop.tabs.accounts'),
				mentions: t('desktop.tabs.mentions'),
				unread: t('desktop.tabs.unread'),
				inCall: t('desktop.tabs.inCall'),
				crashed: t('desktop.tabs.crashed'),
			},
		};
		contents.send(DESKTOP_RAIL_CHANNELS.state, state);
	}

	public focusFromKeyboard(): void {
		const contents = this.railContents;
		if (contents === null || contents.isDestroyed()) return;
		contents.send(DESKTOP_RAIL_CHANNELS.keyboardFocus);
	}

	public dispose(): void {
		ipcMain.removeListener(DESKTOP_RAIL_CHANNELS.focus, this.onFocus);
		ipcMain.removeListener(DESKTOP_RAIL_CHANNELS.add, this.onAdd);
		ipcMain.removeListener(DESKTOP_RAIL_CHANNELS.menu, this.onMenu);
		ipcMain.removeListener(DESKTOP_RAIL_CHANNELS.reorder, this.onReorder);
		ipcMain.removeListener(DESKTOP_RAIL_CHANNELS.ready, this.onReady);
		ipcMain.removeListener(DESKTOP_RAIL_CHANNELS.overlay, this.onOverlay);
		this.railContents = null;
	}

	private isRailSender(event: Electron.IpcMainEvent): boolean {
		const contents = this.railContents;
		return (
			contents !== null && !contents.isDestroyed() && event.sender === contents && event.senderFrame?.parent == null
		);
	}

	private popup(menu: Electron.Menu, anchorY: number | null): void {
		const window = this.actions.hostWindow();
		if (window === null || window.isDestroyed()) {
			menu.popup();
			return;
		}
		if (anchorY === null) {
			menu.popup({window});
			return;
		}
		const scale = this.actions.uiScale();
		const height = window.getContentBounds().height;
		menu.popup({
			window,
			x: Math.round(RAIL_WIDTH * scale),
			y: Math.round(Math.max(0, Math.min(height, anchorY * scale))),
		});
	}

	public showAccountsMenu(): void {
		const entries = this.actions.entries();
		const severalHosts =
			new Set(entries.filter((entry) => entry.state !== 'pending').map((entry) => entry.host)).size > 1;
		const template: Array<Electron.MenuItemConstructorOptions> = [
			...entries
				.filter((entry) => entry.state !== 'pending')
				.map(
					(entry): Electron.MenuItemConstructorOptions => ({
						label: severalHosts
							? t('desktop.tray.accountWithHost', {
									name: isolateBidiText(entry.displayName),
									host: isolateBidiText(entry.host),
								})
							: isolateBidiText(entry.displayName),
						sublabel: t('desktop.tabs.usernameOnHost', {
							username: isolateBidiText(entry.username),
							host: isolateBidiText(entry.host),
						}),
						type: 'radio',
						checked: entry.selected,
						click: () => this.actions.focus(entry.railId),
					}),
				),
			{type: 'separator'},
			{label: t('desktop.tabs.addAccount'), click: () => this.actions.add()},
			...(entries.length >= 2
				? [
						{
							label: this.actions.railHidden() ? t('desktop.tabs.menu.showRail') : t('desktop.tabs.menu.hideRail'),
							click: () => this.actions.toggleRail(),
						},
					]
				: []),
		];
		try {
			this.popup(Menu.buildFromTemplate(template), TITLEBAR_HEIGHT * this.actions.uiScale());
		} catch (error) {
			log.warn('Failed to show the accounts menu', {error});
		}
	}

	private showMenu(railId: string, anchorY: number | null): void {
		const entries = this.actions.entries();
		const index = entries.findIndex((entry) => entry.railId === railId);
		const entry = entries[index];
		if (entry === undefined) return;
		const open = menuItem('open', t('desktop.tabs.menu.open'), () => this.actions.focus(railId));
		const hideRail = menuItem('hideRail', t('desktop.tabs.menu.hideRail'), () => this.actions.toggleRail());
		const items: ReadonlyArray<RailMenuEntry> =
			entry.state === 'pending'
				? [
						open,
						menuItem('cancelSignIn', t('desktop.tabs.cancelSignIn'), () => this.actions.signOut(railId)),
						SEPARATOR,
						hideRail,
					]
				: [
						open,
						...(this.actions.canMarkRead(railId)
							? [menuItem('markRead', t('desktop.tabs.menu.markAllRead'), () => this.actions.markRead(railId))]
							: []),
						SEPARATOR,
						menuItem('moveUp', t('desktop.tabs.menu.moveUp'), () => this.actions.move(railId, index - 1), {
							enabled: entries[index - 1]?.groupKey === entry.groupKey,
						}),
						menuItem('moveDown', t('desktop.tabs.menu.moveDown'), () => this.actions.move(railId, index + 1), {
							enabled: entries[index + 1]?.groupKey === entry.groupKey,
						}),
						SEPARATOR,
						menuItem('unload', t('desktop.tabs.menu.unload'), () => this.actions.unload(railId), {
							enabled: this.actions.canUnload(railId),
						}),
						menuItem('signOut', t('desktop.tabs.menu.signOut'), () => this.actions.signOut(railId), {
							danger: true,
						}),
						SEPARATOR,
						hideRail,
					];
		const label =
			entry.state === 'pending'
				? t('desktop.tabs.signIn')
				: t('desktop.tabs.accessibleName', {
						displayName: isolateBidiText(entry.displayName),
						host: isolateBidiText(entry.host),
					});
		if (this.showOverlayMenu(label, items, anchorY)) return;
		try {
			this.popup(Menu.buildFromTemplate(items.map(nativeMenuItem)), anchorY);
		} catch (error) {
			log.warn('Failed to show the account rail menu', {error});
		}
	}

	private showOverlayMenu(label: string, items: ReadonlyArray<RailMenuEntry>, anchorY: number | null): boolean {
		const runs = new Map(items.flatMap((item) => ('separator' in item ? [] : [[item.id, item.run] as const])));
		const window = this.actions.hostWindow();
		const scale = this.actions.uiScale();
		const height = window === null || window.isDestroyed() ? 0 : window.getContentBounds().height;
		return this.actions.overlayMenu({
			label,
			entries: items.map(
				(item): DesktopOverlayMenuEntry =>
					'separator' in item
						? SEPARATOR
						: {id: item.id, label: item.label, enabled: item.enabled, danger: item.danger},
			),
			anchor:
				anchorY === null
					? null
					: {x: Math.round(RAIL_WIDTH * scale), y: Math.round(Math.max(0, Math.min(height, anchorY * scale)))},
			theme: railTheme(this.actions.theme()),
			direction: railDirection(),
			onSelect: (itemId) => runs.get(itemId)?.(),
			onClose: (restoreFocus) => this.actions.menuClosed(restoreFocus),
		});
	}
}
