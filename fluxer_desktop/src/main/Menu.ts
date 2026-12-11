// SPDX-License-Identifier: AGPL-3.0-or-later

import {DESKTOP_APP_NAME} from '@electron/common/DesktopIdentity';
import {registeredDesktopInstanceOrigins} from '@electron/main/DesktopOutboundHTTP';
import {quitFromTray} from '@electron/main/DesktopTray';
import {canCheckForUpdatesFromShell, checkForUpdatesFromShell} from '@electron/main/DesktopUpdatePrompt';
import {onLocaleChange, t} from '@electron/main/MainI18n';
import {openExternalDeduped} from '@electron/main/OpenExternal';
import {buildTroubleshootingMenuItems} from '@electron/main/Troubleshooting';
import {
	closeWindowFromUser,
	getMainWindow,
	reloadWindowAfterBootStateFlush,
	toggleWindowDevTools,
} from '@electron/main/Window';
import {isOfficialInstanceHost, OFFICIAL_FEEDBACK_URL} from '@fluxer/instance_bootstrap/src/OfficialInstance';
import {app, type BaseWindow, BrowserWindow, Menu, type MenuItem, type MenuItemConstructorOptions} from 'electron';

const MACOS_HELP_MENU_TITLE_AUTODETECT_OPT_OUT = '\u200C';

function checkForUpdatesItem(): MenuItemConstructorOptions {
	return {
		label: t('desktop.appMenu.checkForUpdates'),
		click: () => {
			void checkForUpdatesFromShell();
		},
	};
}

function buildTemplate(): Array<MenuItemConstructorOptions> {
	const appName = DESKTOP_APP_NAME;
	const isMac = process.platform === 'darwin';
	const template: Array<MenuItemConstructorOptions> = [];
	if (isMac) {
		template.push({
			label: appName,
			submenu: [
				{
					role: 'about',
					label: t('desktop.appMenu.about', {appName}),
				},
				...(canCheckForUpdatesFromShell() ? [checkForUpdatesItem()] : []),
				{type: 'separator'},
				{
					label: t('desktop.appMenu.preferences'),
					accelerator: 'Cmd+,',
					click: () => {
						const mainWindow = getMainWindow();
						if (mainWindow) {
							mainWindow.webContents.send('open-settings');
						}
					},
				},
				{type: 'separator'},
				{role: 'services', label: t('desktop.appMenu.services')},
				{type: 'separator'},
				{
					role: 'hide',
					label: t('desktop.appMenu.hide', {appName}),
				},
				{role: 'hideOthers', label: t('desktop.appMenu.hideOthers')},
				{role: 'unhide', label: t('desktop.appMenu.showAll')},
				{type: 'separator'},
				{
					role: 'quit',
					label: t('desktop.appMenu.quit', {appName}),
				},
			],
		});
	}
	template.push({
		label: t('desktop.appMenu.file'),
		submenu: isMac
			? [{role: 'close', label: t('desktop.appMenu.close')}]
			: [
					{
						label: t('desktop.appMenu.preferencesPlain'),
						accelerator: 'Ctrl+,',
						click: () => {
							const mainWindow = getMainWindow();
							if (mainWindow) {
								mainWindow.webContents.send('open-settings');
							}
						},
					},
					{type: 'separator'},
					{
						label: t('desktop.appMenu.exit'),
						click: quitFromTray,
					},
				],
	});
	template.push({
		label: t('desktop.appMenu.edit'),
		submenu: [
			{role: 'undo', label: t('desktop.appMenu.undo')},
			{role: 'redo', label: t('desktop.appMenu.redo')},
			{type: 'separator'},
			{role: 'cut', label: t('desktop.appMenu.cut')},
			{role: 'copy', label: t('desktop.appMenu.copy')},
			{role: 'paste', label: t('desktop.appMenu.paste')},
			...(isMac
				? [
						{role: 'pasteAndMatchStyle' as const, label: t('desktop.appMenu.pasteAndMatchStyle')},
						{role: 'delete' as const, label: t('desktop.appMenu.delete')},
						{role: 'selectAll' as const, label: t('desktop.appMenu.selectAll')},
						{type: 'separator' as const},
						{
							label: t('desktop.appMenu.speech'),
							submenu: [
								{role: 'startSpeaking' as const, label: t('desktop.appMenu.startSpeaking')},
								{role: 'stopSpeaking' as const, label: t('desktop.appMenu.stopSpeaking')},
							],
						},
					]
				: [
						{role: 'delete' as const, label: t('desktop.appMenu.delete')},
						{type: 'separator' as const},
						{role: 'selectAll' as const, label: t('desktop.appMenu.selectAll')},
					]),
		],
	});
	const zoomInHandler = () => {
		const mainWindow = getMainWindow();
		if (mainWindow) {
			mainWindow.webContents.send('zoom-in');
		}
	};
	template.push({
		label: t('desktop.appMenu.view'),
		submenu: [
			{
				label: t('desktop.appMenu.reload'),
				accelerator: 'CmdOrCtrl+R',
				click: (_menuItem, browserWindow) => {
					const targetWindow = browserWindow instanceof BrowserWindow ? browserWindow : getMainWindow();
					if (targetWindow) reloadWindowAfterBootStateFlush(targetWindow, false);
				},
			},
			{
				label: t('desktop.appMenu.forceReload'),
				accelerator: 'Shift+CmdOrCtrl+R',
				click: (_menuItem, browserWindow) => {
					const targetWindow = browserWindow instanceof BrowserWindow ? browserWindow : getMainWindow();
					if (targetWindow) reloadWindowAfterBootStateFlush(targetWindow, true);
				},
			},
			{
				label: t('desktop.appMenu.toggleDeveloperTools'),
				accelerator: isMac ? 'Alt+Command+I' : 'Ctrl+Shift+I',
				click: (_menuItem, browserWindow) => {
					const targetWindow = browserWindow instanceof BrowserWindow ? browserWindow : getMainWindow();
					if (targetWindow) {
						toggleWindowDevTools(targetWindow);
					}
				},
			},
			{type: 'separator'},
			{
				label: t('desktop.appMenu.actualSize'),
				accelerator: 'CmdOrCtrl+0',
				click: () => {
					const mainWindow = getMainWindow();
					if (mainWindow) {
						mainWindow.webContents.send('zoom-reset');
					}
				},
			},
			{
				label: t('desktop.appMenu.zoomIn'),
				accelerator: 'CmdOrCtrl+Plus',
				click: zoomInHandler,
			},
			{
				label: t('desktop.appMenu.zoomIn'),
				accelerator: 'CmdOrCtrl+=',
				visible: false,
				click: zoomInHandler,
			},
			{
				label: t('desktop.appMenu.zoomOut'),
				accelerator: 'CmdOrCtrl+-',
				click: () => {
					const mainWindow = getMainWindow();
					if (mainWindow) {
						mainWindow.webContents.send('zoom-out');
					}
				},
			},
			{type: 'separator'},
			{role: 'togglefullscreen', label: t('desktop.appMenu.toggleFullScreen')},
		],
	});
	template.push({
		label: t('desktop.appMenu.window'),
		...(isMac ? {role: 'window' as const} : {}),
		submenu: [
			isMac
				? {role: 'minimize', label: t('desktop.appMenu.minimize')}
				: {
						label: t('desktop.appMenu.minimize'),
						click: (_menuItem: MenuItem, browserWindow: BaseWindow | undefined) => {
							const targetWindow = browserWindow ?? getMainWindow();
							if (targetWindow && !targetWindow.isDestroyed()) {
								targetWindow.minimize();
							}
						},
					},
			...(isMac
				? [
						{role: 'zoom' as const, label: t('desktop.appMenu.zoomWindow')},
						{type: 'separator' as const},
						{role: 'front' as const, label: t('desktop.appMenu.bringAllToFront')},
					]
				: [
						{
							label: t('desktop.appMenu.close'),
							click: (_menuItem: MenuItem, browserWindow: BaseWindow | undefined) => {
								const targetWindow = browserWindow ?? getMainWindow();
								if (targetWindow && !targetWindow.isDestroyed()) {
									if (targetWindow instanceof BrowserWindow) {
										closeWindowFromUser(targetWindow);
									} else {
										targetWindow.close();
									}
								}
							},
						},
					]),
		],
	});
	template.push({
		label: isMac
			? `${t('desktop.appMenu.help')}${MACOS_HELP_MENU_TITLE_AUTODETECT_OPT_OUT}`
			: t('desktop.appMenu.help'),
		submenu: [
			...(isMac || !canCheckForUpdatesFromShell() ? [] : [checkForUpdatesItem(), {type: 'separator' as const}]),
			{
				label: t('desktop.appMenu.website'),
				click: async () => {
					await openExternalDeduped('https://fluxer.com');
				},
			},
			{
				label: t('desktop.appMenu.github'),
				click: async () => {
					await openExternalDeduped('https://github.com/fluxerapp/fluxer');
				},
			},
			{type: 'separator'},
			...(usesOfficialInstance()
				? [
						{
							label: t('desktop.appMenu.reportIssue'),
							click: async () => {
								await openExternalDeduped(OFFICIAL_FEEDBACK_URL);
							},
						},
						{type: 'separator' as const},
					]
				: []),
			{
				label: t('desktop.appMenu.troubleshooting'),
				submenu: buildTroubleshootingMenuItems(),
			},
		],
	});
	return template;
}

function usesOfficialInstance(): boolean {
	return registeredDesktopInstanceOrigins().some(isOfficialInstanceHost);
}

let subscribed = false;
let builtForOfficialInstance = false;

function applyApplicationMenu(): void {
	builtForOfficialInstance = usesOfficialInstance();
	Menu.setApplicationMenu(Menu.buildFromTemplate(buildTemplate()));
}

export function createApplicationMenu(): void {
	applyApplicationMenu();
	if (!subscribed) {
		subscribed = true;
		onLocaleChange(applyApplicationMenu);
		app.on('browser-window-focus', () => {
			if (usesOfficialInstance() !== builtForOfficialInstance) applyApplicationMenu();
		});
	}
}
