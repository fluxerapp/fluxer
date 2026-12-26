// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import path from 'node:path';
import {isolateBidiText} from '@electron/common/BidiIsolation';
import {BUILD_CHANNEL, type BuildChannel} from '@electron/common/BuildChannel';
import {getDesktopWindowBehaviorSettings} from '@electron/common/DesktopConfig';
import {DESKTOP_APP_NAME} from '@electron/common/DesktopIdentity';
import {createChildLogger} from '@electron/common/Logger';
import type {
	TrayPresenceStatus as SharedTrayPresenceStatus,
	TrayActionPayload,
	TrayRuntimeStatePayload,
} from '@electron/common/Types';
import {
	getAccountEngineLabels,
	getAccountEngineSummaries,
	onAccountEngineSummaries,
} from '@electron/main/AccountEngineHost';
import {buildAccountMenuEntries, buildAccountMenuItems, createRefreshThrottle} from '@electron/main/AccountMenu';
import {getAppResourcesPath} from '@electron/main/DesktopDistributionPath';
import {getDesktopUpdateState, observeDesktopUpdateState} from '@electron/main/DesktopUpdateGate';
import {
	canCheckForUpdatesFromShell,
	checkForUpdatesFromShell,
	startDesktopUpdateFromShell,
} from '@electron/main/DesktopUpdatePrompt';
import {readKdePanelDark, readKdePanelDarkSync, watchKdePanelTheme} from '@electron/main/KdePanelTheme';
import {getLinuxDesktop} from '@electron/main/LinuxSession';
import {onLocaleChange, t} from '@electron/main/MainI18n';
import {isUsingDownloadedModBuild, selectModBuild} from '@electron/main/ModBuilds';
import {relaunchApp} from '@electron/main/ShellSelfUpdate';
import {getTabsViewLookup} from '@electron/main/TabsViewLookup';
import {renderTrayIcon, resolveTrayIconAppearance, trayIconFollowsSystemTheme} from '@electron/main/TrayIconImage';
import {describeUnreadBadge} from '@electron/main/UnreadBadge';
import {
	app,
	type BrowserWindow,
	clipboard,
	webContents as electronWebContents,
	Menu,
	nativeImage,
	nativeTheme,
	Tray,
} from 'electron';

const logger = createChildLogger('DesktopTray');
const ICON_DIR_NAMES: Record<BuildChannel, string> = {
	stable: 'icons-stable',
	canary: 'icons-canary',
	development: 'icons-development',
};
const TRAY_POSITION_GUIDS: Record<BuildChannel, string> = {
	stable: '11c70c9f-a35d-4328-9040-f722dc5fa0a0',
	canary: '1a39981b-b4cc-46a4-8f7e-9fce187110f5',
	development: 'd0070fe2-067b-419c-af26-6fd197700d63',
};
const APP_NAME = DESKTOP_APP_NAME;
const ICON_DIR_NAME = ICON_DIR_NAMES[BUILD_CHANNEL];
const TRAY_POSITION_GUID = TRAY_POSITION_GUIDS[BUILD_CHANNEL];

interface DesktopTrayController {
	createWindow: () => BrowserWindow;
	getMainWindow: () => BrowserWindow | null;
	hideWindow: () => void;
	setQuitting: (quitting: boolean) => void;
	showWindow: () => void;
}

let controller: DesktopTrayController | null = null;
let tray: Tray | null = null;
let initialTrayDesired: boolean | null = null;
let linuxTrayCreatedInProcess = false;
let linuxTrayRecreateWarningLogged = false;
let trayRestartRequested = false;
let pendingTrayMenuRefresh: NodeJS.Timeout | null = null;
let pendingTrayActionFlush: NodeJS.Timeout | null = null;
const trayActionBridgeWebContentsIds = new Set<number>();
let trayForcedExitTimer: NodeJS.Timeout | null = null;
interface PendingTrayAction {
	readonly payload: TrayActionPayload;
	readonly targetId: number | null;
}

let pendingTrayActions: Array<PendingTrayAction> = [];
let trayUnreadBadge = 0;
let trayBaseIcon: Electron.NativeImage | null = null;
let appliedTrayIconKey: string | null = null;
const trayIconCache = new Map<string, Electron.NativeImage>();

const MAX_PENDING_TRAY_ACTIONS = 16;
const ACCOUNT_MENU_REFRESH_INTERVAL_MS = 1000;
const LINUX_TRAY_MENU_ACTION_DELAY_MS = 25;
const TRAY_FORCED_EXIT_DELAY_MS = 5000;

type TrayPresenceStatus = SharedTrayPresenceStatus;

const trayState: TrayRuntimeStatePayload = {
	voiceConnected: false,
	voiceChannelLabel: null,
	selfMute: false,
	selfDeaf: false,
	presenceStatus: null,
	buildInfo: null,
	hidePersonalInformation: false,
	customCssOff: null,
};

const privacyListeners = new Set<() => void>();

export function onAccountMenuPrivacyChange(listener: () => void): () => void {
	privacyListeners.add(listener);
	return () => privacyListeners.delete(listener);
}

export function updateTrayRuntimeState(update: Partial<TrayRuntimeStatePayload>, webContentsId?: number): void {
	if (webContentsId !== undefined && !trayActionBridgeWebContentsIds.has(webContentsId)) {
		trackTrayActionBridge(webContentsId);
	}
	if (typeof update.buildInfo === 'string' && update.buildInfo !== trayState.buildInfo) {
		logger.info(`The renderer reported its build: ${update.buildInfo}`);
	}
	const privacyChanged =
		typeof update.hidePersonalInformation === 'boolean' &&
		update.hidePersonalInformation !== trayState.hidePersonalInformation;
	const changed = (Object.keys(update) as Array<keyof TrayRuntimeStatePayload>).some(
		(key) => update[key] !== trayState[key],
	);
	Object.assign(trayState, update);
	if (changed) refreshDesktopTrayMenu();
	if (privacyChanged) {
		for (const listener of Array.from(privacyListeners)) listener();
	}
	schedulePendingTrayActionFlush();
}

function trackTrayActionBridge(webContentsId: number): void {
	const contents = electronWebContents.fromId(webContentsId);
	if (contents === undefined || contents.isDestroyed()) return;
	trayActionBridgeWebContentsIds.add(webContentsId);
	contents.once('destroyed', () => trayActionBridgeWebContentsIds.delete(webContentsId));
}

function schedulePendingTrayActionFlush(): void {
	if (pendingTrayActionFlush) return;
	pendingTrayActionFlush = setTimeout(() => {
		pendingTrayActionFlush = null;
		flushPendingTrayActions();
	}, 0);
	pendingTrayActionFlush.unref?.();
}

function getLiveMainWindow(): BrowserWindow | null {
	const mainWindow = controller?.getMainWindow();
	if (!mainWindow || mainWindow.isDestroyed()) {
		return null;
	}
	return mainWindow;
}

const VOICE_TRAY_ACTIONS: ReadonlySet<TrayActionPayload['action']> = new Set([
	'toggle-mute',
	'toggle-deafen',
	'disconnect-voice',
]);

export function isVoiceTrayStateKey(key: string): boolean {
	return key === 'voiceConnected' || key === 'voiceChannelLabel' || key === 'selfMute' || key === 'selfDeaf';
}

function trayActionTarget(payload: TrayActionPayload): Electron.WebContents | null {
	const lookup = getTabsViewLookup();
	if (lookup !== null) {
		return VOICE_TRAY_ACTIONS.has(payload.action) ? lookup.leaseHolderContents() : lookup.activeContents();
	}
	return getLiveMainWindow()?.webContents ?? null;
}

function canSendTrayAction(webContents: Electron.WebContents): boolean {
	return (
		!webContents.isDestroyed() &&
		trayActionBridgeWebContentsIds.has(webContents.id) &&
		!webContents.isLoadingMainFrame() &&
		Boolean(webContents.getURL())
	);
}

function sendTrayAction(webContents: Electron.WebContents, payload: TrayActionPayload): boolean {
	try {
		webContents.send('tray-action', payload);
		return true;
	} catch (error) {
		logger.warn('Failed to send tray action to renderer', {action: payload.action, error});
		return false;
	}
}

function queueTrayAction(payload: TrayActionPayload): void {
	const target = trayActionTarget(payload);
	const tabs = getTabsViewLookup() !== null;
	if (target === null && tabs) {
		logger.debug('Dropped a tray action because no account view is open', {action: payload.action});
		return;
	}
	const targetId = tabs && target !== null ? target.id : null;
	if (payload.action === 'set-status') {
		pendingTrayActions = pendingTrayActions.filter(
			(action) => action.payload.action !== 'set-status' || action.targetId !== targetId,
		);
	}
	pendingTrayActions.push({payload, targetId});
	if (pendingTrayActions.length > MAX_PENDING_TRAY_ACTIONS) {
		const dropped = pendingTrayActions.shift();
		logger.warn('Dropped oldest pending tray action because the renderer bridge is not ready', {
			action: dropped?.payload.action,
			limit: MAX_PENDING_TRAY_ACTIONS,
		});
	}
	if (target === null) {
		ensureMainWindowVisible();
		return;
	}
	target.once('did-finish-load', schedulePendingTrayActionFlush);
}

function flushPendingTrayActions(): void {
	if (pendingTrayActions.length === 0) return;
	const actions = pendingTrayActions;
	pendingTrayActions = [];
	for (let index = 0; index < actions.length; index += 1) {
		const {payload: action, targetId} = actions[index];
		const target = trayActionTarget(action);
		if (targetId !== null && target?.id !== targetId) {
			logger.debug('Dropped a queued tray action because its account is no longer the target', {
				action: action.action,
			});
			continue;
		}
		if (target === null || !canSendTrayAction(target) || !sendTrayAction(target, action)) {
			pendingTrayActions.unshift(...actions.slice(index));
			return;
		}
	}
}

function dispatchTrayAction(payload: TrayActionPayload): void {
	const target = trayActionTarget(payload);
	if (target === null && VOICE_TRAY_ACTIONS.has(payload.action) && getTabsViewLookup() !== null) {
		logger.debug('Dropped a voice tray action because no account holds the call', {action: payload.action});
		return;
	}
	if (target === null || !canSendTrayAction(target)) {
		logger.debug('Queueing tray action until the renderer bridge is ready', {action: payload.action});
		queueTrayAction(payload);
		return;
	}
	if (!sendTrayAction(target, payload)) {
		queueTrayAction(payload);
	}
}

function requestAccountSwitch(accountKey: string): void {
	ensureMainWindowVisible();
	const lookup = getTabsViewLookup();
	if (lookup !== null) {
		lookup.focusAccountByKey(accountKey);
		return;
	}
	dispatchTrayAction({action: 'switch-account', accountKey});
}

export function requestAccountSwitcher(): void {
	ensureMainWindowVisible();
	const lookup = getTabsViewLookup();
	if (lookup !== null) {
		lookup.focusRail();
		return;
	}
	dispatchTrayAction({action: 'open-account-switcher'});
}

export function buildAccountSwitchMenuItems(): Array<Electron.MenuItemConstructorOptions> {
	const entries = buildAccountMenuEntries(getAccountEngineLabels(), getAccountEngineSummaries(), t, {
		hidePersonalInformation: trayState.hidePersonalInformation,
	});
	return buildAccountMenuItems(
		entries,
		{
			switchAccount: (accountKey) => runTrayMenuAction(() => requestAccountSwitch(accountKey)),
			openAccountSwitcher: () => runTrayMenuAction(requestAccountSwitcher),
		},
		t,
	);
}

export function hasActiveDesktopTray(): boolean {
	return Boolean(tray && !tray.isDestroyed());
}

function getCandidateIconDirs(): Array<string> {
	const candidates = [
		path.join(getAppResourcesPath(), 'icons'),
		path.join(getAppResourcesPath(), ICON_DIR_NAME),
		getAppResourcesPath(),
		path.join(app.getAppPath(), 'build_resources', ICON_DIR_NAME),
		path.resolve(process.cwd(), 'build_resources', ICON_DIR_NAME),
		path.resolve(process.cwd(), 'fluxer_desktop', 'build_resources', ICON_DIR_NAME),
		path.dirname(app.getPath('exe')),
	];
	return [...new Set(candidates)];
}

function createTrayImage(
	fileNames: Array<string>,
	options?: {
		resize?: {
			width: number;
			height: number;
		};
		template?: boolean;
	},
): Electron.NativeImage | null {
	for (const dir of getCandidateIconDirs()) {
		for (const fileName of fileNames) {
			const candidate = path.join(dir, fileName);
			if (!fs.existsSync(candidate)) {
				continue;
			}
			let image = nativeImage.createFromPath(candidate);
			if (image.isEmpty()) {
				logger.warn('Tray icon candidate could not be decoded', {candidate});
				continue;
			}
			if (options?.resize) {
				image = image.resize(options.resize);
			}
			if (options?.template) {
				image.setTemplateImage(true);
			}
			return image;
		}
	}
	return null;
}

function createTrayIcon(): Electron.NativeImage | null {
	if (process.platform === 'win32') {
		return (
			createTrayImage(['16x16.png'], {resize: {width: 16, height: 16}}) ??
			createTrayImage(['32x32.png'], {resize: {width: 16, height: 16}}) ??
			createTrayImage(['icon.ico', 'icon.png'])
		);
	}
	if (process.platform === 'darwin') {
		return (
			createTrayImage(['FluxerTrayTemplate.png'], {
				resize: {width: 16, height: 16},
				template: true,
			}) ??
			createTrayImage(['32x32.png', '16x16.png', '24x24.png', 'icon.png'], {
				resize: {width: 16, height: 16},
				template: true,
			})
		);
	}
	return createTrayImage(['256x256.png', '512x512.png', '128x128.png', '64x64.png', '48x48.png', 'icon.png']);
}

let darkKdePanel: boolean | null | undefined;
let kdePanelReadGeneration = 0;

function isKdeSession(): boolean {
	return process.platform === 'linux' && getLinuxDesktop() === 'kde';
}

function getDarkKdePanel(): boolean | null {
	if (!isKdeSession()) return null;
	if (darkKdePanel === undefined) darkKdePanel = readKdePanelDarkSync();
	return darkKdePanel;
}

function refreshKdePanelTheme(): void {
	if (!isKdeSession()) return;
	const generation = ++kdePanelReadGeneration;
	void readKdePanelDark()
		.then((dark) => {
			if (generation !== kdePanelReadGeneration) return;
			darkKdePanel = dark;
			syncTrayIcon(false);
		})
		.catch((error: unknown) => logger.warn('Could not read the KDE panel colours', {error}));
}

function resolveTrayIcon(): {key: string; image: Electron.NativeImage} | null {
	trayBaseIcon ??= createTrayIcon();
	if (!trayBaseIcon) return null;
	const settings = getDesktopWindowBehaviorSettings();
	const linuxDesktop = getLinuxDesktop();
	const appearance = resolveTrayIconAppearance({
		platform: process.platform,
		linuxDesktop,
		coloredTrayIcon: settings.coloredTrayIcon,
		monochromeTone: settings.monochromeTrayIconTone,
		darkWindowsTaskbar: nativeTheme.shouldUseDarkColorsForSystemIntegratedUI,
		darkKdePanel: getDarkKdePanel(),
	});
	const indicator = trayUnreadBadge !== 0;
	const key = `${appearance}:${indicator}`;
	let image = trayIconCache.get(key);
	if (!image) {
		image = renderTrayIcon(trayBaseIcon, appearance, indicator, process.platform, linuxDesktop);
		trayIconCache.set(key, image);
	}
	return {key, image};
}

function getTrayToolTip(): string {
	const description = describeUnreadBadge(trayUnreadBadge);
	return description ? t('desktop.tray.toolTipWithUnread', {appName: APP_NAME, description}) : APP_NAME;
}

function syncTrayIcon(force: boolean): void {
	if (!tray || tray.isDestroyed()) return;
	const icon = resolveTrayIcon();
	if (!icon) {
		logger.warn('Tray icon asset could not be reloaded; keeping existing tray image');
	} else if (force || icon.key !== appliedTrayIconKey) {
		tray.setImage(icon.image);
		appliedTrayIconKey = icon.key;
	}
	tray.setToolTip(getTrayToolTip());
}

export function setDesktopTrayUnreadBadge(badge: number): void {
	if (badge === trayUnreadBadge) return;
	trayUnreadBadge = badge;
	syncTrayIcon(false);
}

function settingsContents(): Electron.WebContents | null {
	const lookup = getTabsViewLookup();
	if (lookup === null) {
		const mainWindow = controller?.getMainWindow();
		return mainWindow && !mainWindow.isDestroyed() ? mainWindow.webContents : null;
	}
	const contents = lookup.activeContents();
	if (contents === null || contents.isDestroyed() || lookup.bindingFor(contents)?.state !== 'bound') return null;
	return contents;
}

function ensureMainWindowVisible(): void {
	if (!controller) return;
	const mainWindow = controller.getMainWindow();
	if (!mainWindow || mainWindow.isDestroyed()) {
		controller.createWindow();
	}
	controller.showWindow();
	refreshDesktopTrayMenu();
}

function toggleMainWindow(): void {
	if (!controller) return;
	const mainWindow = controller.getMainWindow();
	if (mainWindow && !mainWindow.isDestroyed() && mainWindow.isVisible() && !mainWindow.isMinimized()) {
		controller.hideWindow();
	} else {
		ensureMainWindowVisible();
	}
	refreshDesktopTrayMenu();
}

function armTrayForcedExit(reason: 'quit' | 'restart'): void {
	if (trayForcedExitTimer) return;
	trayForcedExitTimer = setTimeout(() => {
		logger.warn('Tray shutdown did not complete before the forced-exit timeout', {
			reason,
			timeoutMs: TRAY_FORCED_EXIT_DELAY_MS,
		});
		app.exit(0);
	}, TRAY_FORCED_EXIT_DELAY_MS);
	trayForcedExitTimer.unref?.();
}

export function quitFromTray(): void {
	if (!controller) {
		destroyDesktopTray();
		app.quit();
		armTrayForcedExit('quit');
		return;
	}
	controller.setQuitting(true);
	destroyDesktopTray();
	app.quit();
	armTrayForcedExit('quit');
}

function restartFromTray(): void {
	if (trayRestartRequested) return;
	trayRestartRequested = true;
	controller?.setQuitting(true);
	destroyDesktopTray();
	relaunchApp();
	app.quit();
	armTrayForcedExit('restart');
}

function runTrayMenuAction(action: () => void): void {
	const run = (): void => {
		try {
			action();
		} catch (error) {
			logger.error('Tray menu action failed', {error});
		}
	};
	if (process.platform !== 'linux') {
		run();
		return;
	}
	const timeout = setTimeout(run, LINUX_TRAY_MENU_ACTION_DELAY_MS);
	timeout.unref?.();
}

function buildTrayMenu(): Menu {
	const mainWindow = controller?.getMainWindow() ?? null;
	const visible = Boolean(
		mainWindow && !mainWindow.isDestroyed() && mainWindow.isVisible() && !mainWindow.isMinimized(),
	);
	const statusItem = (label: string, status: TrayPresenceStatus): Electron.MenuItemConstructorOptions => ({
		label,
		type: 'radio',
		checked: trayState.presenceStatus === status,
		click: () => {
			runTrayMenuAction(() => {
				trayState.presenceStatus = status;
				refreshDesktopTrayMenu();
				dispatchTrayAction({action: 'set-status', status});
			});
		},
	});
	const menuTemplate: Array<Electron.MenuItemConstructorOptions> = [
		{
			label: visible ? t('desktop.tray.hide', {appName: APP_NAME}) : t('desktop.tray.show', {appName: APP_NAME}),
			click: () => {
				runTrayMenuAction(() => {
					if (visible) {
						controller?.hideWindow();
						refreshDesktopTrayMenu();
					} else {
						ensureMainWindowVisible();
					}
				});
			},
		},
		{
			label: t('desktop.tray.openSettings'),
			click: () => {
				runTrayMenuAction(() => {
					ensureMainWindowVisible();
					const contents = settingsContents();
					if (contents === null) return;
					const send = (): void => {
						if (!contents.isDestroyed()) contents.send('open-settings');
					};
					if (contents.isLoading() || !contents.getURL()) contents.once('did-finish-load', send);
					else send();
				});
			},
		},
		{type: 'separator'},
		{
			label: t('desktop.tray.status'),
			submenu: [
				statusItem(t('desktop.tray.statusOnline'), 'online'),
				statusItem(t('desktop.tray.statusIdle'), 'idle'),
				statusItem(t('desktop.tray.statusDnd'), 'dnd'),
				statusItem(t('desktop.tray.statusInvisible'), 'invisible'),
			],
		},
	];
	const accountItems = buildAccountSwitchMenuItems();
	if (accountItems.length > 0) {
		menuTemplate.push({label: t('desktop.tray.accounts'), submenu: accountItems});
	}
	if (trayState.voiceConnected) {
		menuTemplate.push({type: 'separator'});
		menuTemplate.push({
			label: t(trayState.selfMute ? 'desktop.tray.unmuteMic' : 'desktop.tray.muteMic'),
			click: () => runTrayMenuAction(() => dispatchTrayAction({action: 'toggle-mute'})),
		});
		menuTemplate.push({
			label: t(trayState.selfDeaf ? 'desktop.tray.undeafen' : 'desktop.tray.deafen'),
			click: () => runTrayMenuAction(() => dispatchTrayAction({action: 'toggle-deafen'})),
		});
		menuTemplate.push({
			label: trayState.voiceChannelLabel
				? t('desktop.tray.disconnectFrom', {channel: isolateBidiText(trayState.voiceChannelLabel)})
				: t('desktop.tray.disconnectVoice'),
			click: () => runTrayMenuAction(() => dispatchTrayAction({action: 'disconnect-voice'})),
		});
	}
	menuTemplate.push({type: 'separator'});
	if (trayState.customCssOff !== null) {
		menuTemplate.push({
			label: t(trayState.customCssOff ? 'desktop.tray.turnOnCustomCss' : 'desktop.tray.turnOffCustomCss'),
			click: () => runTrayMenuAction(() => dispatchTrayAction({action: 'toggle-custom-css'})),
		});
	}
	const desktopUpdate = getDesktopUpdateState();
	if (desktopUpdate.available) {
		menuTemplate.push({
			label: t(desktopUpdate.replacesShell === true ? 'desktop.tray.restartToUpdate' : 'desktop.tray.reloadToUpdate', {
				appName: APP_NAME,
			}),
			click: () => runTrayMenuAction(startDesktopUpdateFromShell),
		});
	}
	if (canCheckForUpdatesFromShell()) {
		menuTemplate.push({
			label: t('desktop.tray.checkForUpdates'),
			click: () =>
				runTrayMenuAction(() => {
					void checkForUpdatesFromShell();
				}),
		});
	}
	if (trayState.buildInfo) {
		menuTemplate.push({
			label: t('desktop.tray.copyBuildInfo'),
			click: () => {
				runTrayMenuAction(() => {
					void clipboard.writeText(trayState.buildInfo ?? '').catch((error) => {
						logger.error('Failed to copy build info to the clipboard', {error});
					});
				});
			},
		});
	}
	menuTemplate.push({type: 'separator'});
	if (isUsingDownloadedModBuild()) {
		menuTemplate.push({
			label: 'Go back to the built-in version',
			click: () =>
				runTrayMenuAction(() => {
					selectModBuild(null);
					restartFromTray();
				}),
		});
	}
	menuTemplate.push({
		label: t('desktop.tray.restart', {appName: APP_NAME}),
		click: () => runTrayMenuAction(restartFromTray),
	});
	menuTemplate.push({
		label: t('desktop.tray.quit', {appName: APP_NAME}),
		click: () => runTrayMenuAction(quitFromTray),
	});
	return Menu.buildFromTemplate(menuTemplate);
}

function createTray(): Tray | null {
	const trayIcon = resolveTrayIcon();
	if (!trayIcon) {
		logger.warn('Tray icon asset could not be resolved; tray disabled');
		return null;
	}
	try {
		const nextTray =
			process.platform === 'darwin' ? new Tray(trayIcon.image, TRAY_POSITION_GUID) : new Tray(trayIcon.image);
		appliedTrayIconKey = trayIcon.key;
		nextTray.setToolTip(getTrayToolTip());
		nextTray.setContextMenu(buildTrayMenu());
		if (process.platform !== 'darwin') {
			nextTray.on('click', toggleMainWindow);
		}
		nextTray.on('double-click', ensureMainWindowVisible);
		if (process.platform === 'linux') {
			linuxTrayCreatedInProcess = true;
			linuxTrayRecreateWarningLogged = false;
		}
		return nextTray;
	} catch (error) {
		logger.error('Failed to create tray icon:', error);
		return null;
	}
}

function canCreateTray(lifecycleLocked: boolean): boolean {
	if (lifecycleLocked) return false;
	if (process.platform !== 'linux' || !linuxTrayCreatedInProcess) return true;
	if (!linuxTrayRecreateWarningLogged) {
		linuxTrayRecreateWarningLogged = true;
		logger.warn('Suppressing Linux tray recreation after a tray was already created in this process');
	}
	return false;
}

function setCurrentTrayContextMenu(): void {
	if (!tray || tray.isDestroyed()) return;
	try {
		tray.setContextMenu(buildTrayMenu());
	} catch (error) {
		logger.warn('Failed to refresh desktop tray context menu', {error});
	}
}

export function refreshDesktopTrayMenu(): void {
	if (!tray || tray.isDestroyed()) return;
	if (process.platform !== 'linux') {
		setCurrentTrayContextMenu();
		return;
	}
	if (pendingTrayMenuRefresh) return;
	pendingTrayMenuRefresh = setTimeout(() => {
		pendingTrayMenuRefresh = null;
		setCurrentTrayContextMenu();
	}, 0);
	pendingTrayMenuRefresh.unref?.();
}

function revealHiddenWindowIfTrayUnavailable(): void {
	if (hasActiveDesktopTray() || !controller) return;
	const mainWindow = controller.getMainWindow();
	if (mainWindow && !mainWindow.isDestroyed() && !mainWindow.isVisible()) {
		controller.showWindow();
	}
}

export function applyDesktopWindowBehaviorSettings(): void {
	const settings = getDesktopWindowBehaviorSettings();
	if (initialTrayDesired === null) {
		initialTrayDesired = settings.showTrayIcon;
	}
	const lifecycleLocked = process.platform === 'linux' && settings.showTrayIcon !== initialTrayDesired;
	if (!settings.showTrayIcon) {
		if (!lifecycleLocked) {
			if (tray && !tray.isDestroyed()) {
				tray.destroy();
			}
			tray = null;
		}
		revealHiddenWindowIfTrayUnavailable();
		return;
	}
	if (!tray || tray.isDestroyed()) {
		if (canCreateTray(lifecycleLocked)) {
			tray = createTray();
		}
	} else {
		syncTrayIcon(true);
	}
	refreshDesktopTrayMenu();
	revealHiddenWindowIfTrayUnavailable();
}

export function desktopTrayChangePendingRestart(): boolean {
	if (process.platform !== 'linux' || initialTrayDesired === null) return false;
	return getDesktopWindowBehaviorSettings().showTrayIcon !== initialTrayDesired;
}

let trayLocaleSubscribed = false;
const accountMenuRefresh = createRefreshThrottle(() => refreshDesktopTrayMenu(), ACCOUNT_MENU_REFRESH_INTERVAL_MS);

export function initializeDesktopTray(nextController: DesktopTrayController): void {
	controller = nextController;
	applyDesktopWindowBehaviorSettings();
	if (!trayLocaleSubscribed) {
		trayLocaleSubscribed = true;
		onLocaleChange(() => {
			if (tray && !tray.isDestroyed()) {
				tray.setToolTip(getTrayToolTip());
			}
			refreshDesktopTrayMenu();
		});
		if (trayIconFollowsSystemTheme(process.platform, getLinuxDesktop())) {
			nativeTheme.on('updated', () => {
				syncTrayIcon(false);
				refreshKdePanelTheme();
			});
		}
		if (isKdeSession()) {
			watchKdePanelTheme(refreshKdePanelTheme);
			refreshKdePanelTheme();
		}
		observeDesktopUpdateState(refreshDesktopTrayMenu);
		onAccountEngineSummaries(accountMenuRefresh.schedule);
	}
}

export function destroyDesktopTray(): void {
	const existingTray = tray;
	tray = null;
	controller = null;
	trayActionBridgeWebContentsIds.clear();
	pendingTrayActions = [];
	accountMenuRefresh.cancel();
	if (pendingTrayMenuRefresh) {
		clearTimeout(pendingTrayMenuRefresh);
		pendingTrayMenuRefresh = null;
	}
	if (pendingTrayActionFlush) {
		clearTimeout(pendingTrayActionFlush);
		pendingTrayActionFlush = null;
	}
	if (existingTray && !existingTray.isDestroyed()) {
		try {
			existingTray.removeAllListeners();
		} catch (error) {
			logger.warn('Failed to remove desktop tray listeners cleanly', {error});
		}
		try {
			existingTray.setContextMenu(null);
		} catch (error) {
			logger.warn('Failed to clear desktop tray context menu cleanly', {error});
		}
		try {
			existingTray.destroy();
		} catch (error) {
			logger.warn('Failed to destroy desktop tray icon cleanly', {error});
		}
	}
}
