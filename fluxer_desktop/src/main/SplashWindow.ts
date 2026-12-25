// SPDX-License-Identifier: AGPL-3.0-or-later

import {pathToFileURL} from 'node:url';
import {createChildLogger} from '@electron/common/Logger';
import {getDesktopDistributionPath} from '@electron/main/DesktopDistributionPath';
import {isHeadless} from '@electron/main/HeadlessLaunch';
import {getNativeLocale, t} from '@electron/main/MainI18n';
import {isModuleLaunchGranted} from '@electron/main/ModuleBootHandoff';
import {app, BrowserWindow, type IpcMainEvent, ipcMain, nativeTheme} from 'electron';

const SPLASH_WINDOW_WIDTH = 300;
const SPLASH_WINDOW_HEIGHT_DARWIN = 300;
const SPLASH_WINDOW_HEIGHT_DEFAULT = 350;
const SPLASH_BACKGROUND_COLOR = '#1a1a1a';
const SPLASH_ACTION_LABEL_MAX_LENGTH = 48;
const SPLASH_MESSAGE_MAX_LENGTH = 320;
const SPLASH_PROGRESS_MAX = 100;

const SPLASH_READY_WATCHDOG_MS = 3000;
const SPLASH_CLOSE_DELAY_MS = 100;

const DESKTOP_SPLASH_STATE_CHANNEL = 'desktop-splash:state';
const DESKTOP_SPLASH_READY_CHANNEL = 'desktop-splash:ready';
const DESKTOP_SPLASH_RETRY_NOW_CHANNEL = 'desktop-splash:retry-now';
const DESKTOP_SPLASH_QUIT_CHANNEL = 'desktop-splash:quit';
const DESKTOP_SPLASH_OPEN_DOWNLOAD_CHANNEL = 'desktop-splash:open-download';
const DESKTOP_SPLASH_NETWORK_ONLINE_CHANNEL = 'desktop-splash:network-online';
const DESKTOP_SPLASH_OPEN_LOGS_CHANNEL = 'desktop-splash:open-logs';
const DESKTOP_SPLASH_COPY_DIAGNOSTICS_CHANNEL = 'desktop-splash:copy-diagnostics';

export const SplashStatus = Object.freeze({
	CHECKING_FOR_UPDATES: 'checking-for-updates',
	DOWNLOADING_UPDATES: 'downloading-updates',
	INSTALLING_UPDATES: 'installing-updates',
	VERIFYING: 'verifying',
	UPDATE_FAILURE: 'update-failure',
	DOWNLOAD_STALLED: 'download-stalled',
	SHELL_UPDATE_DOWNLOADING: 'shell-update-downloading',
	SHELL_UPDATE_RESTARTING: 'shell-update-restarting',
	BLOCKED_UPDATE_REQUIRED: 'blocked-update-required',
	BLOCKED_UPDATE_UNREACHABLE: 'blocked-update-unreachable',
	BLOCKED_SHELL_UPDATE: 'blocked-shell-update',
	BLOCKED_UNSUPPORTED_BUILD: 'blocked-unsupported-build',
	LAUNCHING: 'launching',
	UNREACHABLE_LAUNCH: 'unreachable-launch',
	WAITING_LOCAL_NETWORK: 'waiting-local-network',
} as const);

export type SplashStatus = (typeof SplashStatus)[keyof typeof SplashStatus];

const SplashActionKind = Object.freeze({
	RETRY: 'retry',
	DOWNLOAD: 'download',
	QUIT: 'quit',
} as const);

type SplashActionKind = (typeof SplashActionKind)[keyof typeof SplashActionKind];

export interface SplashActionDescriptor {
	readonly kind: SplashActionKind;
}

interface SerializedSplashAction {
	readonly kind: SplashActionKind;
	readonly label: string;
}

export const SplashAction = Object.freeze({
	RETRY: Object.freeze({kind: SplashActionKind.RETRY}),
	DOWNLOAD: Object.freeze({kind: SplashActionKind.DOWNLOAD}),
	QUIT: Object.freeze({kind: SplashActionKind.QUIT}),
} as const satisfies Readonly<Record<string, SplashActionDescriptor>>);

const SPLASH_ACTION_LABEL_KEYS: Readonly<Record<SplashActionKind, string>> = Object.freeze({
	[SplashActionKind.RETRY]: 'desktop.splash.retryNow',
	[SplashActionKind.DOWNLOAD]: 'desktop.splash.downloadUpdate',
	[SplashActionKind.QUIT]: 'desktop.splash.quit',
});

const SPLASH_STRING_KEYS = Object.freeze({
	windowTitle: 'desktop.splash.windowTitle',
	checkingForUpdates: 'desktop.splash.checkingForUpdates',
	downloadingUpdates: 'desktop.splash.downloadingUpdates',
	installingUpdates: 'desktop.splash.installingUpdates',
	verifying: 'desktop.splash.verifying',
	downloadStalled: 'desktop.splash.downloadStalled',
	updateFailed: 'desktop.splash.updateFailed',
	shellUpdateDownloading: 'desktop.splash.shellUpdateDownloading',
	shellUpdateRestarting: 'desktop.splash.shellUpdateRestarting',
	blockedUpdateRequired: 'desktop.splash.blockedUpdateRequired',
	blockedUpdateUnreachable: 'desktop.splash.blockedUpdateUnreachable',
	blockedShellUpdate: 'desktop.splash.blockedShellUpdate',
	blockedUnsupportedBuild: 'desktop.splash.blockedUnsupportedBuild',
	launching: 'desktop.splash.launching',
	unreachableLaunch: 'desktop.splash.unreachableLaunch',
	waitingLocalNetwork: 'desktop.splash.waitingLocalNetwork',
	downloadAmount: 'desktop.splash.downloadAmount',
	downloadAmountWithSpeed: 'desktop.splash.downloadAmountWithSpeed',
	speedMegabytes: 'desktop.splash.speedMegabytes',
	speedKilobytes: 'desktop.splash.speedKilobytes',
	openLogs: 'desktop.splash.openLogs',
	copyDiagnostics: 'desktop.splash.copyDiagnostics',
	copied: 'desktop.splash.copied',
} as const);

type SplashStrings = {readonly [Name in keyof typeof SPLASH_STRING_KEYS]: string};

export interface SplashState {
	readonly status: SplashStatus;
	readonly current?: number | null;
	readonly total?: number | null;
	readonly progress?: number | null;
	readonly seconds?: number | null;
	readonly receivedBytes?: number | null;
	readonly totalBytes?: number | null;
	readonly bytesPerSecond?: number | null;
	readonly action?: SplashActionDescriptor | null;
	readonly message?: string | null;
}

interface SerializedSplashState {
	readonly status: SplashStatus;
	readonly current: number | null;
	readonly total: number | null;
	readonly progress: number | null;
	readonly seconds: number | null;
	readonly receivedBytes: number | null;
	readonly totalBytes: number | null;
	readonly bytesPerSecond: number | null;
	readonly action: SerializedSplashAction | null;
	readonly message: string | null;
	readonly locale: string;
	readonly strings: SplashStrings;
}

type SplashListener = () => void;

const logger = createChildLogger('SplashWindow');
const SPLASH_STATUSES = new Set<string>(Object.values(SplashStatus));
const SPLASH_ACTION_KINDS = new Set<string>(Object.values(SplashActionKind));
const retryListeners = new Set<SplashListener>();
const quitListeners = new Set<SplashListener>();
const networkOnlineListeners = new Set<SplashListener>();
const openDownloadListeners = new Set<SplashListener>();
const openLogsListeners = new Set<SplashListener>();
const copyDiagnosticsListeners = new Set<SplashListener>();

let splashWindow: BrowserWindow | null = null;
let splashIpcRegistered = false;
let affordanceLatched = false;
let lastSerializedState: SerializedSplashState | null = null;
let readyWatchdog: NodeJS.Timeout | null = null;
let themeSourceBeforeSplash: typeof nativeTheme.themeSource | null = null;
let darkThemePendingShow = false;

function toSplashCount(value: number | null | undefined): number | null {
	if (typeof value !== 'number' || !Number.isFinite(value)) return null;
	return Math.max(0, Math.trunc(value));
}

function toSplashProgress(value: number | null | undefined): number | null {
	if (typeof value !== 'number' || !Number.isFinite(value)) return null;
	return Math.min(SPLASH_PROGRESS_MAX, Math.max(0, value));
}

function toSplashText(value: string | null | undefined, maxLength: number): string | null {
	if (typeof value !== 'string') return null;
	const trimmed = value.trim();
	if (trimmed.length === 0) return null;
	return trimmed.slice(0, maxLength);
}

function toSplashAction(action: SplashActionDescriptor | null | undefined): SerializedSplashAction | null {
	if (action == null || typeof action !== 'object') return null;
	if (!SPLASH_ACTION_KINDS.has(action.kind)) return null;
	const label = toSplashText(t(SPLASH_ACTION_LABEL_KEYS[action.kind]), SPLASH_ACTION_LABEL_MAX_LENGTH);
	if (label == null) return null;
	return {kind: action.kind, label};
}

function resolveSplashStrings(): SplashStrings {
	const strings = {} as Record<keyof typeof SPLASH_STRING_KEYS, string>;
	for (const [name, key] of Object.entries(SPLASH_STRING_KEYS) as Array<[keyof typeof SPLASH_STRING_KEYS, string]>) {
		strings[name] = t(key);
	}
	return strings;
}

function serializeSplashState(state: SplashState): SerializedSplashState {
	return {
		status: SPLASH_STATUSES.has(state.status) ? state.status : SplashStatus.CHECKING_FOR_UPDATES,
		current: toSplashCount(state.current),
		total: toSplashCount(state.total),
		progress: toSplashProgress(state.progress),
		seconds: toSplashCount(state.seconds),
		receivedBytes: toSplashCount(state.receivedBytes),
		totalBytes: toSplashCount(state.totalBytes),
		bytesPerSecond: toSplashCount(state.bytesPerSecond),
		action: toSplashAction(state.action),
		message: toSplashText(state.message, SPLASH_MESSAGE_MAX_LENGTH),
		locale: getNativeLocale(),
		strings: resolveSplashStrings(),
	};
}

function hasSplashAffordance(state: SerializedSplashState): boolean {
	return state.action != null;
}

function addSplashListener(listeners: Set<SplashListener>, listener: SplashListener): () => void {
	listeners.add(listener);
	return () => {
		listeners.delete(listener);
	};
}

function emitSplashListeners(listeners: Set<SplashListener>): void {
	for (const listener of Array.from(listeners)) {
		try {
			listener();
		} catch (error) {
			logger.error('A splash listener threw', error);
		}
	}
}

function isSplashSender(event: IpcMainEvent): boolean {
	return splashWindow != null && !splashWindow.isDestroyed() && event.sender === splashWindow.webContents;
}

function showSplashWindow(reason: 'ready' | 'watchdog'): void {
	if (readyWatchdog != null) {
		clearTimeout(readyWatchdog);
		readyWatchdog = null;
	}
	const window = splashWindow;
	if (window == null || window.isDestroyed() || window.isVisible() || isHeadless()) return;
	if (reason === 'watchdog') {
		logger.warn('The splash preload never reported ready, showing the window anyway');
	}
	applySplashTheme();
	window.showInactive();
}

function registerSplashIpc(): void {
	if (splashIpcRegistered) return;
	splashIpcRegistered = true;
	ipcMain.on(DESKTOP_SPLASH_READY_CHANNEL, (event) => {
		if (!isSplashSender(event)) return;
		event.sender.send(
			DESKTOP_SPLASH_STATE_CHANNEL,
			lastSerializedState ?? serializeSplashState({status: SplashStatus.CHECKING_FOR_UPDATES}),
		);
		showSplashWindow('ready');
	});
	ipcMain.on(DESKTOP_SPLASH_RETRY_NOW_CHANNEL, (event) => {
		if (!isSplashSender(event)) return;
		emitSplashListeners(retryListeners);
	});
	ipcMain.on(DESKTOP_SPLASH_QUIT_CHANNEL, (event) => {
		if (!isSplashSender(event)) return;
		emitSplashListeners(quitListeners);
	});
	ipcMain.on(DESKTOP_SPLASH_NETWORK_ONLINE_CHANNEL, (event) => {
		if (!isSplashSender(event)) return;
		emitSplashListeners(networkOnlineListeners);
	});
	ipcMain.on(DESKTOP_SPLASH_OPEN_DOWNLOAD_CHANNEL, (event) => {
		if (!isSplashSender(event)) return;
		emitSplashListeners(openDownloadListeners);
	});
	ipcMain.on(DESKTOP_SPLASH_OPEN_LOGS_CHANNEL, (event) => {
		if (!isSplashSender(event)) return;
		emitSplashListeners(openLogsListeners);
	});
	ipcMain.on(DESKTOP_SPLASH_COPY_DIAGNOSTICS_CHANNEL, (event) => {
		if (!isSplashSender(event)) return;
		emitSplashListeners(copyDiagnosticsListeners);
	});
}

function registerSplashDiagnostics(window: BrowserWindow): void {
	window.webContents.on('did-fail-load', (_event, errorCode, errorDescription, validatedUrl) => {
		logger.error('The splash document failed to load', {errorCode, errorDescription, validatedUrl});
	});
	window.webContents.on('preload-error', (_event, preloadPath, error) => {
		logger.error('The splash preload threw', {preloadPath, error});
	});
	window.webContents.on('console-message', (details) => {
		logger.info('The splash renderer logged', {
			level: details.level,
			message: details.message,
			line: details.lineNumber,
		});
	});
}

export function openSplashWindow(): BrowserWindow {
	const existing = splashWindow;
	if (existing != null && !existing.isDestroyed()) {
		return existing;
	}
	registerSplashIpc();
	darkThemePendingShow = true;
	const window = new BrowserWindow({
		width: SPLASH_WINDOW_WIDTH,
		height: process.platform === 'darwin' ? SPLASH_WINDOW_HEIGHT_DARWIN : SPLASH_WINDOW_HEIGHT_DEFAULT,
		frame: false,
		hasShadow: true,
		resizable: false,
		center: true,
		show: false,
		transparent: false,
		backgroundColor: SPLASH_BACKGROUND_COLOR,
		webPreferences: {
			preload: getDesktopDistributionPath('preload', 'splash.cjs'),
			contextIsolation: true,
			nodeIntegration: false,
			sandbox: true,
			webSecurity: true,
			spellcheck: false,
			backgroundThrottling: false,
		},
	});
	splashWindow = window;
	registerSplashDiagnostics(window);
	window.webContents.on('will-navigate', (event) => {
		event.preventDefault();
	});
	window.webContents.setWindowOpenHandler(() => ({action: 'deny'}));
	window.on('closed', () => {
		if (splashWindow === window) {
			splashWindow = null;
		}
		restoreThemeSource();
		if (process.platform === 'darwin' || isModuleLaunchGranted()) {
			return;
		}
		logger.info('The splash window closed before launch, quitting');
		app.quit();
	});
	readyWatchdog = setTimeout(() => {
		readyWatchdog = null;
		showSplashWindow('watchdog');
	}, SPLASH_READY_WATCHDOG_MS);
	readyWatchdog.unref();
	window.loadURL(pathToFileURL(getDesktopDistributionPath('splash', 'index.html')).href).catch((error) => {
		logger.error('Failed to load the splash document', error);
	});
	return window;
}

export function focusSplashWindow(): void {
	const window = splashWindow;
	if (window == null || window.isDestroyed() || isHeadless()) return;
	if (window.isMinimized()) {
		window.restore();
	}
	applySplashTheme();
	window.show();
	window.focus();
}

function applySplashTheme(): void {
	if (!darkThemePendingShow) return;
	darkThemePendingShow = false;
	if (themeSourceBeforeSplash == null) themeSourceBeforeSplash = nativeTheme.themeSource;
	nativeTheme.themeSource = 'dark';
}

function restoreThemeSource(): void {
	darkThemePendingShow = false;
	if (themeSourceBeforeSplash == null) return;
	nativeTheme.themeSource = themeSourceBeforeSplash;
	themeSourceBeforeSplash = null;
}

export function closeSplashWindow(): void {
	const window = splashWindow;
	splashWindow = null;
	restoreThemeSource();
	lastSerializedState = null;
	affordanceLatched = false;
	retryListeners.clear();
	quitListeners.clear();
	networkOnlineListeners.clear();
	openDownloadListeners.clear();
	openLogsListeners.clear();
	copyDiagnosticsListeners.clear();
	if (readyWatchdog != null) {
		clearTimeout(readyWatchdog);
		readyWatchdog = null;
	}
	if (window == null || window.isDestroyed()) return;
	window.setSkipTaskbar(true);
	const closeTimer = setTimeout(() => {
		if (window.isDestroyed()) return;
		window.hide();
		window.close();
	}, SPLASH_CLOSE_DELAY_MS);
	closeTimer.unref();
}

export function setSplashState(state: SplashState): void {
	const serialized = serializeSplashState(state);
	if (affordanceLatched && !hasSplashAffordance(serialized)) {
		logger.warn('Dropping a splash state that would erase a terminal affordance', {status: serialized.status});
		return;
	}
	affordanceLatched = hasSplashAffordance(serialized);
	lastSerializedState = serialized;
	if (splashWindow == null || splashWindow.isDestroyed() || splashWindow.webContents.isDestroyed()) return;
	if (affordanceLatched) {
		splashWindow.setAlwaysOnTop(true);
	}
	splashWindow.webContents.send(DESKTOP_SPLASH_STATE_CHANNEL, serialized);
}

export function releaseSplashAffordance(): void {
	if (!affordanceLatched) return;
	affordanceLatched = false;
	if (splashWindow == null || splashWindow.isDestroyed()) return;
	splashWindow.setAlwaysOnTop(false);
}

export function onSplashRetry(listener: SplashListener): () => void {
	return addSplashListener(retryListeners, listener);
}

export function onSplashQuit(listener: SplashListener): () => void {
	return addSplashListener(quitListeners, listener);
}

export function onSplashNetworkOnline(listener: SplashListener): () => void {
	return addSplashListener(networkOnlineListeners, listener);
}

export function onSplashOpenDownload(listener: SplashListener): () => void {
	return addSplashListener(openDownloadListeners, listener);
}

export function onSplashOpenLogs(listener: SplashListener): () => void {
	return addSplashListener(openLogsListeners, listener);
}

export function onSplashCopyDiagnostics(listener: SplashListener): () => void {
	return addSplashListener(copyDiagnosticsListeners, listener);
}
