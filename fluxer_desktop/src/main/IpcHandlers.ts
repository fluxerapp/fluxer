// SPDX-License-Identifier: AGPL-3.0-or-later

import {APP_PROTOCOL, DESKTOP_APP_ORIGIN, DESKTOP_PREBOOT_THEME_CHANNEL} from '@electron/common/Constants';
import {
	type DesktopTroubleshootingSettings,
	type DesktopWindowBehaviorSettings,
	getDesktopWindowBehaviorSettings,
	isMonochromeTrayIconTone,
	rememberInstanceProductName,
	setDesktopWindowBehaviorSettings,
	setPrebootTheme,
} from '@electron/common/DesktopConfig';
import type {
	ClipboardWriteFileResult,
	DownloadFileResult,
	LinuxAppMenuEntryState,
	MediaAccessType,
	TrayPresenceStatus,
} from '@electron/common/Types';
import {getAccountViewRegistry} from '@electron/main/AccountViewRegistry';
import {DesktopBrowserHandoff} from '@electron/main/BrowserHandoff';
import {hasEnabledBlinkFeature, MIDDLE_CLICK_AUTOSCROLL_BLINK_FEATURE} from '@electron/main/ChromiumRuntime';
import {setHandoffReturnLinkSink} from '@electron/main/DeepLinks';
import {getDesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {createDesktopAppStorageIpcRoutes} from '@electron/main/DesktopAppStorageIpc';
import {setDesktopBadgeViewReport} from '@electron/main/DesktopBadge';
import {getLaunchDesktopTroubleshootingSettings} from '@electron/main/DesktopDebugInfo';
import {cleanupDesktopInstanceCertificateHandlers} from '@electron/main/DesktopInstanceCertificatesIpc';
import {cleanupDesktopRuntimeConfigHandlers} from '@electron/main/DesktopRuntimeConfigIpc';
import {DesktopTabsStorageBroker} from '@electron/main/DesktopTabsStorageBroker';
import {
	applyDesktopWindowBehaviorSettings,
	desktopTrayChangePendingRestart,
	hasActiveDesktopTray,
	setDesktopTrayUnreadBadge,
	updateTrayRuntimeState,
} from '@electron/main/DesktopTray';
import {getDesktopUpdateState, observeDesktopUpdateState, startDesktopUpdate} from '@electron/main/DesktopUpdateGate';
import {registerFavoritesCopiesHandlers} from '@electron/main/FavoritesCopiesIpc';
import {DownloadChecksumError} from '@electron/main/FileDownloads';
import {getGatewayOriginRegistry} from '@electron/main/GatewayOriginRegistry';
import {retryBlockedGlobalShortcutHooks} from '@electron/main/GlobalShortcutsIpc';
import {setDirectMessagesAvailable} from '@electron/main/JumpList';
import {
	type LinuxAppearanceSnapshot,
	type LinuxAppearanceSubscription,
	readLinuxAppearance,
	subscribeLinuxAppearance,
} from '@electron/main/LinuxAppearance';
import {
	dismissLinuxAppMenuEntryPrompt,
	getLinuxAppMenuEntryState,
	setLinuxAppMenuEntryEnabled,
} from '@electron/main/LinuxDesktopEntry';
import {setLinuxLauncherBadge} from '@electron/main/LinuxLauncherBadge';
import {refreshTccStatus, registerMacTccIpcHandlers} from '@electron/main/MacTcc';
import {setNativeStrings} from '@electron/main/MainI18n';
import {copyRemoteFileToClipboard, parseClipboardWriteFileOptions} from '@electron/main/MediaClipboard';
import {registerModActivityHandlers} from '@electron/main/ModActivity';
import {registerModBuildsHandlers} from '@electron/main/ModBuildsIpc';
import {signalRendererLaunchConfirmed} from '@electron/main/ModuleBootHandoff';
import {ensureDesktopModule} from '@electron/main/ModuleOnDemand';
import {
	createDesktopNativeGatewayTransport,
	type DesktopNativeGatewayTransport,
} from '@electron/main/NativeGatewayTransport';
import {registerNotificationIpcHandlers} from '@electron/main/NotificationsIpc';
import {openExternalDeduped} from '@electron/main/OpenExternal';
import {
	cleanupOtherPlatformTemplateHandlers,
	registerOtherPlatformTemplateHandlers,
} from '@electron/main/OtherPlatformTemplateIpc';
import {registerPasskeyHandlers} from '@electron/main/Passkeys';
import {getAppMetricsSnapshot, getDesktopInfo, getGpuInfo} from '@electron/main/PlatformInfo';
import {
	createPrivilegedRendererDocumentOwners,
	isPrivilegedRendererDocumentSender,
	requirePrivilegedRendererDocumentSender,
} from '@electron/main/PrivilegedRendererDocuments';
import {saveDialogFilters, withDefaultExtension} from '@electron/main/SaveDialogFileType';
import {getDesktopSelectedInstanceClient} from '@electron/main/SelectedInstanceFetch';
import {getStreamerModeCaptureAppStatus} from '@electron/main/StreamerModeProcessDetection';
import {
	acquireCallPriority,
	acquireStreamingPriority,
	getStreamingPriorityDiagnostics,
	releaseCallPriority,
	releaseStreamingPriority,
} from '@electron/main/StreamingPriority';
import {
	getTabsViewLookup,
	isActiveOrLeaseHolderContents,
	isActiveTabContents,
	sendToAppContentsOf,
	tabsBindingFor,
} from '@electron/main/TabsViewLookup';
import {registerThemeLocalFileHandlers} from '@electron/main/ThemeLocalFiles';
import {downloadTrackedFile, registerTrackedDownloadsIpcHandlers} from '@electron/main/TrackedDownloads';
import {
	restartApp,
	setHardwareAccelerationDisabled,
	setHardwareAccelerationDisabledAndRestart,
	setModuleUpdatesDisabledAndRestart,
} from '@electron/main/Troubleshooting';
import {parseUnreadBadge, UNREAD_BADGE_DOT} from '@electron/main/UnreadBadge';
import {acquireViewerDisplayAwake, releaseViewerDisplayAwake} from '@electron/main/ViewerDisplayAwake';
import {registerVoiceBackgroundMediaCacheHandlers} from '@electron/main/VoiceBackgroundMediaCache';
import {
	focusVoiceDebugEventSinkPopout,
	registerVoiceDebugEventSinkPopoutIpcHandlers,
	setVoiceDebugEventSinkAlwaysOnTop,
	VOICE_DEBUG_EVENT_SINK_POPOUT_KEY,
} from '@electron/main/VoiceDebugEventSinkPopout';
import {
	clearSavedWindowBounds,
	closeWindowFromUser,
	desktopTransparencyPendingRestart,
	desktopUseNativeTitleBarPendingRestart,
	focusQuickCssEditorWindow,
	focusVoicePopoutWindow,
	getActiveAllowTransparency,
	getActiveUseNativeTitleBar,
	getMainWindow,
	isAppDocumentWindowContents,
	isFocusedPopoutOwnedBy,
	popoutOwnerContents,
	QUICK_CSS_EDITOR_WINDOW_KEY,
	setQuickCssEditorAlwaysOnTop,
	setVoicePopoutAlwaysOnTop,
	showWindow,
	windowForAppContents,
} from '@electron/main/Window';
import {isShownTo} from '@electron/main/WindowShown';
import {refreshWindowsBadgeOverlay, setWindowsBadgeOverlay} from '@electron/main/WindowsBadge';
import {DESKTOP_DIRECT_MESSAGES_AVAILABLE_CHANNEL} from '@fluxer/desktop_ipc/src/DirectMessagesContract';
import {
	DESKTOP_INSTANCE_PRODUCT_NAME_CHANNEL,
	readInstanceProductNameReport,
} from '@fluxer/desktop_ipc/src/InstanceProductNameContract';
import {
	DESKTOP_MODULE_CHANNELS,
	DESKTOP_UPDATE_CHANNELS,
	DESKTOP_UPDATE_EVENTS,
} from '@fluxer/desktop_ipc/src/ModuleContract';
import {isOfficialInstanceHost} from '@fluxer/instance_bootstrap/src/OfficialInstance';
import {isObjectLike as isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {app, BrowserWindow, clipboard, dialog, ipcMain, powerMonitor, shell, systemPreferences} from 'electron';
import log from 'electron-log';

interface TrayRuntimeStateUpdate {
	voiceConnected?: boolean;
	voiceChannelLabel?: string | null;
	selfMute?: boolean;
	selfDeaf?: boolean;
	presenceStatus?: TrayPresenceStatus | null;
	buildInfo?: string | null;
}

function requireForegroundClipboardSender(event: Electron.IpcMainInvokeEvent, channel: string): void {
	requirePrivilegedRendererDocumentSender(event, channel);
	if (!isActiveTabContents(event.sender) && !isForegroundPopoutSender(event.sender)) {
		throw new Error(`${channel} is only reachable from the account in front`);
	}
}

function isForegroundPopoutSender(sender: Electron.WebContents): boolean {
	if (!isFocusedPopoutOwnedBy(sender)) return false;
	const owner = popoutOwnerContents(sender);
	return owner !== null && isActiveOrLeaseHolderContents(owner);
}

function acceptsNativeStringsFrom(sender: Electron.WebContents): boolean {
	if (getTabsViewLookup() === null) {
		return true;
	}
	const instanceKey = tabsBindingFor(sender)?.instanceKey;
	return instanceKey != null && isOfficialInstanceHost(instanceKey);
}

function normalizeDesktopWindowBehaviorUpdate(value: unknown): Partial<DesktopWindowBehaviorSettings> {
	if (!isRecord(value)) {
		return {};
	}
	const update: Partial<DesktopWindowBehaviorSettings> = {};
	if (typeof value.showTrayIcon === 'boolean') {
		update.showTrayIcon = value.showTrayIcon;
	}
	if (typeof value.coloredTrayIcon === 'boolean') {
		update.coloredTrayIcon = value.coloredTrayIcon;
	}
	if (isMonochromeTrayIconTone(value.monochromeTrayIconTone)) {
		update.monochromeTrayIconTone = value.monochromeTrayIconTone;
	}
	if (typeof value.darkTaskbarBadge === 'boolean') {
		update.darkTaskbarBadge = value.darkTaskbarBadge;
	}
	if (typeof value.unreadLauncherBadge === 'boolean') {
		update.unreadLauncherBadge = value.unreadLauncherBadge;
	}
	if (typeof value.minimizeToTray === 'boolean') {
		update.minimizeToTray = value.minimizeToTray;
	}
	if (typeof value.closeToTray === 'boolean') {
		update.closeToTray = value.closeToTray;
	}
	if (typeof value.startMinimized === 'boolean') {
		update.startMinimized = value.startMinimized;
	}
	if (typeof value.useNativeTitleBar === 'boolean') {
		update.useNativeTitleBar = value.useNativeTitleBar;
	}
	if (typeof value.rememberWindowState === 'boolean') {
		update.rememberWindowState = value.rememberWindowState;
	}
	if (typeof value.allowTransparency === 'boolean') {
		update.allowTransparency = value.allowTransparency;
	}
	if (typeof value.smoothScrolling === 'boolean') {
		update.smoothScrolling = value.smoothScrolling;
	}
	if (typeof value.middleClickAutoscroll === 'boolean') {
		update.middleClickAutoscroll = value.middleClickAutoscroll;
	}
	return update;
}

function getActiveSmoothScrolling(): boolean {
	return !app.commandLine.hasSwitch('disable-smooth-scrolling');
}

function getActiveMiddleClickAutoscroll(): boolean {
	return process.platform === 'linux' && hasEnabledBlinkFeature(MIDDLE_CLICK_AUTOSCROLL_BLINK_FEATURE);
}

let lastUnreadBadge = 0;

function launcherBadgeCount(badge: number): number {
	if (badge !== UNREAD_BADGE_DOT) return badge;
	return getDesktopWindowBehaviorSettings().unreadLauncherBadge ? 1 : 0;
}

function reportUnreadBadge(sender: Electron.WebContents, badge: number): void {
	const binding = tabsBindingFor(sender);
	if (getTabsViewLookup() === null) {
		applyUnreadBadge(badge);
		return;
	}
	if (binding?.accountKey == null) return;
	setDesktopBadgeViewReport(binding.accountKey, badge);
}

export function applyUnreadBadge(badge: number): void {
	lastUnreadBadge = badge;
	if (process.platform === 'win32') {
		setWindowsBadgeOverlay(getMainWindow(), badge);
	} else if (process.platform === 'darwin' && badge === UNREAD_BADGE_DOT) {
		app.dock?.setBadge('•');
	} else if (process.platform === 'linux') {
		setLinuxLauncherBadge(launcherBadgeCount(badge));
	} else {
		app.setBadgeCount(launcherBadgeCount(badge));
	}
	setDesktopTrayUnreadBadge(badge);
}

export function registerIpcHandlers(): void {
	registerVoiceDebugEventSinkPopoutIpcHandlers();
	registerVoiceBackgroundMediaCacheHandlers();
	registerFavoritesCopiesHandlers();
	ipcMain.handle(DESKTOP_MODULE_CHANNELS.ensure, (event, moduleName: unknown) => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_MODULE_CHANNELS.ensure);
		return ensureDesktopModule(moduleName);
	});
	ipcMain.handle(DESKTOP_UPDATE_CHANNELS.state, (event) => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_UPDATE_CHANNELS.state);
		return getDesktopUpdateState();
	});
	ipcMain.handle(DESKTOP_UPDATE_CHANNELS.start, (event) => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_UPDATE_CHANNELS.start);
		startDesktopUpdate();
	});
	ipcMain.handle(DESKTOP_MODULE_CHANNELS.confirmLaunch, (event) => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_MODULE_CHANNELS.confirmLaunch);
		const mainWindow = getMainWindow();
		if (
			mainWindow == null ||
			mainWindow.isDestroyed() ||
			!isAppDocumentWindowContents(event.sender) ||
			event.senderFrame?.origin !== DESKTOP_APP_ORIGIN
		) {
			return;
		}
		signalRendererLaunchConfirmed();
	});
	observeDesktopUpdateState((state) => {
		const mainWindow = getMainWindow();
		if (mainWindow == null || mainWindow.isDestroyed()) {
			return;
		}
		sendToAppContentsOf(mainWindow, DESKTOP_UPDATE_EVENTS.stateChanged, state);
	});
	ipcMain.handle('get-desktop-info', () => getDesktopInfo());
	ipcMain.handle('linux-app-menu-entry-get', (): LinuxAppMenuEntryState => getLinuxAppMenuEntryState());
	ipcMain.handle('linux-app-menu-entry-set', (_event, enabled: unknown): LinuxAppMenuEntryState => {
		if (typeof enabled !== 'boolean') throw new Error('Invalid app menu entry value');
		return setLinuxAppMenuEntryEnabled(enabled);
	});
	ipcMain.handle('linux-app-menu-entry-dismiss-prompt', (): void => dismissLinuxAppMenuEntryPrompt());
	ipcMain.handle('get-gpu-info', () => getGpuInfo());
	ipcMain.handle('get-app-metrics', () => getAppMetricsSnapshot());
	ipcMain.handle('streamer-mode:get-capture-app-status', () => getStreamerModeCaptureAppStatus());
	ipcMain.handle('system-idle-time-ms', (): number => {
		return Math.max(0, powerMonitor.getSystemIdleTime() * 1000);
	});
	ipcMain.handle('desktop-window-behavior-get', (): DesktopWindowBehaviorSettings => {
		return {
			...getDesktopWindowBehaviorSettings(),
			activeUseNativeTitleBar: getActiveUseNativeTitleBar(),
			activeAllowTransparency: getActiveAllowTransparency(),
			activeSmoothScrolling: getActiveSmoothScrolling(),
			activeMiddleClickAutoscroll: getActiveMiddleClickAutoscroll(),
		};
	});
	ipcMain.handle('desktop-troubleshooting-get', (): DesktopTroubleshootingSettings => {
		return getLaunchDesktopTroubleshootingSettings();
	});
	ipcMain.handle(
		'desktop-troubleshooting-set-disable-hardware-acceleration',
		(
			_event,
			payload: {
				disable: boolean;
				restart?: boolean;
			},
		): DesktopTroubleshootingSettings => {
			const disable = Boolean(payload?.disable);
			if (payload?.restart) {
				setHardwareAccelerationDisabledAndRestart(disable);
			} else {
				setHardwareAccelerationDisabled(disable);
			}
			return getLaunchDesktopTroubleshootingSettings();
		},
	);
	ipcMain.handle(
		'desktop-troubleshooting-set-disable-module-updates',
		(_event, payload: {disable: boolean}): DesktopTroubleshootingSettings => {
			setModuleUpdatesDisabledAndRestart(Boolean(payload?.disable));
			return getLaunchDesktopTroubleshootingSettings();
		},
	);
	ipcMain.on('streaming-priority-acquire', (event) => {
		const lookup = getTabsViewLookup();
		if (lookup !== null && !lookup.isLeaseHolder(event.sender)) {
			log.warn('[StreamingPriority] Refused an acquire from a view that does not hold the call');
			return;
		}
		acquireStreamingPriority(event.sender);
	});
	ipcMain.on('streaming-priority-release', (event) => {
		releaseStreamingPriority(event.sender);
	});
	ipcMain.on('streaming-priority-call-acquire', (event) => {
		acquireCallPriority(event.sender);
	});
	ipcMain.on('streaming-priority-call-release', (event) => {
		releaseCallPriority(event.sender);
	});
	ipcMain.on('viewer-display-awake:acquire', (event) => {
		acquireViewerDisplayAwake(event.sender);
	});
	ipcMain.on('viewer-display-awake:release', (event) => {
		releaseViewerDisplayAwake(event.sender);
	});
	ipcMain.handle('streaming-priority-get-diagnostics', () => getStreamingPriorityDiagnostics());
	ipcMain.on('tray-runtime-state-update', (event, state: unknown) => {
		if (!state || typeof state !== 'object') return;
		const update = state as TrayRuntimeStateUpdate;
		const lookup = getTabsViewLookup();
		if (lookup === null) updateTrayRuntimeState(update, event.sender.id);
		else lookup.reportTrayState(event.sender, update);
	});
	ipcMain.on(DESKTOP_DIRECT_MESSAGES_AVAILABLE_CHANNEL, (event, available: unknown) => {
		if (typeof available !== 'boolean' || !isPrivilegedRendererDocumentSender(event)) return;
		const lookup = getTabsViewLookup();
		if (lookup === null) setDirectMessagesAvailable(available);
		else lookup.reportDirectMessagesAvailable(event.sender, available);
	});
	ipcMain.on('native-locale-set', (event, payload: unknown) => {
		if (!payload || typeof payload !== 'object') return;
		if (!acceptsNativeStringsFrom(event.sender)) return;
		const {locale, strings} = payload as {
			locale?: unknown;
			strings?: unknown;
		};
		if (typeof locale !== 'string' || !strings || typeof strings !== 'object') return;
		const sanitized: Record<string, string> = {};
		for (const [key, value] of Object.entries(strings)) {
			if (typeof key === 'string' && typeof value === 'string') {
				sanitized[key] = value;
			}
		}
		setNativeStrings(locale, sanitized);
	});
	ipcMain.on('window-flash', (_event, persistent: unknown) => {
		flashWindowForAttention(persistent === true);
	});
	ipcMain.on('window-stop-flash', () => {
		stopFlashingWindow();
	});
	ipcMain.on('taskbar-progress-set', (_event, payload: unknown) => {
		if (!payload || typeof payload !== 'object') return;
		const {fraction, mode} = payload as {
			fraction?: unknown;
			mode?: unknown;
		};
		const numericFraction = typeof fraction === 'number' ? fraction : -1;
		const validModes: ReadonlyArray<TaskbarProgressMode> = ['normal', 'indeterminate', 'error', 'paused', 'none'];
		const resolvedMode: TaskbarProgressMode =
			typeof mode === 'string' && (validModes as ReadonlyArray<string>).includes(mode)
				? (mode as TaskbarProgressMode)
				: 'normal';
		setTaskbarProgress(numericFraction, resolvedMode);
	});
	ipcMain.on(DESKTOP_PREBOOT_THEME_CHANNEL, (event, theme: unknown) => {
		if (event.senderFrame?.origin !== DESKTOP_APP_ORIGIN || typeof theme !== 'string') return;
		const registry = getAccountViewRegistry();
		if (registry === null) {
			setPrebootTheme(theme);
		} else {
			registry.reportTheme(event.sender, theme);
		}
	});
	ipcMain.on(DESKTOP_INSTANCE_PRODUCT_NAME_CHANNEL, (event, value: unknown) => {
		if (event.senderFrame?.origin !== DESKTOP_APP_ORIGIN) return;
		const report = readInstanceProductNameReport(value);
		if (report === null) return;
		if (getTabsViewLookup() === null) {
			rememberInstanceProductName(report, true);
			return;
		}
		if (report.instanceKey === tabsBindingFor(event.sender)?.instanceKey) {
			rememberInstanceProductName(report, false);
		}
	});
	ipcMain.handle('desktop-window-behavior-pending-restart', (): boolean => {
		return (
			desktopTrayChangePendingRestart() ||
			desktopUseNativeTitleBarPendingRestart() ||
			desktopTransparencyPendingRestart()
		);
	});
	ipcMain.handle('desktop-app-relaunch', (): Promise<void> => restartApp());
	registerThemeLocalFileHandlers(getMainWindow);
	registerModBuildsHandlers();
	registerModActivityHandlers();
	ipcMain.handle('desktop-window-behavior-set', (_event, settings: unknown): DesktopWindowBehaviorSettings => {
		const nextSettings = setDesktopWindowBehaviorSettings(normalizeDesktopWindowBehaviorUpdate(settings));
		applyDesktopWindowBehaviorSettings();
		refreshWindowsBadgeOverlay(getMainWindow());
		if (process.platform === 'linux') setLinuxLauncherBadge(launcherBadgeCount(lastUnreadBadge));
		if (!nextSettings.showTrayIcon) {
			const mainWindow = getMainWindow();
			if (mainWindow && !mainWindow.isDestroyed() && !mainWindow.isVisible()) {
				showWindow();
			}
		}
		if (!nextSettings.rememberWindowState) {
			clearSavedWindowBounds();
		}
		return {
			...nextSettings,
			activeUseNativeTitleBar: getActiveUseNativeTitleBar(),
			activeAllowTransparency: getActiveAllowTransparency(),
			activeSmoothScrolling: getActiveSmoothScrolling(),
			activeMiddleClickAutoscroll: getActiveMiddleClickAutoscroll(),
		};
	});
	ipcMain.on('window-minimize', (event) => {
		const win = windowForAppContents(event.sender);
		if (!win) return;
		const settings = getDesktopWindowBehaviorSettings();
		if (win === getMainWindow() && hasActiveDesktopTray() && settings.showTrayIcon && settings.minimizeToTray) {
			win.hide();
			return;
		}
		win.minimize();
	});
	ipcMain.on('window-maximize', (event) => {
		const win = windowForAppContents(event.sender);
		if (win) {
			if (win.isMaximized()) {
				win.unmaximize();
			} else {
				win.maximize();
			}
		}
	});
	ipcMain.on('window-show', (event) => {
		if (BrowserWindow.fromWebContents(event.sender) === getMainWindow()) showWindow();
	});
	ipcMain.on('window-close', (event) => {
		const window = windowForAppContents(event.sender);
		if (window) closeWindowFromUser(window);
	});
	ipcMain.handle('window-is-maximized', (event): boolean => {
		return windowForAppContents(event.sender)?.isMaximized() ?? false;
	});
	ipcMain.handle('window-is-shown', (event): boolean => {
		const window = windowForAppContents(event.sender);
		return window ? isShownTo(window, event.sender) : true;
	});

	ipcMain.handle('popout:set-always-on-top', (event, key: unknown, flag: unknown): boolean => {
		if (typeof key !== 'string' || typeof flag !== 'boolean') {
			return false;
		}
		if (key === QUICK_CSS_EDITOR_WINDOW_KEY) {
			return setQuickCssEditorAlwaysOnTop(event.sender.id, flag);
		}
		if (key === VOICE_DEBUG_EVENT_SINK_POPOUT_KEY) {
			return setVoiceDebugEventSinkAlwaysOnTop(flag);
		}
		return setVoicePopoutAlwaysOnTop(event.sender.id, key, flag);
	});
	ipcMain.handle('popout:focus', (event, key: unknown): boolean => {
		if (typeof key !== 'string') {
			return false;
		}
		if (key === QUICK_CSS_EDITOR_WINDOW_KEY) {
			return focusQuickCssEditorWindow(event.sender.id);
		}
		if (key === VOICE_DEBUG_EVENT_SINK_POPOUT_KEY) {
			return focusVoiceDebugEventSinkPopout();
		}
		return focusVoicePopoutWindow(event.sender.id, key);
	});
	ipcMain.handle('open-external', async (_event, url: string): Promise<void> => {
		if (typeof url !== 'string') {
			throw new Error('Invalid URL');
		}
		await openExternalDeduped(url);
	});
	ipcMain.handle('clipboard-write-text', async (event, text: unknown): Promise<void> => {
		requireForegroundClipboardSender(event, 'clipboard-write-text');
		if (typeof text !== 'string') {
			throw new Error('Invalid clipboard text');
		}
		await clipboard.writeText(text);
	});
	ipcMain.handle('clipboard-read-text', (event): Promise<string> => {
		requireForegroundClipboardSender(event, 'clipboard-read-text');
		return clipboard.readText();
	});
	ipcMain.handle('clipboard-write-file', async (event, rawOptions: unknown): Promise<ClipboardWriteFileResult> => {
		requireForegroundClipboardSender(event, 'clipboard-write-file');
		try {
			return await copyRemoteFileToClipboard(parseClipboardWriteFileOptions(rawOptions));
		} catch (error) {
			return {success: false, error: error instanceof Error ? error.message : 'Invalid clipboard file payload'};
		}
	});
	ipcMain.handle('clipboard-paste', (event): void => {
		requireForegroundClipboardSender(event, 'clipboard-paste');
		event.sender.paste();
	});
	ipcMain.handle(
		'download-file',
		async (
			event,
			options: {
				url: string;
				defaultPath: string;
				sha256?: string | null;
			},
		): Promise<DownloadFileResult> => {
			requirePrivilegedRendererDocumentSender(event, 'download-file');
			const win = BrowserWindow.fromWebContents(event.sender);
			if (!win) {
				return {success: false, error: 'No window found'};
			}
			try {
				const result = await dialog.showSaveDialog(win, {
					defaultPath: options.defaultPath,
					filters: saveDialogFilters(options.defaultPath),
				});
				if (result.canceled || !result.filePath) {
					return {success: false, canceled: true};
				}
				const filePath = withDefaultExtension(result.filePath, options.defaultPath);
				const outcome = await downloadTrackedFile(event.sender, options.url, filePath, options.sha256);
				if (outcome === 'canceled') {
					return {success: false, canceled: true};
				}
				return {success: true, path: filePath};
			} catch (error) {
				if (error instanceof DownloadChecksumError) {
					return {success: false, checksumMismatch: true, error: error.message};
				}
				return {success: false, error: error instanceof Error ? error.message : 'Unknown error'};
			}
		},
	);
	registerTrackedDownloadsIpcHandlers();
	ipcMain.handle('check-media-access', async (_event, type: MediaAccessType): Promise<string> => {
		if (process.platform !== 'darwin') {
			return 'granted';
		}
		if (type === 'screen') {
			return refreshTccStatus('screen-recording');
		}
		return systemPreferences.getMediaAccessStatus(type);
	});
	ipcMain.handle('request-media-access', async (_event, type: MediaAccessType): Promise<boolean> => {
		if (process.platform !== 'darwin') {
			return true;
		}
		if (type === 'screen') {
			return (await refreshTccStatus('screen-recording')) === 'granted';
		}
		return systemPreferences.askForMediaAccess(type);
	});
	ipcMain.handle('open-media-access-settings', async (_event, type: MediaAccessType): Promise<void> => {
		if (process.platform !== 'darwin') {
			return;
		}
		const privacyKeys: Record<MediaAccessType, string> = {
			microphone: 'Privacy_Microphone',
			camera: 'Privacy_Camera',
			screen: 'Privacy_ScreenCapture',
		};
		await shell.openExternal(`x-apple.systempreferences:com.apple.preference.security?${privacyKeys[type]}`);
	});
	ipcMain.handle('open-input-monitoring-settings', async (): Promise<void> => {
		if (process.platform !== 'darwin') {
			return;
		}
		await shell.openExternal('x-apple.systempreferences:com.apple.preference.security?Privacy_ListenEvent');
	});
	registerNotificationIpcHandlers(getMainWindow);
	registerMacTccIpcHandlers({
		onStatus: (surface, status) => {
			if (surface === 'input-monitoring' && status === 'granted') retryBlockedGlobalShortcutHooks();
		},
	});
	ipcMain.on('set-badge-count', (event, count: unknown) => {
		const badge = parseUnreadBadge(count);
		if (badge === null || !isPrivilegedRendererDocumentSender(event)) return;
		reportUnreadBadge(event.sender, Math.max(badge, 0));
	});
	ipcMain.on('set-unread-badge', (event, value: unknown) => {
		const badge = parseUnreadBadge(value);
		if (badge === null || !isPrivilegedRendererDocumentSender(event)) return;
		reportUnreadBadge(event.sender, badge);
	});
	ipcMain.on('set-zoom-factor', (event, factor: number) => {
		if (!(factor > 0)) return;
		if (getTabsViewLookup() !== null) {
			if (isAppDocumentWindowContents(event.sender)) event.sender.setZoomFactor(factor);
			return;
		}
		const win = BrowserWindow.fromWebContents(event.sender);
		if (win) {
			win.webContents.setZoomFactor(factor);
		}
	});
	ipcMain.handle('get-accessibility-support-enabled', (): boolean => app.accessibilitySupportEnabled);
	ipcMain.handle('system-locale-get', (): string => app.getSystemLocale());
	app.on('accessibility-support-changed', (_event, accessibilitySupportEnabled) => {
		const mainWindow = getMainWindow();
		if (!mainWindow || mainWindow.isDestroyed()) return;
		sendToAppContentsOf(mainWindow, 'accessibility-support-changed', Boolean(accessibilitySupportEnabled));
	});
	registerPasskeyHandlers();
	registerLinuxAppearanceHandlers();
	registerBrowserHandoffHandlers();
	registerOtherPlatformTemplateHandlers();
}

let linuxAppearanceSubscription: LinuxAppearanceSubscription | null = null;

function broadcastLinuxAppearance(snapshot: LinuxAppearanceSnapshot): void {
	for (const window of BrowserWindow.getAllWindows()) {
		if (window.isDestroyed()) continue;
		window.webContents.send('linux-appearance-changed', snapshot);
	}
}

function registerLinuxAppearanceHandlers(): void {
	ipcMain.handle('linux-appearance-get', (): LinuxAppearanceSnapshot => {
		if (process.platform !== 'linux') {
			return {colorScheme: 'no-preference', contrast: 'no-preference', accent: null};
		}
		return readLinuxAppearance();
	});
	if (process.platform !== 'linux') return;
	if (linuxAppearanceSubscription) return;
	linuxAppearanceSubscription = subscribeLinuxAppearance((snapshot) => {
		broadcastLinuxAppearance(snapshot);
	});
}

export function registerDesktopAppStorageHandlers(): void {
	const storage = getDesktopAppStorage();
	if (storage === null) {
		return;
	}
	const registry = getAccountViewRegistry();
	if (registry !== null) {
		for (const [channel, handler] of Object.entries(new DesktopTabsStorageBroker(storage, registry).routes())) {
			ipcMain.handle(channel, (event, ...args: Array<unknown>) => {
				requirePrivilegedRendererDocumentSender(event, channel);
				return handler(event, ...args);
			});
		}
		return;
	}
	for (const [channel, handler] of Object.entries(createDesktopAppStorageIpcRoutes(storage))) {
		ipcMain.handle(channel, (event, ...args: Array<unknown>) => {
			requirePrivilegedRendererDocumentSender(event, channel);
			return handler(...args);
		});
	}
}

let browserHandoff: DesktopBrowserHandoff | null = null;

function registerBrowserHandoffHandlers(): void {
	if (browserHandoff !== null) {
		return;
	}
	const handoff = new DesktopBrowserHandoff({
		logger: log,
		rendererDocumentOwners: createPrivilegedRendererDocumentOwners('BrowserHandoff'),
		selectedInstanceClient: getDesktopSelectedInstanceClient(),
		returnUri: () => (app.isDefaultProtocolClient(APP_PROTOCOL) ? `${APP_PROTOCOL}://handoff` : null),
	});
	browserHandoff = handoff;
	setHandoffReturnLinkSink((url) => handoff.acceptReturnLink(url));
	for (const [channel, handler] of Object.entries(handoff.ipcRoutes())) {
		ipcMain.handle(channel, handler);
	}
}

let nativeGatewayTransport: DesktopNativeGatewayTransport | null = null;

export function registerGatewayTransportHandlers(): void {
	if (nativeGatewayTransport !== null) {
		return;
	}
	nativeGatewayTransport = createDesktopNativeGatewayTransport({
		logger: log,
		originRegistry: getGatewayOriginRegistry(),
		rendererDocumentOwners: createPrivilegedRendererDocumentOwners('NativeGateway'),
	});
	for (const [channel, handler] of Object.entries(nativeGatewayTransport.ipcRoutes())) {
		ipcMain.handle(channel, handler);
	}
}

export function warmGatewayTransport(): void {
	nativeGatewayTransport?.warm();
}

export function cleanupGatewayTransportHandlers(): void {
	nativeGatewayTransport?.cleanup();
	nativeGatewayTransport = null;
}

export function cleanupIpcHandlers(_options: {quitting?: boolean} = {}): void {
	cleanupDesktopRuntimeConfigHandlers();
	cleanupDesktopInstanceCertificateHandlers();
	browserHandoff?.cleanup();
	browserHandoff = null;
	setHandoffReturnLinkSink(null);
	cleanupOtherPlatformTemplateHandlers();
	if (linuxAppearanceSubscription) {
		try {
			linuxAppearanceSubscription.close();
		} catch {}
		linuxAppearanceSubscription = null;
	}
}

type TaskbarProgressMode = 'normal' | 'indeterminate' | 'error' | 'paused' | 'none';

function setTaskbarProgress(fraction: number, mode: TaskbarProgressMode = 'normal'): void {
	const mainWindow = getMainWindow();
	if (!mainWindow || mainWindow.isDestroyed()) return;
	try {
		if (mode === 'none' || fraction < 0) {
			mainWindow.setProgressBar(-1);
			return;
		}
		const clamped = Math.max(0, Math.min(1, fraction));
		mainWindow.setProgressBar(clamped, {mode});
	} catch {}
}

function flashWindowForAttention(persistent: boolean): void {
	if (process.platform === 'darwin') return;
	const mainWindow = getMainWindow();
	if (!mainWindow || mainWindow.isDestroyed()) return;
	if (mainWindow.isFocused()) return;
	try {
		mainWindow.flashFrame(persistent);
	} catch {}
}

function stopFlashingWindow(): void {
	const mainWindow = getMainWindow();
	if (!mainWindow || mainWindow.isDestroyed()) return;
	try {
		mainWindow.flashFrame(false);
	} catch {}
}
