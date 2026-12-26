import {MOD_ACTIVITY_CHANNELS, type ModActivityAPI} from '@fluxer/desktop_ipc/src/ModActivityContract';
import {MOD_BUILDS_CHANNELS, type ModBuildProgress, type ModBuildsAPI} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
// SPDX-License-Identifier: AGPL-3.0-or-later

import {BUILD_CHANNEL} from '@electron/common/BuildChannel';
import {
	DESKTOP_PREBOOT_THEME_CHANNEL,
	LOCAL_DEVELOPMENT_INSTANCE_URL,
	RELEASE_RENDERER_MEMORY_CHANNEL,
	WINDOW_SHOWN_CHANGE_CHANNEL,
} from '@electron/common/Constants';
import {IS_OFFLINE_BUILD} from '@electron/common/OfflineBuild';
import {readExactPlainRecord} from '@electron/common/PlainRecord';
import type {
	AppMetricsSnapshot,
	ClipboardWriteFileOptions,
	ClipboardWriteFileResult,
	DesktopInfo,
	DesktopSource,
	DesktopTroubleshootingSettings,
	DesktopVoiceDebugEventSinkEntry,
	DesktopWindowBehaviorSettings,
	DisplayMediaPortalSurfacePreference,
	DisplayMediaRequestInfo,
	DownloadEntryEvent,
	DownloadFileResult,
	ElectronAPI,
	GetDesktopSourcesOptions,
	GlobalKeybindTriggeredEvent,
	GlobalKeyEvent,
	GlobalKeyHookRegisterOptions,
	GlobalMouseEvent,
	GlobalShortcutCaptureEvent,
	GlobalShortcutEvent,
	GlobalShortcutsStatus,
	GlobalShortcutsSyncPayload,
	GpuInfo,
	InputMonitoringPermissionStatus,
	LinuxAppearanceSnapshot,
	LinuxAppMenuEntryState,
	MediaAccessStatus,
	MediaAccessType,
	NativeAudioApplication,
	NativeAudioAvailability,
	NativeAudioEndMessage,
	NativeAudioFrameMessage,
	NativeAudioPlaybackDevice,
	NativeAudioStartOptions,
	NativeAudioStartResult,
	NativeScreenCaptureLifecycleEventKind,
	NativeScreenCaptureLifecycleMessage,
	NativeScreenCaptureLifecycleSource,
	NotificationOptions,
	NotificationResult,
	SetDesktopTroubleshootingDisableHardwareAccelerationOptions,
	SetDesktopTroubleshootingDisableModuleUpdatesOptions,
	SpellcheckBundledDictionary,
	SpellcheckResolvedEngineInfo,
	SpellcheckState,
	StreamerModeCaptureAppStatus,
	StreamingPriorityDiagnostics,
	TextareaContextMenuParams,
	ThemeFolderChange,
	ThemeLinkedFileChange,
	TrayActionPayload,
	TrayRuntimeStatePayload,
	UpdaterContext,
	UpdaterEvent,
	VirtmicAvailability,
	VirtmicNode,
} from '@electron/common/Types';
import {createAccountEnginePreloadAPI} from '@electron/preload/AccountEnginePreload';
import {installBootFrame} from '@electron/preload/BootFramePreload';
import {createBootStatePreloadAPI} from '@electron/preload/BootStatePreload';
import {createBrowserHandoffPreloadAPI} from '@electron/preload/BrowserHandoffPreload';
import {createDesktopStoragePreloadAPI} from '@electron/preload/DesktopStoragePreload';
import {createDesktopTabsPreloadAPI} from '@electron/preload/DesktopTabsPreload';
import {createFirstContentPaintSignal} from '@electron/preload/FirstContentPaint';
import {renewFluxerVoiceNativeGrant, takeFluxerVoiceNativeGrant} from '@electron/preload/FluxerVoiceNativeGrantLease';
import {createFluxerVoicePreloadAPI} from '@electron/preload/FluxerVoicePreload';
import {applyLegacyRawLocalStorage} from '@electron/preload/LegacyRawStorageSeed';
import {createLocalAppPreloadAPI} from '@electron/preload/LocalAppPreload';
import {createNativeGatewayPreloadAPI} from '@electron/preload/NativeGatewayPreload';
import {createOtherPlatformTemplatePreloadAPI} from '@electron/preload/OtherPlatformTemplatePreload';
import {DESKTOP_API_ATTACHMENT_AUTHORIZATION_CHANNEL} from '@fluxer/desktop_ipc/src/ApiAttachmentAuthorizationContract';
import type {
	DesktopCapabilityManifest,
	DesktopCapabilityManifestRequest,
} from '@fluxer/desktop_ipc/src/CapabilityManifest';
import {
	DESKTOP_APP_LAUNCH_ID_CHANNEL,
	DESKTOP_CAPABILITY_MANIFEST_CHANNEL,
} from '@fluxer/desktop_ipc/src/CapabilityManifest';
import {DESKTOP_TABS_CHANNELS} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {DESKTOP_DIRECT_MESSAGES_AVAILABLE_CHANNEL} from '@fluxer/desktop_ipc/src/DirectMessagesContract';
import {FAVORITES_COPIES_CHANNELS, type FavoritesCopiesStatus} from '@fluxer/desktop_ipc/src/FavoritesCopiesContract';
import {
	DESKTOP_INSTANCE_PRODUCT_NAME_CHANNEL,
	readInstanceProductName,
} from '@fluxer/desktop_ipc/src/InstanceProductNameContract';
import {DESKTOP_LAST_ROUTE_CHANNEL} from '@fluxer/desktop_ipc/src/LastRouteContract';
import {
	buildNativeTitlebarStartupHtml,
	NATIVE_TITLEBAR_CLASS,
	NATIVE_TITLEBAR_CONTROL_ATTR,
	type NativeTitlebarControlName,
	type NativeTitlebarLayout,
} from '@fluxer/desktop_ipc/src/NativeTitlebarShell';
import {ZOOM_PREBOOT_MIRROR_STORAGE_KEY} from '@fluxer/desktop_ipc/src/StorageContract';
import {
	VOICE_ENGINE_V2_HARDWARE_ENCODER_IPC_CHANNEL,
	type VoiceEngineV2BridgeHardwareEncoderApi,
} from '@fluxer/voice_engine_v2/bridge';
import type {
	AuthenticationResponseJSON,
	PublicKeyCredentialCreationOptionsJSON,
	PublicKeyCredentialRequestOptionsJSON,
	RegistrationResponseJSON,
} from '@simplewebauthn/browser';
import {contextBridge, ipcRenderer, sharedTexture, webFrame} from 'electron';

const ACCESSIBILITY_STORE_STORAGE_KEY = 'AccessibilityStore';
const ACTIVE_ALLOW_TRANSPARENCY_RENDERER_ARG = '--fluxer-active-allow-transparency=1';
const ACTIVE_USE_NATIVE_TITLEBAR_RENDERER_ARG = '--fluxer-active-use-native-titlebar=1';
const CUSTOM_TITLEBAR_HEIGHT = '32px';
const NATIVE_TITLEBAR_HEIGHT = '0px';
const STARTUP_NATIVE_TITLEBAR_ID = 'fluxer-startup-native-titlebar';
const SERVED_PRODUCT_NAME_SELECTOR = 'meta[name="apple-mobile-web-app-title"]:not([data-fluxer-branding])';
const DESKTOP_CAPABILITY_MANIFEST_KEYS = Object.freeze([
	'appStore',
	'gatewaySocket',
	'youtubeNoCookie',
	'tabs',
	'fluxerVoiceNative',
	'fluxerVoiceNativeRequired',
] as const);

class DesktopCapabilityManifestContractError extends TypeError {
	public constructor(reason: string, options?: ErrorOptions) {
		super(`Desktop capability manifest contract violation: ${reason}`, options);
		this.name = 'DesktopCapabilityManifestContractError';
	}
}

interface AccessibilityStartupSettings {
	syncReducedMotionWithSystem: boolean;
	reducedMotionOverride: boolean | null;
}

const NATIVE_SCREEN_CAPTURE_LIFECYCLE_KINDS: ReadonlySet<NativeScreenCaptureLifecycleEventKind> = new Set([
	'error',
	'closed',
	'closed-clean',
	'stalled',
	'diagnostic',
]);

const NATIVE_SCREEN_CAPTURE_LIFECYCLE_SOURCES: ReadonlySet<NativeScreenCaptureLifecycleSource> = new Set([
	'delegate',
	'programmatic',
]);

const PENDING_NOTIFICATION_CLICKS_MAX = 8;

type NotificationClickListener = (id: string, url: string | null, accountKey: string | null) => void;

interface PendingNotificationClick {
	readonly id: string;
	readonly url: string | null;
	readonly accountKey: string | null;
}

const notificationClickListeners = new Set<NotificationClickListener>();
const pendingNotificationClicks: Array<PendingNotificationClick> = [];

ipcRenderer.on('notification-click', (_event, id: unknown, url: unknown, accountKey: unknown) => {
	if (typeof id !== 'string') return;
	const click: PendingNotificationClick = {
		id,
		url: typeof url === 'string' ? url : null,
		accountKey: typeof accountKey === 'string' ? accountKey : null,
	};
	if (notificationClickListeners.size === 0) {
		pendingNotificationClicks.push(click);
		if (pendingNotificationClicks.length > PENDING_NOTIFICATION_CLICKS_MAX) pendingNotificationClicks.shift();
		return;
	}
	for (const listener of notificationClickListeners) listener(click.id, click.url, click.accountKey);
});

const NATIVE_SCREEN_CAPTURE_LIFECYCLE_MAX_MESSAGE_LENGTH = 4096;
const NATIVE_SCREEN_CAPTURE_LIFECYCLE_MAX_CAPTURE_ID_LENGTH = 256;

function validateNativeScreenCaptureLifecycleMessage(value: unknown): NativeScreenCaptureLifecycleMessage | null {
	if (!isRecord(value)) return null;
	const captureId = value['captureId'];
	if (typeof captureId !== 'string') return null;
	if (captureId.length === 0) return null;
	if (captureId.length > NATIVE_SCREEN_CAPTURE_LIFECYCLE_MAX_CAPTURE_ID_LENGTH) return null;
	const kind = value['kind'];
	if (typeof kind !== 'string') return null;
	if (!NATIVE_SCREEN_CAPTURE_LIFECYCLE_KINDS.has(kind as NativeScreenCaptureLifecycleEventKind)) return null;
	const rawMessage = value['message'];
	const message =
		typeof rawMessage === 'string' ? rawMessage.slice(0, NATIVE_SCREEN_CAPTURE_LIFECYCLE_MAX_MESSAGE_LENGTH) : '';
	const rawSource = value['source'];
	const source =
		typeof rawSource === 'string' &&
		NATIVE_SCREEN_CAPTURE_LIFECYCLE_SOURCES.has(rawSource as NativeScreenCaptureLifecycleSource)
			? (rawSource as NativeScreenCaptureLifecycleSource)
			: undefined;
	return source === undefined
		? {captureId, kind: kind as NativeScreenCaptureLifecycleEventKind, message}
		: {captureId, kind: kind as NativeScreenCaptureLifecycleEventKind, message, source};
}

function readLegacyAccessibilityStartupSettings(): AccessibilityStartupSettings | null {
	let raw: string | null;
	try {
		raw = window.localStorage.getItem(ACCESSIBILITY_STORE_STORAGE_KEY);
	} catch {
		return null;
	}
	if (raw === null) {
		return null;
	}
	let parsed: unknown;
	try {
		parsed = JSON.parse(raw);
	} catch {
		return null;
	}
	if (!isRecord(parsed)) {
		return null;
	}
	const metadata = parsed.__mps__;
	if (isRecord(metadata) && metadata.version !== 1) {
		return null;
	}
	return {
		syncReducedMotionWithSystem:
			typeof parsed.syncReducedMotionWithSystem === 'boolean' ? parsed.syncReducedMotionWithSystem : true,
		reducedMotionOverride: typeof parsed.reducedMotionOverride === 'boolean' ? parsed.reducedMotionOverride : null,
	};
}

function hasPrebootZoomMirror(): boolean {
	let raw: string | null;
	try {
		raw = window.localStorage.getItem(ZOOM_PREBOOT_MIRROR_STORAGE_KEY);
	} catch {
		return false;
	}
	return raw !== null && Number.isFinite(Number.parseInt(raw, 10));
}

function readAccessibilityStartupSettings(): AccessibilityStartupSettings | null {
	const hasZoomMirror = hasPrebootZoomMirror();
	const legacySettings = readLegacyAccessibilityStartupSettings();
	if (!hasZoomMirror && legacySettings === null) {
		return null;
	}
	return {
		syncReducedMotionWithSystem: legacySettings?.syncReducedMotionWithSystem ?? true,
		reducedMotionOverride: legacySettings?.reducedMotionOverride ?? null,
	};
}

function getSystemReducedMotionPreference(): boolean {
	if (typeof window.matchMedia !== 'function') {
		return false;
	}
	return window.matchMedia('(prefers-reduced-motion: reduce)').matches;
}

function resolveReducedMotion(settings: AccessibilityStartupSettings): boolean {
	return settings.syncReducedMotionWithSystem
		? getSystemReducedMotionPreference()
		: (settings.reducedMotionOverride ?? false);
}

function withDocumentElement(callback: (root: HTMLElement) => void): void {
	const apply = (): boolean => {
		const root = document.documentElement as HTMLElement | null;
		if (root === null) {
			return false;
		}
		callback(root);
		return true;
	};
	if (apply()) {
		return;
	}
	let observer: MutationObserver | null = null;
	let applied = false;
	const applyWhenReady = (): void => {
		if (applied) {
			return;
		}
		const root = document.documentElement as HTMLElement | null;
		if (root === null) {
			return;
		}
		applied = true;
		observer?.disconnect();
		document.removeEventListener('DOMContentLoaded', applyWhenReady);
		callback(root);
	};
	observer = new MutationObserver(applyWhenReady);
	observer.observe(document, {childList: true});
	document.addEventListener('DOMContentLoaded', applyWhenReady, {once: true});
	applyWhenReady();
}

function applyReducedMotionClass(reducedMotion: boolean): void {
	withDocumentElement((root) => {
		root.classList.toggle('reduced-motion', reducedMotion);
	});
}

function getStartupPlatformClass(): string {
	switch (process.platform) {
		case 'darwin':
			return 'platform-macos';
		case 'win32':
			return 'platform-windows';
		case 'linux':
			return 'platform-linux';
		default:
			return 'platform-unknown';
	}
}

function getStartupPlatform(): string {
	return getStartupPlatformClass().replace('platform-', '');
}

function startupNativeTitlebarLayout(): NativeTitlebarLayout {
	return process.platform === 'darwin' ? 'macos' : 'controls';
}

function wireStartupNativeTitlebarControls(titlebar: HTMLElement): void {
	titlebar.querySelectorAll<HTMLButtonElement>(`[${NATIVE_TITLEBAR_CONTROL_ATTR}]`).forEach((button) => {
		const control = button.getAttribute(NATIVE_TITLEBAR_CONTROL_ATTR) as NativeTitlebarControlName | null;
		if (control == null) return;
		button.addEventListener('click', () => {
			ipcRenderer.send(`window-${control}`);
		});
	});
}

function readServedProductName(): string | null {
	const content = document.head?.querySelector<HTMLMetaElement>(SERVED_PRODUCT_NAME_SELECTOR)?.getAttribute('content');
	return readInstanceProductName(content);
}

function installStartupNativeTitlebar(activeUseNativeTitleBar: boolean): void {
	if (activeUseNativeTitleBar || window.location.protocol === 'data:') {
		return;
	}
	const layout = startupNativeTitlebarLayout();
	const install = (): void => {
		if (!document.body || document.getElementById(STARTUP_NATIVE_TITLEBAR_ID)) return;
		const titlebar = document.createElement('div');
		titlebar.id = STARTUP_NATIVE_TITLEBAR_ID;
		titlebar.className = NATIVE_TITLEBAR_CLASS.root;
		titlebar.setAttribute('role', 'group');
		titlebar.setAttribute('aria-hidden', 'true');
		titlebar.setAttribute('data-native-titlebar', '');
		titlebar.setAttribute('data-platform', getStartupPlatform());
		titlebar.innerHTML = buildNativeTitlebarStartupHtml(layout, readServedProductName());
		if (layout === 'controls') {
			wireStartupNativeTitlebarControls(titlebar);
		}
		document.body.prepend(titlebar);
	};
	if (document.body) {
		install();
		return;
	}
	document.addEventListener('DOMContentLoaded', install, {once: true});
}

function startsUnderGlobalStrip(): boolean {
	const mode: unknown = ipcRenderer.sendSync(DESKTOP_TABS_CHANNELS.getMode);
	return isRecord(mode) && mode.enabled === true && mode.globalStrip === true;
}

function applyStartupDesktopWindowClasses(): void {
	const activeUseNativeTitleBar = process.argv.includes(ACTIVE_USE_NATIVE_TITLEBAR_RENDERER_ARG);
	const globalStrip = startsUnderGlobalStrip();
	withDocumentElement((root) => {
		root.classList.remove(
			'platform-web',
			'platform-native',
			'platform-macos',
			'platform-windows',
			'platform-linux',
			'platform-unknown',
		);
		root.classList.add('platform-native', getStartupPlatformClass());
		root.classList.toggle('allow-transparency', process.argv.includes(ACTIVE_ALLOW_TRANSPARENCY_RENDERER_ARG));
		root.classList.toggle('native-system-titlebar', activeUseNativeTitleBar);
		root.style.setProperty(
			'--native-titlebar-height',
			activeUseNativeTitleBar || globalStrip ? NATIVE_TITLEBAR_HEIGHT : CUSTOM_TITLEBAR_HEIGHT,
		);
	});
	if (!globalStrip) installStartupNativeTitlebar(activeUseNativeTitleBar);
}

function applyStartupAccessibilitySettings(): void {
	const settings = readAccessibilityStartupSettings();
	if (settings === null) {
		return;
	}
	webFrame.setZoomFactor(1);
	applyReducedMotionClass(resolveReducedMotion(settings));
}

function readDesktopAppLaunchId(): string | null {
	try {
		const launchId: unknown = ipcRenderer.sendSync(DESKTOP_APP_LAUNCH_ID_CHANNEL);
		return typeof launchId === 'string' && launchId.length > 0 ? launchId : null;
	} catch {
		return null;
	}
}

function readDesktopCapabilityManifestRequestFromStorage(): DesktopCapabilityManifestRequest {
	try {
		return {fluxerVoiceNativeGrant: takeFluxerVoiceNativeGrant(window.localStorage, readDesktopAppLaunchId)};
	} catch {
		return {fluxerVoiceNativeGrant: false};
	}
}

function renewFluxerVoiceNativeGrantInStorage(): void {
	try {
		renewFluxerVoiceNativeGrant(window.localStorage);
	} catch {}
}

function readDesktopCapabilityManifest(): DesktopCapabilityManifest {
	let value: unknown;
	try {
		value = ipcRenderer.sendSync(
			DESKTOP_CAPABILITY_MANIFEST_CHANNEL,
			readDesktopCapabilityManifestRequestFromStorage(),
		);
	} catch (error) {
		throw new DesktopCapabilityManifestContractError('the main process request failed', {cause: error});
	}
	const manifest = readExactPlainRecord({value, expectedKeys: DESKTOP_CAPABILITY_MANIFEST_KEYS});
	if (manifest === null) {
		throw new DesktopCapabilityManifestContractError(
			'the main process response must be a plain object with exactly appStore, gatewaySocket, youtubeNoCookie, tabs, fluxerVoiceNative and fluxerVoiceNativeRequired',
		);
	}
	if (typeof manifest.appStore !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('appStore must be a boolean');
	}
	if (typeof manifest.gatewaySocket !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('gatewaySocket must be a boolean');
	}
	if (typeof manifest.youtubeNoCookie !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('youtubeNoCookie must be a boolean');
	}
	if (typeof manifest.tabs !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('tabs must be a boolean');
	}
	if (typeof manifest.fluxerVoiceNative !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('fluxerVoiceNative must be a boolean');
	}
	if (typeof manifest.fluxerVoiceNativeRequired !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('fluxerVoiceNativeRequired must be a boolean');
	}
	return {
		appStore: manifest.appStore,
		gatewaySocket: manifest.gatewaySocket,
		youtubeNoCookie: manifest.youtubeNoCookie,
		tabs: manifest.tabs,
		fluxerVoiceNative: manifest.fluxerVoiceNative,
		fluxerVoiceNativeRequired: manifest.fluxerVoiceNativeRequired,
	};
}

function reportPrebootTheme(renderer: typeof ipcRenderer): void {
	let theme: string | null = null;
	try {
		theme = window.localStorage.getItem('theme');
	} catch {
		return;
	}
	if (typeof theme === 'string' && theme.length > 0) {
		renderer.send(DESKTOP_PREBOOT_THEME_CHANNEL, theme);
	}
}

const releaseBootFrame = installBootFrame(ipcRenderer, (callback) => window.requestAnimationFrame(callback));

applyStartupDesktopWindowClasses();

applyLegacyRawLocalStorage(ipcRenderer);

reportPrebootTheme(ipcRenderer);
window.addEventListener('pagehide', () => reportPrebootTheme(ipcRenderer));
document.addEventListener('visibilitychange', () => {
	if (document.visibilityState === 'hidden') {
		reportPrebootTheme(ipcRenderer);
	}
});

applyStartupAccessibilitySettings();

const desktopCapabilities = readDesktopCapabilityManifest();

const modActivity: ModActivityAPI = {
	findGame: (programs) => ipcRenderer.invoke(MOD_ACTIVITY_CHANNELS.findGame, programs),
	listPrograms: () => ipcRenderer.invoke(MOD_ACTIVITY_CHANNELS.listPrograms),
};

const modBuilds: ModBuildsAPI = {
	getState: () => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.getState),
	addSource: (repo) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.addSource, repo),
	removeSource: (repo) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.removeSource, repo),
	listBuilds: (repo) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.listBuilds, repo),
	install: (repo, tag) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.install, repo, tag),
	activate: (id) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.activate, id),
	remove: (id) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.remove, id),
	confirmStarted: () => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.confirmStarted),
	listShared: (repo) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.listShared, repo),
	readShared: (file) => ipcRenderer.invoke(MOD_BUILDS_CHANNELS.readShared, file),
	onProgress: (callback) => {
		const handler = (_event: Electron.IpcRendererEvent, progress: ModBuildProgress) => callback(progress);
		ipcRenderer.on(MOD_BUILDS_CHANNELS.progress, handler);
		return () => ipcRenderer.removeListener(MOD_BUILDS_CHANNELS.progress, handler);
	},
};

const api: ElectronAPI = {
	platform: process.platform,
	buildChannel: BUILD_CHANNEL,
	localDevelopmentInstanceUrl: LOCAL_DEVELOPMENT_INSTANCE_URL,
	capabilities: desktopCapabilities,
	offlineBuild: IS_OFFLINE_BUILD,
	...createDesktopStoragePreloadAPI(ipcRenderer),
	...createLocalAppPreloadAPI(ipcRenderer),
	...createBrowserHandoffPreloadAPI(ipcRenderer),
	...createNativeGatewayPreloadAPI(ipcRenderer),
	...createAccountEnginePreloadAPI(ipcRenderer),
	...createFluxerVoicePreloadAPI(
		ipcRenderer,
		desktopCapabilities.fluxerVoiceNative,
		window,
		{
			sharedTexture,
			createChannel: () => new MessageChannel(),
			rewrap: (frame, init) => new VideoFrame(frame, init),
		},
		renewFluxerVoiceNativeGrantInStorage,
	),
	...createOtherPlatformTemplatePreloadAPI(ipcRenderer),
	...createBootStatePreloadAPI(ipcRenderer),
	...createDesktopTabsPreloadAPI(ipcRenderer),
	reportLastRoute: (routePath: string): void => {
		ipcRenderer.send(DESKTOP_LAST_ROUTE_CHANNEL, routePath);
	},
	setApiAttachmentAuthorization: (apiEndpoint: string, token: string | null): Promise<boolean> =>
		ipcRenderer.invoke(DESKTOP_API_ATTACHMENT_AUTHORIZATION_CHANNEL, {apiEndpoint, token}) as Promise<boolean>,
	reportInstanceProductName: (instanceKey: string, productName: string): void => {
		ipcRenderer.send(DESKTOP_INSTANCE_PRODUCT_NAME_CHANNEL, {instanceKey, productName});
	},
	notifyFirstContentPainted: createFirstContentPaintSignal(
		ipcRenderer,
		(callback) => window.requestAnimationFrame(callback),
		releaseBootFrame,
	),
	getDesktopInfo: (): Promise<DesktopInfo> => ipcRenderer.invoke('get-desktop-info'),
	getGpuInfo: (): Promise<GpuInfo> => ipcRenderer.invoke('get-gpu-info'),
	getAppMetrics: (): Promise<AppMetricsSnapshot> => ipcRenderer.invoke('get-app-metrics'),
	getSystemIdleTimeMs: (): Promise<number> => ipcRenderer.invoke('system-idle-time-ms'),
	getDesktopWindowBehaviorSettings: (): Promise<DesktopWindowBehaviorSettings> =>
		ipcRenderer.invoke('desktop-window-behavior-get'),
	setDesktopWindowBehaviorSettings: (
		settings: Partial<DesktopWindowBehaviorSettings>,
	): Promise<DesktopWindowBehaviorSettings> => ipcRenderer.invoke('desktop-window-behavior-set', settings),
	getDesktopWindowBehaviorPendingRestart: (): Promise<boolean> =>
		ipcRenderer.invoke('desktop-window-behavior-pending-restart'),
	desktopAppRelaunch: (): Promise<void> => ipcRenderer.invoke('desktop-app-relaunch'),
	pickThemeLocalFiles: () => ipcRenderer.invoke('theme-local-files-pick'),
	readThemeLocalFiles: (paths: Array<string>) => ipcRenderer.invoke('theme-local-files-read', paths),
	clearThemeLocalFiles: () => ipcRenderer.invoke('theme-local-files-clear'),
	importThemeDirectory: () => ipcRenderer.invoke('theme-directory-import'),
	pickThemeLinkedFiles: (options?: {multiple?: boolean}) => ipcRenderer.invoke('theme-linked-files-pick', options),
	watchThemeLinkedFiles: (paths: Array<string>) => ipcRenderer.invoke('theme-linked-files-watch', paths),
	onThemeLinkedFileChange: (callback: (change: ThemeLinkedFileChange) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, change: ThemeLinkedFileChange) => callback(change);
		ipcRenderer.on('theme-linked-file-changed', handler);
		return () => ipcRenderer.removeListener('theme-linked-file-changed', handler);
	},
	importThemeFolder: () => ipcRenderer.invoke('theme-folder-import'),
	watchThemeFolders: (paths: Array<string>) => ipcRenderer.invoke('theme-folders-watch', paths),
	removeThemeFolder: (path: string) => ipcRenderer.invoke('theme-folder-remove', path),
	onThemeFolderChange: (callback: (change: ThemeFolderChange) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, change: ThemeFolderChange) => callback(change);
		ipcRenderer.on('theme-folder-changed', handler);
		return () => ipcRenderer.removeListener('theme-folder-changed', handler);
	},
	themeFolderWatch: true,
	...(IS_OFFLINE_BUILD ? {modBuilds, modActivity} : {}),
	cacheVoiceBackgroundMedia: (options) => ipcRenderer.invoke('voice-background-media-cache:write', options),
	readVoiceBackgroundMedia: (id) => ipcRenderer.invoke('voice-background-media-cache:read', id),
	deleteVoiceBackgroundMedia: (id) => ipcRenderer.invoke('voice-background-media-cache:delete', id),
	favoritesCopies: {
		configure: (config) => ipcRenderer.invoke(FAVORITES_COPIES_CHANNELS.configure, config),
		sync: (items) => ipcRenderer.send(FAVORITES_COPIES_CHANNELS.sync, items),
		retry: () => ipcRenderer.invoke(FAVORITES_COPIES_CHANNELS.retry),
		setOnline: (online) => ipcRenderer.send(FAVORITES_COPIES_CHANNELS.online, online),
		chooseFolder: () => ipcRenderer.invoke(FAVORITES_COPIES_CHANNELS.chooseFolder),
		openFolder: () => ipcRenderer.invoke(FAVORITES_COPIES_CHANNELS.openFolder),
		reveal: (id) => ipcRenderer.invoke(FAVORITES_COPIES_CHANNELS.reveal, id),
		readFile: (id) => ipcRenderer.invoke(FAVORITES_COPIES_CHANNELS.readFile, id),
		defaultFolder: (accountId) => ipcRenderer.invoke(FAVORITES_COPIES_CHANNELS.defaultFolder, accountId),
		onStatus: (callback) => {
			const handler = (_event: Electron.IpcRendererEvent, status: FavoritesCopiesStatus) => callback(status);
			ipcRenderer.on(FAVORITES_COPIES_CHANNELS.status, handler);
			return () => ipcRenderer.removeListener(FAVORITES_COPIES_CHANNELS.status, handler);
		},
	},
	getDesktopTroubleshootingSettings: (): Promise<DesktopTroubleshootingSettings> =>
		ipcRenderer.invoke('desktop-troubleshooting-get'),
	setDesktopDisableHardwareAcceleration: (
		options: SetDesktopTroubleshootingDisableHardwareAccelerationOptions,
	): Promise<DesktopTroubleshootingSettings> =>
		ipcRenderer.invoke('desktop-troubleshooting-set-disable-hardware-acceleration', options),
	setDesktopDisableModuleUpdates: (
		options: SetDesktopTroubleshootingDisableModuleUpdatesOptions,
	): Promise<DesktopTroubleshootingSettings> =>
		ipcRenderer.invoke('desktop-troubleshooting-set-disable-module-updates', options),
	onUpdaterEvent: (callback: (event: UpdaterEvent) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: UpdaterEvent) => callback(data);
		ipcRenderer.on('updater-event', handler);
		return () => ipcRenderer.removeListener('updater-event', handler);
	},
	updaterCheck: (context: UpdaterContext): Promise<void> => ipcRenderer.invoke('updater-check', context),
	windowMinimize: (): void => {
		ipcRenderer.send('window-minimize');
	},
	windowMaximize: (): void => {
		ipcRenderer.send('window-maximize');
	},
	windowClose: (): void => {
		ipcRenderer.send('window-close');
	},
	windowShow: (): void => {
		ipcRenderer.send('window-show');
	},
	windowIsMaximized: (): Promise<boolean> => ipcRenderer.invoke('window-is-maximized'),
	windowIsShown: (): Promise<boolean> => ipcRenderer.invoke('window-is-shown'),
	onWindowShownChange: (callback: (shown: boolean) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, shown: boolean): void => {
			callback(shown);
		};
		ipcRenderer.on(WINDOW_SHOWN_CHANGE_CHANNEL, handler);
		return () => {
			ipcRenderer.removeListener(WINDOW_SHOWN_CHANGE_CHANNEL, handler);
		};
	},
	onDownloadsChanged: (handler: (entries: Array<DownloadEntryEvent>) => void): (() => void) => {
		const listener = (_event: Electron.IpcRendererEvent, entries: Array<DownloadEntryEvent>): void => handler(entries);
		ipcRenderer.on('downloads-changed', listener);
		return () => {
			ipcRenderer.off('downloads-changed', listener);
		};
	},
	downloadsList: (): Promise<Array<DownloadEntryEvent>> => ipcRenderer.invoke('downloads-list'),
	downloadCancel: (id: string): void => {
		ipcRenderer.send('download-cancel', id);
	},
	downloadOpen: (id: string): void => {
		ipcRenderer.send('download-open', id);
	},
	downloadReveal: (id: string): void => {
		ipcRenderer.send('download-reveal', id);
	},
	downloadDismiss: (id: string): void => {
		ipcRenderer.send('download-dismiss', id);
	},
	downloadsClear: (): void => {
		ipcRenderer.send('downloads-clear');
	},
	popoutSetAlwaysOnTop: (key: string, flag: boolean): Promise<boolean> =>
		ipcRenderer.invoke('popout:set-always-on-top', key, flag),
	popoutFocus: (key: string): Promise<boolean> => ipcRenderer.invoke('popout:focus', key),
	cssEditorWindow: true,
	openVoiceDebugEventSinkPopout: (entries: Array<DesktopVoiceDebugEventSinkEntry>): Promise<void> =>
		ipcRenderer.invoke('voice-debug-event-sink:open', entries),
	appendVoiceDebugEventSinkEntries: (entries: Array<DesktopVoiceDebugEventSinkEntry>): void => {
		ipcRenderer.send('voice-debug-event-sink:append', entries);
	},
	setVoiceDebugEventSinkStatsHtml: (html: string): void => {
		ipcRenderer.send('voice-debug-event-sink:set-stats-html', html);
	},
	onWindowLiveResizeChange: (callback: (resizing: boolean) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, resizing: boolean): void => {
			callback(resizing);
		};
		ipcRenderer.on('window-live-resize-change', handler);
		return () => {
			ipcRenderer.removeListener('window-live-resize-change', handler);
		};
	},
	onWindowMaximizeChange: (callback: (maximized: boolean) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, maximized: boolean): void => {
			callback(maximized);
		};
		ipcRenderer.on('window-maximize-change', handler);
		return () => {
			ipcRenderer.removeListener('window-maximize-change', handler);
		};
	},
	openExternal: (url: string): Promise<void> => ipcRenderer.invoke('open-external', url),
	clipboardWriteText: (text: string): Promise<void> => ipcRenderer.invoke('clipboard-write-text', text),
	clipboardReadText: (): Promise<string> => ipcRenderer.invoke('clipboard-read-text'),
	clipboardWriteFile: (options: ClipboardWriteFileOptions): Promise<ClipboardWriteFileResult> =>
		ipcRenderer.invoke('clipboard-write-file', options),
	pasteFromClipboard: (): Promise<void> => ipcRenderer.invoke('clipboard-paste'),
	onDeepLink: (callback: (url: string) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, url: string): void => {
			callback(url);
		};
		ipcRenderer.on('deep-link', handler);
		return () => {
			ipcRenderer.removeListener('deep-link', handler);
		};
	},
	getInitialDeepLink: (): Promise<string | null> => ipcRenderer.invoke('get-initial-deep-link'),
	autostartEnable: (): Promise<void> => ipcRenderer.invoke('autostart-enable'),
	autostartDisable: (): Promise<void> => ipcRenderer.invoke('autostart-disable'),
	autostartIsEnabled: (): Promise<boolean> => ipcRenderer.invoke('autostart-is-enabled'),
	autostartIsInitialized: (): Promise<boolean> => ipcRenderer.invoke('autostart-is-initialized'),
	autostartMarkInitialized: (): Promise<void> => ipcRenderer.invoke('autostart-mark-initialized'),
	linuxAppMenuEntryGet: (): Promise<LinuxAppMenuEntryState> => ipcRenderer.invoke('linux-app-menu-entry-get'),
	linuxAppMenuEntrySet: (enabled: boolean): Promise<LinuxAppMenuEntryState> =>
		ipcRenderer.invoke('linux-app-menu-entry-set', enabled),
	linuxAppMenuEntryDismissPrompt: (): Promise<void> => ipcRenderer.invoke('linux-app-menu-entry-dismiss-prompt'),
	checkMediaAccess: (type: MediaAccessType): Promise<MediaAccessStatus> =>
		ipcRenderer.invoke('check-media-access', type),
	requestMediaAccess: (type: MediaAccessType): Promise<boolean> => ipcRenderer.invoke('request-media-access', type),
	openMediaAccessSettings: (type: MediaAccessType): Promise<void> =>
		ipcRenderer.invoke('open-media-access-settings', type),
	openInputMonitoringSettings: (): Promise<void> => ipcRenderer.invoke('open-input-monitoring-settings'),
	getInputMonitoringPermissionStatus: (): Promise<InputMonitoringPermissionStatus> =>
		ipcRenderer.invoke('mac-tcc:status', 'input-monitoring'),
	requestInputMonitoringPermission: (): Promise<InputMonitoringPermissionStatus> =>
		ipcRenderer.invoke('mac-tcc:request', 'input-monitoring'),
	getScreenRecordingPermissionStatus: (liveProbe?: boolean): Promise<InputMonitoringPermissionStatus> =>
		ipcRenderer.invoke('mac-tcc:status', 'screen-recording', liveProbe === true),
	requestScreenRecordingPermission: (): Promise<InputMonitoringPermissionStatus> =>
		ipcRenderer.invoke('mac-tcc:request', 'screen-recording'),
	downloadFile: (url: string, defaultPath: string, sha256?: string | null): Promise<DownloadFileResult> =>
		ipcRenderer.invoke('download-file', {url, defaultPath, sha256}),
	passkeyIsSupported: (): Promise<boolean> => ipcRenderer.invoke('passkey-is-supported'),
	passkeySupportsPhone: (): Promise<boolean> => ipcRenderer.invoke('passkey-supports-phone'),
	passkeyAuthenticate: (
		options: PublicKeyCredentialRequestOptionsJSON,
		requestContext?: {pin?: string; instanceKey?: string},
	): Promise<AuthenticationResponseJSON> => ipcRenderer.invoke('passkey-authenticate', options, requestContext),
	passkeyRegister: (
		options: PublicKeyCredentialCreationOptionsJSON,
		requestContext?: {pin?: string; instanceKey?: string},
	): Promise<RegistrationResponseJSON> => ipcRenderer.invoke('passkey-register', options, requestContext),
	getDesktopSources: (
		types: Array<'screen' | 'window'>,
		requestId?: string,
		options?: GetDesktopSourcesOptions,
	): Promise<Array<DesktopSource>> => ipcRenderer.invoke('get-desktop-sources', types, requestId, options),
	onDisplayMediaRequested: (callback: (requestId: string, info: DisplayMediaRequestInfo) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, requestId: string, info: DisplayMediaRequestInfo): void => {
			callback(requestId, info);
		};
		ipcRenderer.on('display-media-requested', handler);
		return () => {
			ipcRenderer.removeListener('display-media-requested', handler);
		};
	},
	onDisplayMediaPortalEmpty: (callback: (requestId: string) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, requestId: string): void => {
			callback(requestId);
		};
		ipcRenderer.on('display-media-portal-empty', handler);
		return () => {
			ipcRenderer.removeListener('display-media-portal-empty', handler);
		};
	},
	selectDisplayMediaSource: (requestId: string, sourceId: string | null, withAudio: boolean): void => {
		ipcRenderer.send('select-display-media-source', requestId, sourceId, withAudio);
	},
	setDisplayMediaPortalPreference: (preference: DisplayMediaPortalSurfacePreference): Promise<void> =>
		ipcRenderer.invoke('set-display-media-portal-preference', preference),
	showNotification: (options: NotificationOptions): Promise<NotificationResult> =>
		ipcRenderer.invoke('show-notification', options),
	shouldPlayNotificationSound: (purpose?: 'call-ring'): Promise<boolean> =>
		ipcRenderer.invoke('notification-sound-allowed', purpose),
	getStreamerModeCaptureAppStatus: (): Promise<StreamerModeCaptureAppStatus> =>
		ipcRenderer.invoke('streamer-mode:get-capture-app-status'),
	closeNotification: (id: string): void => {
		ipcRenderer.send('close-notification', id);
	},
	closeNotifications: (ids: Array<string>): void => {
		ipcRenderer.send('close-notifications', ids);
	},
	onNotificationClick: (callback: NotificationClickListener): (() => void) => {
		notificationClickListeners.add(callback);
		for (const click of pendingNotificationClicks.splice(0)) {
			callback(click.id, click.url, click.accountKey);
		}
		return () => {
			notificationClickListeners.delete(callback);
		};
	},
	setBadgeCount: (count: number): void => {
		ipcRenderer.send('set-badge-count', count);
	},
	setUnreadBadge: (badge: number): void => {
		ipcRenderer.send('set-unread-badge', badge);
	},
	setNativeLocale: (locale: string, strings: Record<string, string>): void => {
		ipcRenderer.send('native-locale-set', {locale, strings});
	},
	flashFrame: (persistent?: boolean): void => {
		ipcRenderer.send('window-flash', persistent === true);
	},
	stopFlashFrame: (): void => {
		ipcRenderer.send('window-stop-flash');
	},
	setTaskbarProgress: (fraction: number, mode?: 'normal' | 'indeterminate' | 'error' | 'paused' | 'none'): void => {
		ipcRenderer.send('taskbar-progress-set', {fraction, mode: mode ?? 'normal'});
	},
	onJumpListNewDm: (callback: () => void): (() => void) => {
		const handler = (): void => callback();
		ipcRenderer.on('jump-list-new-dm', handler);
		return () => ipcRenderer.removeListener('jump-list-new-dm', handler);
	},
	setZoomFactor: (factor: number): void => {
		ipcRenderer.send('set-zoom-factor', factor);
	},
	getAccessibilitySupportEnabled: (): Promise<boolean> => ipcRenderer.invoke('get-accessibility-support-enabled'),
	getSystemLocale: (): Promise<string> => ipcRenderer.invoke('system-locale-get'),
	onAccessibilitySupportChanged: (callback: (enabled: boolean) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, enabled: boolean): void => callback(enabled);
		ipcRenderer.on('accessibility-support-changed', handler);
		return () => ipcRenderer.removeListener('accessibility-support-changed', handler);
	},
	getLinuxAppearance: (): Promise<LinuxAppearanceSnapshot> => ipcRenderer.invoke('linux-appearance-get'),
	setPrebootTheme: (theme: string): void => {
		ipcRenderer.send(DESKTOP_PREBOOT_THEME_CHANNEL, theme);
	},
	onLinuxAppearanceChanged: (callback: (snapshot: LinuxAppearanceSnapshot) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, snapshot: LinuxAppearanceSnapshot): void => callback(snapshot);
		ipcRenderer.on('linux-appearance-changed', handler);
		return () => ipcRenderer.removeListener('linux-appearance-changed', handler);
	},
	onZoomIn: (callback: () => void): (() => void) => {
		const handler = (): void => callback();
		ipcRenderer.on('zoom-in', handler);
		return () => ipcRenderer.removeListener('zoom-in', handler);
	},
	onZoomOut: (callback: () => void): (() => void) => {
		const handler = (): void => callback();
		ipcRenderer.on('zoom-out', handler);
		return () => ipcRenderer.removeListener('zoom-out', handler);
	},
	onZoomReset: (callback: () => void): (() => void) => {
		const handler = (): void => callback();
		ipcRenderer.on('zoom-reset', handler);
		return () => ipcRenderer.removeListener('zoom-reset', handler);
	},
	onOpenSettings: (callback: () => void): (() => void) => {
		const handler = (): void => callback();
		ipcRenderer.on('open-settings', handler);
		return () => ipcRenderer.removeListener('open-settings', handler);
	},
	setTrayRuntimeState: (state: Partial<TrayRuntimeStatePayload>): void => {
		ipcRenderer.send('tray-runtime-state-update', state);
	},
	setDirectMessagesAvailable: (available: boolean): void => {
		ipcRenderer.send(DESKTOP_DIRECT_MESSAGES_AVAILABLE_CHANNEL, available);
	},
	acquireStreamingPriority: (): void => {
		ipcRenderer.send('streaming-priority-acquire');
	},
	releaseStreamingPriority: (): void => {
		ipcRenderer.send('streaming-priority-release');
	},
	acquireCallPriority: (): void => {
		ipcRenderer.send('streaming-priority-call-acquire');
	},
	releaseCallPriority: (): void => {
		ipcRenderer.send('streaming-priority-call-release');
	},
	acquireViewerDisplayAwake: (): void => {
		ipcRenderer.send('viewer-display-awake:acquire');
	},
	releaseViewerDisplayAwake: (): void => {
		ipcRenderer.send('viewer-display-awake:release');
	},
	getStreamingPriorityDiagnostics: (): Promise<StreamingPriorityDiagnostics> =>
		ipcRenderer.invoke('streaming-priority-get-diagnostics'),
	onTrayAction: (callback: (action: TrayActionPayload) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: TrayActionPayload): void => callback(data);
		ipcRenderer.on('tray-action', handler);
		return () => ipcRenderer.removeListener('tray-action', handler);
	},
	globalKeyHookStart: (): Promise<boolean> => ipcRenderer.invoke('global-key-hook-start'),
	globalKeyHookStop: (): Promise<void> => ipcRenderer.invoke('global-key-hook-stop'),
	checkInputMonitoringAccess: (): Promise<boolean> => ipcRenderer.invoke('check-input-monitoring-access'),
	globalKeyHookRegister: (options: GlobalKeyHookRegisterOptions): Promise<void> =>
		ipcRenderer.invoke('global-key-hook-register', options),
	globalKeyHookUnregister: (id: string): Promise<void> => ipcRenderer.invoke('global-key-hook-unregister', id),
	globalKeyHookUnregisterAll: (): Promise<void> => ipcRenderer.invoke('global-key-hook-unregister-all'),
	linuxEvdevStatus: () => ipcRenderer.invoke('linux-evdev-status'),

	onGlobalKeyEvent: (callback: (event: GlobalKeyEvent) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: GlobalKeyEvent): void => {
			callback(data);
		};
		ipcRenderer.on('global-key-event', handler);
		return () => {
			ipcRenderer.removeListener('global-key-event', handler);
		};
	},
	onGlobalMouseEvent: (callback: (event: GlobalMouseEvent) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: GlobalMouseEvent): void => {
			callback(data);
		};
		ipcRenderer.on('global-mouse-event', handler);
		return () => {
			ipcRenderer.removeListener('global-mouse-event', handler);
		};
	},
	onGlobalKeybindTriggered: (callback: (event: GlobalKeybindTriggeredEvent) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: GlobalKeybindTriggeredEvent): void => {
			callback(data);
		};
		ipcRenderer.on('global-keybind-triggered', handler);
		return () => {
			ipcRenderer.removeListener('global-keybind-triggered', handler);
		};
	},
	globalShortcuts: {
		sync: (payload: GlobalShortcutsSyncPayload): Promise<void> => ipcRenderer.invoke('global-shortcuts:sync', payload),
		setPaused: (paused: boolean): Promise<void> => ipcRenderer.invoke('global-shortcuts:set-paused', paused),
		getStatus: (): Promise<GlobalShortcutsStatus> => ipcRenderer.invoke('global-shortcuts:get-status'),
		onStatus: (callback: (status: GlobalShortcutsStatus) => void): (() => void) => {
			const handler = (_event: Electron.IpcRendererEvent, data: GlobalShortcutsStatus): void => {
				callback(data);
			};
			ipcRenderer.on('global-shortcuts:status', handler);
			return () => {
				ipcRenderer.removeListener('global-shortcuts:status', handler);
			};
		},
		onEvent: (callback: (event: GlobalShortcutEvent) => void): (() => void) => {
			const handler = (_event: Electron.IpcRendererEvent, data: GlobalShortcutEvent): void => {
				callback(data);
			};
			ipcRenderer.on('global-shortcut-event', handler);
			return () => {
				ipcRenderer.removeListener('global-shortcut-event', handler);
			};
		},
		setUp: (): Promise<GlobalShortcutsStatus> => ipcRenderer.invoke('global-shortcuts:set-up'),
		recheck: (): Promise<GlobalShortcutsStatus> => ipcRenderer.invoke('global-shortcuts:recheck'),
		configure: (): Promise<void> => ipcRenderer.invoke('global-shortcuts:configure'),
		setDirectInputEnabled: (enabled: boolean): Promise<GlobalShortcutsStatus> =>
			ipcRenderer.invoke('global-shortcuts:set-direct-input-enabled', enabled),
		startCapture: (): Promise<number | null> => ipcRenderer.invoke('global-shortcuts:start-capture'),
		stopCapture: (captureId: number): Promise<void> => ipcRenderer.invoke('global-shortcuts:stop-capture', captureId),
		onCapture: (callback: (event: GlobalShortcutCaptureEvent) => void): (() => void) => {
			const handler = (_event: Electron.IpcRendererEvent, data: GlobalShortcutCaptureEvent): void => {
				callback(data);
			};
			ipcRenderer.on('global-shortcuts:capture', handler);
			return () => {
				ipcRenderer.removeListener('global-shortcuts:capture', handler);
			};
		},
	},
	spellcheckSetState: (state: Partial<SpellcheckState>): Promise<SpellcheckState> =>
		ipcRenderer.invoke('spellcheck-set-state', state),
	spellcheckGetAvailableLanguages: (): Promise<Array<string>> =>
		ipcRenderer.invoke('spellcheck-get-available-languages'),
	spellcheckGetBundledDictionaries: (): Promise<Array<SpellcheckBundledDictionary>> =>
		ipcRenderer.invoke('spellcheck:get-bundled-dictionaries'),
	onSpellcheckEngineResolved: (callback: (info: SpellcheckResolvedEngineInfo) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: SpellcheckResolvedEngineInfo): void => callback(data);
		ipcRenderer.on('spellcheck-engine-resolved', handler);
		return () => {
			ipcRenderer.removeListener('spellcheck-engine-resolved', handler);
		};
	},
	onSpellcheckStateChanged: (callback: (state: SpellcheckState) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: SpellcheckState): void => callback(data);
		ipcRenderer.on('spellcheck-state-changed', handler);
		return () => {
			ipcRenderer.removeListener('spellcheck-state-changed', handler);
		};
	},
	onTextareaContextMenu: (callback: (params: TextareaContextMenuParams) => void): (() => void) => {
		const handler = (_event: Electron.IpcRendererEvent, data: TextareaContextMenuParams): void => callback(data);
		ipcRenderer.on('textarea-context-menu', handler);
		return () => {
			ipcRenderer.removeListener('textarea-context-menu', handler);
		};
	},
	spellcheckReplaceMisspelling: (replacement: string): Promise<void> =>
		ipcRenderer.invoke('spellcheck-replace-misspelling', replacement),
	spellcheckAddWordToDictionary: (word: string): Promise<void> =>
		ipcRenderer.invoke('spellcheck-add-word-to-dictionary', word),
	virtmic: {
		getAvailability: (): Promise<VirtmicAvailability> => ipcRenderer.invoke('virtmic:get-availability'),
		listTargets: (options?: {
			granular?: boolean;
		}): Promise<{
			ok: boolean;
			targets?: Array<VirtmicNode>;
			availability: VirtmicAvailability;
		}> => ipcRenderer.invoke('virtmic:list', options),
		stop: (): Promise<void> => ipcRenderer.invoke('virtmic:stop'),
	},
	nativeAudio: {
		getAvailability: (): Promise<NativeAudioAvailability> => ipcRenderer.invoke('native-audio:get-availability'),
		listAudibleApplications: (): Promise<Array<NativeAudioApplication>> =>
			ipcRenderer.invoke('native-audio:list-applications'),
		resolveAudioRootPidForSource: (sourceId: string): Promise<number | null> =>
			ipcRenderer.invoke('native-audio:resolve-root-pid', sourceId),
		start: (options: NativeAudioStartOptions): Promise<NativeAudioStartResult> =>
			ipcRenderer.invoke('native-audio:start', options),
		setRule: (captureId: string, linuxRule: NonNullable<NativeAudioStartOptions['linuxRule']>): Promise<boolean> =>
			ipcRenderer.invoke('native-audio:set-rule', captureId, linuxRule),
		listPlaybackDevices: (): Promise<Array<NativeAudioPlaybackDevice>> =>
			ipcRenderer.invoke('native-audio:list-playback-devices'),
		setWinEndpoints: (captureId: string, endpoints: Array<string>): Promise<boolean> =>
			ipcRenderer.invoke('native-audio:set-win-endpoints', captureId, endpoints),
		stop: (captureId: string): Promise<void> => ipcRenderer.invoke('native-audio:stop', captureId),
		onFrame: (callback: (message: NativeAudioFrameMessage) => void): (() => void) => {
			const handler = (_event: Electron.IpcRendererEvent, message: NativeAudioFrameMessage): void => {
				callback(message);
			};
			ipcRenderer.on('native-audio:frame', handler);
			return () => ipcRenderer.removeListener('native-audio:frame', handler);
		},
		onEnd: (callback: (message: NativeAudioEndMessage) => void): (() => void) => {
			const handler = (_event: Electron.IpcRendererEvent, message: NativeAudioEndMessage): void => {
				callback(message);
			};
			ipcRenderer.on('native-audio:end', handler);
			return () => ipcRenderer.removeListener('native-audio:end', handler);
		},
	},
	nativeScreenCapture: {
		onLifecycleEvent: (callback: (message: NativeScreenCaptureLifecycleMessage) => void): (() => void) => {
			const handler = (_event: Electron.IpcRendererEvent, message: unknown): void => {
				const validated = validateNativeScreenCaptureLifecycleMessage(message);
				if (!validated) return;
				callback(validated);
			};
			ipcRenderer.on('native-screen-capture:lifecycle', handler);
			return () => ipcRenderer.removeListener('native-screen-capture:lifecycle', handler);
		},
	},
	voiceEngine: {
		getHardwareEncoderCapabilities: () => ipcRenderer.invoke(VOICE_ENGINE_V2_HARDWARE_ENCODER_IPC_CHANNEL),
	} satisfies VoiceEngineV2BridgeHardwareEncoderApi,
};

let spellcheckAutodetectTimer: NodeJS.Timeout | null = null;
let spellcheckAutodetectContextSequence = 0;
const SPELLCHECK_AUTODETECT_DEBOUNCE_MS = 750;
const SPELLCHECK_AUTODETECT_PREFIX_SKIP_CHARS = 20;
const spellcheckAutodetectContexts = new WeakMap<
	HTMLTextAreaElement,
	{
		contextId: string;
		lastSentText: string;
		pendingText: string;
	}
>();

const isTinySpellcheckPrefixChange = (previous: string, next: string): boolean => {
	if (previous.length === 0 || next.length === 0) return false;
	if (Math.abs(next.length - previous.length) >= SPELLCHECK_AUTODETECT_PREFIX_SKIP_CHARS) return false;
	return next.startsWith(previous) || previous.startsWith(next);
};

const getSpellcheckAutodetectContext = (target: HTMLTextAreaElement) => {
	let context = spellcheckAutodetectContexts.get(target);
	if (!context) {
		spellcheckAutodetectContextSequence++;
		context = {
			contextId: `textarea-${spellcheckAutodetectContextSequence}`,
			lastSentText: '',
			pendingText: '',
		};
		spellcheckAutodetectContexts.set(target, context);
	}
	return context;
};

const sendSpellcheckAutodetectText = (target: HTMLTextAreaElement): void => {
	const context = getSpellcheckAutodetectContext(target);
	context.pendingText = target.value;
	if (spellcheckAutodetectTimer) {
		clearTimeout(spellcheckAutodetectTimer);
	}
	spellcheckAutodetectTimer = setTimeout(() => {
		spellcheckAutodetectTimer = null;
		if (context.pendingText === context.lastSentText) return;
		if (isTinySpellcheckPrefixChange(context.lastSentText, context.pendingText)) return;
		context.lastSentText = context.pendingText;
		ipcRenderer.send('spellcheck:update-autodetect-text', {
			contextId: context.contextId,
			text: context.pendingText,
		});
	}, SPELLCHECK_AUTODETECT_DEBOUNCE_MS);
};

window.addEventListener(
	'input',
	(event) => {
		const target = event.target as HTMLTextAreaElement | null;
		if (!(target instanceof HTMLTextAreaElement)) return;
		sendSpellcheckAutodetectText(target);
	},
	true,
);

let providerInstalled = false;

const installSpellcheckProvider = () => {
	if (providerInstalled) return;
	providerInstalled = true;
	webFrame.setSpellCheckProvider('en-US', {
		spellCheck(words, callback) {
			const list = Array.isArray(words) ? words : [words as unknown as string];
			ipcRenderer
				.invoke('spellcheck:check-words', list)
				.then((misspelled: Array<string>) => callback(Array.isArray(misspelled) ? misspelled : []))
				.catch(() => callback([]));
		},
	});
};

ipcRenderer.on('spellcheck-engine-resolved', (_event, info: SpellcheckResolvedEngineInfo) => {
	if (info?.mode === 'hunspell') {
		installSpellcheckProvider();
	}
});

ipcRenderer.on(RELEASE_RENDERER_MEMORY_CHANNEL, () => {
	webFrame.clearCache();
});

contextBridge.exposeInMainWorld('electron', api);
