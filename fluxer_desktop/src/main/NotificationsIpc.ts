// SPDX-License-Identifier: AGPL-3.0-or-later

import {createRequire} from 'node:module';
import {DESKTOP_APP_NAME} from '@electron/common/DesktopIdentity';
import {errorMessage} from '@electron/common/ErrorMessage';
import {createChildLogger} from '@electron/common/Logger';
import type {NotificationOptions} from '@electron/common/Types';
import {isHeadless} from '@electron/main/HeadlessLaunch';
import {getNativeNotificationsMode} from '@electron/main/LaunchOptions';
import {getLinuxDesktopId} from '@electron/main/LinuxSandbox';
import {t} from '@electron/main/MainI18n';
import {resolveNotificationIcon} from '@electron/main/NotificationIcon';
import {notificationSoundAllowed} from '@electron/main/NotificationSoundPurpose';
import {shouldPlayNotificationSound} from '@electron/main/NotificationState';
import {NotificationTargets, readNotificationAccountKey, readNotificationUrl} from '@electron/main/NotificationTargets';
import {requirePrivilegedRendererDocumentSender} from '@electron/main/PrivilegedRendererDocuments';
import {getTabsViewLookup, isTabsModeActive, tabsBindingFor} from '@electron/main/TabsViewLookup';
import {type BrowserWindow, ipcMain, Notification, nativeImage} from 'electron';

const logger = createChildLogger('Notifications');
const requireModule = createRequire(import.meta.url);

interface NativeNotifyImageData {
	width: number;
	height: number;
	rowstride: number;
	hasAlpha: boolean;
	bitsPerSample: number;
	channels: number;
	data: Buffer | Uint8Array;
}

interface NativeNotifyPayload {
	appName: string;
	replacesId?: number;
	appIcon?: string;
	summary: string;
	body: string;
	expireTimeoutMs?: number;
	hints?: {
		urgency?: 'low' | 'normal' | 'critical';
		category?: string;
		desktopEntry?: string;
		soundFile?: string;
		suppressSound?: boolean;
		transient?: boolean;
		actionIcons?: boolean;
		imageData?: NativeNotifyImageData;
	};
	actions?: ReadonlyArray<{key: string; label: string}>;
}

type NativeFreedesktopNotificationEvent =
	| {kind: 'actionInvoked'; id: number; actionKey: string}
	| {kind: 'closed'; id: number; reason: number};
interface NativeNotificationClient {
	notify(payload: NativeNotifyPayload): Promise<number>;
	closeNotification(id: number): Promise<void>;
	getServerCapabilities(): Promise<Array<string>>;
	close(): Promise<void>;
}
type NativeNotificationsCtor = new (
	onEvent: (event: NativeFreedesktopNotificationEvent) => void,
) => NativeNotificationClient;

interface NativeNotificationsModule {
	FreedesktopNotifications: NativeNotificationsCtor | null;
	loadError: Error | null;
}

const REQUIRED_LINUX_NOTIFICATION_METHODS = ['notify', 'closeNotification', 'getServerCapabilities', 'close'] as const;

function formatError(error: unknown): string {
	if (error instanceof Error) {
		return `${error.name}: ${error.message}${error.stack ? `\n${error.stack}` : ''}`;
	}
	return String(error);
}

function listOwnProperties(value: unknown): Array<string> {
	if ((typeof value !== 'object' && typeof value !== 'function') || value == null) return [];
	return Object.getOwnPropertyNames(value).sort();
}

function describeLinuxNotificationsSurface(mod: NativeNotificationsModule, client?: unknown): Record<string, unknown> {
	const notificationConstructor = mod.FreedesktopNotifications;
	const prototype = notificationConstructor ? notificationConstructor.prototype : null;
	return {
		moduleKeys: listOwnProperties(mod),
		constructorType: typeof notificationConstructor,
		constructorName: notificationConstructor ? notificationConstructor.name : null,
		prototypeKeys: listOwnProperties(prototype),
		instanceKeys: client === undefined ? undefined : listOwnProperties(client),
		loadError: mod.loadError ? formatError(mod.loadError) : null,
	};
}

function assertLinuxNotificationsModule(
	mod: NativeNotificationsModule,
): asserts mod is NativeNotificationsModule & {FreedesktopNotifications: NativeNotificationsCtor} {
	if (!mod.FreedesktopNotifications) {
		throw new Error(
			`@fluxer/linux-notifications loaded but exports no FreedesktopNotifications. ` +
				`Surface: ${JSON.stringify(describeLinuxNotificationsSurface(mod))}`,
		);
	}
	if (typeof mod.FreedesktopNotifications !== 'function') {
		throw new Error(
			`@fluxer/linux-notifications FreedesktopNotifications export is not constructable. ` +
				`Surface: ${JSON.stringify(describeLinuxNotificationsSurface(mod))}`,
		);
	}
}

function assertLinuxNotificationClient(
	mod: NativeNotificationsModule,
	client: unknown,
): asserts client is NativeNotificationClient {
	const record = client as Partial<Record<(typeof REQUIRED_LINUX_NOTIFICATION_METHODS)[number], unknown>>;
	const missingMethods = REQUIRED_LINUX_NOTIFICATION_METHODS.filter((method) => typeof record[method] !== 'function');
	if (missingMethods.length === 0) return;
	throw new Error(
		`@fluxer/linux-notifications FreedesktopNotifications ABI mismatch: missing instance method(s) ` +
			`${missingMethods.join(', ')}. Surface: ${JSON.stringify(describeLinuxNotificationsSurface(mod, client))}`,
	);
}

function loadLinuxNotificationsModule(): NativeNotificationsModule | null {
	if (process.platform !== 'linux') return null;
	const mode = getNativeNotificationsMode(process.argv);
	if (mode === 'off' || mode === 'electron') {
		throw new Error(
			`Linux native notifications are disabled by launch mode (${mode}); refusing Electron Notification fallback.`,
		);
	}
	let mod: NativeNotificationsModule;
	try {
		mod = requireModule('@fluxer/linux-notifications') as NativeNotificationsModule;
	} catch (error) {
		throw new Error(
			`@fluxer/linux-notifications failed to load on Linux — this is a packaging bug, not a runtime fallback case. ` +
				`Original error: ${errorMessage(error)}`,
		);
	}
	assertLinuxNotificationsModule(mod);
	return mod;
}

let linuxNotificationsModuleCache: NativeNotificationsModule | null | undefined;

function getLinuxNotificationsModule(): NativeNotificationsModule | null {
	if (linuxNotificationsModuleCache !== undefined) return linuxNotificationsModuleCache;
	linuxNotificationsModuleCache = loadLinuxNotificationsModule();
	return linuxNotificationsModuleCache;
}

interface NotificationHandle {
	type: 'electron';
	notification: Notification;
}

interface LinuxNotificationHandle {
	type: 'linux-native';
	nativeId: number;
}

type ActiveNotificationHandle = NotificationHandle | LinuxNotificationHandle;

const activeNotifications = new Map<string, ActiveNotificationHandle>();

let notificationIdCounter = 0;
let linuxNativeClient: NativeNotificationClient | null = null;
let linuxBodyMarkupSupported: Promise<boolean> | null = null;
let linuxNativeWindowGetter: (() => BrowserWindow | null) | null = null;

const linuxNativeIdToString = new Map<number, string>();
const notificationTargets = new NotificationTargets();

function sendNotificationClick(getMainWindow: () => BrowserWindow | null, id: string): void {
	const target = notificationTargets.take(id);
	const mainWindow = getMainWindow();
	if (!mainWindow) return;
	if (mainWindow.isMinimized()) mainWindow.restore();
	mainWindow.show();
	mainWindow.focus();
	const lookup = getTabsViewLookup();
	if (lookup !== null) {
		if (target?.accountKey == null) return;
		lookup.deliverToAccount(target.accountKey, 'notification-click', target.rendererId, target.url, target.accountKey);
		return;
	}
	mainWindow.webContents.send('notification-click', id, target?.url ?? null, target?.accountKey ?? null);
}

function notificationScope(sender: Electron.WebContents): string {
	const binding = tabsBindingFor(sender);
	return binding === null ? '' : `${binding.viewId}|`;
}

const OTHER_ACCOUNT_NOTIFICATION_LIMIT = 200;
const otherAccountNotifications = new Map<string, string>();

function otherAccountNotificationKey(sender: Electron.WebContents, rendererId: string): string {
	return `${sender.id}|${rendererId}`;
}

export function allowOtherAccountNotification(
	sender: Electron.WebContents,
	rendererId: string,
	accountKey: string,
): void {
	const key = otherAccountNotificationKey(sender, rendererId);
	otherAccountNotifications.delete(key);
	otherAccountNotifications.set(key, accountKey);
	while (otherAccountNotifications.size > OTHER_ACCOUNT_NOTIFICATION_LIMIT) {
		const oldest = otherAccountNotifications.keys().next().value;
		if (oldest === undefined) break;
		otherAccountNotifications.delete(oldest);
	}
}

function notificationAccountKey(sender: Electron.WebContents, requested: unknown, rendererId: string): string | null {
	if (!isTabsModeActive()) {
		return readNotificationAccountKey(requested);
	}
	const own = tabsBindingFor(sender)?.accountKey ?? null;
	const key = otherAccountNotificationKey(sender, rendererId);
	const other = otherAccountNotifications.get(key);
	if (other === undefined || readNotificationAccountKey(requested) !== other) return own;
	otherAccountNotifications.delete(key);
	return own === null ? null : other;
}

function getNotificationId(options: NotificationOptions): string {
	return options.id && options.id.length > 0 ? options.id : `notification-${++notificationIdCounter}`;
}

function deleteActiveNotification(id: string, handle: ActiveNotificationHandle): void {
	if (activeNotifications.get(id) === handle) {
		activeNotifications.delete(id);
	}
}

function ensureLinuxNativeClient(getMainWindow: () => BrowserWindow | null): NativeNotificationClient {
	if (process.platform !== 'linux') {
		throw new Error(`Linux native notifications requested on ${process.platform}`);
	}
	const linuxNotificationsModule = getLinuxNotificationsModule();
	if (!linuxNotificationsModule?.FreedesktopNotifications) {
		throw new Error('@fluxer/linux-notifications is unavailable on Linux; refusing Electron Notification fallback.');
	}
	if (linuxNativeClient) {
		linuxNativeWindowGetter = getMainWindow;
		return linuxNativeClient;
	}
	linuxNativeWindowGetter = getMainWindow;
	try {
		linuxNativeClient = new linuxNotificationsModule.FreedesktopNotifications((event) => {
			const stringId = linuxNativeIdToString.get(event.id);
			if (event.kind === 'actionInvoked') {
				if (!stringId) return;
				sendNotificationClick(linuxNativeWindowGetter ?? (() => null), stringId);
				cleanupLinuxNativeNotification(stringId, event.id);
			} else if (event.kind === 'closed') {
				if (stringId) cleanupLinuxNativeNotification(stringId, event.id);
			}
		});
		assertLinuxNotificationClient(linuxNotificationsModule, linuxNativeClient);
	} catch (error) {
		linuxNativeClient = null;
		throw new Error(
			`Failed to construct FreedesktopNotifications client; refusing Electron Notification fallback. ` +
				`Original error: ${formatError(error)}`,
		);
	}
	return linuxNativeClient;
}

function cleanupLinuxNativeNotification(stringId: string, nativeId: number): void {
	const handle = activeNotifications.get(stringId);
	if (handle?.type === 'linux-native' && handle.nativeId === nativeId) {
		activeNotifications.delete(stringId);
		notificationTargets.forget(stringId);
	}
	linuxNativeIdToString.delete(nativeId);
}

function imageToNotifyImageData(image: Electron.NativeImage): NativeNotifyImageData | null {
	if (image.isEmpty()) return null;
	const size = image.getSize();
	if (size.width <= 0 || size.height <= 0) return null;
	const bitmap = image.toBitmap();
	if (bitmap.length === 0) return null;
	const rgba = Buffer.allocUnsafe(bitmap.length);
	for (let i = 0; i < bitmap.length; i += 4) {
		rgba[i] = bitmap[i + 2] ?? 0;
		rgba[i + 1] = bitmap[i + 1] ?? 0;
		rgba[i + 2] = bitmap[i] ?? 0;
		rgba[i + 3] = bitmap[i + 3] ?? 0;
	}
	return {
		width: size.width,
		height: size.height,
		rowstride: size.width * 4,
		hasAlpha: true,
		bitsPerSample: 8,
		channels: 4,
		data: rgba,
	};
}

async function resolveImageDataForLinux(iconSource: string | undefined): Promise<NativeNotifyImageData | null> {
	if (!iconSource) return null;
	try {
		const resolved = await resolveNotificationIcon(iconSource);
		if (!resolved) return null;
		const image: Electron.NativeImage = typeof resolved === 'string' ? nativeImage.createFromPath(resolved) : resolved;
		return imageToNotifyImageData(image);
	} catch (error) {
		logger.warn('Failed to resolve notification icon for Linux native client', {error});
		return null;
	}
}

function linuxBodyMarkupSupport(client: NativeNotificationClient): Promise<boolean> {
	if (!linuxBodyMarkupSupported) {
		linuxBodyMarkupSupported = client
			.getServerCapabilities()
			.then((capabilities) => capabilities.includes('body-markup'))
			.catch((error) => {
				logger.warn('FreedesktopNotifications.getServerCapabilities failed', {error});
				linuxBodyMarkupSupported = null;
				return false;
			});
	}
	return linuxBodyMarkupSupported;
}

function escapeNotificationMarkup(text: string): string {
	return text.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;');
}

async function showLinuxNativeNotification(
	id: string,
	options: NotificationOptions,
	getMainWindow: () => BrowserWindow | null,
): Promise<void> {
	const client = ensureLinuxNativeClient(getMainWindow);
	const previousHandle = activeNotifications.get(id);
	const replacesId = previousHandle?.type === 'linux-native' ? previousHandle.nativeId : undefined;
	const imageData = await resolveImageDataForLinux(options.icon);
	const bodyMarkupSupported = await linuxBodyMarkupSupport(client);
	const payload: NativeNotifyPayload = {
		appName: DESKTOP_APP_NAME,
		...(replacesId !== undefined ? {replacesId} : {}),
		summary: options.title,
		body: bodyMarkupSupported ? escapeNotificationMarkup(options.body) : options.body,
		expireTimeoutMs: -1,
		hints: {
			urgency: 'normal',
			category: 'im',
			desktopEntry: getLinuxDesktopId(),
			suppressSound: true,
			transient: false,
			actionIcons: false,
			...(imageData ? {imageData} : {}),
		},
		actions: [{key: 'default', label: t('desktop.notifications.open')}],
	};
	try {
		const nativeId = await client.notify(payload);
		if (replacesId !== undefined && replacesId !== nativeId) {
			linuxNativeIdToString.delete(replacesId);
		}
		linuxNativeIdToString.set(nativeId, id);
		activeNotifications.set(id, {type: 'linux-native', nativeId});
	} catch (error) {
		throw new Error(
			`FreedesktopNotifications.notify failed; refusing Electron Notification fallback. ` +
				`Payload summary: ${JSON.stringify({
					appName: payload.appName,
					summary: payload.summary,
					hasBody: payload.body.length > 0,
					hasImageData: Boolean(payload.hints?.imageData),
					desktopEntry: payload.hints?.desktopEntry,
				})}. Original error: ${formatError(error)}`,
		);
	}
}

export function registerNotificationIpcHandlers(getMainWindow: () => BrowserWindow | null): void {
	ipcMain.handle(
		'notification-sound-allowed',
		async (_event, purpose: unknown): Promise<boolean> =>
			notificationSoundAllowed(purpose, shouldPlayNotificationSound),
	);
	ipcMain.handle(
		'show-notification',
		async (
			event,
			options: NotificationOptions,
		): Promise<{
			id: string;
		}> => {
			requirePrivilegedRendererDocumentSender(event, 'show-notification');
			const rendererId = getNotificationId(options);
			const id = `${notificationScope(event.sender)}${rendererId}`;
			if (isHeadless()) return {id: rendererId};
			const accountKey = notificationAccountKey(event.sender, options.accountKey, rendererId);
			if (isTabsModeActive() && accountKey === null) {
				return {id: rendererId};
			}
			notificationTargets.remember(id, {rendererId, accountKey, url: readNotificationUrl(options.url)});
			if (process.platform === 'linux') {
				await showLinuxNativeNotification(id, options, getMainWindow);
				return {id: rendererId};
			}
			const previousHandle = activeNotifications.get(id);
			if (previousHandle) {
				deleteActiveNotification(id, previousHandle);
				if (previousHandle.type === 'electron') previousHandle.notification.close();
			}
			if (!Notification.isSupported()) {
				notificationTargets.forget(id);
				return {id: rendererId};
			}
			const notificationOpts: Electron.NotificationConstructorOptions = {
				title: options.title,
				body: options.body,
				silent: true,
			};
			if (process.platform === 'darwin' && options.subtitle) {
				notificationOpts.subtitle = options.subtitle;
			}
			if (options.icon) {
				try {
					const icon = await resolveNotificationIcon(options.icon);
					if (icon) notificationOpts.icon = icon;
				} catch (error) {
					logger.warn('Failed to load notification icon:', error);
				}
			}
			const notification = new Notification(notificationOpts);
			const handle: NotificationHandle = {type: 'electron', notification};
			activeNotifications.set(id, handle);
			notification.on('click', () => {
				if (activeNotifications.get(id) !== handle) return;
				deleteActiveNotification(id, handle);
				sendNotificationClick(getMainWindow, id);
			});
			notification.on('close', () => {
				if (activeNotifications.get(id) !== handle) return;
				deleteActiveNotification(id, handle);
				notificationTargets.forget(id);
			});
			notification.show();
			return {id: rendererId};
		},
	);
	ipcMain.on('close-notification', (event, rendererId: unknown) => {
		if (typeof rendererId !== 'string') return;
		const id = `${notificationScope(event.sender)}${rendererId}`;
		const handle = activeNotifications.get(id);
		if (!handle) return;
		closeNotificationHandle(id, handle);
	});
	ipcMain.on('close-notifications', (event, ids: unknown) => {
		if (!Array.isArray(ids)) return;
		const scope = notificationScope(event.sender);
		for (const rendererId of ids) {
			if (typeof rendererId !== 'string') continue;
			const id = `${scope}${rendererId}`;
			const handle = activeNotifications.get(id);
			if (handle) closeNotificationHandle(id, handle);
		}
	});
}

function closeNotificationHandle(id: string, handle: ActiveNotificationHandle): void {
	if (handle.type === 'electron') {
		deleteActiveNotification(id, handle);
		notificationTargets.forget(id);
		handle.notification.close();
		return;
	}
	if (linuxNativeClient) {
		void linuxNativeClient.closeNotification(handle.nativeId).catch((error) => {
			logger.warn('FreedesktopNotifications.closeNotification failed', {error});
		});
	}
	cleanupLinuxNativeNotification(id, handle.nativeId);
}

export function closeNotificationsForScope(viewId: string): void {
	const scope = `${viewId}|`;
	for (const [id, handle] of [...activeNotifications]) {
		if (id.startsWith(scope)) closeNotificationHandle(id, handle);
	}
}
