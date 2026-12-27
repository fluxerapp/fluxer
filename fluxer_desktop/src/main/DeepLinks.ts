// SPDX-License-Identifier: AGPL-3.0-or-later

import {APP_PROTOCOL} from '@electron/common/Constants';
import {AUTOSTART_LAUNCH_ARG} from '@electron/main/AutostartLaunch';
import {requestAccountSwitcher} from '@electron/main/DesktopTray';
import {updateFromCommandLine} from '@electron/main/DesktopUpdatePrompt';
import {type JumpListTaskId, parseJumpListTaskFromArgv} from '@electron/main/JumpList';
import {isDesktopUpdateRequested} from '@electron/main/LaunchOptions';
import {getTabsViewLookup} from '@electron/main/TabsViewLookup';
import {getAppContents, isTrustedOrigin, showWindow} from '@electron/main/Window';
import {app, ipcMain} from 'electron';
import log from 'electron-log';

let initialDeepLink: string | null = null;
let handoffReturnLinkSink: ((url: URL) => void) | null = null;

const DUPLICATE_URL_SUPPRESS_MS = 1500;
const APP_PROTOCOL_SCHEME = `${APP_PROTOCOL}:`;
const HANDOFF_RETURN_HOST = 'handoff';
const DEEP_LINK_RENDERER_PAYLOAD_BLOCKLIST = /["'<>\\|\t\r\n]/;
const INSTANCE_DESIGNATING_KEYS = new Set([
	'api',
	'apibase',
	'apiendpoint',
	'domain',
	'endpoint',
	'gateway',
	'host',
	'instance',
	'instancekey',
	'origin',
]);

function designationKey(name: string): string {
	return name.toLowerCase().replace(/[^a-z0-9]/gu, '');
}

function findInstanceDesignation(url: URL): string | null {
	if (INSTANCE_DESIGNATING_KEYS.has(designationKey(url.hostname))) {
		return url.hostname;
	}
	for (const name of url.searchParams.keys()) {
		if (INSTANCE_DESIGNATING_KEYS.has(designationKey(name))) {
			return name;
		}
	}
	return null;
}

function findRawInstanceDesignation(rawUrl: string): string | null {
	for (const match of rawUrl.matchAll(/[?&]([^=&#]+)=/gu)) {
		const name = match[1];
		if (INSTANCE_DESIGNATING_KEYS.has(designationKey(name))) {
			return name;
		}
	}
	return null;
}

function rejectInstanceDesignation(designation: string): null {
	log.warn(
		`[DeepLinks] Rejected a deep link that tries to designate an instance through "${designation}" because deep links resolve against the foreground account only`,
	);
	return null;
}

let lastDispatchedUrl: string | null = null;
let lastDispatchedAt = 0;

function shouldSuppressAsDuplicate(url: string): boolean {
	const now = Date.now();
	if (lastDispatchedUrl === url && now - lastDispatchedAt < DUPLICATE_URL_SUPPRESS_MS) {
		return true;
	}
	lastDispatchedUrl = url;
	lastDispatchedAt = now;
	return false;
}

function isAppProtocolUrl(value: string): boolean {
	if (value.length <= APP_PROTOCOL_SCHEME.length) return false;
	try {
		return new URL(value).protocol.toLowerCase() === APP_PROTOCOL_SCHEME;
	} catch {
		return value.toLowerCase().startsWith(APP_PROTOCOL_SCHEME);
	}
}

function extractDeepLinkFromArgv(argv: ReadonlyArray<string>): string | null {
	const urlFlagIndex = argv.indexOf('--url');
	if (urlFlagIndex !== -1) {
		const separatorIndex = argv.indexOf('--', urlFlagIndex + 1);
		const urlArgs = separatorIndex === -1 ? argv.slice(urlFlagIndex + 1) : argv.slice(separatorIndex + 1);
		const url = urlArgs.find(isAppProtocolUrl);
		if (url) return url;
	}
	return argv.find(isAppProtocolUrl) ?? null;
}

export function setHandoffReturnLinkSink(sink: ((url: URL) => void) | null): void {
	handoffReturnLinkSink = sink;
}

function parseHandoffReturnLink(rawUrl: string): URL | null {
	try {
		const parsed = new URL(rawUrl);
		if (
			parsed.protocol.toLowerCase() !== APP_PROTOCOL_SCHEME ||
			parsed.hostname.toLowerCase() !== HANDOFF_RETURN_HOST
		) {
			return null;
		}
		return parsed;
	} catch {
		return null;
	}
}

function normalizeDeepLinkForRenderer(rawUrl: string): string | null {
	try {
		const parsed = new URL(rawUrl);
		if (parsed.protocol.toLowerCase() !== APP_PROTOCOL_SCHEME) {
			return null;
		}
		const designation = findInstanceDesignation(parsed);
		if (designation !== null) {
			return rejectInstanceDesignation(designation);
		}
		const host = parsed.hostname;
		const path = host && host !== '-' ? `/${host}${parsed.pathname}` : parsed.pathname || '/';
		const payload = `${path.startsWith('/') ? path : `/${path}`}${parsed.search}${parsed.hash}`;
		return DEEP_LINK_RENDERER_PAYLOAD_BLOCKLIST.test(payload) ? null : payload;
	} catch {
		const designation = findRawInstanceDesignation(rawUrl);
		if (designation !== null) {
			return rejectInstanceDesignation(designation);
		}
		return isAppProtocolUrl(rawUrl) && !DEEP_LINK_RENDERER_PAYLOAD_BLOCKLIST.test(rawUrl) ? rawUrl : null;
	}
}

export function initializeDeepLinks(): void {
	if (process.platform === 'linux') {
		registerInitialDeepLinkHandler();
		return;
	}
	if (app.isPackaged) {
		app.setAsDefaultProtocolClient(APP_PROTOCOL);
	}
	registerInitialDeepLinkHandler();
}

function registerInitialDeepLinkHandler(): void {
	const deepLinkArg = extractDeepLinkFromArgv(process.argv);
	if (deepLinkArg && parseHandoffReturnLink(deepLinkArg) == null) {
		const normalized = normalizeDeepLinkForRenderer(deepLinkArg);
		if (normalized) {
			initialDeepLink = normalized;
			shouldSuppressAsDuplicate(normalized);
		}
	}
	ipcMain.handle('get-initial-deep-link', (event): string | null => {
		const lookup = getTabsViewLookup();
		if (lookup !== null && !lookup.isDeepLinkReceiver(event.sender)) return null;
		const url = initialDeepLink;
		initialDeepLink = null;
		return url;
	});
}

function dispatchDeepLink(url: string): void {
	const handoffReturnLink = parseHandoffReturnLink(url);
	if (handoffReturnLink != null) {
		handoffReturnLinkSink?.(handoffReturnLink);
		showWindow();
		return;
	}
	const normalized = normalizeDeepLinkForRenderer(url);
	if (!normalized || shouldSuppressAsDuplicate(normalized)) return;
	recordRecentDeepLink(url);
	const lookup = getTabsViewLookup();
	const contents = lookup === null ? getAppContents() : lookup.focusDeepLinkReceiver();
	if (contents !== null && isTrustedOrigin(contents.getURL()) && !contents.isLoadingMainFrame()) {
		contents.send('deep-link', normalized);
	} else {
		initialDeepLink = normalized;
	}
	showWindow();
}

function dispatchJumpListTask(taskId: JumpListTaskId): void {
	if (taskId === 'open-account-switcher') {
		requestAccountSwitcher();
		return;
	}
	showWindow();
	const contents = getAppContents();
	if (contents === null) return;
	const sendTask = (): void => {
		if (contents.isDestroyed()) return;
		contents.send(taskId === 'open-settings' ? 'open-settings' : 'jump-list-new-dm');
	};
	if (isTrustedOrigin(contents.getURL()) && !contents.isLoadingMainFrame()) sendTask();
	else contents.once('did-finish-load', sendTask);
}

export function handleOpenUrl(url: string): void {
	dispatchDeepLink(url);
}

function isSquirrelOrSyntheticArg(arg: string): boolean {
	return arg.startsWith('--squirrel-');
}

export function handleSecondInstance(argv: Array<string>): void {
	if (isDesktopUpdateRequested(argv)) {
		void updateFromCommandLine();
		return;
	}
	const task = parseJumpListTaskFromArgv(argv);
	if (task) {
		dispatchJumpListTask(task);
		return;
	}
	const url = extractDeepLinkFromArgv(argv);
	if (url) {
		dispatchDeepLink(url);
		return;
	}
	if (argv.includes(AUTOSTART_LAUNCH_ARG)) {
		log.info('[DeepLinks] Ignoring a login item launch because the app is already running');
		return;
	}
	if (argv.some(isSquirrelOrSyntheticArg)) {
		return;
	}
	showWindow();
}

export function consumeInitialJumpListTask(): 'open-settings' | 'new-dm' | null {
	const task = parseJumpListTaskFromArgv(process.argv);
	if (task === 'open-account-switcher') {
		requestAccountSwitcher();
		return null;
	}
	return task;
}

function recordRecentDeepLink(url: string): void {
	if (process.platform !== 'win32' && process.platform !== 'darwin') return;
	try {
		app.addRecentDocument(url);
	} catch (error) {
		log.debug('addRecentDocument failed', {error});
	}
}
