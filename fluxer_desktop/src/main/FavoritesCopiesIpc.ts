// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import fs from 'node:fs/promises';
import path from 'node:path';
import type {CopierConfig, CopierInbound, CopierOutbound} from '@electron/engine/FavoritesCopierMain';
import {getDesktopDistributionPath} from '@electron/main/DesktopDistributionPath';
import {
	isPrivilegedRendererDocumentSender,
	requirePrivilegedRendererDocumentSender,
} from '@electron/main/PrivilegedRendererDocuments';
import {
	FAVORITES_COPIES_CHANNELS,
	type FavoritesCopiesConfig,
	type FavoritesCopiesFile,
	type FavoritesCopiesStatus,
	type FavoritesCopiesSyncItem,
	OFF_STATUS,
} from '@fluxer/desktop_ipc/src/FavoritesCopiesContract';
import {
	app,
	BrowserWindow,
	dialog,
	type IpcMainInvokeEvent,
	ipcMain,
	shell,
	type UtilityProcess,
	utilityProcess,
} from 'electron';
import log from 'electron-log';

const FOLDER_NAME = 'Favorites';
const REPLY_TIMEOUT_MS = 30_000;
const ACCOUNT_ID = /^\d{1,20}$/;
const RESTART_WINDOW_MS = 60_000;
const MAX_RESTARTS = 3;

let child: UtilityProcess | null = null;
let lastStatus: FavoritesCopiesStatus = OFF_STATUS;
let lastConfig: CopierConfig | null = null;
const statusWaiters: Array<(status: FavoritesCopiesStatus) => void> = [];
const replies = new Map<string, (message: CopierOutbound) => void>();
let recentExits: Array<number> = [];

function defaultFolder(accountId: string): string {
	return path.join(app.getPath('userData'), FOLDER_NAME, accountId);
}

function broadcast(status: FavoritesCopiesStatus): void {
	for (const window of BrowserWindow.getAllWindows()) {
		if (!window.isDestroyed()) window.webContents.send(FAVORITES_COPIES_CHANNELS.status, status);
	}
}

function ensureChild(): UtilityProcess {
	if (child !== null) return child;
	const forked = utilityProcess.fork(getDesktopDistributionPath('engine', 'FavoritesCopier.cjs'), [], {
		serviceName: 'Fluxer favorites copier',
		stdio: 'pipe',
	});
	forked.stdout?.on('data', (chunk: Buffer) => log.info('[FavoritesCopier]', chunk.toString('utf8').trimEnd()));
	forked.stderr?.on('data', (chunk: Buffer) => log.warn('[FavoritesCopier]', chunk.toString('utf8').trimEnd()));
	forked.on('message', (message: CopierOutbound) => {
		if (message.type === 'status') {
			lastStatus = message.status;
			broadcast(message.status);
			for (const waiter of statusWaiters.splice(0)) waiter(message.status);
			return;
		}
		replies.get(message.requestId)?.(message);
		replies.delete(message.requestId);
	});
	forked.on('exit', (code) => {
		log.warn('[FavoritesCopier] exited', code);
		child = null;
		for (const resolve of replies.values()) resolve({type: 'read-result', requestId: '', file: null});
		replies.clear();
		for (const waiter of statusWaiters.splice(0)) waiter(lastStatus);
		const now = Date.now();
		recentExits = [...recentExits.filter((at) => now - at < RESTART_WINDOW_MS), now];
		if (lastConfig?.enabled && recentExits.length <= MAX_RESTARTS) {
			const restarted = ensureChild();
			restarted.postMessage({type: 'configure', config: lastConfig} satisfies CopierInbound);
		}
	});
	child = forked;
	return forked;
}

function post(message: CopierInbound): void {
	ensureChild().postMessage(message);
}

function nextStatus(): Promise<FavoritesCopiesStatus> {
	return new Promise((resolve) => {
		const timer = setTimeout(() => resolve(lastStatus), REPLY_TIMEOUT_MS);
		statusWaiters.push((status) => {
			clearTimeout(timer);
			resolve(status);
		});
	});
}

function request(message: Extract<CopierInbound, {requestId: string}>): Promise<CopierOutbound | null> {
	return new Promise((resolve) => {
		const timer = setTimeout(() => {
			replies.delete(message.requestId);
			resolve(null);
		}, REPLY_TIMEOUT_MS);
		replies.set(message.requestId, (reply) => {
			clearTimeout(timer);
			resolve(reply);
		});
		post(message);
	});
}

function parseConfig(value: unknown): CopierConfig | null {
	if (typeof value !== 'object' || value === null) return null;
	const config = value as Partial<FavoritesCopiesConfig>;
	const accountId = typeof config.accountId === 'string' ? config.accountId : '';
	if (accountId !== '' && !ACCOUNT_ID.test(accountId)) return null;
	const enabled = config.enabled === true && accountId !== '';
	const chosen =
		typeof config.folder === 'string' && path.isAbsolute(config.folder) ? path.normalize(config.folder) : null;
	return {
		accountId,
		enabled,
		folder: chosen ?? (accountId ? defaultFolder(accountId) : ''),
		createFolder: chosen === null,
		paused: config.paused === true,
	};
}

function guard(event: IpcMainInvokeEvent, channel: string): void {
	requirePrivilegedRendererDocumentSender(event, channel);
}

function isWebUrl(value: unknown): boolean {
	if (typeof value !== 'string') return false;
	try {
		const protocol = new URL(value).protocol;
		return protocol === 'https:' || protocol === 'http:';
	} catch {
		return false;
	}
}

function parseSyncItems(value: unknown): Array<FavoritesCopiesSyncItem> | null {
	if (!Array.isArray(value)) return null;
	const items: Array<FavoritesCopiesSyncItem> = [];
	for (const entry of value as Array<Partial<FavoritesCopiesSyncItem> | null>) {
		if (typeof entry?.item?.id !== 'string') return null;
		items.push({item: entry.item, fetchUrl: isWebUrl(entry.fetchUrl) ? (entry.fetchUrl as string) : null});
	}
	return items;
}

export function registerFavoritesCopiesHandlers(): void {
	ipcMain.handle(FAVORITES_COPIES_CHANNELS.configure, async (event, value: unknown) => {
		guard(event, FAVORITES_COPIES_CHANNELS.configure);
		const config = parseConfig(value);
		if (config === null) return lastStatus;
		lastConfig = config;
		recentExits = [];
		if (!config.enabled && child === null) {
			lastStatus = OFF_STATUS;
			return lastStatus;
		}
		const waiting = nextStatus();
		post({type: 'configure', config});
		return waiting;
	});
	ipcMain.on(FAVORITES_COPIES_CHANNELS.sync, (event, value: unknown) => {
		if (!isPrivilegedRendererDocumentSender(event) || child === null || !lastConfig?.enabled) return;
		const items = parseSyncItems(value);
		if (items !== null) post({type: 'sync', items});
	});
	ipcMain.on(FAVORITES_COPIES_CHANNELS.online, (event, online: unknown) => {
		if (isPrivilegedRendererDocumentSender(event) && child !== null) post({type: 'online', online: online === true});
	});
	ipcMain.handle(FAVORITES_COPIES_CHANNELS.retry, async (event) => {
		guard(event, FAVORITES_COPIES_CHANNELS.retry);
		if (child === null) return lastStatus;
		const waiting = nextStatus();
		post({type: 'retry'});
		return waiting;
	});
	ipcMain.handle(FAVORITES_COPIES_CHANNELS.chooseFolder, async (event) => {
		guard(event, FAVORITES_COPIES_CHANNELS.chooseFolder);
		const parent = BrowserWindow.fromWebContents(event.sender);
		const options = {properties: ['openDirectory', 'createDirectory'] as Array<'openDirectory' | 'createDirectory'>};
		const result = parent ? await dialog.showOpenDialog(parent, options) : await dialog.showOpenDialog(options);
		if (result.canceled || result.filePaths.length === 0) return null;
		return fs.realpath(result.filePaths[0]!).catch(() => result.filePaths[0]!);
	});
	ipcMain.handle(FAVORITES_COPIES_CHANNELS.openFolder, async (event) => {
		guard(event, FAVORITES_COPIES_CHANNELS.openFolder);
		const folder = lastConfig?.folder;
		if (!folder) return;
		await fs.mkdir(folder, {recursive: true}).catch(() => undefined);
		const failure = await shell.openPath(folder);
		if (failure) log.warn('[FavoritesCopier] could not open the folder', failure);
	});
	ipcMain.handle(FAVORITES_COPIES_CHANNELS.reveal, async (event, id: unknown) => {
		guard(event, FAVORITES_COPIES_CHANNELS.reveal);
		if (typeof id !== 'string' || child === null) return;
		const reply = await request({type: 'locate', requestId: randomUUID(), id});
		if (reply?.type === 'locate-result' && reply.path) shell.showItemInFolder(reply.path);
	});
	ipcMain.handle(
		FAVORITES_COPIES_CHANNELS.readFile,
		async (event, id: unknown): Promise<FavoritesCopiesFile | null> => {
			guard(event, FAVORITES_COPIES_CHANNELS.readFile);
			if (typeof id !== 'string' || child === null) return null;
			const reply = await request({type: 'read', requestId: randomUUID(), id});
			return reply?.type === 'read-result' ? reply.file : null;
		},
	);
	ipcMain.handle(FAVORITES_COPIES_CHANNELS.defaultFolder, (event, accountId: unknown) => {
		guard(event, FAVORITES_COPIES_CHANNELS.defaultFolder);
		return typeof accountId === 'string' && ACCOUNT_ID.test(accountId) ? defaultFolder(accountId) : '';
	});
	app.on('before-quit', () => {
		child?.kill();
		child = null;
		lastConfig = null;
	});
}
