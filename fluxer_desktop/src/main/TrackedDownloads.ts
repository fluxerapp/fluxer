// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import type {DownloadEntryEvent} from '@electron/common/Types';
import {downloadFile} from '@electron/main/FileDownloads';
import {
	isPrivilegedRendererDocumentSender,
	requirePrivilegedRendererDocumentSender,
} from '@electron/main/PrivilegedRendererDocuments';
import {type IpcMainEvent, ipcMain, shell, type WebContents} from 'electron';

const DOWNLOAD_PROGRESS_EMIT_INTERVAL_MS = 250;
const TRACKED_DOWNLOADS_LIMIT = 10;

type TrackedDownloadState = DownloadEntryEvent['state'];

interface TrackedDownload {
	id: string;
	fileName: string;
	filePath: string;
	owner: WebContents;
	controller: AbortController;
	state: TrackedDownloadState;
	receivedBytes: number;
	totalBytes: number | null;
	fileExists: boolean;
}

const trackedDownloads = new Map<string, TrackedDownload>();
const watchedOwners = new WeakSet<WebContents>();
const changeListeners = new Set<(owner: WebContents) => void>();

function isInProgress(download: TrackedDownload): boolean {
	return download.state === 'started' || download.state === 'progressing';
}

function toEntry(download: TrackedDownload): DownloadEntryEvent {
	return {
		id: download.id,
		fileName: download.fileName,
		state: download.state,
		receivedBytes: download.receivedBytes,
		totalBytes: download.totalBytes,
		fileExists: download.fileExists,
	};
}

function listDownloads(owner: WebContents): Array<DownloadEntryEvent> {
	const entries: Array<DownloadEntryEvent> = [];
	for (const download of trackedDownloads.values()) {
		if (download.owner === owner) entries.unshift(toEntry(download));
	}
	return entries;
}

function refreshFileExists(download: TrackedDownload): void {
	download.fileExists = download.state === 'completed' && fs.existsSync(download.filePath);
}

function sendDownloads(owner: WebContents): void {
	if (owner.isDestroyed()) return;
	owner.send('downloads-changed', listDownloads(owner));
	for (const listener of changeListeners) listener(owner);
}

export function onTrackedDownloadsChanged(listener: (owner: WebContents) => void): () => void {
	changeListeners.add(listener);
	return () => {
		changeListeners.delete(listener);
	};
}

export function listTrackedDownloads(owner: WebContents): Array<DownloadEntryEvent> {
	for (const download of trackedDownloads.values()) {
		if (download.owner === owner) refreshFileExists(download);
	}
	return listDownloads(owner);
}

type TrackedDownloadAction = 'cancel' | 'open' | 'reveal' | 'dismiss' | 'clear';

export function runTrackedDownloadAction(owner: WebContents, action: TrackedDownloadAction, id: unknown): void {
	if (action === 'clear') {
		for (const [trackedId, download] of trackedDownloads) {
			if (download.owner === owner && !isInProgress(download)) trackedDownloads.delete(trackedId);
		}
		sendDownloads(owner);
		return;
	}
	const download = typeof id === 'string' ? trackedDownloads.get(id) : undefined;
	if (download === undefined || download.owner !== owner) return;
	switch (action) {
		case 'cancel':
			if (isInProgress(download)) download.controller.abort();
			return;
		case 'open': {
			const filePath = completedFilePath(download);
			if (filePath !== null) void shell.openPath(filePath);
			return;
		}
		case 'reveal': {
			const filePath = completedFilePath(download);
			if (filePath !== null) shell.showItemInFolder(filePath);
			return;
		}
		case 'dismiss':
			if (isInProgress(download)) return;
			trackedDownloads.delete(download.id);
			sendDownloads(owner);
			return;
	}
}

function completedFilePath(download: TrackedDownload): string | null {
	if (download.state !== 'completed') return null;
	refreshFileExists(download);
	if (!download.fileExists) {
		sendDownloads(download.owner);
		return null;
	}
	return download.filePath;
}

function releaseOwner(owner: WebContents): void {
	for (const [id, download] of trackedDownloads) {
		if (download.owner !== owner) continue;
		if (isInProgress(download)) download.controller.abort();
		trackedDownloads.delete(id);
	}
}

function watchOwner(owner: WebContents): void {
	if (watchedOwners.has(owner)) return;
	watchedOwners.add(owner);
	owner.once('destroyed', () => releaseOwner(owner));
}

function addDownload(download: TrackedDownload): void {
	watchOwner(download.owner);
	for (const [id, tracked] of trackedDownloads) {
		if (tracked.filePath !== download.filePath || isInProgress(tracked)) continue;
		trackedDownloads.delete(id);
		if (tracked.owner !== download.owner) sendDownloads(tracked.owner);
	}
	trackedDownloads.set(download.id, download);
	for (const [id, tracked] of trackedDownloads) {
		if (trackedDownloads.size <= TRACKED_DOWNLOADS_LIMIT) break;
		if (isInProgress(tracked)) continue;
		trackedDownloads.delete(id);
		if (tracked.owner !== download.owner) sendDownloads(tracked.owner);
	}
	sendDownloads(download.owner);
}

function updateDownload(
	download: TrackedDownload,
	state: TrackedDownloadState,
	receivedBytes: number,
	totalBytes: number | null,
): void {
	download.state = state;
	download.receivedBytes = receivedBytes;
	download.totalBytes = totalBytes;
	download.fileExists = state === 'completed';
	sendDownloads(download.owner);
}

export async function downloadTrackedFile(
	owner: WebContents,
	url: string,
	filePath: string,
	sha256: string | null | undefined,
): Promise<'completed' | 'canceled'> {
	const download: TrackedDownload = {
		id: randomUUID(),
		fileName: path.basename(filePath),
		filePath,
		owner,
		controller: new AbortController(),
		state: 'started',
		receivedBytes: 0,
		totalBytes: null,
		fileExists: false,
	};
	addDownload(download);
	let lastEmitAt = 0;
	let lastReceivedBytes = 0;
	try {
		await downloadFile(url, filePath, {
			maxBytes: null,
			sha256,
			signal: download.controller.signal,
			onProgress: (receivedBytes, totalBytes) => {
				lastReceivedBytes = receivedBytes;
				const now = Date.now();
				if (now - lastEmitAt < DOWNLOAD_PROGRESS_EMIT_INTERVAL_MS) return;
				lastEmitAt = now;
				updateDownload(download, 'progressing', receivedBytes, totalBytes);
			},
		});
		updateDownload(download, 'completed', lastReceivedBytes, lastReceivedBytes);
		return 'completed';
	} catch (error) {
		if (download.controller.signal.aborted) {
			updateDownload(download, 'canceled', lastReceivedBytes, null);
			return 'canceled';
		}
		updateDownload(download, 'failed', lastReceivedBytes, null);
		throw error;
	}
}

function privilegedOwner(event: IpcMainEvent): WebContents | null {
	return isPrivilegedRendererDocumentSender(event) ? event.sender : null;
}

export function registerTrackedDownloadsIpcHandlers(): void {
	ipcMain.handle('downloads-list', (event): Array<DownloadEntryEvent> => {
		requirePrivilegedRendererDocumentSender(event, 'downloads-list');
		return listTrackedDownloads(event.sender);
	});
	const actions: ReadonlyArray<[string, TrackedDownloadAction]> = [
		['download-cancel', 'cancel'],
		['download-open', 'open'],
		['download-reveal', 'reveal'],
		['download-dismiss', 'dismiss'],
		['downloads-clear', 'clear'],
	];
	for (const [channel, action] of actions) {
		ipcMain.on(channel, (event, id: unknown) => {
			const owner = privilegedOwner(event);
			if (owner !== null) runTrackedDownloadAction(owner, action, id);
		});
	}
}
