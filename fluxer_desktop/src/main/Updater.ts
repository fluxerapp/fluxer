import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
// SPDX-License-Identifier: AGPL-3.0-or-later

import {errorMessage as getErrorMessage} from '@electron/common/ErrorMessage';
import {checkDesktopUpdateNow} from '@electron/main/DesktopUpdateGate';
import {compareShellVersions} from '@electron/main/ModuleVersion';
import {MANUAL_DESKTOP_FORMATS, type ManualDesktopFormat} from '@electron/main/ShellDownloadFormats';
import {
	resolveShellUpdatePlan,
	ShellUpdateCapability,
	type ShellUpdatePlan,
} from '@electron/main/ShellUpdateCapability';
import {sendToAppContentsOf} from '@electron/main/TabsViewLookup';
import {
	DOWNLOAD_PAGE_URL,
	getManualDownloadFile,
	type ManualLatestFile,
	type ManualLatestInfo,
	UPDATE_BASE_URL,
} from '@electron/main/UpdaterDownloads';
import {app, type BrowserWindow, ipcMain, net} from 'electron';
import log from 'electron-log';

type UpdaterContext = 'user' | 'background' | 'focus';
type UpdaterEvent =
	| {
			type: 'checking';
			context: UpdaterContext;
	  }
	| {
			type: 'available';
			context: UpdaterContext;
			version?: string | null;
			downloadUrl?: string;
			sha256?: string | null;
	  }
	| {
			type: 'not-available';
			context: UpdaterContext;
	  }
	| {
			type: 'error';
			context: UpdaterContext;
			message: string;
	  }
	| {
			type: 'unsupported';
			context: UpdaterContext;
			reason: 'platform' | 'unpackaged' | 'managed-package';
			downloadUrl?: string;
	  };

function send(win: BrowserWindow | null, event: UpdaterEvent) {
	if (win !== null && !win.isDestroyed()) sendToAppContentsOf(win, 'updater-event', event);
}

let manualLatestCache: {at: number; info: ManualLatestInfo} | null = null;

const MANUAL_CACHE_TTL_MS = 5 * 60 * 1000;

function parseManualLatestFiles(value: unknown): Partial<Record<ManualDesktopFormat, ManualLatestFile>> {
	if (!isRecord(value)) {
		return {};
	}
	const files: Partial<Record<ManualDesktopFormat, ManualLatestFile>> = {};
	for (const format of MANUAL_DESKTOP_FORMATS) {
		const entry = value[format];
		if (!isRecord(entry) || typeof entry.url !== 'string' || entry.url.trim().length === 0) {
			continue;
		}
		files[format] = {
			url: entry.url,
			sha256: typeof entry.sha256 === 'string' ? entry.sha256 : null,
		};
	}
	return files;
}

async function fetchFluxerLatest(): Promise<ManualLatestInfo> {
	const response = await net.fetch(`${UPDATE_BASE_URL}/latest`, {
		cache: 'no-store',
		headers: {
			Accept: 'application/json',
			'Cache-Control': 'no-cache',
			Pragma: 'no-cache',
		},
	});
	if (!response.ok) {
		throw new Error(`Latest version request failed: ${response.status}`);
	}
	const payload = (await response.json()) as {version?: unknown; pub_date?: unknown; files?: unknown};
	if (typeof payload.version !== 'string' || payload.version.length === 0) {
		throw new Error('Latest version response missing version string');
	}
	return {
		version: payload.version,
		pubDate: typeof payload.pub_date === 'string' ? payload.pub_date : null,
		files: parseManualLatestFiles(payload.files),
	};
}

async function fetchManualLatest(options: {forceRefresh?: boolean} = {}): Promise<ManualLatestInfo> {
	const now = Date.now();
	if (!options.forceRefresh && manualLatestCache && now - manualLatestCache.at < MANUAL_CACHE_TTL_MS) {
		return manualLatestCache.info;
	}
	const info = await fetchFluxerLatest();
	manualLatestCache = {at: now, info};
	return info;
}

export async function findNewerManualShell(): Promise<ManualLatestInfo | null> {
	const plan = resolveShellUpdatePlan();
	if (plan.capability !== ShellUpdateCapability.MANUAL_DOWNLOAD || plan.reason !== 'platform') {
		return null;
	}
	const latest = await fetchManualLatest({forceRefresh: true});
	return compareShellVersions(latest.version, app.getVersion()) > 0 ? latest : null;
}

function sendManualUpdateAvailable(
	getMainWindow: () => BrowserWindow | null,
	context: UpdaterContext,
	latest: ManualLatestInfo,
): void {
	const file = getManualDownloadFile(latest);
	send(getMainWindow(), {
		type: 'available',
		context,
		version: latest.version,
		downloadUrl: file.url,
		sha256: file.sha256,
	});
}

async function checkManualUpdate(context: UpdaterContext, getMainWindow: () => BrowserWindow | null): Promise<void> {
	send(getMainWindow(), {type: 'checking', context});
	try {
		const latest = await fetchManualLatest({forceRefresh: context === 'user'});
		const current = app.getVersion();
		if (compareShellVersions(latest.version, current) > 0) {
			sendManualUpdateAvailable(getMainWindow, context, latest);
		} else {
			send(getMainWindow(), {type: 'not-available', context});
		}
	} catch (error) {
		log.warn('Manual update check failed', error);
		send(getMainWindow(), {type: 'error', context, message: getErrorMessage(error)});
	}
}

function registerSelfUpdater(getMainWindow: () => BrowserWindow | null): void {
	ipcMain.handle('updater-check', async (_e, context: UpdaterContext) => {
		if (context !== 'user') {
			return;
		}
		try {
			await checkDesktopUpdateNow({manual: true});
			send(getMainWindow(), {type: 'not-available', context});
		} catch (error) {
			log.warn('Desktop update check failed', error);
			send(getMainWindow(), {type: 'error', context, message: getErrorMessage(error)});
		}
	});
}

type ManualShellUpdatePlan = Exclude<ShellUpdatePlan, {capability: typeof ShellUpdateCapability.SELF_UPDATE}>;

function registerManualUpdater(getMainWindow: () => BrowserWindow | null, plan: ManualShellUpdatePlan): void {
	ipcMain.handle('updater-check', async (_e, context: UpdaterContext) => {
		if (context === 'user') {
			try {
				await checkDesktopUpdateNow({manual: true});
			} catch (error) {
				log.warn('Desktop module update check failed', error);
			}
		}
		if (plan.capability === ShellUpdateCapability.MANAGED_PACKAGE) {
			send(getMainWindow(), {type: 'unsupported', context, reason: 'managed-package'});
			return;
		}
		if (plan.reason === 'unpackaged') {
			send(getMainWindow(), {type: 'unsupported', context, reason: 'unpackaged', downloadUrl: DOWNLOAD_PAGE_URL});
			return;
		}
		await checkManualUpdate(context, getMainWindow);
	});
}

export function registerUpdater(getMainWindow: () => BrowserWindow | null) {
	const plan = resolveShellUpdatePlan();
	if (plan.capability === ShellUpdateCapability.SELF_UPDATE) {
		registerSelfUpdater(getMainWindow);
		return;
	}
	if (plan.capability === ShellUpdateCapability.MANAGED_PACKAGE) {
		log.info('The desktop app is updated by its package manager', {manager: plan.manager});
	}
	registerManualUpdater(getMainWindow, plan);
}
