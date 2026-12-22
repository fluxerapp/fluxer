// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {accessSync, constants, existsSync, mkdtempSync, readdirSync, renameSync, rmSync, statSync} from 'node:fs';
import {basename, dirname, join, resolve, sep} from 'node:path';
import {asStagingError, downloadVerifiedFile} from '@electron/main/VerifiedDownload';

type AppImageUnavailableReason =
	| 'appimage-path-missing'
	| 'appimage-path-gone'
	| 'appimage-path-not-a-file'
	| 'directory-not-writable';

export type AppImageTarget = {
	installedPath: string;
	directory: string;
};

type AppImageTargetResult = {ok: true; target: AppImageTarget} | {ok: false; reason: AppImageUnavailableReason};

export type StagedAppImageUpdate = {
	stagedPath: string;
	stagingDirectory: string;
};

type AppImageDownloadProgress = {
	transferred: number;
	total: number;
};

const STAGING_DIRECTORY_PREFIX = '.fluxer-update-';
const APPDIR_ENTRYPOINT = 'AppRun';
const APPIMAGE_MODE = 0o755;

function stagingDirectoryPrefix(installedPath: string): string {
	const scope = createHash('sha256').update(installedPath).digest('hex').slice(0, 8);
	return `${STAGING_DIRECTORY_PREFIX}${scope}-`;
}

export function isRunningFromAppImage(env: NodeJS.ProcessEnv = process.env, execPath = process.execPath): boolean {
	const appDir = env.APPDIR;
	if (typeof appDir !== 'string' || appDir.trim().length === 0) {
		return false;
	}
	const mounted = resolve(appDir.trim());
	const running = resolve(execPath);
	if (running !== mounted && !running.startsWith(`${mounted}${sep}`)) {
		return false;
	}
	return existsSync(join(mounted, APPDIR_ENTRYPOINT));
}

export function resolveAppImageTarget(appImagePath = process.env.APPIMAGE): AppImageTargetResult {
	if (typeof appImagePath !== 'string' || appImagePath.trim().length === 0) {
		return {ok: false, reason: 'appimage-path-missing'};
	}
	let stats: ReturnType<typeof statSync>;
	try {
		stats = statSync(appImagePath);
	} catch {
		return {ok: false, reason: 'appimage-path-gone'};
	}
	if (!stats.isFile()) {
		return {ok: false, reason: 'appimage-path-not-a-file'};
	}
	const directory = dirname(appImagePath);
	try {
		accessSync(directory, constants.W_OK | constants.X_OK);
	} catch {
		return {ok: false, reason: 'directory-not-writable'};
	}
	return {ok: true, target: {installedPath: appImagePath, directory}};
}

export async function stageAppImageUpdate(options: {
	target: AppImageTarget;
	url: string;
	expectedSha256: string;
	onProgress?: (progress: AppImageDownloadProgress) => void;
	fetchImpl: typeof fetch;
	stallMs?: number;
}): Promise<StagedAppImageUpdate> {
	let stagingDirectory: string;
	try {
		stagingDirectory = mkdtempSync(
			join(options.target.directory, stagingDirectoryPrefix(options.target.installedPath)),
		);
	} catch (error) {
		throw asStagingError(error);
	}
	const staged: StagedAppImageUpdate = {
		stagedPath: join(stagingDirectory, basename(options.target.installedPath)),
		stagingDirectory,
	};
	try {
		await downloadVerifiedFile({
			url: options.url,
			destination: staged.stagedPath,
			expectedSha256: options.expectedSha256,
			mode: APPIMAGE_MODE,
			onProgress: options.onProgress,
			fetchImpl: options.fetchImpl,
			stallMs: options.stallMs,
		});
		return staged;
	} catch (error) {
		discardStagedAppImageUpdate(staged);
		throw error;
	}
}

export function applyStagedAppImageUpdate(target: AppImageTarget, staged: StagedAppImageUpdate): void {
	const resolved = resolveAppImageTarget(target.installedPath);
	if (!resolved.ok) {
		discardStagedAppImageUpdate(staged);
		throw new Error(`AppImage cannot be replaced in place: ${resolved.reason}`);
	}
	renameSync(staged.stagedPath, target.installedPath);
	discardStagedAppImageUpdate(staged);
}

function discardStagedAppImageUpdate(staged: StagedAppImageUpdate): void {
	try {
		rmSync(staged.stagingDirectory, {recursive: true, force: true});
	} catch {}
}

export function sweepAbandonedAppImageUpdates(target: AppImageTarget): Array<string> {
	const prefix = stagingDirectoryPrefix(target.installedPath);
	const reclaimed: Array<string> = [];
	for (const entry of readdirSync(target.directory)) {
		if (!entry.startsWith(prefix)) {
			continue;
		}
		const abandoned = join(target.directory, entry);
		rmSync(abandoned, {recursive: true, force: true});
		reclaimed.push(abandoned);
	}
	return reclaimed;
}
