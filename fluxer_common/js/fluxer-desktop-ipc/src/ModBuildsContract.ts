// SPDX-License-Identifier: AGPL-3.0-or-later

/**
 * Raise this when an interface build starts to need something new from the desktop app (a new bridge call, a native
 * module). Older installs then ask for the full download instead of switching to an interface they cannot run.
 */
export const MOD_BUILDS_SHELL_LEVEL = 1;
export const MOD_BUILD_MANIFEST_FORMAT = 1;
export const MOD_BUILD_TAG_PREFIX = 'mods-build-';
export const MOD_BUILD_MANIFEST_ASSET = 'interface.json';
export const MOD_BUILD_PACK_ASSET = 'interface.pack';
export const MOD_BUILD_WINDOWS_ASSET = 'fluxer-mods-windows-x64.zip';
export const SHARED_LIBRARY_FOLDER = 'shared-themes';

export const MOD_BUILDS_CHANNELS = Object.freeze({
	getState: 'mod-builds:get-state',
	addSource: 'mod-builds:add-source',
	removeSource: 'mod-builds:remove-source',
	listBuilds: 'mod-builds:list-builds',
	install: 'mod-builds:install',
	activate: 'mod-builds:activate',
	remove: 'mod-builds:remove',
	confirmStarted: 'mod-builds:confirm-started',
	listShared: 'mod-builds:list-shared',
	readShared: 'mod-builds:read-shared',
	progress: 'mod-builds:progress',
} as const);

export interface ModBuildSummary {
	readonly id: string;
	readonly repo: string;
	readonly version: string;
	readonly title: string;
}

export interface ModBuild extends ModBuildSummary {
	readonly tag: string;
	readonly notes: string;
	readonly publishedAt: string;
	readonly pageUrl: string;
	readonly hasWindowsDownload: boolean;
}

export interface ModBuildsState {
	/** The repository this desktop app was built from. */
	readonly home: string;
	readonly builtInVersion: string;
	/** Other people's repositories, added by hand. */
	readonly sources: ReadonlyArray<string>;
	readonly active: ModBuildSummary | null;
	readonly installed: ReadonlyArray<ModBuildSummary>;
	/** A build that did not start, so the app went back. Cleared by the next switch. */
	readonly failed: ModBuildSummary | null;
}

export type ModBuildsFailure =
	| 'not-found'
	| 'rate-limited'
	| 'offline'
	| 'invalid'
	| 'needs-full-download'
	| 'disk'
	| 'cancelled'
	| 'busy';

export type ModBuildsResult<T> =
	| {readonly ok: true; readonly value: T}
	| {readonly ok: false; readonly reason: ModBuildsFailure};

export interface ModBuildProgress {
	readonly id: string;
	readonly doneBytes: number;
	readonly totalBytes: number;
}

export interface SharedLibraryFile {
	readonly repo: string;
	readonly name: string;
	readonly size: number;
	/** Changes whenever the file's contents change. */
	readonly revision: string;
}

export interface ModBuildsAPI {
	getState: () => Promise<ModBuildsState>;
	addSource: (repo: string) => Promise<ModBuildsResult<ModBuildsState>>;
	removeSource: (repo: string) => Promise<ModBuildsState>;
	listBuilds: (repo: string) => Promise<ModBuildsResult<ReadonlyArray<ModBuild>>>;
	install: (repo: string, tag: string) => Promise<ModBuildsResult<ModBuildSummary>>;
	/** Restarts the app on this build. Null goes back to the version that came with the app. */
	activate: (id: string | null) => Promise<ModBuildsResult<null>>;
	remove: (id: string) => Promise<ModBuildsState>;
	confirmStarted: () => Promise<void>;
	listShared: (repo: string) => Promise<ModBuildsResult<ReadonlyArray<SharedLibraryFile>>>;
	readShared: (file: SharedLibraryFile) => Promise<ModBuildsResult<Uint8Array>>;
	onProgress: (callback: (progress: ModBuildProgress) => void) => () => void;
}

export interface ModBuildManifestFile {
	readonly path: string;
	readonly size: number;
	readonly sha256: string;
	readonly offset: number;
	readonly length: number;
	readonly encoding: 'br' | 'raw';
}

export interface ModBuildManifest {
	readonly format: number;
	readonly version: string;
	readonly shellLevel: number;
	readonly files: ReadonlyArray<ModBuildManifestFile>;
}

const REPO_PATTERN = /^[a-z0-9](?:[a-z0-9-]{0,38})\/[a-z0-9._-]{1,100}$/iu;

/** Accepts "owner/name" or a pasted GitHub address. */
export function parseModBuildsRepo(text: string): string | null {
	const repo = text
		.trim()
		.replace(/^(?:https?:\/\/)?(?:www\.)?github\.com\//iu, '')
		.replace(/[?#].*$/u, '')
		.split('/')
		.slice(0, 2)
		.join('/')
		.replace(/\.git$/iu, '');
	return REPO_PATTERN.test(repo) && !repo.split('/').some((part) => part === '.' || part === '..') ? repo : null;
}

/** Compares versions like 2026.1226.1534 number by number. */
export function compareModBuildVersions(a: string, b: string): number {
	const left = a.split('.').map(Number);
	const right = b.split('.').map(Number);
	for (let i = 0; i < Math.max(left.length, right.length); i++) {
		const difference = (left[i] ?? 0) - (right[i] ?? 0);
		if (difference !== 0) return difference;
	}
	return 0;
}
