// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import path from 'node:path';
import {createChildLogger} from '@electron/common/Logger';
import {resolveAsarUnpackedPath} from '@electron/common/ModuleSystem';
import {IS_OFFLINE_BUILD} from '@electron/common/OfflineBuild';
import {
	fetchBuilds,
	fetchSharedFile,
	fetchSharedFiles,
	ModBuildsError,
	requireRepo,
} from '@electron/main/ModBuildGitHub';
import {installModBuild} from '@electron/main/ModBuildInstaller';
import {ModBuildStore, toSummary} from '@electron/main/ModBuildStore';
import {setCommittedModuleFiles} from '@electron/main/ModuleBootHandoff';
import {
	type ModBuild,
	type ModBuildProgress,
	type ModBuildSummary,
	type ModBuildsState,
	parseModBuildsRepo,
	type SharedLibraryFile,
} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {app} from 'electron';

const logger = createChildLogger('ModBuilds');
const STORE_FOLDER = 'mod-builds';
const START_DEADLINE_MS = 120_000;
const LIST_CACHE_MS = 60_000;
const DEFAULT_HOME = 'Crisp3Sounds/fluxer';

let store: ModBuildStore | null = null;
let builtInVersion = '';
let installing = false;
let startDeadline: NodeJS.Timeout | null = null;
const buildLists = new Map<string, {readonly at: number; readonly builds: Array<ModBuild>}>();

export const MOD_BUILDS_HOME = parseModBuildsRepo(process.env.FLUXER_MOD_BUILDS_REPO ?? '') ?? DEFAULT_HOME;

function builtInRendererRoot(): string {
	return resolveAsarUnpackedPath(path.join(app.getAppPath(), 'dist', 'renderer'));
}

function readBuiltInVersion(): string {
	try {
		const parsed: unknown = JSON.parse(fs.readFileSync(path.join(builtInRendererRoot(), 'version.json'), 'utf8'));
		const version = (parsed as {version?: unknown} | null)?.version;
		return typeof version === 'string' ? version : '';
	} catch {
		return '';
	}
}

function requireStore(): ModBuildStore {
	if (store === null) throw new ModBuildsError('invalid');
	return store;
}

function requireKnownRepo(value: unknown): string {
	const repo = typeof value === 'string' ? parseModBuildsRepo(value) : null;
	if (repo === null) throw new ModBuildsError('invalid');
	if (isHomeRepo(repo)) return MOD_BUILDS_HOME;
	if (!requireStore().hasSource(repo)) throw new ModBuildsError('invalid');
	return repo;
}

export function isHomeRepo(repo: string): boolean {
	return repo.toLowerCase() === MOD_BUILDS_HOME.toLowerCase();
}

/** Points the app at the chosen interface build before the first window asks for files. */
export function startSelectedModBuild(userData: string, revertAndRestart: () => void): void {
	if (!IS_OFFLINE_BUILD) return;
	try {
		builtInVersion = readBuiltInVersion();
		store = new ModBuildStore(path.join(userData, STORE_FOLDER), builtInVersion);
		const build = store.selectForLaunch();
		if (build === null) return;
		setCommittedModuleFiles(store.root, store.fileIndex(build));
		logger.info('Starting a downloaded interface build', {id: build.id, files: Object.keys(build.files).length});
		if (store.isConfirmed) return;
		startDeadline = setTimeout(() => {
			startDeadline = null;
			logger.warn('This interface build did not start in time, going back', {id: build.id});
			if (store?.revertFailed()) revertAndRestart();
		}, START_DEADLINE_MS);
	} catch (error) {
		logger.error('Failed to prepare a downloaded interface build, using the built-in one', error);
		setCommittedModuleFiles('', new Map());
	}
}

export function confirmModBuildStarted(): void {
	if (startDeadline !== null) clearTimeout(startDeadline);
	startDeadline = null;
	store?.confirm();
}

export function isUsingDownloadedModBuild(): boolean {
	return store !== null && store.activeId !== null;
}

export function getModBuildsState(): ModBuildsState {
	const current = requireStore();
	const installed = current.installed().map(toSummary);
	return {
		home: MOD_BUILDS_HOME,
		builtInVersion,
		sources: [...current.sources],
		active: installed.find((build) => build.id === current.activeId) ?? null,
		installed,
		failed: current.failed,
	};
}

export function parseNewSource(value: unknown): string {
	const repo = typeof value === 'string' ? parseModBuildsRepo(value) : null;
	if (repo === null) throw new ModBuildsError('invalid');
	return repo;
}

export async function addModBuildSource(repo: string): Promise<void> {
	if (isHomeRepo(repo)) return;
	await requireRepo(repo);
	requireStore().addSource(repo);
}

export function removeModBuildSource(value: unknown): void {
	requireStore().removeSource(requireKnownRepo(value));
}

export async function listModBuilds(value: unknown): Promise<Array<ModBuild>> {
	const repo = requireKnownRepo(value);
	const cached = buildLists.get(repo);
	if (cached && Date.now() - cached.at < LIST_CACHE_MS) return cached.builds;
	const builds = await fetchBuilds(repo);
	buildLists.set(repo, {at: Date.now(), builds});
	return builds;
}

export async function findModBuild(repo: unknown, tag: unknown): Promise<ModBuild> {
	const build = (await listModBuilds(repo)).find((candidate) => candidate.tag === tag);
	if (!build) throw new ModBuildsError('not-found');
	return build;
}

export async function downloadModBuild(
	build: ModBuild,
	onProgress: (progress: ModBuildProgress) => void,
): Promise<ModBuildSummary> {
	const current = requireStore();
	const existing = current.find(build.id);
	if (existing) return toSummary(existing);
	if (installing) throw new ModBuildsError('busy');
	installing = true;
	try {
		const installed = await installModBuild({
			build,
			store: current,
			builtInRoot: builtInRendererRoot(),
			builtInVersion,
			onProgress: (doneBytes, totalBytes) => onProgress({id: build.id, doneBytes, totalBytes}),
		});
		return toSummary(installed);
	} finally {
		installing = false;
	}
}

export function selectModBuild(id: unknown): void {
	const current = requireStore();
	if (id !== null && (typeof id !== 'string' || !current.find(id))) throw new ModBuildsError('not-found');
	current.setActive(id);
}

export async function removeModBuild(id: unknown): Promise<void> {
	if (typeof id === 'string') await requireStore().remove(id);
}

export async function listSharedLibrary(repo: unknown): Promise<Array<SharedLibraryFile>> {
	return await fetchSharedFiles(requireKnownRepo(repo));
}

export async function readSharedLibraryFile(file: unknown): Promise<Buffer> {
	const {repo, name, revision} = (file ?? {}) as Partial<Record<keyof SharedLibraryFile, unknown>>;
	if (typeof name !== 'string' || /[/\\]/u.test(name) || name.startsWith('.') || typeof revision !== 'string') {
		throw new ModBuildsError('invalid');
	}
	return await fetchSharedFile(requireKnownRepo(repo), name, revision);
}
