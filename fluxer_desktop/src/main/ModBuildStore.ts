// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomUUID} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import {renameWithRetry} from '@electron/main/AtomicFile';
import {isSafeBuildPath} from '@electron/main/ModBuildManifest';
import {type ModBuildSummary, parseModBuildsRepo} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {isObjectLike as isRecord} from '@fluxer/record_utils/src/RecordGuards';

const STATE_FILE = 'state.json';
const RECORD_FILE = 'build.json';
const FILES_FOLDER = 'files';
const STAGING_PREFIX = 'staging-';
const MAX_SOURCES = 20;
const MAX_UNCONFIRMED_LAUNCHES = 2;

export interface InstalledModBuild extends ModBuildSummary {
	/** The built-in interface this build was downloaded against. Files that match it are not stored again. */
	readonly builtInVersion: string;
	/** Stored files, by path, with their checksums. */
	readonly files: Readonly<Record<string, string>>;
}

interface ModBuildStoreState {
	sources: Array<string>;
	activeId: string | null;
	previousId: string | null;
	confirmed: boolean;
	launches: number;
	failed: ModBuildSummary | null;
}

const EMPTY_STATE: ModBuildStoreState = {
	sources: [],
	activeId: null,
	previousId: null,
	confirmed: true,
	launches: 0,
	failed: null,
};

function readSummary(value: unknown): ModBuildSummary | null {
	if (!isRecord(value)) return null;
	const {id, repo, version, title} = value;
	return typeof id === 'string' && typeof repo === 'string' && typeof version === 'string' && typeof title === 'string'
		? {id, repo, version, title}
		: null;
}

function readRecord(value: unknown): InstalledModBuild | null {
	const summary = readSummary(value);
	if (!summary || !isRecord(value) || typeof value.builtInVersion !== 'string' || !isRecord(value.files)) return null;
	const files: Record<string, string> = {};
	for (const [name, sha256] of Object.entries(value.files)) {
		if (typeof sha256 !== 'string' || !isSafeBuildPath(name)) return null;
		files[name] = sha256;
	}
	return {...summary, builtInVersion: value.builtInVersion, files};
}

function readJson(file: string): unknown {
	try {
		return JSON.parse(fs.readFileSync(file, 'utf8'));
	} catch {
		return null;
	}
}

function writeJson(file: string, value: unknown): void {
	const temporary = `${file}.${randomUUID()}.tmp`;
	fs.writeFileSync(temporary, JSON.stringify(value));
	fs.renameSync(temporary, file);
}

export function toSummary({id, repo, version, title}: ModBuildSummary): ModBuildSummary {
	return {id, repo, version, title};
}

/** Keeps downloaded interface builds on disk and remembers which one to start. */
export class ModBuildStore {
	readonly root: string;
	private readonly builtInVersion: string;
	private state: ModBuildStoreState;

	constructor(root: string, builtInVersion: string) {
		this.root = root;
		this.builtInVersion = builtInVersion;
		this.state = this.readState();
	}

	get sources(): ReadonlyArray<string> {
		return this.state.sources;
	}

	get failed(): ModBuildSummary | null {
		return this.state.failed;
	}

	get activeId(): string | null {
		return this.state.activeId;
	}

	get isConfirmed(): boolean {
		return this.state.confirmed;
	}

	/** Builds made for a different full download are missing files, so they are not offered. */
	installed(): Array<InstalledModBuild> {
		let folders: Array<string>;
		try {
			folders = fs.readdirSync(this.root);
		} catch {
			return [];
		}
		return folders
			.filter((folder) => !folder.startsWith(STAGING_PREFIX) && folder !== STATE_FILE)
			.map((folder) => readRecord(readJson(path.join(this.root, folder, RECORD_FILE))))
			.filter((build): build is InstalledModBuild => build !== null && build.builtInVersion === this.builtInVersion);
	}

	find(id: string | null): InstalledModBuild | null {
		return id === null ? null : (this.installed().find((build) => build.id === id) ?? null);
	}

	filePath(build: ModBuildSummary, name: string): string {
		return path.join(this.root, this.folderName(build.id), FILES_FOLDER, ...name.split('/'));
	}

	fileIndex(build: InstalledModBuild): Map<string, string> {
		return new Map(Object.keys(build.files).map((name) => [name, this.filePath(build, name)]));
	}

	/**
	 * Picks the build to start. A build that never reports a working interface is dropped after two tries, and the app
	 * goes back to the build before it.
	 */
	selectForLaunch(): InstalledModBuild | null {
		this.removeLeftovers();
		if (this.state.activeId === null) return null;
		let build = this.find(this.state.activeId);
		if (build && !this.state.confirmed && this.state.launches >= MAX_UNCONFIRMED_LAUNCHES) {
			this.revertFailed();
			build = this.find(this.state.activeId);
		}
		if (!build || !this.isComplete(build)) {
			this.save({activeId: null, previousId: null, confirmed: true, launches: 0});
			return null;
		}
		if (!this.state.confirmed) this.save({launches: this.state.launches + 1});
		return build;
	}

	setActive(id: string | null): void {
		this.save({
			activeId: id,
			previousId: this.state.confirmed ? this.state.activeId : this.state.previousId,
			confirmed: id === null,
			launches: 0,
			failed: null,
		});
	}

	confirm(): void {
		if (!this.state.confirmed) this.save({confirmed: true, launches: 0});
	}

	/** Returns false when there was nothing to go back from. */
	revertFailed(): boolean {
		if (this.state.confirmed || this.state.activeId === null) return false;
		const broken = this.find(this.state.activeId);
		const previous = this.state.previousId === this.state.activeId ? null : this.find(this.state.previousId);
		this.save({
			activeId: previous?.id ?? null,
			previousId: null,
			confirmed: true,
			launches: 0,
			failed: broken ? toSummary(broken) : null,
		});
		return true;
	}

	addSource(repo: string): void {
		if (this.hasSource(repo)) return;
		this.save({sources: [...this.state.sources, repo].slice(-MAX_SOURCES)});
	}

	hasSource(repo: string): boolean {
		return this.state.sources.some((source) => source.toLowerCase() === repo.toLowerCase());
	}

	removeSource(repo: string): void {
		this.save({sources: this.state.sources.filter((source) => source.toLowerCase() !== repo.toLowerCase())});
	}

	createStaging(): string {
		const staging = path.join(this.root, `${STAGING_PREFIX}${randomUUID()}`);
		fs.mkdirSync(path.join(staging, FILES_FOLDER), {recursive: true});
		return staging;
	}

	stagedFilePath(staging: string, name: string): string {
		return path.join(staging, FILES_FOLDER, ...name.split('/'));
	}

	async commitStaging(staging: string, build: InstalledModBuild): Promise<void> {
		writeJson(path.join(staging, RECORD_FILE), build);
		const folder = path.join(this.root, this.folderName(build.id));
		await fs.promises.rm(folder, {recursive: true, force: true});
		await renameWithRetry(staging, folder);
	}

	async remove(id: string): Promise<void> {
		if (id === this.state.activeId) return;
		if (id === this.state.previousId) this.save({previousId: null});
		await fs.promises.rm(path.join(this.root, this.folderName(id)), {recursive: true, force: true});
	}

	private isComplete(build: InstalledModBuild): boolean {
		return Object.keys(build.files).every((name) => fs.existsSync(this.filePath(build, name)));
	}

	private removeLeftovers(): void {
		let folders: Array<string>;
		try {
			folders = fs.readdirSync(this.root);
		} catch {
			return;
		}
		const usable = new Set(this.installed().map((build) => this.folderName(build.id)));
		for (const folder of folders) {
			if (folder === STATE_FILE || usable.has(folder)) continue;
			void fs.promises.rm(path.join(this.root, folder), {recursive: true, force: true}).catch(() => undefined);
		}
	}

	private folderName(id: string): string {
		return createHash('sha256').update(id).digest('hex').slice(0, 24);
	}

	private readState(): ModBuildStoreState {
		const value = readJson(path.join(this.root, STATE_FILE));
		if (!isRecord(value)) return {...EMPTY_STATE};
		const readId = (id: unknown): string | null => (typeof id === 'string' ? id : null);
		return {
			sources: Array.isArray(value.sources)
				? value.sources
						.filter((repo): repo is string => typeof repo === 'string' && parseModBuildsRepo(repo) === repo)
						.slice(0, MAX_SOURCES)
				: [],
			activeId: readId(value.activeId),
			previousId: readId(value.previousId),
			confirmed: value.confirmed !== false,
			launches: typeof value.launches === 'number' ? value.launches : 0,
			failed: readSummary(value.failed),
		};
	}

	private save(changes: Partial<ModBuildStoreState>): void {
		this.state = {...this.state, ...changes};
		fs.mkdirSync(this.root, {recursive: true});
		writeJson(path.join(this.root, STATE_FILE), this.state);
	}
}
