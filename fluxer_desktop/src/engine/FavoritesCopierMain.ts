// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomUUID} from 'node:crypto';
import {createWriteStream} from 'node:fs';
import fs from 'node:fs/promises';
import path from 'node:path';
import {Readable} from 'node:stream';
import type {ReadableStream as WebReadableStream} from 'node:stream/web';
import {
	FAVORITES_ARCHIVE_FORMAT,
	FAVORITES_ARCHIVE_VERSION,
	FAVORITES_MANIFEST_NAME,
	FAVORITES_REMOVED_FOLDER,
	FAVORITES_REMOVED_KEEP_DAYS,
	type FavoritesCopiesError,
	type FavoritesCopiesStatus,
	type FavoritesCopiesSyncItem,
	type FavoritesManifest,
	type FavoritesManifestItem,
} from '@fluxer/desktop_ipc/src/FavoritesCopiesContract';

export interface CopierConfig {
	accountId: string;
	enabled: boolean;
	folder: string;
	createFolder: boolean;
	paused: boolean;
}

export type CopierInbound =
	| {type: 'configure'; config: CopierConfig}
	| {type: 'sync'; items: Array<FavoritesCopiesSyncItem>}
	| {type: 'online'; online: boolean}
	| {type: 'retry'}
	| {type: 'read'; requestId: string; id: string}
	| {type: 'locate'; requestId: string; id: string};

export type CopierOutbound =
	| {type: 'status'; status: FavoritesCopiesStatus}
	| {type: 'read-result'; requestId: string; file: {data: Uint8Array; name: string; contentType: string} | null}
	| {type: 'locate-result'; requestId: string; path: string | null};

const CONCURRENCY = 2;
const BATCH_PAUSE_MS = 250;
const FETCH_TIMEOUT_MS = 120_000;
const MAX_ATTEMPTS = 3;
const OFFLINE_RETRY_MS = 30_000;
const MANIFEST_WRITE_DELAY_MS = 5000;
const PROGRESS_DELAY_MS = 500;
const WINDOWS_PATH_LIMIT = 240;
const PARTIAL_FOLDER = '.partial';
const DAY_MS = 86_400_000;
const WINDOWS_RESERVED = /^(con|prn|aux|nul|com[1-9]|lpt[1-9])$/i;

class CopierStop extends Error {
	constructor(readonly code: FavoritesCopiesError) {
		super(code);
		this.name = 'CopierStop';
	}
}

function errorCode(error: unknown): string | null {
	return typeof error === 'object' && error !== null && 'code' in error
		? String((error as {code: unknown}).code)
		: null;
}

function classifyFsError(error: unknown, rootMissing: boolean): FavoritesCopiesError | null {
	switch (errorCode(error)) {
		case 'ENOSPC':
		case 'EDQUOT':
			return 'disk_full';
		case 'EACCES':
		case 'EPERM':
		case 'EROFS':
			return 'no_permission';
		case 'ENOENT':
		case 'ENOTDIR':
		case 'ENODEV':
		case 'ENXIO':
			return rootMissing ? 'missing_folder' : null;
		default:
			return null;
	}
}

function today(): string {
	const now = new Date();
	return `${now.getFullYear()}-${String(now.getMonth() + 1).padStart(2, '0')}-${String(now.getDate()).padStart(2, '0')}`;
}

function safeSegment(segment: string): string {
	const cleaned = segment
		.normalize('NFC')
		.replace(/[<>:"/\\|?*]/g, ' ')
		.split('')
		.filter((char) => char.charCodeAt(0) >= 32 && char.charCodeAt(0) !== 127)
		.join('')
		.trim()
		.replace(/[. ]+$/, '');
	const stem = cleaned.split('.')[0] ?? '';
	return cleaned.length === 0 || WINDOWS_RESERVED.test(stem) ? `_${cleaned || 'favorite'}` : cleaned;
}

function safeRelativePath(relative: string, root: string, platform: NodeJS.Platform = process.platform): string | null {
	if (relative.includes('\\') || relative.split('/').includes('..')) return null;
	const parts = relative.split('/').filter((part) => part.length > 0 && part !== '.');
	if (parts.length < 2 || parts[0] !== 'files') return null;
	const segments = parts.map(safeSegment);
	let joined = segments.join('/');
	if (platform === 'win32') {
		const budget = WINDOWS_PATH_LIMIT - root.length - 1;
		if (joined.length > budget) {
			const last = segments.at(-1)!;
			const dot = last.lastIndexOf('.');
			const extension = dot > 0 ? last.slice(dot) : '';
			const head = segments.slice(0, -1).join('/');
			const room = budget - head.length - 1 - extension.length;
			if (room < 8) return null;
			const stem = last.slice(0, dot > 0 ? dot : last.length);
			segments[segments.length - 1] = `${stem.slice(0, room - 7).trimEnd()}~${stem.slice(-6)}${extension}`;
			joined = segments.join('/');
		}
	}
	return joined;
}

class FavoritesCopier {
	private config: CopierConfig | null = null;
	private online = true;
	private error: FavoritesCopiesError | null = null;
	private manifest = new Map<string, FavoritesManifestItem>();
	private manifestAccount: string | null = null;
	private lastSyncedAt: string | null = null;
	private desired: Map<string, FavoritesCopiesSyncItem> | null = null;
	private queue: Array<string> = [];
	private active = new Set<string>();
	private attempts = new Map<string, number>();
	private failed = new Set<string>();
	private batchDone = 0;
	private batchTotal = 0;
	private generation = 0;
	private manifestTimer: ReturnType<typeof setTimeout> | null = null;
	private progressTimer: ReturnType<typeof setTimeout> | null = null;
	private offlineTimer: ReturnType<typeof setTimeout> | null = null;
	private pumping = false;

	constructor(private readonly send: (message: CopierOutbound) => void) {}

	async handle(message: CopierInbound): Promise<void> {
		switch (message.type) {
			case 'configure':
				await this.configure(message.config);
				return;
			case 'sync':
				this.desired = new Map(message.items.map((entry) => [entry.item.id, entry]));
				await this.reconcile();
				return;
			case 'online':
				this.online = message.online;
				if (message.online) void this.pump();
				this.emit();
				return;
			case 'retry':
				this.error = null;
				this.attempts.clear();
				this.failed.clear();
				if (this.config) await this.configure(this.config);
				return;
			case 'read':
				this.send({type: 'read-result', requestId: message.requestId, file: await this.readFile(message.id)});
				return;
			case 'locate':
				this.send({type: 'locate-result', requestId: message.requestId, path: this.locate(message.id)});
				return;
		}
	}

	private root(): string | null {
		return this.config?.enabled ? this.config.folder : null;
	}

	private async configure(config: CopierConfig): Promise<void> {
		const generation = ++this.generation;
		const previous = this.config;
		await this.flushManifest();
		this.config = config;
		if (previous?.folder !== config.folder || previous?.accountId !== config.accountId) {
			this.manifest.clear();
			this.manifestAccount = null;
			this.lastSyncedAt = null;
			this.desired = null;
			this.attempts.clear();
			this.failed.clear();
		}
		this.queue = [];
		this.error = null;
		this.batchDone = 0;
		this.batchTotal = 0;
		if (!config.enabled) {
			this.emit();
			return;
		}
		try {
			await this.openFolder(config);
		} catch (error) {
			if (generation !== this.generation) return;
			this.error = error instanceof CopierStop ? error.code : (classifyFsError(error, true) ?? 'no_permission');
			this.emit();
			return;
		}
		if (generation !== this.generation) return;
		if (!config.paused) await this.sweepRemoved().catch(() => undefined);
		await this.reconcile();
	}

	private async openFolder(config: CopierConfig): Promise<void> {
		if (config.createFolder) await fs.mkdir(config.folder, {recursive: true});
		const stat = await fs.stat(config.folder).catch((error: unknown) => {
			throw new CopierStop(classifyFsError(error, true) ?? 'missing_folder');
		});
		if (!stat.isDirectory()) throw new CopierStop('missing_folder');
		const probe = path.join(config.folder, `.fluxer-write-test-${randomUUID()}`);
		await fs.writeFile(probe, '');
		await fs.rm(probe, {force: true});
		const raw = await fs.readFile(path.join(config.folder, FAVORITES_MANIFEST_NAME), 'utf8').catch((error: unknown) => {
			if (errorCode(error) === 'ENOENT') return null;
			throw error;
		});
		if (raw === null) {
			this.manifestAccount = config.accountId;
			return;
		}
		let parsed: Partial<FavoritesManifest> | null = null;
		try {
			parsed = JSON.parse(raw) as Partial<FavoritesManifest>;
		} catch {
			parsed = null;
		}
		if (parsed?.format !== FAVORITES_ARCHIVE_FORMAT || !Array.isArray(parsed.items)) {
			this.manifestAccount = config.accountId;
			return;
		}
		if (parsed.account_id && parsed.account_id !== config.accountId) throw new CopierStop('other_account');
		this.manifestAccount = config.accountId;
		this.lastSyncedAt = typeof parsed.exported_at === 'string' ? parsed.exported_at : null;
		for (const item of parsed.items) {
			if (item && typeof item.id === 'string') this.manifest.set(item.id, item);
		}
	}

	private async reconcile(): Promise<void> {
		const root = this.root();
		if (
			root === null ||
			this.config?.paused ||
			this.error !== null ||
			this.desired === null ||
			this.manifestAccount === null
		) {
			this.emit();
			return;
		}
		const generation = this.generation;
		try {
			for (const [id, item] of [...this.manifest]) {
				if (this.desired.has(id)) continue;
				if (item.file) await this.moveToRemoved(root, item.file);
				this.manifest.delete(id);
			}
			const queue: Array<string> = [];
			for (const [id, entry] of this.desired) {
				const existing = this.manifest.get(id);
				const hasFile = existing?.file ? await this.fileExists(root, existing.file) : false;
				if (generation !== this.generation) return;
				if (hasFile && existing) {
					this.manifest.set(id, {...entry.item, file: existing.file, sha256: existing.sha256, size: existing.size});
					continue;
				}
				this.manifest.set(id, {...entry.item, file: null});
				if (entry.item.kind !== 'link' && entry.fetchUrl && !this.failed.has(id)) queue.push(id);
			}
			this.queue = queue.filter((id) => !this.active.has(id));
			this.batchDone = 0;
			this.batchTotal = this.queue.length + this.active.size;
			this.scheduleManifestWrite();
		} catch (error) {
			this.stopFor(error);
			return;
		}
		this.emit();
		void this.pump();
	}

	private async fileExists(root: string, relative: string): Promise<boolean> {
		const safe = safeRelativePath(relative, root);
		if (safe === null) return false;
		const stat = await fs.stat(path.join(root, ...safe.split('/'))).catch(() => null);
		return stat?.isFile() === true;
	}

	private async moveToRemoved(root: string, relative: string): Promise<void> {
		const safe = safeRelativePath(relative, root);
		if (safe === null) return;
		const from = path.join(root, ...safe.split('/'));
		const to = path.join(root, FAVORITES_REMOVED_FOLDER, today(), ...safe.split('/'));
		await fs.mkdir(path.dirname(to), {recursive: true});
		await fs.rename(from, to).catch((error: unknown) => {
			if (errorCode(error) !== 'ENOENT') throw error;
		});
	}

	private async sweepRemoved(): Promise<void> {
		const root = this.root();
		if (root === null) return;
		const removed = path.join(root, FAVORITES_REMOVED_FOLDER);
		const entries = await fs.readdir(removed, {withFileTypes: true}).catch(() => []);
		const cutoff = Date.now() - FAVORITES_REMOVED_KEEP_DAYS * DAY_MS;
		for (const entry of entries) {
			if (!entry.isDirectory() || !/^\d{4}-\d{2}-\d{2}$/.test(entry.name)) continue;
			if (Date.parse(`${entry.name}T00:00:00`) < cutoff) {
				await fs.rm(path.join(removed, entry.name), {recursive: true, force: true});
			}
		}
	}

	private canRun(): boolean {
		return this.root() !== null && !this.config!.paused && this.online && this.error === null;
	}

	private async pump(): Promise<void> {
		if (this.pumping) return;
		this.pumping = true;
		try {
			while (this.canRun() && this.queue.length > 0) {
				const batch = this.queue.splice(0, CONCURRENCY - this.active.size);
				if (batch.length === 0) break;
				await Promise.all(batch.map((id) => this.copy(id)));
				if (this.queue.length > 0) await new Promise((resolve) => setTimeout(resolve, BATCH_PAUSE_MS));
			}
		} finally {
			this.pumping = false;
		}
		if (this.queue.length === 0 && this.active.size === 0 && this.error === null && this.online) {
			this.lastSyncedAt = new Date().toISOString();
			this.scheduleManifestWrite();
			await this.flushManifest();
		}
		this.emit();
	}

	private async copy(id: string): Promise<void> {
		const root = this.root();
		const entry = this.desired?.get(id);
		const item = this.manifest.get(id);
		if (root === null || !entry?.fetchUrl || !item) return;
		const relative = entry.item.file ? safeRelativePath(entry.item.file, root) : null;
		if (relative === null) {
			this.failed.add(id);
			return;
		}
		const generation = this.generation;
		this.active.add(id);
		this.emitProgress();
		const partialDir = path.join(root, PARTIAL_FOLDER);
		const partial = path.join(partialDir, `${id}.part`);
		try {
			const response = await fetch(entry.fetchUrl, {signal: AbortSignal.timeout(FETCH_TIMEOUT_MS)});
			if (!response.ok || !response.body) throw new Error(`HTTP ${response.status}`);
			await fs.mkdir(partialDir, {recursive: true});
			const hash = createHash('sha256');
			let size = 0;
			const body = Readable.fromWeb(response.body as WebReadableStream<Uint8Array>);
			await new Promise<void>((resolve, reject) => {
				const out = createWriteStream(partial);
				body.on('data', (chunk: Buffer) => {
					hash.update(chunk);
					size += chunk.byteLength;
				});
				body.on('error', reject);
				out.on('error', reject);
				out.on('finish', resolve);
				body.pipe(out);
			});
			const current = this.manifest.get(id);
			if (generation !== this.generation || !current || !this.desired?.has(id)) {
				await fs.rm(partial, {force: true});
				return;
			}
			const target = path.join(root, ...relative.split('/'));
			await fs.mkdir(path.dirname(target), {recursive: true});
			await fs.rename(partial, target);
			this.manifest.set(id, {...current, file: relative, sha256: hash.digest('hex'), size});
			this.attempts.delete(id);
			this.batchDone++;
			this.scheduleManifestWrite();
			this.emitProgress();
		} catch (error) {
			await fs.rm(partial, {force: true}).catch(() => undefined);
			if (generation !== this.generation) return;
			const rootMissing = await fs
				.stat(root)
				.then(() => false)
				.catch(() => true);
			const stop = classifyFsError(error, rootMissing);
			if (stop !== null) {
				this.queue.unshift(id);
				this.error = stop;
				return;
			}
			if (error instanceof TypeError && errorCode((error as {cause?: unknown}).cause) !== null) {
				this.queue.unshift(id);
				this.goOffline();
				return;
			}
			const attempts = (this.attempts.get(id) ?? 0) + 1;
			this.attempts.set(id, attempts);
			if (attempts >= MAX_ATTEMPTS) {
				this.failed.add(id);
				this.batchDone++;
			} else {
				this.queue.push(id);
			}
		} finally {
			this.active.delete(id);
		}
	}

	private goOffline(): void {
		this.online = false;
		if (this.offlineTimer !== null) clearTimeout(this.offlineTimer);
		this.offlineTimer = setTimeout(() => {
			this.offlineTimer = null;
			this.online = true;
			void this.pump();
		}, OFFLINE_RETRY_MS);
	}

	private stopFor(error: unknown): void {
		this.error = classifyFsError(error, false) ?? 'no_permission';
		this.emit();
	}

	private scheduleManifestWrite(): void {
		if (this.manifestTimer !== null) return;
		this.manifestTimer = setTimeout(() => {
			this.manifestTimer = null;
			void this.writeManifest().catch((error: unknown) => this.stopFor(error));
		}, MANIFEST_WRITE_DELAY_MS);
	}

	private async flushManifest(): Promise<void> {
		if (this.manifestTimer === null) return;
		clearTimeout(this.manifestTimer);
		this.manifestTimer = null;
		await this.writeManifest().catch(() => undefined);
	}

	private async writeManifest(): Promise<void> {
		const root = this.root();
		if (root === null || this.manifestAccount === null) return;
		const manifest: FavoritesManifest = {
			format: FAVORITES_ARCHIVE_FORMAT,
			version: FAVORITES_ARCHIVE_VERSION,
			exported_at: this.lastSyncedAt ?? new Date().toISOString(),
			account_id: this.manifestAccount,
			items: [...this.manifest.values()].sort((a, b) => newestFirst(a.favorited_at, b.favorited_at)),
		};
		const target = path.join(root, FAVORITES_MANIFEST_NAME);
		const temporary = `${target}.${randomUUID()}.tmp`;
		await fs.writeFile(temporary, `${JSON.stringify(manifest, null, '\t')}\n`, 'utf8');
		await fs.rename(temporary, target);
	}

	private locate(id: string): string | null {
		const root = this.root();
		const file = this.manifest.get(id)?.file;
		if (root === null || !file) return null;
		const safe = safeRelativePath(file, root);
		return safe === null ? null : path.join(root, ...safe.split('/'));
	}

	private async readFile(id: string): Promise<{data: Uint8Array; name: string; contentType: string} | null> {
		const location = this.locate(id);
		if (location === null) return null;
		const data = await fs.readFile(location).catch(() => null);
		if (data === null) return null;
		return {
			data: new Uint8Array(data.buffer, data.byteOffset, data.byteLength),
			name: path.basename(location),
			contentType: this.manifest.get(id)?.content_type ?? 'application/octet-stream',
		};
	}

	status(): FavoritesCopiesStatus {
		const config = this.config;
		const localIds: Array<string> = [];
		let bytes = 0;
		for (const item of this.manifest.values()) {
			if (!item.file) continue;
			localIds.push(item.id);
			bytes += item.size ?? 0;
		}
		let state: FavoritesCopiesStatus['state'] = 'idle';
		if (!config?.enabled) state = 'off';
		else if (this.error !== null) state = 'error';
		else if (config.paused) state = 'paused';
		else if (!this.online) state = 'offline';
		else if (this.queue.length > 0 || this.active.size > 0) state = 'copying';
		return {
			state,
			error: this.error,
			folder: config?.folder ?? null,
			files: localIds.length,
			bytes,
			done: this.batchDone,
			total: Math.max(this.batchTotal, this.batchDone),
			lastSyncedAt: this.lastSyncedAt,
			localIds,
			failedIds: [...this.failed],
		};
	}

	private emitProgress(): void {
		if (this.progressTimer !== null) return;
		this.progressTimer = setTimeout(() => {
			this.progressTimer = null;
			this.emit();
		}, PROGRESS_DELAY_MS);
	}

	private emit(): void {
		if (this.progressTimer !== null) {
			clearTimeout(this.progressTimer);
			this.progressTimer = null;
		}
		this.send({type: 'status', status: this.status()});
	}
}

function newestFirst(a: string, b: string): number {
	if (a === b) return 0;
	return a < b ? 1 : -1;
}

interface ParentPortLike {
	on(event: 'message', listener: (event: {data: unknown}) => void): void;
	postMessage(message: unknown): void;
}

function main(): void {
	const parentPort = (process as unknown as {parentPort?: ParentPortLike}).parentPort;
	if (!parentPort) return;
	const copier = new FavoritesCopier((message) => parentPort.postMessage(message));
	let chain = Promise.resolve();
	parentPort.on('message', (event) => {
		const message = event.data as CopierInbound;
		chain = chain
			.then(() => copier.handle(message))
			.catch((error: unknown) => console.error('[FavoritesCopier]', error));
	});
}

main();
