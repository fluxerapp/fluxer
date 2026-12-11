// SPDX-License-Identifier: AGPL-3.0-or-later

import {Endpoints} from '@app/features/app/constants/Endpoints';
import * as FavoriteItemCommands from '@app/features/favorites/commands/FavoriteItemCommands';
import {type FavoriteItemWire, favoriteKeys} from '@app/features/favorites/models/FavoriteItem';
import FavoriteItems from '@app/features/favorites/state/FavoriteItems';
import {
	archivePathFor,
	FavoritesTransfer,
	FavoritesTransferCancelled,
	fetchableFileUrl,
	manifestItemFor,
	sha256Hex,
} from '@app/features/favorites/utils/FavoritesFiles';
import {normalizeFavoriteTags} from '@app/features/favorites/utils/FavoriteTags';
import {providerSource} from '@app/features/favorites/utils/FavoriteTargets';
import {mapLimited} from '@app/features/favorites/utils/MapLimited';
import {http} from '@app/features/platform/transport/RestTransport';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {ME} from '@fluxer/constants/src/AppConstants';
import {
	FAVORITES_ARCHIVE_FORMAT,
	FAVORITES_ARCHIVE_VERSION,
	FAVORITES_MANIFEST_NAME,
	type FavoritesManifest,
	type FavoritesManifestItem,
} from '@fluxer/desktop_ipc/src/FavoritesCopiesContract';
import {
	FAVORITE_ALT_TEXT_MAX_LENGTH,
	FAVORITE_KINDS,
	FAVORITE_NAME_MAX_LENGTH,
	type FavoriteKind,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {I18n} from '@lingui/core';
import {strFromU8, strToU8, Unzip, UnzipInflate, unzip, Zip, ZipPassThrough} from 'fflate';
import {runInAction} from 'mobx';

const FETCH_CONCURRENCY = 2;
const RESOLVE_POLL_MS = 1500;
const RESOLVE_POLLS = 4;
const IMPORT_RETRIES = 6;
const FALLBACK_CONTENT_TYPES: Partial<Record<FavoriteKind, string>> = {
	gif: 'image/gif',
	video: 'video/mp4',
	audio: 'audio/mpeg',
};
const KINDS: ReadonlySet<string> = new Set(FAVORITE_KINDS);

const logger = new Logger('FavoritesArchive');

function previewContentType(item: FavoritesManifestItem): string | null {
	const contentType = item.content_type?.toLowerCase() ?? null;
	const fallback = FALLBACK_CONTENT_TYPES[item.kind] ?? null;
	if (contentType === null || fallback === null) return contentType ?? fallback;
	if (item.kind === 'gif')
		return contentType === 'image/gif' || contentType.startsWith('video/') ? contentType : fallback;
	return contentType.startsWith(`${item.kind}/`) ? contentType : fallback;
}

async function fetchBytes(wire: FavoriteItemWire): Promise<Uint8Array | null> {
	const url = await fetchableFileUrl(wire);
	if (!url) return null;
	const response = await fetch(url, {credentials: 'omit'});
	if (!response.ok) return null;
	return new Uint8Array(await response.arrayBuffer());
}

interface ExportResult {
	exported: number;
	missingFiles: number;
	archive: Blob;
}

function addZipEntry(archive: Zip, path: string, data: Uint8Array): void {
	const entry = new ZipPassThrough(path);
	archive.add(entry);
	entry.push(data, true);
}

export async function buildArchive(
	wires: ReadonlyArray<FavoriteItemWire>,
	readLocal: ((wire: FavoriteItemWire) => Promise<Uint8Array | null>) | null,
	signal: AbortSignal,
): Promise<ExportResult> {
	const parts: Array<BlobPart> = [];
	let done!: () => void;
	let fail!: (error: Error) => void;
	const finished = new Promise<void>((resolve, reject) => {
		done = resolve;
		fail = reject;
	});
	const archive = new Zip((error, chunk, final) => {
		if (error) {
			fail(error);
			return;
		}
		parts.push(chunk as Uint8Array<ArrayBuffer>);
		if (final) done();
	});
	const items: Array<FavoritesManifestItem> = [];
	let missingFiles = 0;
	try {
		await mapLimited(
			wires,
			FETCH_CONCURRENCY,
			async (wire) => {
				let data: Uint8Array | null = null;
				if (wire.kind !== 'link' || wire.proxy_url) {
					data = (await readLocal?.(wire).catch(() => null)) ?? null;
					if (data === null) data = await fetchBytes(wire).catch(() => null);
				}
				if (signal.aborted) return;
				if (data === null) {
					if (wire.kind !== 'link') missingFiles++;
					items.push(manifestItemFor(wire, null));
				} else {
					const path = archivePathFor(wire);
					items.push(manifestItemFor(wire, {path, sha256: await sha256Hex(data), size: data.byteLength}));
					addZipEntry(archive, path, data);
				}
				runInAction(() => FavoritesTransfer.step());
			},
			signal,
		);
		if (signal.aborted) throw new FavoritesTransferCancelled();
		items.sort((a, b) => Date.parse(b.favorited_at) - Date.parse(a.favorited_at));
		const manifest: FavoritesManifest = {
			format: FAVORITES_ARCHIVE_FORMAT,
			version: FAVORITES_ARCHIVE_VERSION,
			exported_at: new Date().toISOString(),
			items,
		};
		addZipEntry(archive, FAVORITES_MANIFEST_NAME, strToU8(JSON.stringify(manifest, null, '\t')));
		archive.end();
		await finished;
	} catch (error) {
		archive.terminate();
		throw error;
	}
	return {exported: items.length, missingFiles, archive: new Blob(parts, {type: 'application/zip'})};
}

export function archiveFileName(date = new Date()): string {
	const day = `${date.getFullYear()}-${String(date.getMonth() + 1).padStart(2, '0')}-${String(date.getDate()).padStart(2, '0')}`;
	return `fluxer-favorites-${day}.zip`;
}

interface ParsedArchive {
	items: Array<FavoritesManifestItem>;
	files: Map<string, Uint8Array>;
	skipped: number;
}

export class FavoritesArchiveError extends Error {
	constructor(readonly reason: 'unreadable' | 'not_favorites' | 'newer_version') {
		super(reason);
		this.name = 'FavoritesArchiveError';
	}
}

function unzipAll(data: Uint8Array): Promise<Record<string, Uint8Array>> {
	return new Promise((resolve, reject) => {
		unzip(data, (error, files) => (error ? reject(error) : resolve(files)));
	});
}

function unzipTolerant(data: Uint8Array): Record<string, Uint8Array> {
	const files: Record<string, Uint8Array> = {};
	const unzipper = new Unzip((file) => {
		const chunks: Array<Uint8Array> = [];
		file.ondata = (error, chunk, final) => {
			if (error) return;
			chunks.push(chunk);
			if (!final) return;
			const size = chunks.reduce((sum, part) => sum + part.byteLength, 0);
			const joined = new Uint8Array(size);
			let offset = 0;
			for (const part of chunks) {
				joined.set(part, offset);
				offset += part.byteLength;
			}
			files[file.name] = joined;
		};
		try {
			file.start();
		} catch {
			return;
		}
	});
	unzipper.register(UnzipInflate);
	try {
		unzipper.push(data, true);
	} catch (error) {
		logger.warn('The archive is damaged, keeping what could be read:', error);
	}
	return files;
}

function stringOrNull(value: unknown, max = 2048): string | null {
	return typeof value === 'string' && value.length > 0 ? value.slice(0, max) : null;
}

function numberOrNull(value: unknown): number | null {
	return typeof value === 'number' && Number.isFinite(value) && value >= 0 ? value : null;
}

function isHttpUrl(value: string | null): value is string {
	if (!value) return false;
	try {
		const url = new URL(value);
		return url.protocol === 'https:' || url.protocol === 'http:';
	} catch {
		return false;
	}
}

function parseManifestItem(raw: unknown, tagLimit: number): FavoritesManifestItem | null {
	if (raw === null || typeof raw !== 'object') return null;
	const value = raw as Record<string, unknown>;
	const source = (value.source && typeof value.source === 'object' ? value.source : {}) as Record<string, unknown>;
	const url = stringOrNull(value.url);
	const sourceUrl = stringOrNull(source.url);
	if (!isHttpUrl(url) && !isHttpUrl(sourceUrl)) return null;
	const kind = KINDS.has(value.kind as string) ? (value.kind as FavoriteKind) : 'image';
	const tags = Array.isArray(value.tags)
		? normalizeFavoriteTags(
				value.tags.filter((tag): tag is string => typeof tag === 'string'),
				tagLimit,
			)
		: [];
	const favoritedAt = stringOrNull(value.favorited_at);
	return {
		id: stringOrNull(value.id, 32) ?? '',
		kind,
		name: (stringOrNull(value.name, FAVORITE_NAME_MAX_LENGTH) ?? '').trim(),
		tags,
		alt_text: stringOrNull(value.alt_text, FAVORITE_ALT_TEXT_MAX_LENGTH),
		file: stringOrNull(value.file, 400),
		sha256: stringOrNull(value.sha256, 64)?.toLowerCase() ?? null,
		size: numberOrNull(value.size),
		width: numberOrNull(value.width),
		height: numberOrNull(value.height),
		duration: numberOrNull(value.duration),
		content_type: stringOrNull(value.content_type, 128),
		url: (isHttpUrl(url) ? url : sourceUrl)!,
		source: {
			channel_id: stringOrNull(source.channel_id, 32),
			message_id: stringOrNull(source.message_id, 32),
			attachment_id: stringOrNull(source.attachment_id, 32),
			embed_index: numberOrNull(source.embed_index),
			provider: stringOrNull(source.provider, 32),
			slug: stringOrNull(source.slug, 300),
			url: isHttpUrl(sourceUrl) ? sourceUrl : null,
		},
		send_as: value.send_as === 'attachment' ? 'attachment' : 'link',
		favorited_at: favoritedAt && !Number.isNaN(Date.parse(favoritedAt)) ? favoritedAt : new Date().toISOString(),
	};
}

export async function readArchive(file: Blob & {name?: string}, tagLimit: number): Promise<ParsedArchive> {
	const data = new Uint8Array(await file.arrayBuffer());
	const isZip = data.byteLength > 3 && data[0] === 0x50 && data[1] === 0x4b;
	if (!isZip) {
		const urls = strFromU8(data)
			.split(/\s+/)
			.map((line) => line.trim())
			.filter(isHttpUrl);
		if (urls.length === 0) throw new FavoritesArchiveError('not_favorites');
		const now = Date.now();
		return {
			items: [...new Set(urls)].map((url, index) => ({
				id: '',
				kind: /\.gif(?:$|[?#])/i.test(url) ? 'gif' : 'image',
				name: '',
				tags: [],
				alt_text: null,
				file: null,
				sha256: null,
				size: null,
				width: null,
				height: null,
				duration: null,
				content_type: null,
				url,
				source: {
					channel_id: null,
					message_id: null,
					attachment_id: null,
					embed_index: null,
					provider: null,
					slug: null,
					url,
				},
				send_as: 'link',
				favorited_at: new Date(now - index).toISOString(),
			})),
			files: new Map(),
			skipped: 0,
		};
	}
	let entries: Record<string, Uint8Array>;
	try {
		entries = await unzipAll(data);
	} catch {
		entries = unzipTolerant(data);
	}
	const manifestBytes = entries[FAVORITES_MANIFEST_NAME];
	if (!manifestBytes) throw new FavoritesArchiveError(Object.keys(entries).length > 0 ? 'not_favorites' : 'unreadable');
	let manifest: unknown;
	try {
		manifest = JSON.parse(strFromU8(manifestBytes));
	} catch {
		throw new FavoritesArchiveError('unreadable');
	}
	const record = (manifest ?? {}) as Record<string, unknown>;
	if (record.format !== FAVORITES_ARCHIVE_FORMAT || !Array.isArray(record.items)) {
		throw new FavoritesArchiveError('not_favorites');
	}
	if (typeof record.version !== 'number' || record.version > FAVORITES_ARCHIVE_VERSION) {
		throw new FavoritesArchiveError('newer_version');
	}
	const items: Array<FavoritesManifestItem> = [];
	let skipped = 0;
	for (const raw of record.items) {
		const item = parseManifestItem(raw, tagLimit);
		if (item) items.push(item);
		else skipped++;
	}
	const files = new Map<string, Uint8Array>();
	for (const item of items) {
		if (item.file && entries[item.file]) files.set(item.file, entries[item.file]!);
	}
	return {items, files, skipped};
}

export interface ImportResult {
	added: number;
	alreadyHere: number;
	failed: number;
	restored: number;
	cancelled: boolean;
}

function itemKeys(item: FavoritesManifestItem): Array<string> {
	return favoriteKeys({provider: item.source.provider, slug: item.source.slug, urls: [item.source.url, item.url]});
}

function whenOnline(signal: AbortSignal): Promise<void> {
	if (signal.aborted || typeof navigator === 'undefined' || navigator.onLine) return Promise.resolve();
	return new Promise((resolve) => {
		const done = () => {
			window.removeEventListener('online', done);
			signal.removeEventListener('abort', done);
			resolve();
		};
		window.addEventListener('online', done);
		signal.addEventListener('abort', done);
	});
}

function sourceFor(item: FavoritesManifestItem) {
	const url = item.source.url ?? item.url;
	const provider = providerSource(item.source.provider, item.source.slug);
	return provider ? {...provider, url} : {type: 'url' as const, url};
}

async function settledStatus(id: string, initial: FavoriteItemWire, signal: AbortSignal): Promise<FavoriteItemWire> {
	let current = initial;
	for (let poll = 0; poll < RESOLVE_POLLS && current.status === 'resolving' && !signal.aborted; poll++) {
		await new Promise((resolve) => setTimeout(resolve, RESOLVE_POLL_MS));
		current = FavoriteItems.get(id)?.wire ?? current;
	}
	return current;
}

export async function importArchive(
	parsed: ParsedArchive,
	options: {maxUploadBytes: number; i18n: I18n; signal: AbortSignal},
): Promise<ImportResult> {
	const {signal} = options;
	const result: ImportResult = {added: 0, alreadyHere: 0, failed: parsed.skipped, restored: 0, cancelled: false};
	const knownHashes = new Set(
		FavoriteItems.items.map((item) => item.contentHash).filter((hash): hash is string => !!hash),
	);
	const seenKeys = new Set<string>();
	const pending: Array<{item: FavoritesManifestItem; data: Uint8Array | null}> = [];
	for (const item of parsed.items) {
		const data = item.file ? (parsed.files.get(item.file) ?? null) : null;
		const hash = data ? await sha256Hex(data) : item.sha256;
		const keys = itemKeys(item);
		const duplicate =
			(hash !== null && knownHashes.has(hash)) ||
			keys.some((key) => seenKeys.has(key)) ||
			FavoriteItems.findByKeys(keys) !== null;
		for (const key of keys) seenKeys.add(key);
		if (signal.aborted) throw new FavoritesTransferCancelled();
		if (duplicate) {
			result.alreadyHere++;
			runInAction(() => FavoritesTransfer.step());
			continue;
		}
		pending.push({item, data});
	}
	pending.sort((a, b) => Date.parse(a.item.favorited_at) - Date.parse(b.item.favorited_at));
	const created: Array<{wire: FavoriteItemWire; item: FavoritesManifestItem; data: Uint8Array}> = [];
	try {
		for (const {item, data} of pending) {
			await whenOnline(signal);
			if (signal.aborted) break;
			try {
				const response = await http.post<FavoriteItemWire>(Endpoints.USER_FAVORITES(ME), {
					mode: 'auto-retry',
					retries: IMPORT_RETRIES,
					body: {
						source: sourceFor(item),
						...(item.name ? {name: item.name} : {}),
						...(item.alt_text ? {alt_text: item.alt_text} : {}),
						tags: item.tags,
						...(item.kind === 'sticker' || item.kind === 'link' ? {kind: item.kind} : {}),
						...(Date.parse(item.favorited_at) < Date.now() ? {favorited_at: item.favorited_at} : {}),
						preview: {
							width: item.width,
							height: item.height,
							content_type: previewContentType(item),
						},
					},
				});
				if (signal.aborted) break;
				if (response.status === 200) {
					result.alreadyHere++;
				} else {
					result.added++;
					FavoriteItems.upsertItems([response.body], null);
					if (data && item.kind !== 'link') created.push({wire: response.body, item, data});
				}
			} catch (error) {
				logger.warn('Failed to import a favorite:', error);
				result.failed++;
			}
			runInAction(() => FavoritesTransfer.step());
		}
		if (created.length > 0 && !signal.aborted) await new Promise((resolve) => setTimeout(resolve, RESOLVE_POLL_MS));
		for (const {wire, item, data} of created) {
			if (signal.aborted) break;
			const settled = await settledStatus(wire.id, wire, signal);
			const current = FavoriteItems.get(settled.id);
			if (settled.status !== 'unavailable' || !current) continue;
			await whenOnline(signal);
			if (signal.aborted) break;
			const outcome = await FavoriteItemCommands.restoreFile(
				options.i18n,
				current,
				{data, name: item.file?.split('/').pop() ?? item.name, contentType: item.content_type ?? ''},
				{maxBytes: options.maxUploadBytes, quiet: true},
			);
			if (outcome === 'restored') result.restored++;
		}
	} finally {
		result.cancelled = signal.aborted;
	}
	return result;
}
