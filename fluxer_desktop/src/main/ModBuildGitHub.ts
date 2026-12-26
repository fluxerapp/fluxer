// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {moduleNetworkFetch} from '@electron/main/ModuleNetworkFetch';
import {
	MOD_BUILD_MANIFEST_ASSET,
	MOD_BUILD_PACK_ASSET,
	MOD_BUILD_TAG_PREFIX,
	MOD_BUILD_WINDOWS_ASSET,
	type ModBuild,
	type ModBuildsFailure,
	SHARED_LIBRARY_FOLDER,
	type SharedLibraryFile,
} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {isObjectLike as isRecord} from '@fluxer/record_utils/src/RecordGuards';

const API_ORIGIN = 'https://api.github.com';
const API_TIMEOUT_MS = 20_000;
const FILE_TIMEOUT_MS = 180_000;
const RETRY_DELAYS_MS = [500, 2000];
const MAX_MANIFEST_BYTES = 16 * 1024 * 1024;
const MAX_SHARED_FILE_BYTES = 60 * 1024 * 1024;
const SHARED_FILE_PATTERN = /\.(?:css|zip|png|jpe?g|webp)$/iu;
const VERSION_PATTERN = /^\d+\.\d+\.\d+$/u;

export class ModBuildsError extends Error {
	readonly reason: ModBuildsFailure;

	constructor(reason: ModBuildsFailure, options?: ErrorOptions) {
		super(`Builds request failed: ${reason}`, options);
		this.name = 'ModBuildsError';
		this.reason = reason;
	}
}

async function request(url: string, headers: Record<string, string>, timeoutMs: number): Promise<Response> {
	let response: Response;
	try {
		response = await moduleNetworkFetch(url, {
			headers: {'User-Agent': 'fluxer-mods', ...headers},
			credentials: 'omit',
			signal: AbortSignal.timeout(timeoutMs),
		});
	} catch (error) {
		throw new ModBuildsError('offline', {cause: error});
	}
	if (response.status === 404) throw new ModBuildsError('not-found');
	if (response.status === 403 || response.status === 429) throw new ModBuildsError('rate-limited');
	if (!response.ok) throw new ModBuildsError('offline');
	return response;
}

async function readBody(response: Response, maxBytes: number): Promise<Buffer> {
	const declared = Number(response.headers.get('content-length') ?? 0);
	if (declared > maxBytes) throw new ModBuildsError('invalid');
	const chunks: Array<Uint8Array> = [];
	let received = 0;
	try {
		for await (const chunk of response.body as unknown as AsyncIterable<Uint8Array>) {
			received += chunk.length;
			if (received > maxBytes) break;
			chunks.push(chunk);
		}
	} catch (error) {
		throw new ModBuildsError('offline', {cause: error});
	}
	if (received > maxBytes) throw new ModBuildsError('invalid');
	return Buffer.concat(chunks);
}

async function withRetries<T>(run: () => Promise<T>): Promise<T> {
	for (const delay of RETRY_DELAYS_MS) {
		try {
			return await run();
		} catch (error) {
			if (!(error instanceof ModBuildsError) || error.reason !== 'offline') throw error;
			await new Promise((resolve) => setTimeout(resolve, delay));
		}
	}
	return await run();
}

async function requestApi(path: string): Promise<unknown> {
	const response = await request(
		`${API_ORIGIN}${path}`,
		{Accept: 'application/vnd.github+json', 'X-GitHub-Api-Version': '2022-11-28'},
		API_TIMEOUT_MS,
	);
	return JSON.parse((await readBody(response, MAX_MANIFEST_BYTES)).toString('utf8'));
}

function readBuild(repo: string, value: unknown): ModBuild | null {
	if (!isRecord(value) || value.draft === true || typeof value.tag_name !== 'string') return null;
	const tag = value.tag_name;
	const version = tag.startsWith(MOD_BUILD_TAG_PREFIX) ? tag.slice(MOD_BUILD_TAG_PREFIX.length) : '';
	if (!VERSION_PATTERN.test(version) || !Array.isArray(value.assets)) return null;
	const assets = new Set(value.assets.map((asset: unknown) => (isRecord(asset) ? asset.name : null)));
	if (!assets.has(MOD_BUILD_MANIFEST_ASSET) || !assets.has(MOD_BUILD_PACK_ASSET)) return null;
	return {
		id: modBuildId(repo, version),
		repo,
		tag,
		version,
		title: (typeof value.name === 'string' && value.name.trim().slice(0, 120)) || version,
		notes: typeof value.body === 'string' ? value.body.trim().slice(0, 2000) : '',
		publishedAt: typeof value.published_at === 'string' ? value.published_at : '',
		pageUrl: `https://github.com/${repo}/releases/tag/${tag}`,
		hasWindowsDownload: assets.has(MOD_BUILD_WINDOWS_ASSET),
	};
}

export function modBuildId(repo: string, version: string): string {
	return `${repo.toLowerCase()}@${version}`;
}

export async function fetchBuilds(repo: string): Promise<Array<ModBuild>> {
	const releases = await requestApi(`/repos/${repo}/releases?per_page=40`);
	if (!Array.isArray(releases)) throw new ModBuildsError('invalid');
	return releases.map((release) => readBuild(repo, release)).filter((build): build is ModBuild => build !== null);
}

export async function requireRepo(repo: string): Promise<void> {
	await requestApi(`/repos/${repo}`);
}

function assetUrl(build: ModBuild, asset: string): string {
	return `https://github.com/${build.repo}/releases/download/${build.tag}/${asset}`;
}

export async function fetchBuildManifest(build: ModBuild): Promise<unknown> {
	return await withRetries(async () => {
		const response = await request(assetUrl(build, MOD_BUILD_MANIFEST_ASSET), {}, FILE_TIMEOUT_MS);
		const text = (await readBody(response, MAX_MANIFEST_BYTES)).toString('utf8');
		try {
			return JSON.parse(text) as unknown;
		} catch (error) {
			throw new ModBuildsError('invalid', {cause: error});
		}
	});
}

export async function fetchBuildRange(build: ModBuild, start: number, end: number): Promise<Buffer> {
	return await withRetries(async () => {
		const response = await request(
			assetUrl(build, MOD_BUILD_PACK_ASSET),
			{Range: `bytes=${start}-${end - 1}`},
			FILE_TIMEOUT_MS,
		);
		if (response.status !== 206) {
			await response.body?.cancel();
			throw new ModBuildsError('invalid');
		}
		const bytes = await readBody(response, end - start);
		if (bytes.length !== end - start) throw new ModBuildsError('offline');
		return bytes;
	});
}

export async function fetchSharedFiles(repo: string): Promise<Array<SharedLibraryFile>> {
	let entries: unknown;
	try {
		entries = await requestApi(`/repos/${repo}/contents/${SHARED_LIBRARY_FOLDER}`);
	} catch (error) {
		// A repository without the folder simply hasn't shared anything yet.
		if (error instanceof ModBuildsError && error.reason === 'not-found') return [];
		throw error;
	}
	if (!Array.isArray(entries)) return [];
	return entries.flatMap((entry: unknown) => {
		if (!isRecord(entry) || entry.type !== 'file') return [];
		const {name, size, sha} = entry;
		if (typeof name !== 'string' || typeof size !== 'number' || typeof sha !== 'string') return [];
		if (!SHARED_FILE_PATTERN.test(name) || size > MAX_SHARED_FILE_BYTES) return [];
		return [{repo, name, size, revision: sha}];
	});
}

function matchesRevision(bytes: Buffer, revision: string): boolean {
	return createHash('sha1').update(`blob ${bytes.length}\0`).update(bytes).digest('hex') === revision;
}

/** Reads from GitHub's file host first, which has no hourly limit, and asks the API when that copy is out of date. */
export async function fetchSharedFile(repo: string, name: string, revision: string): Promise<Buffer> {
	const path = `${SHARED_LIBRARY_FOLDER}/${encodeURIComponent(name)}`;
	const hosted = await request(`https://raw.githubusercontent.com/${repo}/HEAD/${path}`, {}, FILE_TIMEOUT_MS)
		.then((response) => readBody(response, MAX_SHARED_FILE_BYTES))
		.catch(() => null);
	if (hosted && matchesRevision(hosted, revision)) return hosted;
	const response = await request(
		`${API_ORIGIN}/repos/${repo}/contents/${path}`,
		{Accept: 'application/vnd.github.raw+json'},
		FILE_TIMEOUT_MS,
	);
	return await readBody(response, MAX_SHARED_FILE_BYTES);
}
