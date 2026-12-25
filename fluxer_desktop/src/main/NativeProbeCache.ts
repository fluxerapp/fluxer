// SPDX-License-Identifier: AGPL-3.0-or-later

import {existsSync, mkdirSync, readFileSync, renameSync, rmSync, statSync, writeFileSync} from 'node:fs';
import path from 'node:path';

const NATIVE_PROBE_CACHE_ENV = 'FLUXER_NATIVE_PROBE_CACHE_FILE';
const NATIVE_PROBE_CACHE_FILENAME = 'native-module-probes-v1.json';
const NATIVE_PROBE_CACHE_VERSION = 2;
const NATIVE_PROBE_CACHE_MAX_ENTRIES = 64;

export interface NativeBinaryRuntime {
	readonly execPath: string;
	readonly runtime: string;
	readonly arch: string;
}

export interface NativeBinaryIdentity extends NativeBinaryRuntime {
	readonly size: number;
	readonly mtimeMs: number;
}

type NativeProbeCacheEntry = NativeBinaryIdentity & Readonly<Record<string, unknown>>;

export function armNativeProbeCache(userDataPath: string, env: NodeJS.ProcessEnv = process.env): void {
	if (env[NATIVE_PROBE_CACHE_ENV]) {
		return;
	}
	env[NATIVE_PROBE_CACHE_ENV] = path.join(userDataPath, NATIVE_PROBE_CACHE_FILENAME);
}

function currentRuntime(): NativeBinaryRuntime {
	return {
		execPath: process.execPath,
		runtime: process.versions.electron ?? process.versions.node,
		arch: process.arch,
	};
}

export function nativeBinaryIdentity(
	nativePath: string,
	runtime: NativeBinaryRuntime = currentRuntime(),
): NativeBinaryIdentity | null {
	try {
		const stat = statSync(nativePath);
		return {
			size: stat.size,
			mtimeMs: stat.mtimeMs,
			execPath: runtime.execPath,
			runtime: runtime.runtime,
			arch: runtime.arch,
		};
	} catch {
		return null;
	}
}

function sameNativeBinaryIdentity(entry: unknown, identity: NativeBinaryIdentity): entry is NativeProbeCacheEntry {
	if (typeof entry !== 'object' || entry === null) {
		return false;
	}
	const cached = entry as Partial<NativeBinaryIdentity>;
	return (
		cached.size === identity.size &&
		cached.mtimeMs === identity.mtimeMs &&
		cached.execPath === identity.execPath &&
		cached.runtime === identity.runtime &&
		cached.arch === identity.arch
	);
}

function nativeProbeCacheKey(nativePath: string, identity: NativeBinaryIdentity): string {
	return `${identity.execPath}\n${nativePath}`;
}

function readNativeProbeCache(cacheFile: string): Record<string, unknown> {
	try {
		const parsed = JSON.parse(readFileSync(cacheFile, 'utf8')) as {version?: unknown; binaries?: unknown};
		if (
			parsed.version === NATIVE_PROBE_CACHE_VERSION &&
			typeof parsed.binaries === 'object' &&
			parsed.binaries !== null &&
			!Array.isArray(parsed.binaries)
		) {
			return parsed.binaries as Record<string, unknown>;
		}
	} catch {}
	return {};
}

function stillInstalled(key: string, entry: unknown): boolean {
	const execPath = (entry as {execPath?: unknown}).execPath;
	return typeof execPath === 'string' && existsSync(execPath) && existsSync(key.slice(key.indexOf('\n') + 1));
}

export function readNativeProbePass(
	nativePath: string,
	identity: NativeBinaryIdentity,
	env: NodeJS.ProcessEnv = process.env,
): NativeProbeCacheEntry | null {
	const cacheFile = env[NATIVE_PROBE_CACHE_ENV];
	if (!cacheFile) {
		return null;
	}
	const entry = readNativeProbeCache(cacheFile)[nativeProbeCacheKey(nativePath, identity)];
	return sameNativeBinaryIdentity(entry, identity) ? entry : null;
}

export function recordNativeProbePass(
	nativePath: string,
	identity: NativeBinaryIdentity,
	detail: Readonly<Record<string, unknown>>,
	env: NodeJS.ProcessEnv = process.env,
): void {
	const cacheFile = env[NATIVE_PROBE_CACHE_ENV];
	if (!cacheFile) {
		return;
	}
	const key = nativeProbeCacheKey(nativePath, identity);
	const kept = Object.entries(readNativeProbeCache(cacheFile)).filter(
		([cachedKey, entry]) =>
			cachedKey !== key &&
			typeof entry === 'object' &&
			entry !== null &&
			(entry as {runtime?: unknown}).runtime === identity.runtime &&
			stillInstalled(cachedKey, entry),
	);
	const binaries: Record<string, unknown> = Object.fromEntries(kept.slice(-(NATIVE_PROBE_CACHE_MAX_ENTRIES - 1)));
	binaries[key] = {...detail, ...identity};
	const temporary = `${cacheFile}.${process.pid}.${Date.now()}.tmp`;
	try {
		mkdirSync(path.dirname(cacheFile), {recursive: true});
		writeFileSync(temporary, JSON.stringify({version: NATIVE_PROBE_CACHE_VERSION, binaries}));
		renameSync(temporary, cacheFile);
	} catch {
		discardTemporary(temporary);
	}
}

function discardTemporary(temporary: string): void {
	try {
		rmSync(temporary, {force: true});
	} catch {
		return;
	}
}
