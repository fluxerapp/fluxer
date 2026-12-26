// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import {promisify} from 'node:util';
import {brotliDecompress} from 'node:zlib';
import {fetchBuildManifest, fetchBuildRange, ModBuildsError} from '@electron/main/ModBuildGitHub';
import {InvalidModBuildManifestError, parseModBuildManifest, planPackRanges} from '@electron/main/ModBuildManifest';
import {type InstalledModBuild, type ModBuildStore, toSummary} from '@electron/main/ModBuildStore';
import {
	MOD_BUILDS_SHELL_LEVEL,
	type ModBuild,
	type ModBuildManifest,
	type ModBuildManifestFile,
} from '@fluxer/desktop_ipc/src/ModBuildsContract';

const MAX_RANGE_GAP_BYTES = 128 * 1024;
const MAX_RANGE_BYTES = 8 * 1024 * 1024;
const decompress = promisify(brotliDecompress);

interface InstallModBuildOptions {
	readonly build: ModBuild;
	readonly store: ModBuildStore;
	readonly builtInRoot: string;
	readonly builtInVersion: string;
	readonly onProgress: (doneBytes: number, totalBytes: number) => void;
}

function sha256(bytes: Uint8Array): string {
	return createHash('sha256').update(bytes).digest('hex');
}

async function matchesOnDisk(filePath: string, file: ModBuildManifestFile): Promise<boolean> {
	try {
		if ((await fs.promises.stat(filePath)).size !== file.size) return false;
		return sha256(await fs.promises.readFile(filePath)) === file.sha256;
	} catch {
		return false;
	}
}

async function readManifest(build: ModBuild): Promise<ModBuildManifest> {
	let manifest: ModBuildManifest;
	try {
		manifest = parseModBuildManifest(await fetchBuildManifest(build));
	} catch (error) {
		if (error instanceof InvalidModBuildManifestError) throw new ModBuildsError('invalid', {cause: error});
		throw error;
	}
	if (manifest.version !== build.version) throw new ModBuildsError('invalid');
	if (manifest.shellLevel > MOD_BUILDS_SHELL_LEVEL) throw new ModBuildsError('needs-full-download');
	return manifest;
}

async function unpack(file: ModBuildManifestFile, packed: Buffer): Promise<Buffer> {
	let bytes = packed;
	if (file.encoding === 'br') {
		try {
			bytes = await decompress(packed, {maxOutputLength: Math.max(1, file.size)});
		} catch (error) {
			throw new ModBuildsError('invalid', {cause: error});
		}
	}
	if (bytes.length !== file.size || sha256(bytes) !== file.sha256) throw new ModBuildsError('invalid');
	return bytes;
}

/** Downloads only the files this computer doesn't have yet, and checks every one before the build can be used. */
export async function installModBuild(options: InstallModBuildOptions): Promise<InstalledModBuild> {
	const {build, store, builtInRoot, builtInVersion, onProgress} = options;
	const manifest = await readManifest(build);
	const stored = new Map<string, string>();
	for (const installed of store.installed()) {
		for (const [name, checksum] of Object.entries(installed.files))
			stored.set(checksum, store.filePath(installed, name));
	}
	const staging = store.createStaging();
	try {
		const files: Record<string, string> = {};
		const missing: Array<ModBuildManifestFile> = [];
		for (const file of manifest.files) {
			if (await matchesOnDisk(path.join(builtInRoot, ...file.path.split('/')), file)) continue;
			files[file.path] = file.sha256;
			const target = store.stagedFilePath(staging, file.path);
			await fs.promises.mkdir(path.dirname(target), {recursive: true});
			const existing = stored.get(file.sha256);
			if (existing && (await matchesOnDisk(existing, file))) await fs.promises.copyFile(existing, target);
			else missing.push(file);
		}
		const ranges = planPackRanges(missing, MAX_RANGE_GAP_BYTES, MAX_RANGE_BYTES);
		const total = ranges.reduce((sum, range) => sum + range.end - range.start, 0);
		let done = 0;
		onProgress(0, total);
		for (const range of ranges) {
			if (range.end === range.start) {
				for (const file of range.files) {
					await fs.promises.writeFile(store.stagedFilePath(staging, file.path), await unpack(file, Buffer.alloc(0)));
				}
				continue;
			}
			const bytes = await fetchBuildRange(build, range.start, range.end);
			for (const file of range.files) {
				const start = file.offset - range.start;
				const unpacked = await unpack(file, bytes.subarray(start, start + file.length));
				await fs.promises.writeFile(store.stagedFilePath(staging, file.path), unpacked);
			}
			done += range.end - range.start;
			onProgress(done, total);
		}
		const installed: InstalledModBuild = {...toSummary(build), builtInVersion, files};
		await store.commitStaging(staging, installed);
		return installed;
	} catch (error) {
		await fs.promises.rm(staging, {recursive: true, force: true}).catch(() => undefined);
		if (error instanceof ModBuildsError) throw error;
		throw new ModBuildsError('disk', {cause: error});
	}
}
