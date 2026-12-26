// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	MOD_BUILD_MANIFEST_FORMAT,
	type ModBuildManifest,
	type ModBuildManifestFile,
} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {isObjectLike as isRecord} from '@fluxer/record_utils/src/RecordGuards';

const MAX_FILES = 20_000;
const MAX_FILE_BYTES = 256 * 1024 * 1024;
const MAX_TOTAL_BYTES = 2 * 1024 * 1024 * 1024;
const VERSION_PATTERN = /^\d+\.\d+\.\d+$/u;
const SHA256_PATTERN = /^[a-f0-9]{64}$/u;
const PATH_SEGMENT_PATTERN = /^[a-z0-9_@~-][a-z0-9._@~+-]*$/iu;
const WINDOWS_DEVICE_NAME_PATTERN = /^(?:con|prn|aux|nul|com\d|lpt\d)(?:\.|$)/iu;

export class InvalidModBuildManifestError extends Error {
	constructor(detail: string) {
		super(`This build's file list cannot be used: ${detail}`);
		this.name = 'InvalidModBuildManifestError';
	}
}

/** Build files are written to disk under these names, so nothing here may point outside the build's own folder. */
export function isSafeBuildPath(path: string): boolean {
	return (
		path.length <= 240 &&
		path
			.split('/')
			.every(
				(segment) =>
					PATH_SEGMENT_PATTERN.test(segment) && !segment.endsWith('.') && !WINDOWS_DEVICE_NAME_PATTERN.test(segment),
			)
	);
}

function readCount(value: unknown, max: number, name: string): number {
	if (typeof value !== 'number' || !Number.isSafeInteger(value) || value < 0 || value > max) {
		throw new InvalidModBuildManifestError(`bad ${name}`);
	}
	return value;
}

function readFile(value: unknown): ModBuildManifestFile {
	if (!isRecord(value)) throw new InvalidModBuildManifestError('bad file entry');
	const {path, sha256, encoding} = value;
	if (typeof path !== 'string' || !isSafeBuildPath(path)) throw new InvalidModBuildManifestError('unsafe file name');
	if (typeof sha256 !== 'string' || !SHA256_PATTERN.test(sha256))
		throw new InvalidModBuildManifestError('bad checksum');
	if (encoding !== 'br' && encoding !== 'raw') throw new InvalidModBuildManifestError('unknown encoding');
	return {
		path,
		sha256,
		encoding,
		size: readCount(value.size, MAX_FILE_BYTES, 'size'),
		offset: readCount(value.offset, MAX_TOTAL_BYTES, 'offset'),
		length: readCount(value.length, MAX_FILE_BYTES, 'length'),
	};
}

export function parseModBuildManifest(value: unknown): ModBuildManifest {
	if (!isRecord(value) || value.format !== MOD_BUILD_MANIFEST_FORMAT) {
		throw new InvalidModBuildManifestError('unknown format');
	}
	const {version, files} = value;
	if (typeof version !== 'string' || !VERSION_PATTERN.test(version)) {
		throw new InvalidModBuildManifestError('bad version');
	}
	if (!Array.isArray(files) || files.length === 0 || files.length > MAX_FILES) {
		throw new InvalidModBuildManifestError('bad file count');
	}
	const parsed = files.map(readFile);
	const names = new Set(parsed.map((file) => file.path.toLowerCase()));
	if (names.size !== parsed.length) throw new InvalidModBuildManifestError('duplicate file names');
	if (!names.has('index.html')) throw new InvalidModBuildManifestError('no index.html');
	if (parsed.reduce((total, file) => total + file.size, 0) > MAX_TOTAL_BYTES) {
		throw new InvalidModBuildManifestError('too large');
	}
	return {
		format: MOD_BUILD_MANIFEST_FORMAT,
		version,
		shellLevel: readCount(value.shellLevel, 1_000_000, 'shell level'),
		files: parsed,
	};
}

export interface PackRange {
	readonly start: number;
	readonly end: number;
	readonly files: ReadonlyArray<ModBuildManifestFile>;
}

/** Groups neighboring files into a few downloads, reading through small gaps rather than making a request per file. */
export function planPackRanges(
	files: ReadonlyArray<ModBuildManifestFile>,
	maxGap: number,
	maxLength: number,
): Array<PackRange> {
	const ranges: Array<{start: number; end: number; files: Array<ModBuildManifestFile>}> = [];
	for (const file of [...files].sort((a, b) => a.offset - b.offset)) {
		const end = file.offset + file.length;
		const last = ranges.at(-1);
		if (last && file.offset - last.end <= maxGap && end - last.start <= maxLength) {
			last.end = Math.max(last.end, end);
			last.files.push(file);
		} else {
			ranges.push({start: file.offset, end, files: [file]});
		}
	}
	return ranges;
}
