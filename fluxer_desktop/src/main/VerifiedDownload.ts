// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {chmodSync, createReadStream, rmSync, statfsSync} from 'node:fs';
import {open} from 'node:fs/promises';
import {dirname} from 'node:path';
import {errorMessage} from '@electron/common/ErrorMessage';

type DownloadProgress = {
	transferred: number;
	total: number;
};

const SHA256_PATTERN = /^[0-9a-f]{64}$/;
const STAGING_FREE_SPACE_MARGIN_BYTES = 16 * 1024 * 1024;
const DOWNLOAD_STALL_MS = 30_000;
const MAX_DOWNLOAD_BYTES = 2 * 1024 * 1024 * 1024;
const NON_RETRYABLE_STAGING_ERRNOS = new Set([
	'ENOSPC',
	'EDQUOT',
	'EROFS',
	'EACCES',
	'EPERM',
	'EIO',
	'EMFILE',
	'EINVAL',
	'ENOSYS',
]);

class UpdateChecksumError extends Error {
	constructor(expected: string, actual: string) {
		super(`Update checksum mismatch: expected ${expected}, downloaded ${actual}`);
		this.name = 'UpdateChecksumError';
	}
}

class UpdateStagingError extends Error {
	readonly code: string;

	constructor(code: string, message: string) {
		super(message);
		this.name = 'UpdateStagingError';
		this.code = code;
	}
}

function errnoCode(error: unknown): string | null {
	if (error !== null && typeof error === 'object' && 'code' in error) {
		const code = (error as {code?: unknown}).code;
		if (typeof code === 'string') {
			return code;
		}
	}
	return null;
}

export function asStagingError(error: unknown): unknown {
	const code = errnoCode(error);
	if (code === null || !NON_RETRYABLE_STAGING_ERRNOS.has(code)) {
		return error;
	}
	return new UpdateStagingError(code, errorMessage(error));
}

function assertRoomToStage(directory: string, total: number): void {
	if (total <= 0) {
		return;
	}
	let available: number;
	try {
		const stats = statfsSync(directory);
		available = Number(stats.bavail) * Number(stats.bsize);
	} catch {
		return;
	}
	if (!Number.isFinite(available) || available >= total + STAGING_FREE_SPACE_MARGIN_BYTES) {
		return;
	}
	throw new UpdateStagingError(
		'ENOSPC',
		`Not enough free space in ${directory} to stage the update: ${available} bytes available, ${total} bytes needed.`,
	);
}

async function digestFile(path: string): Promise<string> {
	const hash = createHash('sha256');
	const stream = createReadStream(path);
	for await (const chunk of stream) {
		hash.update(chunk as Buffer);
	}
	return hash.digest('hex');
}

export async function downloadVerifiedFile(options: {
	url: string;
	destination: string;
	expectedSha256: string;
	mode: number;
	onProgress?: (progress: DownloadProgress) => void;
	fetchImpl: typeof fetch;
	stallMs?: number;
}): Promise<void> {
	const expected = options.expectedSha256.trim().toLowerCase();
	if (!SHA256_PATTERN.test(expected)) {
		throw new Error('Update checksum is missing or malformed.');
	}
	const stallMs = options.stallMs ?? DOWNLOAD_STALL_MS;
	const stalled = new AbortController();
	let stallTimer: NodeJS.Timeout | null = null;
	const stopStallTimer = (): void => {
		if (stallTimer != null) clearTimeout(stallTimer);
		stallTimer = null;
	};
	const restartStallTimer = (): void => {
		stopStallTimer();
		stallTimer = setTimeout(() => {
			stalled.abort(new Error(`Update download sent no data for ${stallMs} ms.`));
		}, stallMs);
	};
	restartStallTimer();
	try {
		await downloadAndVerify(options, expected, stalled.signal, restartStallTimer);
	} finally {
		stopStallTimer();
	}
}

async function downloadAndVerify(
	options: {
		url: string;
		destination: string;
		mode: number;
		onProgress?: (progress: DownloadProgress) => void;
		fetchImpl: typeof fetch;
	},
	expected: string,
	signal: AbortSignal,
	onData: () => void,
): Promise<void> {
	const response = await options.fetchImpl(options.url, {cache: 'no-store', redirect: 'follow', signal});
	if (!response.ok || response.body == null) {
		throw new Error(`Update download failed: ${response.status}`);
	}
	const declaredTotal = Number.parseInt(response.headers.get('content-length') ?? '', 10);
	const total = Number.isFinite(declaredTotal) && declaredTotal > 0 ? declaredTotal : 0;
	const contentEncoding = (response.headers.get('content-encoding') ?? '').trim().toLowerCase();
	const limit =
		total > 0 && (contentEncoding === '' || contentEncoding === 'identity')
			? Math.min(total, MAX_DOWNLOAD_BYTES)
			: MAX_DOWNLOAD_BYTES;
	try {
		if (total > MAX_DOWNLOAD_BYTES) {
			throw new Error(`Update download is ${total} bytes, above the ${MAX_DOWNLOAD_BYTES} byte limit.`);
		}
		assertRoomToStage(dirname(options.destination), total);
	} catch (error) {
		await response.body.cancel().catch(() => {});
		throw error;
	}
	let handle: Awaited<ReturnType<typeof open>>;
	try {
		handle = await open(options.destination, 'wx', options.mode);
	} catch (error) {
		await response.body.cancel().catch(() => {});
		throw asStagingError(error);
	}
	try {
		const reader = response.body.getReader();
		const cancelOnStall = (): void => {
			void reader.cancel(signal.reason).catch(() => {});
		};
		signal.addEventListener('abort', cancelOnStall, {once: true});
		let transferred = 0;
		try {
			for (;;) {
				const {done, value} = await reader.read();
				if (signal.aborted) {
					throw signal.reason;
				}
				if (done) {
					break;
				}
				onData();
				if (transferred + value.byteLength > limit) {
					throw new Error(`Update download exceeded ${limit} bytes.`);
				}
				let written = 0;
				while (written < value.byteLength) {
					const result = await handle.write(value, written, value.byteLength - written);
					if (result.bytesWritten <= 0) {
						throw new UpdateStagingError('ENOSPC', `Staging write stalled after ${transferred} bytes.`);
					}
					written += result.bytesWritten;
					transferred += result.bytesWritten;
				}
				options.onProgress?.({transferred, total});
			}
			if (total > 0 && transferred < total) {
				throw new Error(`Update download ended after ${transferred} of ${total} bytes.`);
			}
			await handle.datasync();
		} catch (error) {
			await reader.cancel().catch(() => {});
			throw error;
		} finally {
			signal.removeEventListener('abort', cancelOnStall);
			await handle.close();
		}
		const digest = await digestFile(options.destination);
		if (digest !== expected) {
			throw new UpdateChecksumError(expected, digest);
		}
		chmodSync(options.destination, options.mode);
	} catch (error) {
		try {
			rmSync(options.destination, {force: true});
		} catch {}
		throw asStagingError(error);
	}
}
