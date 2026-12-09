// SPDX-License-Identifier: AGPL-3.0-or-later

import {execFile} from 'node:child_process';
import {createHash} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import {Readable} from 'node:stream';
import {setTimeout as delay} from 'node:timers/promises';
import {parseArgs, promisify} from 'node:util';
import {Config} from '@app/api/Config';
import {
	DIRECTORY_MODE,
	GEOIP_BUCKET,
	inferContentType,
	isValidStorageKey,
	LAYOUT_FILE,
	META_DIR,
	mapKey,
	STAGING_DIR,
	STAGING_TMP,
	type StorageBuckets,
	writeLayoutSync,
} from '@app/api/infrastructure/FilesystemStorageLayout';
import {FilesystemStorageService, Semaphore} from '@app/api/infrastructure/FilesystemStorageService';
import {ATTACHMENT_SAMPLE, parseFolders, pickAttachments, withFolders} from '@app/api/migrate/FilesystemS3Migration';
import {type MigrationOutput, MigrationUsageError, positiveInteger} from '@app/api/migrate/MigrationCli';
import {GetObjectCommand, ListObjectsV2Command, S3Client} from '@aws-sdk/client-s3';
import {parseUploadsTtlMs} from '@fluxer/config/src/ConfigLoader';

const STORAGE_MIGRATION_SAMPLE_PERCENT = 1;
const STORAGE_MIGRATION_SAMPLE_MIN = 200;
const STORAGE_MIGRATION_FREE_SPACE_FACTOR = 1.1;

const WEED_MULTIPART_PREFIX = '.uploads/';
const PROGRESS_EVERY = 1000;
const STORAGE_MIGRATION_CONCURRENCY = 32;
const STORAGE_MIGRATION_MAX_CONCURRENCY = 128;
const ROOT_ENTRIES_ALLOWED_BEFORE_IMPORT = new Set([LAYOUT_FILE, STAGING_DIR, META_DIR, 'lost+found']);
const PLACEMENT_ERROR_CODES = new Set(['EEXIST', 'ENOTDIR', 'EISDIR', 'ENOTEMPTY']);
const SOURCE_ATTEMPTS = 7;
const SOURCE_RETRY_BASE_MS = 1000;
const SOURCE_RETRY_MAX_MS = 16_000;
const TRANSIENT_SOURCE_NAMES = new Set([
	'InternalError',
	'SlowDown',
	'ServiceUnavailable',
	'RequestTimeout',
	'RequestTimeoutException',
	'Throttling',
	'ThrottlingException',
	'TooManyRequestsException',
	'TimeoutError',
]);
const TRANSIENT_SOURCE_CODES = new Set([
	'ECONNRESET',
	'ECONNREFUSED',
	'EPIPE',
	'ETIMEDOUT',
	'EAI_AGAIN',
	'ERR_STREAM_PREMATURE_CLOSE',
	'UND_ERR_SOCKET',
]);

export interface S3FilesystemMigrationOptions {
	root: string;
	verifyOnly: boolean;
	folders?: Partial<StorageBuckets>;
	check?: boolean;
	addMissing?: boolean;
	samplePercent: number;
	sampleMin: number;
	uploadsTtlMs: number | null;
	concurrency?: number;
	fsyncEach?: boolean;
}

type StorageMigrationSkipReason =
	| 'uploads-prefix'
	| 'trailing-slash'
	| 'expired-upload'
	| 'invalid-segment'
	| 'object-and-prefix'
	| 'missing-at-source';

interface StorageMigrationSkip {
	bucket: string;
	key: string;
	reason: StorageMigrationSkipReason;
}

interface StorageMigrationBucketReport {
	bucket: string;
	folder: string;
	objects: number;
	bytes: number;
	mappedNames: number;
	sampled: number;
	copied: number;
	missingAtSource: number;
	mismatches: Array<string>;
}

export interface S3FilesystemMigrationReport {
	root: string;
	verified: boolean;
	buckets: Array<StorageMigrationBucketReport>;
	skipped: Array<StorageMigrationSkip>;
	attachments: Array<string>;
}

export const STORAGE_MIGRATION_USAGE = `usage: MigrateEntrypoint storage [--root <dir>] [--verify-only] [--check] [--add-missing] [--sample-percent <n>] [--sample-min <n>] [--concurrency <n>] [--fsync-each]

  --root            the folder to write the files into, FLUXER_STORAGE_ROOT by default
  --folders         the folder of each kind of file when it differs from its bucket, such as cdn=fluxer,uploads=fluxer-uploads
  --verify-only     compare the object store with the folder without copying
  --check           check the folder and count the objects without copying
  --add-missing     copy only the objects the folder doesn't have yet, into a folder that may hold files
  --sample-percent  share of objects whose sha256 is compared, ${STORAGE_MIGRATION_SAMPLE_PERCENT} by default
  --sample-min      least number of objects per bucket whose sha256 is compared, ${STORAGE_MIGRATION_SAMPLE_MIN} by default
  --concurrency     objects copied and checked at once, FLUXER_STORAGE_MIGRATION_CONCURRENCY or ${STORAGE_MIGRATION_CONCURRENCY} by default, at most ${STORAGE_MIGRATION_MAX_CONCURRENCY}
  --fsync-each      flush each file to disk as it is copied, instead of flushing the whole folder once after copying

  Uploads older than FLUXER_STORAGE_UPLOADS_TTL (or FLUXER_SEAWEEDFS_UPLOADS_TTL, 1d by default) are not copied.`;

export function parseS3FilesystemArgs(
	args: ReadonlyArray<string>,
	env: Readonly<Record<string, string | undefined>>,
): S3FilesystemMigrationOptions {
	let parsed: ReturnType<typeof parseStorageArgs>;
	try {
		parsed = parseStorageArgs(args);
	} catch (error) {
		throw new MigrationUsageError(error instanceof Error ? error.message : String(error));
	}
	const {values} = parsed;
	const root = values.root ?? env.FLUXER_STORAGE_ROOT ?? '';
	if (!root.startsWith('/')) {
		throw new MigrationUsageError('--root or FLUXER_STORAGE_ROOT must be an absolute path');
	}
	const samplePercent = positiveInteger('sample-percent', values['sample-percent'], STORAGE_MIGRATION_SAMPLE_PERCENT);
	if (samplePercent > 100) {
		throw new MigrationUsageError('--sample-percent must be at most 100');
	}
	const concurrency = positiveInteger(
		'concurrency',
		values.concurrency ?? (env.FLUXER_STORAGE_MIGRATION_CONCURRENCY || undefined),
		STORAGE_MIGRATION_CONCURRENCY,
	);
	if (concurrency > STORAGE_MIGRATION_MAX_CONCURRENCY) {
		throw new MigrationUsageError(`--concurrency must be at most ${STORAGE_MIGRATION_MAX_CONCURRENCY}`);
	}
	let uploadsTtlMs: number | null;
	try {
		uploadsTtlMs = parseUploadsTtlMs(env.FLUXER_STORAGE_UPLOADS_TTL || env.FLUXER_SEAWEEDFS_UPLOADS_TTL || '1d');
	} catch (error) {
		throw new MigrationUsageError(error instanceof Error ? error.message : String(error));
	}
	return {
		root,
		verifyOnly: values['verify-only'] ?? false,
		folders: parseFolders(values.folders),
		check: values.check ?? false,
		addMissing: values['add-missing'] ?? false,
		samplePercent,
		sampleMin: positiveInteger('sample-min', values['sample-min'], STORAGE_MIGRATION_SAMPLE_MIN),
		uploadsTtlMs,
		concurrency,
		fsyncEach: values['fsync-each'] ?? false,
	};
}

function parseStorageArgs(args: ReadonlyArray<string>) {
	return parseArgs({
		args: [...args],
		strict: true,
		allowPositionals: false,
		options: {
			root: {type: 'string'},
			folders: {type: 'string'},
			'verify-only': {type: 'boolean'},
			check: {type: 'boolean'},
			'add-missing': {type: 'boolean'},
			'sample-percent': {type: 'string'},
			'sample-min': {type: 'string'},
			concurrency: {type: 'string'},
			'fsync-each': {type: 'boolean'},
		},
	});
}

interface SourceObject {
	key: string;
	size: number;
	lastModified?: Date;
}

interface BucketPlan {
	bucket: string;
	folder: string;
	copied: number;
	objects: number;
	bytes: number;
	directories: number;
	mappedNames: number;
	samples: Array<string>;
	sampleSizes: Map<string, number>;
	excluded: Set<string>;
	missingAtSource: number;
}

export interface StorageMigrationSource {
	list(bucket: string): AsyncIterable<SourceObject>;
	read(bucket: string, key: string): Promise<{body: Readable; contentType?: string; lastModified?: Date}>;
	hasBucket(bucket: string): Promise<boolean>;
}

class SourceFault extends Error {
	constructor(readonly fault: unknown) {
		super(fault instanceof Error ? fault.message : String(fault));
		this.name = 'SourceFault';
	}
}

class SourceObjectError extends Error {
	constructor(bucket: string, key: string | null, code: string, attempts: number, fault: unknown) {
		const what = key === null ? `list ${bucket}` : `return ${bucket}/${key}`;
		const tries = attempts === 1 ? 'try' : 'tries';
		const detail = fault instanceof Error && fault.message ? `: ${fault.message}` : '';
		super(`The object store didn't ${what} after ${attempts} ${tries}. It failed with ${code}${detail}`, {
			cause: fault,
		});
		this.name = 'SourceObjectError';
	}
}

function sourceErrorCode(fault: unknown): string {
	if (!(fault instanceof Error)) return 'an unknown error';
	const status = (fault as {$metadata?: {httpStatusCode?: number}}).$metadata?.httpStatusCode;
	const code = (fault as NodeJS.ErrnoException).code;
	const name = status === undefined && code ? code : fault.name;
	return status === undefined ? name : `${name} (HTTP ${status})`;
}

function isMissingAtSource(fault: unknown): boolean {
	if (!(fault instanceof Error)) return false;
	if (fault.name === 'NoSuchKey' || fault.name === 'NotFound') return true;
	const status = (fault as {$metadata?: {httpStatusCode?: number}}).$metadata?.httpStatusCode;
	return status === 404 && fault.name !== 'NoSuchBucket';
}

function isTransientSourceError(fault: unknown): boolean {
	if (!(fault instanceof Error)) return false;
	const status = (fault as {$metadata?: {httpStatusCode?: number}}).$metadata?.httpStatusCode;
	if (status !== undefined && (status >= 500 || status === 429)) return true;
	return (
		TRANSIENT_SOURCE_NAMES.has(fault.name) || TRANSIENT_SOURCE_CODES.has((fault as NodeJS.ErrnoException).code ?? '')
	);
}

async function fromSource<T>(call: Promise<T>): Promise<T> {
	try {
		return await call;
	} catch (error) {
		throw new SourceFault(error);
	}
}

type SourceRead = Awaited<ReturnType<StorageMigrationSource['read']>>;

async function readSource(source: StorageMigrationSource, bucket: string, key: string): Promise<SourceRead | null> {
	try {
		return await source.read(bucket, key);
	} catch (error) {
		if (isMissingAtSource(error)) return null;
		throw new SourceFault(error);
	}
}

function excludeObject(
	plan: BucketPlan,
	object: SourceObject,
	reason: StorageMigrationSkipReason,
	skipped: Array<StorageMigrationSkip>,
): void {
	skipped.push({bucket: plan.bucket, key: object.key, reason});
	plan.objects -= 1;
	plan.bytes -= object.size;
	plan.samples = plan.samples.filter((key) => key !== object.key);
	if (mapKey(object.key).mapped) plan.mappedNames -= 1;
	plan.excluded.add(object.key);
	if (reason === 'missing-at-source') plan.missingAtSource += 1;
}

async function retrySource<T>(bucket: string, key: string | null, run: () => Promise<T>): Promise<T> {
	for (let attempt = 1; ; attempt += 1) {
		try {
			return await run();
		} catch (error) {
			if (!(error instanceof SourceFault)) throw error;
			if (attempt >= SOURCE_ATTEMPTS || !isTransientSourceError(error.fault)) {
				throw new SourceObjectError(bucket, key, sourceErrorCode(error.fault), attempt, error.fault);
			}
			await delay(Math.min(SOURCE_RETRY_BASE_MS * 2 ** (attempt - 1), SOURCE_RETRY_MAX_MS));
		}
	}
}

function s3MigrationSource(client: S3Client): StorageMigrationSource {
	return {
		async *list(bucket) {
			const seen = new Set<string>();
			let token: string | undefined;
			do {
				const page = await retrySource(bucket, null, () =>
					fromSource(client.send(new ListObjectsV2Command({Bucket: bucket, ContinuationToken: token}))),
				);
				for (const object of page.Contents ?? []) {
					if (object.Key === undefined || seen.has(object.Key)) continue;
					seen.add(object.Key);
					yield {key: object.Key, size: object.Size ?? 0, lastModified: object.LastModified};
				}
				if (page.IsTruncated && !page.NextContinuationToken) {
					throw new Error(`The object listing of ${bucket} was cut short without a continuation token`);
				}
				token = page.IsTruncated ? page.NextContinuationToken : undefined;
			} while (token);
		},
		async read(bucket, key) {
			const out = await client.send(new GetObjectCommand({Bucket: bucket, Key: key}));
			if (!(out.Body instanceof Readable)) {
				throw new Error(`Reading ${bucket}/${key} did not return a stream`);
			}
			out.Body.on('error', () => undefined);
			return {
				body: out.Body,
				...(out.ContentType ? {contentType: out.ContentType} : {}),
				...(out.LastModified ? {lastModified: out.LastModified} : {}),
			};
		},
		async hasBucket(bucket) {
			try {
				await retrySource(bucket, null, () =>
					fromSource(client.send(new ListObjectsV2Command({Bucket: bucket, MaxKeys: 1}))),
				);
				return true;
			} catch (error) {
				if (error instanceof SourceObjectError && error.cause instanceof Error && error.cause.name === 'NoSuchBucket') {
					return false;
				}
				throw error;
			}
		},
	};
}

function skipReason(
	bucket: string,
	object: SourceObject,
	buckets: StorageBuckets,
	uploadsTtlMs: number | null,
	now: number,
): StorageMigrationSkipReason | null {
	if (object.key.startsWith(WEED_MULTIPART_PREFIX)) return 'uploads-prefix';
	if (object.key.endsWith('/')) return 'trailing-slash';
	if (!isValidStorageKey(object.key)) return 'invalid-segment';
	if (
		bucket === buckets.uploads &&
		uploadsTtlMs !== null &&
		object.lastModified !== undefined &&
		now - object.lastModified.getTime() > uploadsTtlMs
	) {
		return 'expired-upload';
	}
	return null;
}

async function eachLimit<T>(
	items: AsyncIterable<T> | Iterable<T>,
	limit: number,
	run: (item: T) => Promise<void>,
): Promise<void> {
	const running = new Set<Promise<void>>();
	const failures: Array<unknown> = [];
	for await (const item of items) {
		if (failures.length > 0) break;
		const task: Promise<void> = run(item).then(
			() => {
				running.delete(task);
			},
			(error: unknown) => {
				running.delete(task);
				failures.push(error);
			},
		);
		running.add(task);
		if (running.size >= limit) await Promise.race(running);
	}
	await Promise.all(running);
	if (failures.length > 0) throw failures[0];
}

function concurrencyOf(options: S3FilesystemMigrationOptions): number {
	return options.concurrency ?? STORAGE_MIGRATION_CONCURRENCY;
}

function inSample(key: string, percent: number): boolean {
	return createHash('sha256').update(key).digest().readUInt16BE(0) % 100 < percent;
}

async function sha256Of(stream: Readable): Promise<string> {
	const hash = createHash('sha256');
	for await (const chunk of stream) {
		hash.update(chunk as Buffer);
	}
	return hash.digest('hex');
}

async function countFiles(root: string, limit: number): Promise<{objects: number; bytes: number}> {
	let objects = 0;
	let bytes = 0;
	await walkTree(root, limit, {
		file: async (file) => {
			const {size} = await fs.promises.lstat(file);
			objects += 1;
			bytes += size;
		},
	});
	return {objects, bytes};
}

async function walkTree(
	root: string,
	limit: number,
	visitor: {file?: (file: string) => Promise<void>; dir?: (dir: string) => Promise<void>},
): Promise<void> {
	const dirs: Array<string> = [root];
	let busy = 0;
	let wake: Array<() => void> = [];
	const notify = (): void => {
		const waiting = wake;
		wake = [];
		for (const resolve of waiting) resolve();
	};
	const visit = async (dir: string): Promise<void> => {
		let handle: fs.Dir;
		try {
			handle = await fs.promises.opendir(dir, {bufferSize: 256});
		} catch (error) {
			if (dir === root && (error as NodeJS.ErrnoException).code === 'ENOENT') return;
			throw error;
		}
		const files: Array<string> = [];
		const flush = async (): Promise<void> => {
			const batch = files.splice(0);
			if (visitor.file) await Promise.all(batch.map(visitor.file));
		};
		for await (const entry of handle) {
			const full = path.join(dir, entry.name);
			if (entry.isDirectory()) {
				dirs.push(full);
				notify();
			} else if (entry.isFile()) {
				files.push(full);
				if (files.length >= limit) await flush();
			}
		}
		await flush();
		if (visitor.dir) await visitor.dir(dir);
	};
	const worker = async (): Promise<void> => {
		for (;;) {
			const dir = dirs.pop();
			if (dir === undefined) {
				if (busy === 0) {
					notify();
					return;
				}
				await new Promise<void>((resolve) => wake.push(resolve));
				continue;
			}
			busy += 1;
			try {
				await visit(dir);
			} finally {
				busy -= 1;
				notify();
			}
		}
	};
	await Promise.all(Array.from({length: limit}, worker));
}

async function fsyncPath(target: string): Promise<void> {
	const handle = await fs.promises.open(target, fs.constants.O_RDONLY);
	try {
		await handle.sync();
	} finally {
		await handle.close();
	}
}

async function syncFilesystem(root: string): Promise<boolean> {
	if (process.platform !== 'linux') return false;
	try {
		await promisify(execFile)('sync', ['-f', root]);
		return true;
	} catch {
		return false;
	}
}

async function flushImport(
	root: string,
	folders: Array<string>,
	limit: number,
	output: MigrationOutput,
): Promise<void> {
	const synced = await syncFilesystem(root);
	const fileSyncs = new Semaphore(limit);
	if (!synced) output.info(`sync -f ${root} did not run, flushing each file to disk instead`);
	for (const folder of new Set([...folders, META_DIR])) {
		await walkTree(path.join(root, folder), limit, {
			...(synced ? {} : {file: (file: string) => fileSyncs.run(() => fsyncPath(file))}),
			dir: fsyncPath,
		});
	}
	await fsyncPath(root);
}

async function assertImportTarget(root: string): Promise<void> {
	let entries: Array<string>;
	try {
		entries = await fs.promises.readdir(root);
	} catch (error) {
		if ((error as NodeJS.ErrnoException).code === 'ENOENT') return;
		throw error;
	}
	const unexpected = entries.filter((entry) => !ROOT_ENTRIES_ALLOWED_BEFORE_IMPORT.has(entry));
	if (unexpected.length > 0) {
		throw new Error(`${root} already holds ${unexpected.slice(0, 5).join(', ')}. Import into an empty folder`);
	}
}

async function assertLongNames(root: string): Promise<void> {
	const probe = path.join(root, STAGING_DIR, STAGING_TMP, 'n'.repeat(255));
	try {
		await fs.promises.writeFile(probe, '');
	} catch (error) {
		if ((error as NodeJS.ErrnoException).code === 'ENAMETOOLONG') {
			throw new Error(`${root} cannot hold file names of 255 bytes`);
		}
		throw error;
	}
	await fs.promises.unlink(probe);
}

async function assertFreeSpace(root: string, bytes: number): Promise<void> {
	const stats = await fs.promises.statfs(root);
	const free = Number(stats.bavail) * Number(stats.bsize);
	const needed = Math.ceil(bytes * STORAGE_MIGRATION_FREE_SPACE_FACTOR);
	if (free < needed) {
		throw new Error(`${root} has ${free} bytes free, the import needs ${needed}`);
	}
}

async function assertFreeInodes(
	root: string,
	files: number,
	directories: number,
	output: MigrationOutput,
): Promise<void> {
	const stats = await fs.promises.statfs(root);
	if (Number(stats.files) === 0) return;
	const free = Number(stats.ffree);
	const fewest = files + directories;
	if (free < fewest) {
		throw new Error(
			`${root} has ${free} free inodes, the import needs at least ${fewest} (${files} files and ${directories} folders)`,
		);
	}
	const most = fewest * 2;
	if (free < most) {
		output.info(
			`${root} has ${free} free inodes. The import needs ${fewest} to ${most}, depending on how many files need a metadata file`,
		);
	}
}

async function assertImportFits(
	root: string,
	plans: ReadonlyArray<BucketPlan>,
	output: MigrationOutput,
): Promise<void> {
	await assertLongNames(root);
	await assertFreeSpace(
		root,
		plans.reduce((sum, plan) => sum + plan.bytes, 0),
	);
	await assertFreeInodes(
		root,
		plans.reduce((sum, plan) => sum + plan.objects, 0),
		plans.reduce((sum, plan) => sum + plan.directories, 0),
		output,
	);
}

export async function migrateS3ToFilesystem(params: {
	options: S3FilesystemMigrationOptions;
	source: StorageMigrationSource;
	buckets: StorageBuckets;
	output: MigrationOutput;
	now?: number;
}): Promise<S3FilesystemMigrationReport> {
	const {options} = params;
	const now = params.now ?? Date.now();
	let created: string | undefined;
	if (!options.verifyOnly) {
		if (!options.addMissing) await assertImportTarget(options.root);
		created = await fs.promises.mkdir(options.root, {recursive: true});
		if (created !== undefined) {
			await fs.promises.chmod(options.root, DIRECTORY_MODE);
		}
	}
	try {
		return await importInto(params, now);
	} finally {
		if (options.check && created !== undefined) {
			await fs.promises.rm(created, {recursive: true, force: true});
		}
	}
}

async function importInto(
	params: Parameters<typeof migrateS3ToFilesystem>[0],
	now: number,
): Promise<S3FilesystemMigrationReport> {
	const {options, source, buckets, output} = params;
	const folders = withFolders(buckets, options.folders ?? {});
	const folderOf = (bucket: string): string => {
		const kind = (['cdn', 'uploads', 'reports', 'harvests'] as const).find((name) => buckets[name] === bucket);
		return kind ? folders[kind] : bucket;
	};
	const target = new FilesystemStorageService({
		root: options.root,
		buckets: folders,
		readOnly: false,
		requireLayout: options.verifyOnly || options.addMissing === true,
		fsyncConcurrency: concurrencyOf(options),
		deferSync: options.fsyncEach !== true,
	});
	const names = [...new Set([buckets.cdn, buckets.uploads, buckets.reports, buckets.harvests])];
	if (await source.hasBucket(GEOIP_BUCKET)) names.push(GEOIP_BUCKET);
	const skipped: Array<StorageMigrationSkip> = [];
	const plans: Array<BucketPlan> = [];
	let attachments: Array<string> = [];
	for (const bucket of names) {
		const plan: BucketPlan = {
			bucket,
			folder: folderOf(bucket),
			copied: 0,
			objects: 0,
			bytes: 0,
			directories: 1,
			mappedNames: 0,
			samples: [],
			sampleSizes: new Map(),
			excluded: new Set(),
			missingAtSource: 0,
		};
		const parents: Array<string> = [];
		let folders: Array<string> = [];
		const attachmentKeys: Array<string> = [];
		for await (const object of source.list(bucket)) {
			const reason = skipReason(bucket, object, buckets, options.uploadsTtlMs, now);
			if (reason) {
				skipped.push({bucket, key: object.key, reason});
				continue;
			}
			while (parents.length > 0 && !object.key.startsWith(parents[parents.length - 1]!)) parents.pop();
			if (parents.some((parent) => object.key.startsWith(`${parent}/`))) {
				plan.excluded.add(object.key);
				skipped.push({bucket, key: object.key, reason: 'object-and-prefix'});
				continue;
			}
			parents.push(object.key);
			if (bucket === buckets.cdn) attachmentKeys.push(object.key);
			plan.objects += 1;
			plan.bytes += object.size;
			const keyFolders = object.key.split('/').slice(0, -1);
			let shared = 0;
			while (shared < keyFolders.length && keyFolders[shared] === folders[shared]) shared += 1;
			plan.directories += keyFolders.length - shared;
			folders = keyFolders;
			const mapped = mapKey(object.key).mapped;
			if (mapped) plan.mappedNames += 1;
			if (mapped || plan.samples.length < options.sampleMin || inSample(object.key, options.samplePercent)) {
				plan.samples.push(object.key);
				plan.sampleSizes.set(object.key, object.size);
			}
		}
		if (bucket === buckets.cdn) attachments = pickAttachments(attachmentKeys, ATTACHMENT_SAMPLE);
		plans.push(plan);
		output.info(`${bucket}: ${plan.objects} objects, ${plan.bytes} bytes`);
	}
	if (options.check) {
		await assertImportFits(options.root, plans, output);
		return {
			root: options.root,
			verified: true,
			buckets: plans.map((plan) => ({
				bucket: plan.bucket,
				folder: plan.folder,
				objects: plan.objects,
				bytes: plan.bytes,
				mappedNames: plan.mappedNames,
				sampled: 0,
				copied: 0,
				missingAtSource: 0,
				mismatches: [],
			})),
			skipped,
			attachments,
		};
	}
	if (!options.verifyOnly) {
		await assertImportFits(options.root, plans, output);
		for (const plan of plans) {
			await copyBucket(plan, source, target, options, buckets, now, skipped, output);
		}
		if (options.fsyncEach !== true) {
			await flushImport(
				options.root,
				plans.map((plan) => plan.folder),
				concurrencyOf(options),
				output,
			);
		}
		writeLayoutSync(options.root);
	}
	const reports: Array<StorageMigrationBucketReport> = [];
	for (const plan of plans) {
		reports.push(await verifyBucket(plan, source, target, options, buckets, now, skipped));
	}
	return {
		root: options.root,
		verified: reports.every((report) => report.mismatches.length === 0),
		buckets: reports,
		skipped,
		attachments,
	};
}

async function copyBucket(
	plan: BucketPlan,
	source: StorageMigrationSource,
	target: FilesystemStorageService,
	options: S3FilesystemMigrationOptions,
	buckets: StorageBuckets,
	now: number,
	skipped: Array<StorageMigrationSkip>,
	output: MigrationOutput,
): Promise<void> {
	let copied = 0;
	const wanted = filterObjects(source.list(plan.bucket), (object) => {
		return !skipReason(plan.bucket, object, buckets, options.uploadsTtlMs, now) && !plan.excluded.has(object.key);
	});
	await eachLimit(wanted, concurrencyOf(options), async (object) => {
		if (options.addMissing && (await target.getObjectMetadata(plan.folder, object.key)) !== null) return;
		const placed = await retrySource(plan.bucket, object.key, async (): Promise<StorageMigrationSkipReason | null> => {
			const read = await readSource(source, plan.bucket, object.key);
			if (read === null) return 'missing-at-source';
			const contentType =
				read.contentType === 'application/octet-stream' && inferContentType(object.key) === null
					? undefined
					: read.contentType;
			try {
				await target.importObject({
					bucket: plan.folder,
					key: object.key,
					body: read.body,
					...(contentType ? {contentType} : {}),
					...((read.lastModified ?? object.lastModified)
						? {lastModified: read.lastModified ?? object.lastModified}
						: {}),
				});
				return null;
			} catch (error) {
				const failed = read.body.errored;
				read.body.destroy();
				if (failed) throw new SourceFault(failed);
				if (!PLACEMENT_ERROR_CODES.has((error as NodeJS.ErrnoException).code ?? '')) throw error;
				return 'object-and-prefix';
			}
		});
		if (placed !== null) {
			excludeObject(plan, object, placed, skipped);
			return;
		}
		copied += 1;
		plan.copied = copied;
		if (copied % PROGRESS_EVERY === 0) {
			output.info(`${plan.bucket}: copied ${copied} of ${plan.objects}`);
		}
	});
}

async function* filterObjects(
	objects: AsyncIterable<SourceObject>,
	keep: (object: SourceObject) => boolean,
): AsyncIterable<SourceObject> {
	for await (const object of objects) {
		if (keep(object)) yield object;
	}
}

async function verifyBucket(
	plan: BucketPlan,
	source: StorageMigrationSource,
	target: FilesystemStorageService,
	options: S3FilesystemMigrationOptions,
	buckets: StorageBuckets,
	now: number,
	skipped: Array<StorageMigrationSkip>,
): Promise<StorageMigrationBucketReport> {
	const mismatches: Array<string> = [];
	await eachLimit([...plan.samples], concurrencyOf(options), async (key) => {
		const expected = await retrySource(plan.bucket, key, async () => {
			const read = await readSource(source, plan.bucket, key);
			return read === null ? null : await fromSource(sha256Of(read.body));
		});
		if (expected === null) {
			const meta = await target.getObjectMetadata(plan.folder, key);
			if (meta === null) {
				excludeObject(plan, {key, size: plan.sampleSizes.get(key) ?? 0}, 'missing-at-source', skipped);
			} else {
				plan.samples = plan.samples.filter((sample) => sample !== key);
			}
			return;
		}
		let actual: string;
		try {
			actual = await target.computeObjectSha256(plan.folder, key);
		} catch (error) {
			mismatches.push(`${key}: ${error instanceof Error ? error.message : String(error)}`);
			return;
		}
		if (actual !== expected) mismatches.push(`${key}: sha256 differs`);
	});
	mismatches.sort();
	if (options.addMissing) {
		mismatches.push(...(await compareKeys(plan, source, target, options, buckets, now, skipped)));
	} else {
		const stored = await countFiles(path.join(target.root, plan.folder), concurrencyOf(options));
		if (stored.objects !== plan.objects || stored.bytes !== plan.bytes) {
			const details = await compareKeys(plan, source, target, options, buckets, now, skipped);
			if (stored.objects !== plan.objects) {
				mismatches.push(`${plan.objects} objects in the object store, ${stored.objects} files in the folder`);
			}
			if (stored.bytes !== plan.bytes) {
				mismatches.push(`${plan.bytes} bytes in the object store, ${stored.bytes} bytes in the folder`);
			}
			mismatches.push(...details);
		}
	}
	return {
		bucket: plan.bucket,
		folder: plan.folder,
		objects: plan.objects,
		bytes: plan.bytes,
		mappedNames: plan.mappedNames,
		sampled: plan.samples.length,
		copied: plan.copied,
		missingAtSource: plan.missingAtSource,
		mismatches,
	};
}

async function compareKeys(
	plan: BucketPlan,
	source: StorageMigrationSource,
	target: FilesystemStorageService,
	options: S3FilesystemMigrationOptions,
	buckets: StorageBuckets,
	now: number,
	skipped: Array<StorageMigrationSkip>,
): Promise<Array<string>> {
	const mismatches: Array<string> = [];
	let missing = 0;
	const listed = filterObjects(source.list(plan.bucket), (object) => {
		return !skipReason(plan.bucket, object, buckets, options.uploadsTtlMs, now) && !plan.excluded.has(object.key);
	});
	await eachLimit(listed, concurrencyOf(options), async (object) => {
		const meta = await target.getObjectMetadata(plan.folder, object.key);
		if (meta === null) {
			if (await goneAtSource(source, plan.bucket, object.key)) {
				excludeObject(plan, object, 'missing-at-source', skipped);
				return;
			}
			missing += 1;
			if (missing <= 5) mismatches.push(`${object.key}: not in the folder`);
		} else if (meta.contentLength !== object.size) {
			mismatches.push(`${object.key}: ${object.size} bytes in the object store, ${meta.contentLength} in the folder`);
		}
	});
	if (missing > 5) mismatches.push(`${missing - 5} more objects are not in the folder`);
	return mismatches;
}

async function goneAtSource(source: StorageMigrationSource, bucket: string, key: string): Promise<boolean> {
	return await retrySource(bucket, key, async () => {
		const read = await readSource(source, bucket, key);
		if (read === null) return true;
		read.body.destroy();
		return false;
	});
}

export async function runS3FilesystemMigration(
	options: S3FilesystemMigrationOptions,
	output: MigrationOutput,
): Promise<S3FilesystemMigrationReport> {
	const client = new S3Client({
		endpoint: Config.s3.endpoint,
		region: Config.s3.region,
		forcePathStyle: Config.s3.forcePathStyle,
		credentials: {accessKeyId: Config.s3.accessKeyId, secretAccessKey: Config.s3.secretAccessKey},
		requestChecksumCalculation: 'WHEN_REQUIRED',
		responseChecksumValidation: 'WHEN_REQUIRED',
		maxAttempts: 1,
	});
	try {
		return await migrateS3ToFilesystem({
			options,
			source: s3MigrationSource(client),
			buckets: Config.s3.buckets,
			output,
		});
	} finally {
		client.destroy();
	}
}
