// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomBytes} from 'node:crypto';
import {Readable} from 'node:stream';
import {parseArgs} from 'node:util';
import {Config} from '@app/api/Config';
import {mapKey, type StorageBuckets} from '@app/api/infrastructure/FilesystemStorageLayout';
import {FilesystemStorageService} from '@app/api/infrastructure/FilesystemStorageService';
import {type MigrationOutput, MigrationUsageError, positiveInteger} from '@app/api/migrate/MigrationCli';
import {
	DeleteObjectCommand,
	DeleteObjectsCommand,
	GetObjectCommand,
	HeadObjectCommand,
	ListObjectsV2Command,
	PutObjectCommand,
	S3Client,
	S3ServiceException,
} from '@aws-sdk/client-s3';
import {Upload} from '@aws-sdk/lib-storage';
import {parseUploadsTtlMs} from '@fluxer/config/src/ConfigLoader';

const SAMPLE_PERCENT = 1;
const SAMPLE_MIN = 200;
const COPY_CONCURRENCY = 8;
const PROGRESS_EVERY = 1000;
const PART_BYTES = 8 * 1024 * 1024;
const DELETE_BATCH = 1000;
const LONG_PROBE_BYTES = 300;
export const ATTACHMENT_SAMPLE = 50;
const ATTACHMENTS_PREFIX = 'attachments/';
const MISSING_ERRORS = new Set(['NotFound', 'NoSuchKey', 'NoSuchBucket']);

export interface FilesystemS3MigrationOptions {
	root: string;
	folders: Partial<StorageBuckets>;
	check: boolean;
	addMissing: boolean;
	samplePercent: number;
	sampleMin: number;
	uploadsTtlMs: number | null;
}

interface BucketReport {
	bucket: string;
	target: string;
	objects: number;
	bytes: number;
	copied: number;
	mappedNames: number;
	sampled: number;
	mismatches: Array<string>;
}

interface Skip {
	bucket: string;
	key: string;
	reason: 'expired-upload';
}

export interface FilesystemS3MigrationReport {
	root: string;
	verified: boolean;
	buckets: Array<BucketReport>;
	skipped: Array<Skip>;
	attachments: Array<string>;
}

export interface S3EmptyReport {
	buckets: Array<{bucket: string; deleted: number}>;
}

export const FILES_TO_S3_USAGE = `usage: MigrateEntrypoint storage-to-s3 --root <dir> [--folders <kind=folder,...>] [--check] [--add-missing] [--sample-percent <n>] [--sample-min <n>]

  --root            the folder that holds the files
  --folders         the folder of each kind of file when it differs from its bucket, such as cdn=fluxer,uploads=fluxer-uploads
  --check           check the object store and count the files without copying
  --add-missing     copy only the files the object store doesn't have yet, into buckets that may hold objects
  --sample-percent  share of objects whose sha256 is compared, ${SAMPLE_PERCENT} by default
  --sample-min      least number of objects per bucket whose sha256 is compared, ${SAMPLE_MIN} by default

  The files go to the object store and buckets in FLUXER_S3_*. The buckets must exist,
  and without --add-missing they must be empty.

usage: MigrateEntrypoint storage-empty-s3

  Deletes every object in the buckets in FLUXER_S3_BUCKET_*.`;

const BUCKET_KINDS = ['cdn', 'uploads', 'reports', 'harvests'] as const;

export function parseFolders(value: string | undefined): Partial<StorageBuckets> {
	const out: Partial<StorageBuckets> = {};
	if (value === undefined || value.trim() === '') return out;
	for (const part of value.split(',')) {
		const [kind, folder, extra] = part.split('=').map((item) => item.trim());
		if (!BUCKET_KINDS.includes(kind as (typeof BUCKET_KINDS)[number]) || !folder || extra !== undefined) {
			throw new MigrationUsageError(`--folders takes kind=folder pairs for ${BUCKET_KINDS.join(', ')}, not ${part}`);
		}
		out[kind as (typeof BUCKET_KINDS)[number]] = folder;
	}
	return out;
}

export function withFolders(buckets: StorageBuckets, folders: Partial<StorageBuckets>): StorageBuckets {
	return {...buckets, ...folders};
}

function storageArgs(args: ReadonlyArray<string>) {
	return parseArgs({
		args: [...args],
		strict: true,
		allowPositionals: false,
		options: {
			root: {type: 'string'},
			folders: {type: 'string'},
			check: {type: 'boolean'},
			'add-missing': {type: 'boolean'},
			'sample-percent': {type: 'string'},
			'sample-min': {type: 'string'},
		},
	});
}

export function parseFilesystemS3Args(
	args: ReadonlyArray<string>,
	env: Readonly<Record<string, string | undefined>>,
): FilesystemS3MigrationOptions {
	let parsed: ReturnType<typeof storageArgs>;
	try {
		parsed = storageArgs(args);
	} catch (error) {
		throw new MigrationUsageError(error instanceof Error ? error.message : String(error));
	}
	const {values} = parsed;
	const root = values.root ?? '';
	if (!root.startsWith('/')) {
		throw new MigrationUsageError('--root must be an absolute path');
	}
	const samplePercent = positiveInteger('sample-percent', values['sample-percent'], SAMPLE_PERCENT);
	if (samplePercent > 100) {
		throw new MigrationUsageError('--sample-percent must be at most 100');
	}
	let uploadsTtlMs: number | null;
	try {
		uploadsTtlMs = parseUploadsTtlMs(env.FLUXER_STORAGE_UPLOADS_TTL || env.FLUXER_SEAWEEDFS_UPLOADS_TTL || '1d');
	} catch (error) {
		throw new MigrationUsageError(error instanceof Error ? error.message : String(error));
	}
	return {
		root,
		folders: parseFolders(values.folders),
		check: values.check ?? false,
		addMissing: values['add-missing'] ?? false,
		samplePercent,
		sampleMin: positiveInteger('sample-min', values['sample-min'], SAMPLE_MIN),
		uploadsTtlMs,
	};
}

export interface S3MigrationTarget {
	hasBucket(bucket: string): Promise<boolean>;
	isEmpty(bucket: string): Promise<boolean>;
	probe(bucket: string, longName: boolean): Promise<void>;
	sizes(bucket: string): Promise<Map<string, number>>;
	has(bucket: string, key: string): Promise<boolean>;
	put(bucket: string, key: string, body: Readable, size: number, contentType: string): Promise<void>;
	sha256(bucket: string, key: string): Promise<string>;
	empty(bucket: string): Promise<number>;
}

function isMissing(error: unknown): boolean {
	return (
		error instanceof S3ServiceException && (MISSING_ERRORS.has(error.name) || error.$metadata?.httpStatusCode === 404)
	);
}

export function s3MigrationTarget(client: S3Client): S3MigrationTarget {
	const list = async function* (bucket: string, maxKeys?: number) {
		let token: string | undefined;
		do {
			const page = await client.send(
				new ListObjectsV2Command({Bucket: bucket, ContinuationToken: token, ...(maxKeys ? {MaxKeys: maxKeys} : {})}),
			);
			for (const object of page.Contents ?? []) {
				if (object.Key !== undefined) yield {key: object.Key, size: object.Size ?? 0};
			}
			if (maxKeys) return;
			if (page.IsTruncated && !page.NextContinuationToken) {
				throw new Error(`The object listing of ${bucket} was cut short without a continuation token`);
			}
			token = page.IsTruncated ? page.NextContinuationToken : undefined;
		} while (token);
	};
	return {
		async hasBucket(bucket) {
			try {
				await client.send(new ListObjectsV2Command({Bucket: bucket, MaxKeys: 1}));
				return true;
			} catch (error) {
				if (error instanceof Error && error.name === 'NoSuchBucket') return false;
				throw error;
			}
		},
		async isEmpty(bucket) {
			for await (const _ of list(bucket, 1)) return false;
			return true;
		},
		async probe(bucket, longName) {
			const key = `.fluxer-migrate-probe-${randomBytes(8).toString('hex')}${longName ? `/${'n'.repeat(LONG_PROBE_BYTES)}` : ''}`;
			await client.send(new PutObjectCommand({Bucket: bucket, Key: key, Body: Buffer.alloc(0)}));
			await client.send(new DeleteObjectCommand({Bucket: bucket, Key: key}));
		},
		async sizes(bucket) {
			const out = new Map<string, number>();
			for await (const object of list(bucket)) out.set(object.key, object.size);
			return out;
		},
		async has(bucket, key) {
			try {
				await client.send(new HeadObjectCommand({Bucket: bucket, Key: key}));
				return true;
			} catch (error) {
				if (isMissing(error)) return false;
				throw error;
			}
		},
		async put(bucket, key, body, size, contentType) {
			if (size <= PART_BYTES) {
				const chunks: Array<Buffer> = [];
				for await (const chunk of body) chunks.push(chunk as Buffer);
				await client.send(
					new PutObjectCommand({
						Bucket: bucket,
						Key: key,
						Body: Buffer.concat(chunks),
						ContentLength: size,
						ContentType: contentType,
					}),
				);
				return;
			}
			const upload = new Upload({
				client,
				params: {Bucket: bucket, Key: key, Body: body, ContentType: contentType},
				partSize: PART_BYTES,
				queueSize: 1,
				leavePartsOnError: false,
			});
			await upload.done();
		},
		async sha256(bucket, key) {
			const out = await client.send(new GetObjectCommand({Bucket: bucket, Key: key}));
			if (!(out.Body instanceof Readable)) {
				throw new Error(`Reading ${bucket}/${key} did not return a stream`);
			}
			const hash = createHash('sha256');
			for await (const chunk of out.Body) hash.update(chunk as Buffer);
			return hash.digest('hex');
		},
		async empty(bucket) {
			let deleted = 0;
			for (;;) {
				const page = await client.send(new ListObjectsV2Command({Bucket: bucket, MaxKeys: DELETE_BATCH}));
				const keys = (page.Contents ?? []).flatMap((object) => (object.Key === undefined ? [] : [{Key: object.Key}]));
				if (keys.length === 0) return deleted;
				const out = await client.send(new DeleteObjectsCommand({Bucket: bucket, Delete: {Objects: keys, Quiet: true}}));
				if (out.Errors && out.Errors.length > 0) {
					const first = out.Errors[0]!;
					throw new Error(`Deleting ${bucket}/${first.Key} failed: ${first.Code ?? ''} ${first.Message ?? ''}`.trim());
				}
				deleted += keys.length;
			}
		},
	};
}

function inSample(key: string, percent: number): boolean {
	return createHash('sha256').update(key).digest().readUInt16BE(0) % 100 < percent;
}

async function pool<T>(items: ReadonlyArray<T>, size: number, task: (item: T) => Promise<void>): Promise<void> {
	let next = 0;
	const run = async () => {
		while (next < items.length) {
			const item = items[next++]!;
			await task(item);
		}
	};
	await Promise.all(Array.from({length: Math.min(size, items.length)}, run));
}

function bucketPairs(source: StorageBuckets, target: StorageBuckets): Array<[string, string]> {
	return BUCKET_KINDS.map((kind) => [source[kind], target[kind]]);
}

export function pickAttachments(keys: Iterable<string>, limit: number): Array<string> {
	const mapped: Array<string> = [];
	const plain: Array<string> = [];
	for (const key of keys) {
		if (!key.startsWith(ATTACHMENTS_PREFIX)) continue;
		(mapKey(key).mapped || key !== encodeURI(key) ? mapped : plain).push(key);
	}
	for (let i = plain.length - 1; i > 0; i--) {
		const j = Math.floor(Math.random() * (i + 1));
		[plain[i], plain[j]] = [plain[j]!, plain[i]!];
	}
	return [...mapped.slice(0, limit), ...plain].slice(0, limit);
}

export async function migrateFilesystemToS3(params: {
	options: FilesystemS3MigrationOptions;
	source: FilesystemStorageService;
	sourceBuckets: StorageBuckets;
	target: S3MigrationTarget;
	targetBuckets: StorageBuckets;
	output: MigrationOutput;
	now?: number;
}): Promise<FilesystemS3MigrationReport> {
	const {options, source, sourceBuckets, target, targetBuckets, output} = params;
	const now = params.now ?? Date.now();
	const pairs = bucketPairs(sourceBuckets, targetBuckets);
	const targets = new Set<string>();
	for (const [, bucket] of pairs) {
		if (targets.has(bucket)) {
			throw new Error(
				`Two kinds of files would both go into the bucket ${bucket}. Give each FLUXER_S3_BUCKET_* its own bucket`,
			);
		}
		targets.add(bucket);
		if (!(await target.hasBucket(bucket))) {
			throw new Error(`The object store has no bucket ${bucket}. Create it, then try again`);
		}
		if (!options.addMissing && !(await target.isEmpty(bucket))) {
			throw new Error(`The bucket ${bucket} already holds objects. Move the files into empty buckets`);
		}
	}
	const skipped: Array<Skip> = [];
	const plans: Array<{
		bucket: string;
		target: string;
		objects: Array<{key: string; size: number}>;
		bytes: number;
		samples: Set<string>;
		mappedNames: number;
	}> = [];
	let attachments: Array<string> = [];
	for (const [bucket, into] of pairs) {
		const listed = await source.listObjects({bucket, prefix: ''});
		const objects: Array<{key: string; size: number}> = [];
		const samples = new Set<string>();
		let bytes = 0;
		let mappedNames = 0;
		for (const object of listed) {
			if (
				bucket === sourceBuckets.uploads &&
				options.uploadsTtlMs !== null &&
				object.lastModified !== undefined &&
				now - object.lastModified.getTime() > options.uploadsTtlMs
			) {
				skipped.push({bucket, key: object.key, reason: 'expired-upload'});
				continue;
			}
			const meta = await source.getObjectMetadata(bucket, object.key);
			if (!meta) continue;
			objects.push({key: object.key, size: meta.contentLength});
			bytes += meta.contentLength;
			const mapped = mapKey(object.key).mapped;
			if (mapped) mappedNames += 1;
			if (mapped || samples.size < options.sampleMin || inSample(object.key, options.samplePercent)) {
				samples.add(object.key);
			}
		}
		if (bucket === sourceBuckets.cdn) {
			attachments = pickAttachments(
				objects.map((object) => object.key),
				ATTACHMENT_SAMPLE,
			);
		}
		plans.push({bucket, target: into, objects, bytes, samples, mappedNames});
		output.info(`${bucket}: ${objects.length} files, ${bytes} bytes`);
	}
	if (options.check) {
		for (const plan of plans) {
			await target.probe(plan.target, false);
			if (plan.mappedNames === 0) continue;
			try {
				await target.probe(plan.target, true);
			} catch (error) {
				throw new Error(
					`The object store refuses keys with a part longer than 255 bytes, and ${plan.mappedNames} files in ${plan.bucket} have one. Raise its limit for key names, then try again (${error instanceof Error ? error.message : String(error)})`,
				);
			}
		}
		return {
			root: options.root,
			verified: true,
			buckets: plans.map((plan) => ({
				bucket: plan.bucket,
				target: plan.target,
				objects: plan.objects.length,
				bytes: plan.bytes,
				copied: 0,
				mappedNames: plan.mappedNames,
				sampled: 0,
				mismatches: [],
			})),
			skipped,
			attachments,
		};
	}
	const reports: Array<BucketReport> = [];
	for (const plan of plans) {
		let copied = 0;
		await pool(plan.objects, COPY_CONCURRENCY, async (object) => {
			if (options.addMissing && (await target.has(plan.target, object.key))) return;
			const read = await source.streamObject({bucket: plan.bucket, key: object.key});
			if (!read) throw new Error(`${plan.bucket}/${object.key} disappeared during the copy`);
			try {
				await target.put(
					plan.target,
					object.key,
					read.body,
					read.contentLength,
					read.contentType ?? 'application/octet-stream',
				);
			} finally {
				read.body.destroy();
			}
			copied += 1;
			if (copied % PROGRESS_EVERY === 0) output.info(`${plan.bucket}: copied ${copied} of ${plan.objects.length}`);
		});
		const mismatches: Array<string> = [];
		const stored = await target.sizes(plan.target);
		let missing = 0;
		for (const object of plan.objects) {
			const size = stored.get(object.key);
			if (size === undefined) {
				missing += 1;
				if (missing <= 5) mismatches.push(`${object.key}: not in the object store`);
			} else if (size !== object.size) {
				mismatches.push(`${object.key}: ${object.size} bytes in the folder, ${size} in the object store`);
			}
		}
		if (missing > 5) mismatches.push(`${missing - 5} more files are not in the object store`);
		if (!options.addMissing) {
			const storedBytes = [...stored.values()].reduce((sum, size) => sum + size, 0);
			if (stored.size !== plan.objects.length) {
				mismatches.push(`${plan.objects.length} files in the folder, ${stored.size} objects in the object store`);
			}
			if (storedBytes !== plan.bytes) {
				mismatches.push(`${plan.bytes} bytes in the folder, ${storedBytes} bytes in the object store`);
			}
		}
		for (const key of plan.samples) {
			const [expected, actual] = await Promise.all([
				source.computeObjectSha256(plan.bucket, key),
				target.sha256(plan.target, key).catch((error: unknown) => String(error)),
			]);
			if (expected !== actual) mismatches.push(`${key}: sha256 differs`);
		}
		reports.push({
			bucket: plan.bucket,
			target: plan.target,
			objects: plan.objects.length,
			bytes: plan.bytes,
			copied,
			mappedNames: plan.mappedNames,
			sampled: plan.samples.size,
			mismatches,
		});
	}
	return {
		root: options.root,
		verified: reports.every((report) => report.mismatches.length === 0),
		buckets: reports,
		skipped,
		attachments,
	};
}

function s3Client(): S3Client {
	return new S3Client({
		endpoint: Config.s3.endpoint,
		region: Config.s3.region,
		forcePathStyle: Config.s3.forcePathStyle,
		credentials: {accessKeyId: Config.s3.accessKeyId, secretAccessKey: Config.s3.secretAccessKey},
		requestChecksumCalculation: 'WHEN_REQUIRED',
		responseChecksumValidation: 'WHEN_REQUIRED',
		maxAttempts: 3,
	});
}

export async function runFilesystemS3Migration(
	options: FilesystemS3MigrationOptions,
	output: MigrationOutput,
): Promise<FilesystemS3MigrationReport> {
	const client = s3Client();
	const folders = withFolders(Config.s3.buckets, options.folders);
	try {
		return await migrateFilesystemToS3({
			options,
			source: new FilesystemStorageService({root: options.root, buckets: folders, readOnly: true}),
			sourceBuckets: folders,
			target: s3MigrationTarget(client),
			targetBuckets: Config.s3.buckets,
			output,
		});
	} finally {
		client.destroy();
	}
}

export async function runS3Empty(output: MigrationOutput): Promise<S3EmptyReport> {
	const client = s3Client();
	try {
		const store = s3MigrationTarget(client);
		const buckets: S3EmptyReport['buckets'] = [];
		for (const bucket of new Set(Object.values(Config.s3.buckets))) {
			if (!(await store.hasBucket(bucket))) continue;
			const deleted = await store.empty(bucket);
			output.info(`${bucket}: deleted ${deleted} objects`);
			buckets.push({bucket, deleted});
		}
		return {buckets};
	} finally {
		client.destroy();
	}
}
