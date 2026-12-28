// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import type {ChannelID, UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {applyUploadRelayDecision, resolveUploadRelayDecision} from '@app/api/channel/services/UploadRelay';
import {
	type IStorageService,
	isStorageErrorRecoverable,
	isStorageObjectMissing,
} from '@app/api/infrastructure/IStorageService';
import {Logger} from '@app/api/Logger';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {
	STREAM_PREVIEW_CONTENT_TYPE_E2EE,
	STREAM_PREVIEW_CONTENT_TYPE_JPEG,
	STREAM_PREVIEW_E2EE_HEADER_BYTES,
	STREAM_PREVIEW_E2EE_MAGIC,
	STREAM_PREVIEW_E2EE_MAX_BYTES,
	STREAM_PREVIEW_E2EE_TAG_BYTES,
	STREAM_PREVIEW_E2EE_VERSION,
	STREAM_PREVIEW_MAX_BYTES,
} from '@fluxer/constants/src/StreamConstants';
import {InvalidStreamThumbnailPayloadError} from '@fluxer/errors/src/domains/channel/InvalidStreamThumbnailPayloadError';
import {FileSizeTooLargeError} from '@fluxer/errors/src/domains/core/FileSizeTooLargeError';
import {PreviewMustBeJpegError} from '@fluxer/errors/src/domains/core/PreviewMustBeJpegError';
import type {StreamPreviewUploadUrlResponseSchema} from '@fluxer/schema/src/domains/channel/ChannelRequestSchemas';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import {ms, seconds} from 'itty-time';

const PREVIEW_TTL_SECONDS = seconds('1 day');
const PREVIEW_UPLOAD_URL_TTL_SECONDS = seconds('1 day');

export type StreamPreviewProtection = 'jpeg' | 'e2ee';

export interface StreamPreview {
	body: Uint8Array;
	contentType: string;
}

interface StreamPreviewMeta {
	bucket: string;
	key: string;
	updatedAt: number;
	ownerId: string;
	channelId: string;
	contentType?: string;
}

export function streamPreviewProtection(runsOnFluxerVoice: boolean, channelType: number): StreamPreviewProtection {
	return runsOnFluxerVoice && channelType !== ChannelTypes.GUILD_STAGE_VOICE ? 'e2ee' : 'jpeg';
}

function mediaType(contentType: string | undefined): string {
	return (contentType ?? '').split(';', 1)[0]?.trim().toLowerCase() ?? '';
}

function uploadProtection(allowed: StreamPreviewProtection, contentType: string | undefined): StreamPreviewProtection {
	return allowed === 'e2ee' && mediaType(contentType) === STREAM_PREVIEW_CONTENT_TYPE_E2EE ? 'e2ee' : 'jpeg';
}

function isSealedStreamPreview(buffer: Uint8Array): boolean {
	if (buffer.byteLength <= STREAM_PREVIEW_E2EE_HEADER_BYTES + STREAM_PREVIEW_E2EE_TAG_BYTES) return false;
	if (buffer.byteLength > STREAM_PREVIEW_E2EE_MAX_BYTES) return false;
	if (!STREAM_PREVIEW_E2EE_MAGIC.every((byte, index) => buffer[index] === byte)) return false;
	return buffer[STREAM_PREVIEW_E2EE_MAGIC.length] === STREAM_PREVIEW_E2EE_VERSION;
}

function isObjectTooLargeError(error: unknown): boolean {
	return error instanceof Error && error.message.startsWith('Stream exceeds maximum buffer size');
}

export class StreamPreviewService {
	constructor(
		private readonly storageService: IStorageService,
		private readonly cacheService: ICacheService,
	) {}

	private getCacheKey(streamKey: string): string {
		return `stream_preview:${streamKey}`;
	}

	private getObjectKey(streamKey: string): string {
		const safeSegment = streamKey.replace(/[^A-Za-z0-9._~-]/g, '-');
		const digest = createHash('sha256').update(streamKey).digest('hex').slice(0, 16);
		return `stream_previews/${safeSegment}-${digest}.jpg`;
	}

	private assertSealed(buffer: Uint8Array, contentType?: string) {
		if (mediaType(contentType) !== STREAM_PREVIEW_CONTENT_TYPE_E2EE) {
			throw new InvalidStreamThumbnailPayloadError();
		}
		if (buffer.byteLength > STREAM_PREVIEW_E2EE_MAX_BYTES) {
			throw new FileSizeTooLargeError();
		}
		if (!isSealedStreamPreview(buffer)) {
			throw new InvalidStreamThumbnailPayloadError();
		}
	}

	private assertJpeg(buffer: Uint8Array, contentType?: string) {
		const ct = (contentType || '').toLowerCase();
		const isJpeg = ct.includes('jpeg') || ct.includes('jpg') || this.looksLikeJpeg(buffer);
		if (!isJpeg) {
			throw new PreviewMustBeJpegError();
		}
		if (buffer.byteLength > STREAM_PREVIEW_MAX_BYTES) {
			throw new FileSizeTooLargeError();
		}
	}

	private looksLikeJpeg(buffer: Uint8Array): boolean {
		return (
			buffer.length > 3 &&
			buffer[0] === 0xff &&
			buffer[1] === 0xd8 &&
			buffer[buffer.length - 2] === 0xff &&
			buffer[buffer.length - 1] === 0xd9
		);
	}

	private normalizeUploadUrlContentType(protection: StreamPreviewProtection, contentType?: string): string {
		if (protection === 'e2ee') return STREAM_PREVIEW_CONTENT_TYPE_E2EE;
		if (!contentType) return STREAM_PREVIEW_CONTENT_TYPE_JPEG;
		const ct = contentType.toLowerCase();
		if (!ct.includes('jpeg') && !ct.includes('jpg')) {
			throw new PreviewMustBeJpegError();
		}
		return contentType;
	}

	async uploadPreview(params: {
		streamKey: string;
		channelId: ChannelID;
		userId: UserID;
		body: Uint8Array;
		contentType?: string;
		protection: StreamPreviewProtection;
	}): Promise<void> {
		const protection = uploadProtection(params.protection, params.contentType);
		if (protection === 'e2ee') {
			this.assertSealed(params.body, params.contentType);
		} else {
			this.assertJpeg(params.body, params.contentType);
		}
		const contentType = protection === 'e2ee' ? STREAM_PREVIEW_CONTENT_TYPE_E2EE : STREAM_PREVIEW_CONTENT_TYPE_JPEG;
		const bucket = Config.s3.buckets.uploads;
		const key = this.getObjectKey(params.streamKey);
		const expiresAt = new Date(Date.now() + ms('1 day'));
		try {
			await this.storageService.uploadObject({
				bucket,
				key,
				body: params.body,
				contentType,
				expiresAt,
			});
		} catch (error) {
			if (isStorageErrorRecoverable(error)) {
				Logger.warn(
					{error, streamKey: params.streamKey},
					'Stream preview upload failed due to storage error, skipping',
				);
				return;
			}
			throw error;
		}
		const meta: StreamPreviewMeta = {
			bucket,
			key,
			updatedAt: Date.now(),
			ownerId: params.userId.toString(),
			channelId: params.channelId.toString(),
			contentType,
		};
		try {
			await this.cacheService.set(this.getCacheKey(params.streamKey), meta, PREVIEW_TTL_SECONDS);
		} catch (error) {
			if (!isStorageErrorRecoverable(error)) {
				throw error;
			}
			Logger.warn({error, streamKey: params.streamKey}, 'Stream preview metadata cache write failed, skipping');
		}
	}

	async createUploadUrl(params: {
		streamKey: string;
		channelId: ChannelID;
		userId: UserID;
		contentType?: string;
		clientIp?: string | null;
		protection: StreamPreviewProtection;
	}): Promise<StreamPreviewUploadUrlResponseSchema> {
		const bucket = Config.s3.buckets.uploads;
		const key = this.getObjectKey(params.streamKey);
		const protection = uploadProtection(params.protection, params.contentType);
		const contentType = this.normalizeUploadUrlContentType(protection, params.contentType);
		const maxBytes = protection === 'e2ee' ? STREAM_PREVIEW_E2EE_MAX_BYTES : STREAM_PREVIEW_MAX_BYTES;
		const relayDecision = await resolveUploadRelayDecision(params.clientIp);
		const uploadUrl = await applyUploadRelayDecision({
			presign: () =>
				this.storageService.getPresignedUploadURL({
					bucket,
					key,
					contentType,
					expiresIn: PREVIEW_UPLOAD_URL_TTL_SECONDS,
				}),
			bucket,
			key,
			relayDecision,
			contentType,
			maxBytes,
		});
		const expiresIn = relayDecision ? relayDecision.tokenTtlSecs : PREVIEW_UPLOAD_URL_TTL_SECONDS;
		const expiresAt = new Date(Date.now() + expiresIn * 1000).toISOString();
		const meta: StreamPreviewMeta = {
			bucket,
			key,
			updatedAt: Date.now(),
			ownerId: params.userId.toString(),
			channelId: params.channelId.toString(),
			contentType: protection === 'e2ee' ? STREAM_PREVIEW_CONTENT_TYPE_E2EE : STREAM_PREVIEW_CONTENT_TYPE_JPEG,
		};
		await this.cacheService.set(this.getCacheKey(params.streamKey), meta, PREVIEW_TTL_SECONDS);
		return {
			upload_url: uploadUrl,
			method: 'PUT',
			content_type: contentType,
			expires_at: expiresAt,
			expires_in: expiresIn,
			max_bytes: maxBytes,
		};
	}

	async getPreview(streamKey: string, acceptsSealed: boolean): Promise<StreamPreview | null> {
		const cacheKey = this.getCacheKey(streamKey);
		const meta = await this.cacheService.get<StreamPreviewMeta>(cacheKey);
		if (!meta) return null;
		const sealed = mediaType(meta.contentType) === STREAM_PREVIEW_CONTENT_TYPE_E2EE;
		if (sealed && !acceptsSealed) return null;
		try {
			if (!sealed) {
				const body = await this.storageService.readObject(meta.bucket, meta.key, STREAM_PREVIEW_MAX_BYTES);
				return {body, contentType: STREAM_PREVIEW_CONTENT_TYPE_JPEG};
			}
			const body = await this.storageService.readObject(meta.bucket, meta.key, STREAM_PREVIEW_E2EE_MAX_BYTES);
			if (!isSealedStreamPreview(body)) {
				Logger.warn(
					{streamKey},
					'Stream preview of an end-to-end encrypted stream is not sealed, returning no preview',
				);
				return null;
			}
			return {body, contentType: STREAM_PREVIEW_CONTENT_TYPE_E2EE};
		} catch (error) {
			if (isStorageObjectMissing(error)) {
				return null;
			}
			if (isObjectTooLargeError(error)) {
				Logger.warn({error, streamKey}, 'Stream preview object exceeded maximum size, returning no preview');
				return null;
			}
			if (isStorageErrorRecoverable(error)) {
				Logger.warn({error, streamKey}, 'Stream preview read failed due to storage error, returning no preview');
				return null;
			}
			throw error;
		}
	}

	async deletePreview(streamKey: string): Promise<void> {
		const cacheKey = this.getCacheKey(streamKey);
		const meta = await this.cacheService.get<StreamPreviewMeta>(cacheKey);
		await this.cacheService.delete(cacheKey);
		if (!meta) return;
		try {
			await this.storageService.deleteObject(meta.bucket, meta.key);
		} catch (error) {
			if (isStorageObjectMissing(error)) {
				return;
			}
			if (isStorageErrorRecoverable(error)) {
				Logger.warn({error, streamKey}, 'Stream preview delete failed due to storage error after cache removal');
				return;
			}
			throw error;
		}
	}
}
