// SPDX-License-Identifier: AGPL-3.0-or-later

export const MEDIA_PROXY_METADATA_REQUEST_VERSION = 2 as const;

export type MediaProxyNsfwMode = 'block' | 'flag' | 'allow';

export function mediaProxyMetadataPolicy(nsfw: MediaProxyNsfwMode): MediaProxyMetadataPolicy {
	return {
		version: MEDIA_PROXY_METADATA_REQUEST_VERSION,
		nsfw,
	};
}

interface MediaProxyMetadataPolicy {
	version?: typeof MEDIA_PROXY_METADATA_REQUEST_VERSION;
	nsfw: MediaProxyNsfwMode;
}

type MediaProxyMetadataExternalRequest = {
	type: 'external';
	url: string;
	with_base64?: boolean;
} & MediaProxyMetadataPolicy;
export type MediaProxyMetadataUploadRequest = {
	type: 'upload';
	upload_filename: string;
	filename?: string;
} & MediaProxyMetadataPolicy;
type MediaProxyMetadataBase64Request = {
	type: 'base64';
	base64: string;
} & MediaProxyMetadataPolicy;
type MediaProxyMetadataS3Request = {
	type: 's3';
	bucket: string;
	key: string;
	with_base64?: boolean;
} & MediaProxyMetadataPolicy;
export type MediaProxyMetadataRequest =
	| MediaProxyMetadataExternalRequest
	| MediaProxyMetadataUploadRequest
	| MediaProxyMetadataBase64Request
	| MediaProxyMetadataS3Request;

export interface MediaProxyMetadataOptions {
	sizeBytes?: number;
}

export interface MediaProxyMetadataResponse {
	format: string;
	content_type: string;
	content_hash: string;
	size: number;
	width?: number | null;
	height?: number | null;
	duration?: number;
	placeholder?: string;
	base64?: string;
	animated?: boolean;
	nsfw: boolean;
	nsfw_probability?: number;
}

export interface MediaProxySniffResponse {
	content_type: string | null;
}

export interface MediaProxyStorageObject {
	bucket: string;
	key: string;
}

export interface MediaProxyStrippedObject {
	contentType: string;
	width?: number;
	height?: number;
}

export interface MediaProxyIngestedObject {
	metadata: MediaProxyMetadataResponse;
	stripped: MediaProxyStrippedObject | null;
}

export abstract class IMediaService {
	abstract getMetadata(
		request: MediaProxyMetadataRequest,
		options?: MediaProxyMetadataOptions,
	): Promise<MediaProxyMetadataResponse | null>;

	abstract getExternalMediaProxyURL(url: string): string;

	abstract sniffUpload(uploadFilename: string): Promise<MediaProxySniffResponse | null>;

	abstract stripObjectMetadata(
		source: MediaProxyStorageObject,
		contentType: string,
		outputPath: string,
	): Promise<MediaProxyStrippedObject | null>;

	abstract ingestUpload(
		request: MediaProxyMetadataUploadRequest,
		outputPath: string,
		options?: MediaProxyMetadataOptions,
	): Promise<MediaProxyIngestedObject | null>;

	abstract stripImageMetadata(image: Uint8Array): Promise<Uint8Array | null>;

	abstract getAudioDurationSeconds(base64: string): Promise<number | null>;
}
