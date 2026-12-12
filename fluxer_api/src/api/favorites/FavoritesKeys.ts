// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import type {FavoriteItemID, UserID} from '@app/api/BrandedTypes';
import {createFavoriteItemID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {favoriteDedupeKeys, normalizeFavoriteUrl} from '@fluxer/schema/src/domains/favorites/FavoriteDedupeKeys';
import {createSnowflakeFromTimestamp, snowflakeToDate, TIMESTAMP_SHIFT} from '@fluxer/snowflake/src/Snowflake';
import {
	attachmentStorageKeyFromUrl,
	stripAttachmentSignature,
} from '@pkgs/media_proxy_utils/src/AttachmentUrlSignature';

const BUCKET_MS = 30 * 24 * 60 * 60 * 1000;
const LOW_BITS_MASK = (1n << TIMESTAMP_SHIFT) - 1n;

export function compareBigInt(a: bigint, b: bigint): number {
	if (a === b) return 0;
	return a < b ? -1 : 1;
}

export function bucketForItemId(itemId: bigint): number {
	return Math.floor(snowflakeToDate(itemId).getTime() / BUCKET_MS);
}

function itemIdAt(timestampMs: number, seed: string): FavoriteItemID {
	const base = createSnowflakeFromTimestamp(timestampMs);
	const digest = createHash('sha256').update(seed).digest();
	const low = digest.readBigUInt64BE(0) & LOW_BITS_MASK;
	return createFavoriteItemID((base & ~LOW_BITS_MASK) | low);
}

export function legacyGifItemId(userId: UserID, blobWrittenAtMs: number, index: number, count: number, url: string) {
	return itemIdAt(blobWrittenAtMs - (count - index), `${userId}:${url}`);
}

function stripOwnSignature(url: string): string {
	return attachmentStorageKeyFromUrl(url, Config.endpoints.media) !== null ? stripAttachmentSignature(url) : url;
}

export function normalizeMediaUrl(url: string): string {
	return normalizeFavoriteUrl(url, stripOwnSignature);
}

function attachmentIdFromOwnUrl(url: string): bigint | null {
	const key = attachmentStorageKeyFromUrl(url, Config.endpoints.media);
	return key === null ? null : attachmentIdFromStorageKey(key);
}

export function attachmentIdFromStorageKey(key: string): bigint | null {
	const segments = key.split('/');
	if (segments.length !== 4 || segments[0] !== 'attachments' || !/^\d{1,20}$/.test(segments[2]!)) return null;
	return BigInt(segments[2]!);
}

export function sourceAttachmentId(row: {source_url: string | null}): bigint | null {
	return row.source_url ? attachmentIdFromOwnUrl(row.source_url) : null;
}

export function keysForSource(input: {
	provider?: string | null;
	slug?: string | null;
	urls?: ReadonlyArray<string | null | undefined>;
	attachmentId?: bigint | null;
	contentHash?: string | null;
}): Array<string> {
	const urls = (input.urls ?? []).filter((url): url is string => !!url);
	return favoriteDedupeKeys(
		{
			provider: input.provider,
			slug: input.slug,
			attachmentIds: [input.attachmentId, ...urls.map(attachmentIdFromOwnUrl)],
			urls,
			contentHash: input.contentHash,
		},
		stripOwnSignature,
	);
}

export function slugWords(slug: string | null | undefined): Array<string> {
	if (!slug) return [];
	const parts = slug.split(/[-_\s]+/).filter((part) => part.length > 0);
	if (parts.length > 1 && /^[A-Za-z0-9]{5,}$/.test(parts.at(-1)!) && /\d|[A-Z]/.test(parts.at(-1)!)) parts.pop();
	return parts.map((part) => part.toLowerCase());
}

export function filenameWords(filename: string | null | undefined): Array<string> {
	if (!filename) return [];
	const base = filename.replace(/\.[A-Za-z0-9]{1,5}$/, '');
	return base
		.split(/[-_.\s]+/)
		.map((part) => part.toLowerCase())
		.filter((part) => part.length > 1 && !/^\d+$/.test(part));
}

export function nameFromFilename(filename: string | null | undefined): string | null {
	const words = filenameWords(filename);
	if (words.length === 0) return null;
	const name = words.join(' ').slice(0, 100);
	return name.charAt(0).toLocaleUpperCase() + name.slice(1);
}

export function filenameFromUrl(url: string): string | null {
	try {
		const segment = new URL(url).pathname.split('/').pop();
		return segment ? decodeURIComponent(segment) || null : null;
	} catch {
		return null;
	}
}
