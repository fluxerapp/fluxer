// SPDX-License-Identifier: AGPL-3.0-or-later

import {makePublicAttachmentUrl, publicAttachmentUrl} from '@app/api/attachment/AttachmentPublicUrl';
import {type AttachmentID, createAttachmentID, userIdToChannelId} from '@app/api/BrandedTypes';
import {makeAttachmentCdnKey} from '@app/api/channel/services/message/MessageHelpers';
import type {FavoriteItemRow} from '@app/api/database/types/FavoritesTypes';
import {sourceAttachmentId} from '@app/api/favorites/FavoritesKeys';
import type {
	FavoriteItemResponse,
	FavoriteItemStatus,
	FavoriteKind,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {GifMediaFormat} from '@fluxer/schema/src/domains/gif/GifSchemas';
import type {FavoriteMemeResponse} from '@fluxer/schema/src/domains/meme/MemeSchemas';

export const FavoritesSurface = {
	MEMES: 1,
	GIFS: 2,
} as const;

type FavoriteSourceType = 'attachment' | 'embed' | 'provider' | 'url' | 'upload';

export function hasSurface(row: Pick<FavoriteItemRow, 'surfaces'>, surface: number): boolean {
	return (row.surfaces & surface) !== 0;
}

export function kindFor(input: {
	contentType: string | null | undefined;
	isGifv: boolean | null | undefined;
	provider: string | null | undefined;
	current?: string | null;
}): FavoriteKind {
	if (input.current === 'sticker' || input.current === 'link') return input.current;
	const contentType = input.contentType?.toLowerCase() ?? '';
	if (input.provider || input.isGifv || contentType === 'image/gif') return 'gif';
	if (contentType.startsWith('video/')) return 'video';
	if (contentType.startsWith('audio/')) return 'audio';
	return 'image';
}

export function parseMediaFormats(raw: string | null | undefined): Record<string, GifMediaFormat> | null {
	if (!raw) return null;
	try {
		const parsed = JSON.parse(raw) as unknown;
		if (parsed === null || typeof parsed !== 'object' || Array.isArray(parsed)) return null;
		const formats: Record<string, GifMediaFormat> = {};
		for (const [key, value] of Object.entries(parsed as Record<string, unknown>)) {
			const format = value as Partial<GifMediaFormat> | null;
			if (!format || typeof format.src !== 'string' || typeof format.proxy_src !== 'string') continue;
			formats[key] = {
				src: format.src,
				proxy_src: format.proxy_src,
				width: Number(format.width) || 0,
				height: Number(format.height) || 0,
			};
		}
		return Object.keys(formats).length > 0 ? formats : null;
	} catch {
		return null;
	}
}

export function hasStoredFile(row: Pick<FavoriteItemRow, 'stored_attachment_id' | 'stored_filename'>): boolean {
	return row.stored_attachment_id !== null && !!row.stored_filename;
}

export function referencedAttachmentId(row: FavoriteItemRow): AttachmentID | null {
	if (row.kind === 'link' || hasStoredFile(row)) return null;
	const attachmentId = sourceAttachmentId(row);
	return attachmentId === null ? null : createAttachmentID(attachmentId);
}

export function storedFileKey(row: FavoriteItemRow): string | null {
	if (!hasStoredFile(row)) return null;
	return makeAttachmentCdnKey(userIdToChannelId(row.user_id), row.stored_attachment_id!, row.stored_filename!);
}

function storedFileUrl(row: FavoriteItemRow): string | null {
	if (!hasStoredFile(row)) return null;
	return makePublicAttachmentUrl(userIdToChannelId(row.user_id), row.stored_attachment_id!, row.stored_filename!);
}

function sourceUrl(row: FavoriteItemRow): string {
	return row.source_url ? publicAttachmentUrl(row.source_url) : '';
}

function itemUrl(row: FavoriteItemRow): string {
	return storedFileUrl(row) ?? sourceUrl(row);
}

function sendAs(row: FavoriteItemRow): 'attachment' | 'link' {
	if (row.kind === 'link' || row.kind === 'sticker') return 'link';
	if (row.provider && row.provider_slug) return 'link';
	if (hasStoredFile(row)) return 'attachment';
	return row.source_type === 'attachment' ? 'attachment' : 'link';
}

export function isGifvItem(row: Pick<FavoriteItemRow, 'is_gifv' | 'kind'>): boolean {
	return row.is_gifv === true || row.kind === 'gif';
}

function proxyUrl(row: FavoriteItemRow): string | null {
	if (row.proxy_url) return publicAttachmentUrl(row.proxy_url);
	return storedFileUrl(row);
}

function itemSize(row: FavoriteItemRow): number {
	const size = row.stored_size ?? row.size ?? 0n;
	return Number(size > BigInt(Number.MAX_SAFE_INTEGER) ? BigInt(Number.MAX_SAFE_INTEGER) : size);
}

export function mapFavoriteItemToResponse(row: FavoriteItemRow): FavoriteItemResponse {
	return {
		id: row.item_id.toString(),
		kind: row.kind as FavoriteKind,
		name: row.name,
		alt_text: row.alt_text ?? null,
		tags: row.tags ?? [],
		url: itemUrl(row),
		proxy_url: proxyUrl(row),
		width: row.width ?? null,
		height: row.height ?? null,
		duration: row.duration ?? null,
		content_type: row.content_type ?? null,
		content_hash: row.content_hash ?? null,
		placeholder: row.placeholder ?? null,
		nsfw: row.nsfw === true,
		is_gifv: isGifvItem(row),
		media: parseMediaFormats(row.media_formats),
		source: {
			type: row.source_type as FavoriteSourceType,
			channel_id: row.source_channel_id?.toString() ?? null,
			message_id: row.source_message_id?.toString() ?? null,
			attachment_id: row.source_attachment_id?.toString() ?? null,
			embed_index: row.source_embed_index ?? null,
			embed_media: (row.source_embed_media as 'image' | 'video' | 'thumbnail' | null) ?? null,
			provider: row.provider ?? null,
			slug: row.provider_slug ?? null,
			url: row.source_url ? sourceUrl(row) : null,
		},
		send_as: sendAs(row),
		status: row.status as FavoriteItemStatus,
		stored: hasStoredFile(row),
		size: itemSize(row),
		favorited_at: row.favorited_at.toISOString(),
		last_used_at: row.last_used_at?.toISOString() ?? null,
	};
}

function legacyAttachmentId(row: FavoriteItemRow): AttachmentID {
	if (hasStoredFile(row)) return row.stored_attachment_id!;
	if (row.source_attachment_id !== null) return row.source_attachment_id;
	return createAttachmentID(BigInt(row.item_id));
}

export function mapFavoriteItemToFavoriteMeme(row: FavoriteItemRow): FavoriteMemeResponse {
	return {
		id: row.item_id.toString(),
		user_id: row.user_id.toString(),
		name: row.name,
		alt_text: row.alt_text ?? null,
		tags: row.tags ?? [],
		attachment_id: legacyAttachmentId(row).toString(),
		filename: (hasStoredFile(row) ? row.stored_filename : row.filename) ?? 'media',
		content_type: row.content_type ?? 'application/octet-stream',
		content_hash: row.content_hash ?? null,
		size: itemSize(row),
		width: row.width ?? null,
		height: row.height ?? null,
		duration: row.duration ?? null,
		url: itemUrl(row),
		is_gifv: isGifvItem(row),
		gif_slug: row.provider_slug ?? null,
		gif_provider: row.provider ?? null,
		media: parseMediaFormats(row.media_formats),
		placeholder: row.placeholder ?? null,
		nsfw: row.nsfw === true,
	};
}
