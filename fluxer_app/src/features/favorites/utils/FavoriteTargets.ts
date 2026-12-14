// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FavoriteGifEntry} from '@app/features/channel/components/pickers/gif/FavoriteGifTypes';
import * as GifSlugUtils from '@app/features/expressions/utils/GifSlugUtils';
import {type FavoriteItem, type FavoriteItemWire, favoriteKeys} from '@app/features/favorites/models/FavoriteItem';
import {
	autoFavoriteName,
	autoFavoriteTags,
	filenameFromUrl,
	kindOfContentType,
} from '@app/features/favorites/utils/FavoriteAutofill';
import {
	FAVORITE_ALT_TEXT_MAX_LENGTH,
	FAVORITE_NAME_MAX_LENGTH,
	type FavoriteItemRequestInput,
	type FavoriteKind,
	type FavoriteSourceRequestInput,
} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {GifMediaFormat} from '@fluxer/schema/src/domains/gif/GifSchemas';
import type {I18n} from '@lingui/core';

export interface FavoritePreview {
	url: string;
	proxyUrl: string;
	width: number;
	height: number;
	contentType: string;
	placeholder: string | null;
	name: string;
	nameGenerated?: boolean;
	isGifv: boolean;
	media?: Record<string, GifMediaFormat> | null;
	altText?: string | null;
	kindHint?: 'sticker' | 'link' | null;
	tagHints?: ReadonlyArray<string>;
	contentHash?: string | null;
}

export type FavoriteTarget = FavoritePreview &
	(
		| {type: 'attachment'; channelId: string; messageId: string; attachmentId: string}
		| {
				type: 'embed';
				channelId: string;
				messageId: string;
				embedIndex: number;
				embedMedia: 'image' | 'video' | 'thumbnail' | null;
				provider?: string | null;
				slug?: string | null;
		  }
		| {type: 'provider'; provider: string; slug: string}
		| {type: 'url'}
	);

const PROVIDERS = new Set(['klipy', 'tenor']);

function providerOf(target: FavoriteTarget): {provider: string; slug: string} | null {
	if (target.type === 'provider') return {provider: target.provider, slug: target.slug};
	if (target.type === 'embed' && target.provider && target.slug) return {provider: target.provider, slug: target.slug};
	return GifSlugUtils.providerSlugFromUrl(target.url);
}

export function favoriteTargetKeys(target: FavoriteTarget): Array<string> {
	const provider = providerOf(target);
	return favoriteKeys({
		provider: provider?.provider,
		slug: provider?.slug,
		attachmentIds: [target.type === 'attachment' ? target.attachmentId : null],
		urls: [target.url],
		contentHash: target.contentHash,
		embed:
			target.type === 'embed'
				? {channelId: target.channelId, messageId: target.messageId, index: target.embedIndex}
				: null,
	});
}

export function providerSource(
	provider: string | null | undefined,
	slug: string | null | undefined,
): {type: 'provider'; provider: string; slug: string} | null {
	const name = provider?.toLowerCase();
	if (!name || !slug || !PROVIDERS.has(name)) return null;
	return {type: 'provider', provider: name, slug};
}

function kindOfMedia(contentType: string, isGifv: boolean, hint?: 'sticker' | 'link' | null): FavoriteKind {
	return hint ?? (isGifv ? 'gif' : kindOfContentType(contentType));
}

type MediaSourceRequestInput = Exclude<FavoriteSourceRequestInput, {type: 'message'}>;

function sourceRequest(target: FavoriteTarget): MediaSourceRequestInput {
	switch (target.type) {
		case 'attachment':
			return {
				type: 'attachment',
				channel_id: target.channelId,
				message_id: target.messageId,
				attachment_id: target.attachmentId,
			};
		case 'embed':
			return (
				providerSource(target.provider, target.slug) ?? {
					type: 'embed',
					channel_id: target.channelId,
					message_id: target.messageId,
					embed_index: target.embedIndex,
					...(target.embedMedia ? {media: target.embedMedia} : {}),
				}
			);
		case 'provider':
			return providerSource(target.provider, target.slug) ?? {type: 'url', url: target.url};
		case 'url':
			return {type: 'url', url: target.url};
	}
}

export function buildFavoriteRequest(
	target: FavoriteTarget,
	nonce: string,
	favoritedAt?: string,
): FavoriteItemRequestInput {
	const name = target.name.trim().slice(0, FAVORITE_NAME_MAX_LENGTH);
	const altText = target.altText?.trim().slice(0, FAVORITE_ALT_TEXT_MAX_LENGTH);
	return {
		source: sourceRequest(target),
		...(name ? {name} : {}),
		...(altText ? {alt_text: altText} : {}),
		tags: autoFavoriteTags(target.nameGenerated ? '' : name, target.tagHints),
		...(target.kindHint ? {kind: target.kindHint} : {}),
		preview: {
			width: Math.max(0, Math.round(target.width)),
			height: Math.max(0, Math.round(target.height)),
			content_type: target.contentType,
			proxy_url: target.proxyUrl,
			placeholder: target.placeholder,
		},
		...(favoritedAt ? {favorited_at: favoritedAt} : {}),
		nonce,
	};
}

export function buildOptimisticWire(target: FavoriteTarget, nonce: string, favoritedAt: string): FavoriteItemWire {
	const source = sourceRequest(target);
	return {
		id: nonce,
		kind: kindOfMedia(target.contentType, target.isGifv, target.kindHint),
		name: target.name,
		alt_text: target.altText?.trim() || null,
		tags: autoFavoriteTags(target.nameGenerated ? '' : target.name, target.tagHints),
		url: target.url,
		proxy_url: target.proxyUrl,
		width: target.width > 0 ? target.width : null,
		height: target.height > 0 ? target.height : null,
		duration: null,
		content_type: target.contentType,
		content_hash: target.contentHash ?? null,
		placeholder: target.placeholder,
		nsfw: false,
		is_gifv: target.isGifv,
		media: target.media ?? null,
		source: {
			type: source.type,
			channel_id: 'channel_id' in source ? String(source.channel_id) : null,
			message_id: 'message_id' in source ? String(source.message_id) : null,
			attachment_id: 'attachment_id' in source ? String(source.attachment_id) : null,
			embed_index: 'embed_index' in source ? source.embed_index : null,
			embed_media: 'media' in source ? (source.media ?? null) : null,
			provider: 'provider' in source ? source.provider : null,
			slug: 'slug' in source ? source.slug : null,
			url: target.url,
		},
		send_as: 'link',
		status: 'resolving',
		stored: false,
		kept_until: null,
		copy_expired: false,
		size: 0,
		favorited_at: favoritedAt,
		last_used_at: null,
	};
}

export function favoriteTargetFromItem(wire: FavoriteItemWire): FavoriteTarget {
	const preview: FavoritePreview = {
		url: wire.source.url ?? wire.url,
		proxyUrl: wire.proxy_url ?? wire.url,
		width: wire.width ?? 0,
		height: wire.height ?? 0,
		contentType: wire.content_type ?? '',
		placeholder: wire.placeholder,
		name: wire.name,
		isGifv: wire.is_gifv,
		media: wire.media,
		altText: wire.alt_text,
		kindHint: wire.kind === 'sticker' || wire.kind === 'link' ? wire.kind : null,
		tagHints: wire.tags,
		contentHash: wire.content_hash,
	};
	const {source} = wire;
	if (source.type === 'provider' && source.provider && source.slug) {
		return {...preview, type: 'provider', provider: source.provider, slug: source.slug};
	}
	if (source.type === 'attachment' && source.channel_id && source.message_id && source.attachment_id) {
		return {
			...preview,
			type: 'attachment',
			channelId: source.channel_id,
			messageId: source.message_id,
			attachmentId: source.attachment_id,
		};
	}
	if (source.type === 'embed' && source.channel_id && source.message_id && source.embed_index != null) {
		return {
			...preview,
			type: 'embed',
			channelId: source.channel_id,
			messageId: source.message_id,
			embedIndex: source.embed_index,
			embedMedia: source.embed_media,
		};
	}
	return {...preview, type: 'url'};
}

export function favoriteItemLink(item: FavoriteItem): string {
	const {provider, slug} = item.source;
	if (provider && slug) {
		const shareUrl = GifSlugUtils.buildShareUrl(provider, slug);
		if (shareUrl) return shareUrl;
	}
	return item.url;
}

export function attachmentFavoriteTarget(
	attachment: {
		id: string;
		url?: string | null;
		proxy_url?: string | null;
		content_type?: string | null;
		width?: number | null;
		height?: number | null;
		placeholder?: string | null;
	},
	options: {
		channelId?: string;
		messageId?: string;
		isGifv: boolean;
		name: string;
		nameGenerated?: boolean;
		tagHints?: ReadonlyArray<string>;
		forwarded: boolean;
		altText?: string | null;
	},
): FavoriteTarget | null {
	const url = attachment.url ?? attachment.proxy_url ?? '';
	if (!url || url.startsWith('blob:')) return null;
	const preview: FavoritePreview = {
		url,
		proxyUrl: attachment.proxy_url ?? url,
		width: attachment.width ?? 0,
		height: attachment.height ?? 0,
		contentType: attachment.content_type ?? '',
		placeholder: attachment.placeholder ?? null,
		name: options.name,
		nameGenerated: options.nameGenerated,
		tagHints: options.tagHints,
		isGifv: options.isGifv,
		altText: options.altText ?? null,
	};
	if (options.forwarded || !options.channelId || !options.messageId) return {...preview, type: 'url'};
	return {
		...preview,
		type: 'attachment',
		channelId: options.channelId,
		messageId: options.messageId,
		attachmentId: attachment.id,
	};
}

const KIND_CONTENT_TYPES: Record<FavoriteKind, string> = {
	image: 'image/*',
	video: 'video/*',
	audio: 'audio/*',
	gif: 'image/gif',
	sticker: 'image/*',
	link: 'text/html',
};

export function embedFavoriteTarget(options: {
	channelId?: string;
	messageId?: string;
	attachmentId?: string;
	embedIndex?: number;
	kind: FavoriteKind;
	url?: string;
	proxyUrl?: string;
	width?: number;
	height?: number;
	name: string;
	nameGenerated?: boolean;
	isGifv: boolean;
	provider?: string | null;
	slug?: string | null;
	altText?: string | null;
	kindHint?: 'sticker' | 'link' | null;
	tagHints?: ReadonlyArray<string>;
	contentType?: string | null;
	contentHash?: string | null;
}): FavoriteTarget | null {
	const {channelId, messageId, url} = options;
	if (!channelId || !messageId || !url) return null;
	const preview: FavoritePreview = {
		url,
		proxyUrl: options.proxyUrl ?? url,
		width: options.width ?? 0,
		height: options.height ?? 0,
		contentType: options.contentType || (options.isGifv ? 'video/mp4' : KIND_CONTENT_TYPES[options.kind]),
		placeholder: null,
		name: options.name,
		nameGenerated: options.nameGenerated,
		isGifv: options.isGifv,
		altText: options.altText ?? null,
		kindHint: options.kindHint ?? null,
		tagHints: options.tagHints,
		contentHash: options.contentHash ?? null,
	};
	if (options.attachmentId) {
		return {...preview, type: 'attachment', channelId, messageId, attachmentId: options.attachmentId};
	}
	if (options.embedIndex !== undefined) {
		return {
			...preview,
			type: 'embed',
			channelId,
			messageId,
			embedIndex: options.embedIndex,
			embedMedia: options.kind === 'video' ? 'video' : null,
			provider: options.provider,
			slug: options.slug,
		};
	}
	return {...preview, type: 'url'};
}

export function mediaFavoriteTarget(
	i18n: I18n,
	options: {
		channelId?: string;
		messageId?: string;
		attachmentId?: string;
		embedIndex?: number;
		kind: FavoriteKind;
		isGifv: boolean;
		url?: string;
		proxyUrl?: string;
		width?: number;
		height?: number;
		defaultName?: string;
		altText?: string | null;
		provider?: string | null;
		slug?: string | null;
		authorName?: string | null;
		contentHash?: string | null;
	},
): FavoriteTarget | null {
	const kind = options.isGifv ? 'gif' : options.kind;
	return embedFavoriteTarget({
		channelId: options.channelId,
		messageId: options.messageId,
		attachmentId: options.attachmentId,
		embedIndex: options.embedIndex,
		kind,
		url: options.url,
		proxyUrl: options.proxyUrl,
		width: options.width,
		height: options.height,
		...autoFavoriteName(i18n, {
			kind,
			description: options.altText,
			providerSlug: options.slug,
			filename: options.defaultName || filenameFromUrl(options.url),
			authorName: options.authorName,
		}),
		altText: options.altText ?? null,
		isGifv: options.isGifv,
		provider: options.provider,
		slug: options.slug,
		contentHash: options.contentHash,
	});
}

export function favoritesGifEntries(items: ReadonlyArray<FavoriteItem>): Array<FavoriteGifEntry> {
	const entries: Array<FavoriteGifEntry> = [];
	for (const item of items) {
		if (item.kind !== 'gif') continue;
		entries.push({
			url: item.url,
			proxy_url: item.proxyUrl ?? item.url,
			width: item.width ?? 0,
			height: item.height ?? 0,
			media: item.media ?? {},
			content_type: item.contentType,
			placeholder: item.placeholder,
			favorite_item_id: item.id,
		});
	}
	return entries.reverse();
}
