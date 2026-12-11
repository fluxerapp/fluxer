// SPDX-License-Identifier: AGPL-3.0-or-later

import {stripOwnAttachmentSignature} from '@app/features/channel/components/pickers/gif/FavoriteGifTypes';
import {filenameFromUrl} from '@app/features/favorites/utils/FavoriteAutofill';
import type {FavoriteItemResponse, FavoriteKind} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';

export type FavoriteItemWire = FavoriteItemResponse;

const SLUG_ID_SUFFIX = /-[A-Za-z0-9]{5,}$/;

function providerKey(provider: string, slug: string): string {
	return `p:${provider.toLowerCase()}:${slug}`;
}

function urlKey(url: string): string {
	return `u:${stripOwnAttachmentSignature(url.trim())}`;
}

export function favoriteKeys({
	provider,
	slug,
	urls,
}: {
	provider?: string | null;
	slug?: string | null;
	urls: ReadonlyArray<string | null | undefined>;
}): Array<string> {
	const keys: Array<string> = [];
	if (provider && slug) keys.push(providerKey(provider, slug));
	for (const url of urls) {
		if (url) keys.push(urlKey(url));
	}
	return keys;
}

function slugWords(slug: string | null | undefined): string {
	if (!slug) return '';
	return slug.replace(SLUG_ID_SUFFIX, '').replace(/[-_]+/g, ' ');
}

export class FavoriteItem {
	readonly id: string;
	readonly kind: FavoriteKind;
	readonly name: string;
	readonly altText: string | null;
	readonly tags: Array<string>;
	readonly url: string;
	readonly proxyUrl: string | null;
	readonly width: number | null;
	readonly height: number | null;
	readonly duration: number | null;
	readonly contentType: string;
	readonly placeholder: string | null;
	readonly nsfw: boolean;
	readonly isGifv: boolean;
	readonly media: FavoriteItemWire['media'];
	readonly source: FavoriteItemWire['source'];
	readonly sendAs: FavoriteItemWire['send_as'];
	readonly status: FavoriteItemWire['status'];
	readonly stored: boolean;
	readonly contentHash: string | null;
	readonly size: number | null;
	readonly favoritedAt: number;
	readonly lastUsedAt: number | null;
	readonly filename: string;
	readonly haystack: string;
	readonly keys: ReadonlyArray<string>;
	readonly optimistic: boolean;
	readonly renderKey: string;
	readonly wire: FavoriteItemWire;

	constructor(wire: FavoriteItemWire, optimistic = false, renderKey = wire.id) {
		this.wire = wire;
		this.id = wire.id;
		this.renderKey = renderKey;
		this.kind = wire.kind;
		this.name = wire.name;
		this.altText = wire.alt_text;
		this.tags = wire.tags;
		this.url = wire.url;
		this.proxyUrl = wire.proxy_url;
		this.width = wire.width;
		this.height = wire.height;
		this.duration = wire.duration;
		this.contentType = wire.content_type ?? '';
		this.placeholder = wire.placeholder;
		this.nsfw = wire.nsfw;
		this.isGifv = wire.is_gifv;
		this.media = wire.media;
		this.source = wire.source;
		this.sendAs = wire.send_as;
		this.status = wire.status;
		this.stored = wire.stored;
		this.contentHash = wire.content_hash;
		this.size = wire.size;
		this.favoritedAt = Date.parse(wire.favorited_at);
		this.lastUsedAt = wire.last_used_at ? Date.parse(wire.last_used_at) : null;
		this.filename = filenameFromUrl(wire.source.url ?? wire.url) ?? '';
		this.optimistic = optimistic;
		this.haystack = [wire.name, ...wire.tags, wire.alt_text ?? '', this.filename, slugWords(wire.source.slug)]
			.join('\n')
			.toLocaleLowerCase();
		this.keys = favoriteKeys({provider: wire.source.provider, slug: wire.source.slug, urls: [wire.source.url]});
	}

	get rankAt(): number {
		return Math.max(this.favoritedAt, this.lastUsedAt ?? 0);
	}

	get isUnavailable(): boolean {
		return this.status === 'unavailable';
	}

	get sourceMessageLink(): {channelId: string; messageId: string} | null {
		const {channel_id: channelId, message_id: messageId} = this.source;
		return channelId && messageId ? {channelId, messageId} : null;
	}
}
