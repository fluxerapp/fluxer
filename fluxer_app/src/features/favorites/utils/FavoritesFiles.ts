// SPDX-License-Identifier: AGPL-3.0-or-later

import {ResettableStates} from '@app/features/app/state/ResettableStates';
import type {FavoriteItemWire} from '@app/features/favorites/models/FavoriteItem';
import apiAttachmentFileTokens from '@app/features/messaging/state/ApiAttachmentFileTokens';
import AttachmentUrlRefresher from '@app/features/messaging/state/AttachmentUrlRefresher';
import type {FavoritesManifestItem} from '@fluxer/desktop_ipc/src/FavoritesCopiesContract';
import type {FavoriteKind} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import {makeAutoObservable} from 'mobx';

const NAME_STEM_MAX = 80;

const KIND_FOLDERS: Record<FavoriteKind, string> = {
	image: 'images',
	gif: 'gifs',
	video: 'videos',
	audio: 'audio',
	sticker: 'stickers',
	link: 'links',
};
const WINDOWS_RESERVED = /^(con|prn|aux|nul|com[1-9]|lpt[1-9])$/i;
const EXTENSIONS: Record<string, string> = {
	'image/png': 'png',
	'image/jpeg': 'jpg',
	'image/gif': 'gif',
	'image/webp': 'webp',
	'image/avif': 'avif',
	'image/jxl': 'jxl',
	'image/svg+xml': 'svg',
	'video/mp4': 'mp4',
	'video/webm': 'webm',
	'video/quicktime': 'mov',
	'audio/mpeg': 'mp3',
	'audio/ogg': 'ogg',
	'audio/wav': 'wav',
	'audio/x-wav': 'wav',
	'audio/flac': 'flac',
	'audio/mp4': 'm4a',
	'audio/webm': 'weba',
};

export type TransferKind = 'export' | 'import';

class FavoritesTransferState {
	kind: TransferKind | null = null;
	done = 0;
	total = 0;
	private controller: AbortController | null = null;

	constructor() {
		makeAutoObservable<this, 'controller'>(this, {controller: false}, {autoBind: true});
	}

	get busy(): boolean {
		return this.kind !== null;
	}

	start(kind: TransferKind): AbortSignal | null {
		if (this.kind !== null) return null;
		this.controller = new AbortController();
		this.kind = kind;
		this.done = 0;
		this.total = 0;
		return this.controller.signal;
	}

	setTotal(total: number): void {
		this.total = total;
	}

	cancel(): void {
		this.controller?.abort();
	}

	step(): void {
		this.done = Math.min(this.total, this.done + 1);
	}

	finish(signal: AbortSignal): void {
		if (this.controller?.signal !== signal) return;
		this.controller = null;
		this.kind = null;
		this.done = 0;
		this.total = 0;
	}

	reset(): void {
		const signal = this.controller?.signal;
		this.cancel();
		if (signal) this.finish(signal);
	}
}

export const FavoritesTransfer = new FavoritesTransferState();

ResettableStates.register(FavoritesTransfer, () => FavoritesTransfer.reset());

export class FavoritesTransferCancelled extends Error {
	constructor() {
		super('cancelled');
		this.name = 'FavoritesTransferCancelled';
	}
}

function urlExtension(url: string): string | null {
	const match = /\.([a-z0-9]{2,5})(?:$|[?#])/i.exec(url);
	return match ? match[1]!.toLowerCase() : null;
}

function extensionFor(contentType: string | null, url: string): string | null {
	const known = contentType ? EXTENSIONS[contentType.split(';')[0]!.trim().toLowerCase()] : undefined;
	return known ?? urlExtension(url);
}

function safeFileStem(name: string, id: string): string {
	const cleaned = name
		.normalize('NFC')
		.replace(/[<>:"/\\|?*]/g, ' ')
		.split('')
		.filter((char) => char.charCodeAt(0) >= 32 && char.charCodeAt(0) !== 127)
		.join('')
		.replace(/\s+/g, ' ')
		.trim()
		.replace(/[. ]+$/, '')
		.slice(0, NAME_STEM_MAX)
		.trim()
		.replace(/[. ]+$/, '');
	const base = cleaned && !WINDOWS_RESERVED.test(cleaned) ? cleaned : 'favorite';
	return `${base} ${id.slice(-6)}`;
}

export function archivePathFor(wire: FavoriteItemWire): string {
	return `files/${KIND_FOLDERS[wire.kind]}/${safeFileStem(wire.name, wire.id)}.${extensionFor(wire.content_type, wire.url) ?? 'bin'}`;
}

export function downloadNameFor(wire: FavoriteItemWire): string {
	const extension = extensionFor(wire.content_type, wire.url);
	if (!extension) return wire.name;
	const name = wire.name.toLowerCase();
	const hasExtension = [extension, urlExtension(wire.url) ?? extension].some((known) => name.endsWith(`.${known}`));
	return hasExtension ? wire.name : `${wire.name}.${extension}`;
}

export function manifestItemFor(
	wire: FavoriteItemWire,
	file: {path: string; sha256: string | null; size: number} | null,
): FavoritesManifestItem {
	return {
		id: wire.id,
		kind: wire.kind,
		name: wire.name,
		tags: wire.tags,
		alt_text: wire.alt_text,
		file: file?.path ?? null,
		sha256: file?.sha256 ?? wire.content_hash,
		size: file?.size ?? (wire.size > 0 ? wire.size : null),
		width: wire.width,
		height: wire.height,
		duration: wire.duration,
		content_type: wire.content_type,
		url: wire.url,
		source: {
			channel_id: wire.source.channel_id,
			message_id: wire.source.message_id,
			attachment_id: wire.source.attachment_id,
			embed_index: wire.source.embed_index,
			provider: wire.source.provider,
			slug: wire.source.slug,
			url: wire.source.url,
		},
		send_as: wire.send_as,
		favorited_at: wire.favorited_at,
	};
}

export async function fetchableFileUrl(wire: FavoriteItemWire): Promise<string | null> {
	if (wire.kind === 'link') return wire.proxy_url;
	const formats = wire.media ? Object.entries(wire.media) : [];
	const preferred = ['mp4', 'webm', 'gif'];
	for (const key of preferred) {
		const format = formats.find(([name]) => name === key)?.[1];
		if (format?.proxy_src) return format.proxy_src;
	}
	if (wire.stored || wire.source.type === 'attachment' || wire.source.type === 'embed') {
		return apiAttachmentFileTokens.linkUrl(await AttachmentUrlRefresher.refresh(wire.url));
	}
	return wire.proxy_url ?? wire.url;
}

export async function sha256Hex(data: Uint8Array): Promise<string> {
	const digest = await crypto.subtle.digest('SHA-256', data as Uint8Array<ArrayBuffer>);
	return [...new Uint8Array(digest)].map((byte) => byte.toString(16).padStart(2, '0')).join('');
}
