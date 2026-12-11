// SPDX-License-Identifier: AGPL-3.0-or-later

import {FAVORITE_TAG_MAX_LENGTH, type FavoriteKind} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const IMAGE_FROM_DESCRIPTOR = msg({
	message: 'Image from {name}',
	comment: 'Name given to a new favorite image when its file name says nothing. name is the person who posted it.',
});
const GIF_FROM_DESCRIPTOR = msg({
	message: 'GIF from {name}',
	comment: 'Name given to a new favorite GIF when its file name says nothing. name is the person who posted it.',
});
const VIDEO_FROM_DESCRIPTOR = msg({
	message: 'Video from {name}',
	comment: 'Name given to a new favorite video when its file name says nothing. name is the person who posted it.',
});
const AUDIO_FROM_DESCRIPTOR = msg({
	message: 'Audio from {name}',
	comment: 'Name given to a new favorite audio clip when its file name says nothing. name is the person who posted it.',
});
const STICKER_FROM_DESCRIPTOR = msg({
	message: 'Sticker from {name}',
	comment: 'Name given to a new favorite sticker when it has no name. name is the person who posted it.',
});
const LINK_FROM_DESCRIPTOR = msg({
	message: 'Link from {name}',
	comment: 'Name given to a new favorite link when the page has no title. name is the person who posted it.',
});
const IMAGE_DESCRIPTOR = msg({message: 'Image', comment: 'Fallback name of a new favorite image.'});
const GIF_DESCRIPTOR = msg({message: 'GIF', comment: 'Fallback name of a new favorite GIF.'});
const VIDEO_DESCRIPTOR = msg({message: 'Video', comment: 'Fallback name of a new favorite video.'});
const AUDIO_DESCRIPTOR = msg({message: 'Audio', comment: 'Fallback name of a new favorite audio clip.'});
const STICKER_DESCRIPTOR = msg({message: 'Sticker', comment: 'Fallback name of a new favorite sticker.'});
const LINK_DESCRIPTOR = msg({message: 'Link', comment: 'Fallback name of a new favorite link.'});

const NAME_MAX = 64;
const TAG_LIMIT = 5;
const NOISE_NAME =
	/^(img|image|dsc|dscn|dcim|pxl|vid|video|mvimg|photo|pic|file|download|unknown|untitled|screenshot|screen shot|screen_shot|capture|clip|media|attachment|gif|tenor|giphy|klipy)?[\s_.-]*(\d[\d\s_.:-]*)?(at|from)?[\s_.:-]*(\d[\d\s_.:-]*)?$/i;
const HASH_NAME = /^[a-f0-9-]{12,}$/i;
const PROVIDER_SLUG_ID = /-(gif|sticker)?-?[a-z0-9]{0,4}\d+[a-z0-9]*$/i;
const STOP_WORDS = new Set([
	'and',
	'the',
	'for',
	'with',
	'from',
	'that',
	'this',
	'you',
	'your',
	'are',
	'was',
	'but',
	'not',
	'its',
	'into',
	'over',
	'gif',
	'png',
	'jpg',
	'jpeg',
	'webp',
	'mp4',
	'webm',
	'mov',
	'image',
	'video',
	'audio',
	'sticker',
	'link',
]);

interface FavoriteNameHints {
	kind: FavoriteKind;
	embedTitle?: string | null;
	stickerName?: string | null;
	attachmentTitle?: string | null;
	description?: string | null;
	providerSlug?: string | null;
	filename?: string | null;
	authorName?: string | null;
}

function clip(value: string): string {
	const trimmed = value.replace(/\s+/g, ' ').trim();
	if (trimmed.length <= NAME_MAX) return trimmed;
	const cut = trimmed.slice(0, NAME_MAX);
	const space = cut.lastIndexOf(' ');
	return (space > NAME_MAX / 2 ? cut.slice(0, space) : cut).trim();
}

function capitalise(value: string): string {
	return value.charAt(0).toLocaleUpperCase() + value.slice(1);
}

function firstSentence(value: string): string {
	const match = /^(.+?[.!?])(\s|$)/.exec(value.trim());
	return (match?.[1] ?? value).replace(/[.!?]+$/, '');
}

function nameFromSlug(slug: string): string | null {
	const words = slug.replace(PROVIDER_SLUG_ID, '').replace(/[-_]+/g, ' ').trim();
	return words ? capitalise(words) : null;
}

export function nameFromFilename(filename: string | null | undefined): string | null {
	if (!filename) return null;
	const stem = filename.replace(/\.[a-z0-9]{1,5}$/i, '').trim();
	if (!stem || NOISE_NAME.test(stem) || HASH_NAME.test(stem)) return null;
	const spaced = stem.replace(/[_-]+/g, ' ').replace(/\s+/g, ' ').trim();
	if (!/\p{L}/u.test(spaced)) return null;
	return capitalise(spaced);
}

function typedName(i18n: I18n, kind: FavoriteKind, authorName: string | null | undefined): string {
	const name = authorName?.trim();
	switch (kind) {
		case 'gif':
			return name ? i18n._(GIF_FROM_DESCRIPTOR, {name}) : i18n._(GIF_DESCRIPTOR);
		case 'video':
			return name ? i18n._(VIDEO_FROM_DESCRIPTOR, {name}) : i18n._(VIDEO_DESCRIPTOR);
		case 'audio':
			return name ? i18n._(AUDIO_FROM_DESCRIPTOR, {name}) : i18n._(AUDIO_DESCRIPTOR);
		case 'sticker':
			return name ? i18n._(STICKER_FROM_DESCRIPTOR, {name}) : i18n._(STICKER_DESCRIPTOR);
		case 'link':
			return name ? i18n._(LINK_FROM_DESCRIPTOR, {name}) : i18n._(LINK_DESCRIPTOR);
		default:
			return name ? i18n._(IMAGE_FROM_DESCRIPTOR, {name}) : i18n._(IMAGE_DESCRIPTOR);
	}
}

export interface AutoFavoriteName {
	name: string;
	nameGenerated: boolean;
	tagHints: Array<string>;
}

export function autoFavoriteName(i18n: I18n, hints: FavoriteNameHints): AutoFavoriteName {
	const candidates = [
		hints.embedTitle,
		hints.stickerName,
		hints.attachmentTitle,
		hints.description ? firstSentence(hints.description) : null,
		hints.providerSlug ? nameFromSlug(hints.providerSlug) : null,
		nameFromFilename(hints.filename),
	];
	for (const candidate of candidates) {
		const value = candidate?.trim();
		if (value) return {name: clip(value), nameGenerated: false, tagHints: []};
	}
	return {
		name: clip(typedName(i18n, hints.kind, hints.authorName)),
		nameGenerated: true,
		tagHints: hints.authorName?.split(/\s+/).filter(Boolean) ?? [],
	};
}

export function autoFavoriteTags(name: string, extra: ReadonlyArray<string> = []): Array<string> {
	const tags: Array<string> = [];
	const add = (word: string) => {
		const tag = word.toLocaleLowerCase().slice(0, FAVORITE_TAG_MAX_LENGTH);
		if (tag.length < 3 || STOP_WORDS.has(tag) || /^\d+$/.test(tag) || tags.includes(tag)) return;
		tags.push(tag);
	};
	for (const word of extra) add(word);
	for (const word of name.split(/[^\p{L}\p{N}]+/u)) {
		if (tags.length >= TAG_LIMIT) break;
		add(word);
	}
	return tags.slice(0, TAG_LIMIT);
}

export function filenameFromUrl(url: string | null | undefined): string | null {
	if (!url) return null;
	try {
		const path = new URL(url).pathname;
		return decodeURIComponent(path.slice(path.lastIndexOf('/') + 1)) || null;
	} catch {
		return null;
	}
}

export function kindOfContentType(contentType: string | null | undefined): FavoriteKind {
	const type = (contentType ?? '').split(';')[0]!.trim().toLowerCase();
	if (type.startsWith('video/')) return 'video';
	if (type.startsWith('audio/')) return 'audio';
	if (type === 'image/gif') return 'gif';
	return 'image';
}
