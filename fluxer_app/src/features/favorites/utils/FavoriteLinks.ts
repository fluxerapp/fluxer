// SPDX-License-Identifier: AGPL-3.0-or-later

import {filenameFromUrl} from '@app/features/favorites/utils/FavoriteAutofill';
import type {FavoriteTarget} from '@app/features/favorites/utils/FavoriteTargets';

export const MAX_LINKS_PER_ADD = 100;

const SCHEME = /https?:\/\//i;
const SEPARATOR_BEFORE_SCHEME = /[,;<>()[\]{}"'`|]+(?=https?:\/\/)/i;
const TRAILING = new Set(['.', ',', ';', ':', '!', '?', '"', "'", '*', '_', '~', '`']);
const CLOSERS: Record<string, string> = {')': '(', ']': '[', '}': '{', '>': '<'};

function count(text: string, char: string): number {
	let total = 0;
	for (const current of text) if (current === char) total++;
	return total;
}

function trimTrailing(candidate: string): string {
	let text = candidate;
	while (text.length > 0) {
		const last = text[text.length - 1]!;
		const opener = CLOSERS[last];
		if (TRAILING.has(last) || (opener !== undefined && count(text, opener) < count(text, last))) {
			text = text.slice(0, -1);
			continue;
		}
		return text;
	}
	return text;
}

function normalise(candidate: string): string | null {
	try {
		const url = new URL(candidate);
		if (url.protocol !== 'http:' && url.protocol !== 'https:') return null;
		return url.hostname === '' ? null : url.href;
	} catch {
		return null;
	}
}

export function parseLinks(text: string): Array<string> {
	const links = new Set<string>();
	for (const token of text.split(/\s+/)) {
		for (const piece of token.split(SEPARATOR_BEFORE_SCHEME)) {
			const start = piece.search(SCHEME);
			if (start === -1) continue;
			const link = normalise(trimTrailing(piece.slice(start)));
			if (link !== null) links.add(link);
		}
	}
	return [...links];
}

export function linkTarget(url: string): FavoriteTarget {
	return {
		type: 'url',
		url,
		proxyUrl: url,
		width: 0,
		height: 0,
		contentType: '',
		placeholder: null,
		name: filenameFromUrl(url) ?? '',
		nameGenerated: true,
		isGifv: false,
	};
}
