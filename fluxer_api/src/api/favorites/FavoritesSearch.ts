// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {FavoriteItemRow} from '@app/api/database/types/FavoritesTypes';
import {mapFavoriteItemToResponse} from '@app/api/favorites/FavoriteItem';
import {filenameWords} from '@app/api/favorites/FavoritesKeys';
import type {FavoritesRepository} from '@app/api/favorites/FavoritesRepository';
import type {SearchableFavoriteItem} from '@fluxer/schema/src/contracts/search/SearchDocumentTypes';
import type {FavoriteKind, FavoritesSearchResponse} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';

function sourceHost(url: string | null): string {
	if (!url) return '';
	try {
		return new URL(url).hostname.replace(/^www\./, '');
	} catch {
		return '';
	}
}

export function favoritesSearchDocument(row: FavoriteItemRow): SearchableFavoriteItem {
	const favoritedAt = row.favorited_at.getTime();
	const lastUsedAt = row.last_used_at?.getTime() ?? 0;
	const terms = new Set<string>([...(row.search_terms ?? []), ...filenameWords(row.filename)]);
	const host = sourceHost(row.source_url);
	if (host) terms.add(host);
	return {
		id: row.item_id.toString(),
		userId: row.user_id.toString(),
		kind: row.kind,
		name: row.name,
		tags: row.tags ?? [],
		altText: row.alt_text ?? '',
		filename: row.filename ?? '',
		terms: [...terms].join(' '),
		nsfw: row.nsfw === true,
		size: Number(row.stored_size ?? row.size ?? 0n),
		favoritedAt,
		lastUsedAt,
		rankAt: Math.max(favoritedAt, lastUsedAt),
	};
}

function fold(value: string): string {
	return value
		.normalize('NFKD')
		.replace(/\p{Diacritic}/gu, '')
		.toLowerCase();
}

function haystack(row: FavoriteItemRow): Array<{text: string; weight: number}> {
	return [
		{text: fold(row.name), weight: 4},
		{text: fold((row.tags ?? []).join(' ')), weight: 3},
		{text: fold((row.search_terms ?? []).join(' ')), weight: 2},
		{text: fold(row.alt_text ?? ''), weight: 1},
		{text: fold(filenameWords(row.filename).join(' ')), weight: 1},
	];
}

function scoreFavoritesRow(row: FavoriteItemRow, words: ReadonlyArray<string>): number {
	const fields = haystack(row);
	let score = 0;
	for (const word of words) {
		let best = 0;
		for (const field of fields) {
			if (field.text.length === 0) continue;
			const index = field.text.indexOf(word);
			if (index < 0) continue;
			const atWordStart = index === 0 || /[\s\-_.]/.test(field.text[index - 1]!);
			best = Math.max(best, field.weight * (atWordStart ? 2 : 1));
		}
		if (best === 0) return 0;
		score += best;
	}
	return score;
}

export async function favoritesSearchFallback(
	repository: FavoritesRepository,
	userId: UserID,
	query: string,
	options: {kinds?: Array<FavoriteKind>; limit: number; scanLimit: number},
): Promise<FavoritesSearchResponse> {
	const words = fold(query)
		.split(/\s+/)
		.filter((word) => word.length > 0);
	const kinds = options.kinds && options.kinds.length > 0 ? new Set<string>(options.kinds) : null;
	const hits: Array<{row: FavoriteItemRow; score: number}> = [];
	let scanned = 0;
	let partial = false;
	for await (const rows of repository.walkItems(userId)) {
		for (const row of rows) {
			scanned++;
			if (kinds && !kinds.has(row.kind)) continue;
			const score = scoreFavoritesRow(row, words);
			if (score > 0) hits.push({row, score});
		}
		if (scanned >= options.scanLimit) {
			partial = true;
			break;
		}
	}
	hits.sort((a, b) => b.score - a.score || (a.row.item_id > b.row.item_id ? -1 : 1));
	return {
		items: hits.slice(0, options.limit).map((hit) => mapFavoriteItemToResponse(hit.row)),
		next_cursor: null,
		partial,
		scanned,
	};
}

export async function reindexAllFavorites(
	repository: FavoritesRepository,
	index: (docs: Array<SearchableFavoriteItem>) => Promise<void>,
	onUser: () => Promise<void>,
): Promise<number> {
	let indexed = 0;
	for await (const userIds of repository.walkStateUsers()) {
		for (const userId of userIds) {
			for await (const rows of repository.walkItems(userId)) {
				await index(rows.map(favoritesSearchDocument));
				indexed += rows.length;
			}
			await onUser();
		}
	}
	return indexed;
}
