// SPDX-License-Identifier: AGPL-3.0-or-later

import Users from '@app/features/user/state/Users';
import {MAX_FAVORITE_TAGS} from '@fluxer/constants/src/LimitConstants';
import {FAVORITE_TAG_MAX_LENGTH} from '@fluxer/schema/src/domains/favorites/FavoritesSchemas';

export function normalizeFavoriteTags(tags: Iterable<string>, limit: number): Array<string> {
	const normalized: Array<string> = [];
	for (const raw of tags) {
		const tag = raw.trim().slice(0, FAVORITE_TAG_MAX_LENGTH);
		if (tag.length === 0 || normalized.includes(tag)) continue;
		normalized.push(tag);
		if (normalized.length >= limit) break;
	}
	return normalized;
}

export function sameTags(a: ReadonlyArray<string>, b: ReadonlyArray<string>): boolean {
	return a.length === b.length && a.every((tag, index) => tag === b[index]);
}

export function favoriteTagLimit(): number {
	return Users.getCurrentUser()?.maxFavoriteTags ?? MAX_FAVORITE_TAGS;
}

export function parseTags(value: string): Array<string> {
	return normalizeFavoriteTags(
		value.split(',').map((tag) => tag.toLocaleLowerCase()),
		favoriteTagLimit(),
	);
}
