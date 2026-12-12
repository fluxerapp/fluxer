// SPDX-License-Identifier: AGPL-3.0-or-later

export interface FavoriteKeySource {
	provider?: string | null;
	slug?: string | null;
	attachmentIds?: ReadonlyArray<string | bigint | null | undefined>;
	urls?: ReadonlyArray<string | null | undefined>;
	contentHash?: string | null;
}

export type StripSignature = (url: string) => string;

export function normalizeFavoriteUrl(url: string, stripSignature: StripSignature): string {
	const stripped = stripSignature(url);
	try {
		const parsed = new URL(stripped);
		parsed.hash = '';
		parsed.hostname = parsed.hostname.toLowerCase();
		return parsed.toString();
	} catch {
		return stripped;
	}
}

export function favoriteDedupeKeys(source: FavoriteKeySource, stripSignature: StripSignature): Array<string> {
	const keys = new Set<string>();
	if (source.provider && source.slug) keys.add(`p:${source.provider.toLowerCase()}:${source.slug}`);
	for (const attachmentId of source.attachmentIds ?? []) {
		if (attachmentId != null && attachmentId !== '') keys.add(`a:${attachmentId}`);
	}
	for (const url of source.urls ?? []) {
		if (url) keys.add(`u:${normalizeFavoriteUrl(url, stripSignature)}`);
	}
	if (source.contentHash) keys.add(`h:${source.contentHash.toLowerCase()}`);
	return [...keys];
}
