// SPDX-License-Identifier: AGPL-3.0-or-later

import {escapeRegex} from '@app/features/messaging/utils/RegexUtils';

const COMBINING_MARKS = /[\u{300}-\u{36f}]/gu;
const QUERY_WORD_SEPARATORS = /[, ]+/;

interface SearchTerm {
	readonly substringPattern: RegExp;
	readonly prefixPattern: RegExp;
	readonly spansWholeQuery: boolean;
	readonly loweredText: string;
}

let loadedUnicodeConfusables: ReadonlyMap<string, string> | null = null;
let pendingUnicodeConfusables: Promise<ReadonlyMap<string, string>> | null = null;

export function stripCombiningMarks(text: string): string {
	return text.normalize('NFD').replace(COMBINING_MARKS, '').normalize('NFC');
}

export function toConfusableSkeleton(text: string, confusables: ReadonlyMap<string, string>): string {
	let skeleton = '';
	for (const character of text.normalize('NFD')) {
		skeleton += confusables.get(character) ?? character;
	}
	return skeleton.normalize('NFD').toLocaleLowerCase();
}

export function fuzzySearch(needle: string, haystack: string): boolean {
	if (needle.length > haystack.length) return false;
	if (needle.length === haystack.length) return needle === haystack;
	let searchFrom = 0;
	for (let index = 0; index < needle.length; index++) {
		searchFrom = haystack.indexOf(needle[index], searchFrom) + 1;
		if (searchFrom === 0) return false;
	}
	return true;
}

const WORD_CHARACTER = /[\p{L}\p{N}]/u;

function hasWordStartMatch(needle: string, haystack: string): boolean {
	let index = haystack.indexOf(needle);
	while (index !== -1) {
		if (index === 0 || !WORD_CHARACTER.test(haystack.charAt(index - 1))) return true;
		index = haystack.indexOf(needle, index + 1);
	}
	return false;
}

function resolveSuggestionTier(needle: string, names: Array<string>, details: Array<string>): number | null {
	if (names.some((name) => name === needle)) return 0;
	if (names.some((name) => name.startsWith(needle))) return 1;
	if (names.some((name) => hasWordStartMatch(needle, name))) return 2;
	if (names.some((name) => name.includes(needle))) return 3;
	if (details.some((detail) => hasWordStartMatch(needle, detail))) return 4;
	if (details.some((detail) => detail.includes(needle))) return 5;
	if (names.some((name) => fuzzySearch(needle, name))) return 6;
	return null;
}

export function rankSearchSuggestions<T>(
	items: ReadonlyArray<T>,
	term: string,
	getNames: (item: T) => ReadonlyArray<string>,
	getDetails: (item: T) => ReadonlyArray<string> = () => [],
): Array<T> {
	const needle = term.trim().toLocaleLowerCase();
	if (needle === '') return [...items];
	const ranked: Array<{item: T; tier: number; index: number}> = [];
	items.forEach((item, index) => {
		const names = getNames(item).map((name) => name.toLocaleLowerCase());
		const details = getDetails(item).map((detail) => detail.toLocaleLowerCase());
		const tier = resolveSuggestionTier(needle, names, details);
		if (tier !== null) ranked.push({item, tier, index});
	});
	ranked.sort((a, b) => a.tier - b.tier || a.index - b.index);
	return ranked.map(({item}) => item);
}

export function scoreSearchTerm(value: string, term: SearchTerm, fuzzy = true): number {
	if (term.prefixPattern.test(value)) return value.toLocaleLowerCase() === term.loweredText ? 10 : 7;
	if (term.substringPattern.test(value)) return 5;
	const words = term.loweredText.split(QUERY_WORD_SEPARATORS);
	if (words.every((word) => new RegExp(escapeRegex(word), 'i').test(value))) return 3;
	if (fuzzy && fuzzySearch(term.loweredText, value)) return 1;
	return 0;
}

export function consumeBestSearchTerm(value: string, terms: Array<SearchTerm>, fuzzy: boolean): number {
	let bestScore = 0;
	let bestIndex = -1;
	for (let index = 0; index < terms.length; index++) {
		const score = scoreSearchTerm(value, terms[index], fuzzy);
		if (score <= bestScore) continue;
		bestScore = score;
		bestIndex = index;
	}
	if (bestIndex === -1) return 0;
	if (terms[bestIndex].spansWholeQuery) {
		terms.length = 0;
	} else {
		terms.splice(bestIndex, 1);
	}
	return bestScore;
}

function buildSearchTerm(loweredText: string, pattern: string, spansWholeQuery: boolean): SearchTerm {
	return Object.freeze({
		substringPattern: new RegExp(pattern, 'i'),
		prefixPattern: new RegExp(`^${pattern}`, 'i'),
		spansWholeQuery,
		loweredText,
	});
}

export function createSearchTerm(loweredText: string): SearchTerm {
	return buildSearchTerm(loweredText, escapeRegex(loweredText), false);
}

export function buildChannelSearchTerms(query: string): ReadonlyArray<SearchTerm> {
	const terms = query
		.split(' ')
		.filter((token) => token !== '')
		.map((token) => createSearchTerm(token.toLocaleLowerCase()));
	if (query.includes(' ')) {
		const loweredText = query.toLocaleLowerCase();
		terms.unshift(buildSearchTerm(loweredText, escapeRegex(loweredText).replace(' ', '( |-)'), true));
	}
	return terms;
}

function decodeCodePoints(encoded: string): string {
	return String.fromCodePoint(...encoded.split(' ').map((codePoint) => Number.parseInt(codePoint, 16)));
}

function decodeUnicodeConfusables(encoded: string): ReadonlyMap<string, string> {
	const confusables = new Map<string, string>();
	for (const entry of encoded.split(',')) {
		const separator = entry.indexOf(':');
		confusables.set(decodeCodePoints(entry.slice(0, separator)), decodeCodePoints(entry.slice(separator + 1)));
	}
	return confusables;
}

export function getLoadedUnicodeConfusables(): ReadonlyMap<string, string> | null {
	return loadedUnicodeConfusables;
}

export function loadUnicodeConfusables(): Promise<ReadonlyMap<string, string>> {
	if (pendingUnicodeConfusables == null) {
		pendingUnicodeConfusables = import('@app/features/search/utils/UnicodeConfusables')
			.then(({UNICODE_CONFUSABLES}) => {
				const confusables = decodeUnicodeConfusables(UNICODE_CONFUSABLES);
				loadedUnicodeConfusables = confusables;
				return confusables;
			})
			.catch((error: unknown) => {
				pendingUnicodeConfusables = null;
				throw error;
			});
	}
	return pendingUnicodeConfusables;
}
