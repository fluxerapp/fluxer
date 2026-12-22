// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FlatEmoji} from '@app/features/emoji/types/EmojiTypes';

import {compareStrings} from '@app/lib/list/CompareStrings';

type Brand<T, TBrand extends string> = T & {readonly __brand: TBrand};

type EmojiOrdinal = Brand<number, 'EmojiOrdinal'>;
type NormalizedEmojiQuery = Brand<string, 'NormalizedEmojiQuery'>;
type NGram = Brand<string, 'NGram'>;

const EMPTY_POSTINGS = new Uint32Array(0);
const BASE_MATCH_POINTS = 1;
const EXACT_NAME_POINTS = 4;
const WHOLE_WORD_POINTS = 2;
const NAME_PREFIX_POINTS = 1;
const USAGE_SCORE_PER_BOOST = 100;

type EmojiSearchMeta<TEmoji extends FlatEmoji> = Readonly<{
	emoji: TEmoji;
	primaryName: string;
	lowerPrimaryName: string;
	lowerNames: ReadonlyArray<string>;
	compactNames: ReadonlyArray<string>;
	compactKeywords: ReadonlyArray<string>;
	order: number;
}>;

type SearchResult<TEmoji extends FlatEmoji> = Readonly<{
	emoji: TEmoji;
	points: number;
	primaryName: string;
	order: number;
}>;

type EmojiSearchOptions<TEmoji extends FlatEmoji> = Readonly<{
	count?: number;
	canUse?: (emoji: TEmoji) => boolean;
	getUsageScore?: (emoji: TEmoji) => number;
}>;

type EmojiSearchIndexStats = Readonly<{
	emojiCount: number;
	gramCount: number;
	postingCount: number;
}>;

function asOrdinal(index: number): EmojiOrdinal {
	return index as EmojiOrdinal;
}

function asNGram(value: string): NGram {
	return value as NGram;
}

function normalizeQuery(query: string): NormalizedEmojiQuery {
	return query.toLowerCase() as NormalizedEmojiQuery;
}

function compactName(value: string): string {
	return value.replace(/[_ ]/g, '');
}

function getEmojiNames(emoji: FlatEmoji): ReadonlyArray<string> {
	if (!emoji.id && emoji.names && emoji.names.length > 0) {
		return emoji.names;
	}
	return [emoji.name];
}

function isUpperAsciiLetter(char: string | undefined): boolean {
	return !!char && char >= 'A' && char <= 'Z';
}

function isWordEnd(char: string | undefined): boolean {
	return char === undefined || char === '_' || isUpperAsciiLetter(char);
}

function isWordStart(name: string, index: number): boolean {
	return (
		index === 0 || name[index - 1] === '_' || isUpperAsciiLetter(name[index - 1]) || isUpperAsciiLetter(name[index])
	);
}

function hasWholeWordMatch(name: string, lowerName: string, query: string): boolean {
	let index = lowerName.indexOf(query);
	while (index !== -1) {
		if (isWordStart(name, index)) {
			const endIndex = index + query.length;
			if (isWordEnd(name[endIndex])) return true;
			if (lowerName[endIndex] === 's' && isWordEnd(name[endIndex + 1])) return true;
		}
		index = lowerName.indexOf(query, index + 1);
	}
	return false;
}

function matchesQuery<TEmoji extends FlatEmoji>(meta: EmojiSearchMeta<TEmoji>, compactQuery: string): boolean {
	return (
		meta.compactNames.some((name) => name.includes(compactQuery)) ||
		meta.compactKeywords.some((keyword) => keyword.includes(compactQuery))
	);
}

function getMatchPoints<TEmoji extends FlatEmoji>(meta: EmojiSearchMeta<TEmoji>, query: NormalizedEmojiQuery): number {
	let points = BASE_MATCH_POINTS;
	if (meta.lowerPrimaryName === query) points += EXACT_NAME_POINTS;
	if (hasWholeWordMatch(meta.primaryName, meta.lowerPrimaryName, query)) points += WHOLE_WORD_POINTS;
	if (meta.lowerPrimaryName.startsWith(query)) points += NAME_PREFIX_POINTS;
	return points;
}

function compareSearchResults<TEmoji extends FlatEmoji>(a: SearchResult<TEmoji>, b: SearchResult<TEmoji>): number {
	if (a.points !== b.points) return b.points - a.points;
	const nameOrder = compareStrings(a.primaryName, b.primaryName);
	return nameOrder !== 0 ? nameOrder : a.order - b.order;
}

function uniqueGramsForToken(token: string): ReadonlyArray<NGram> {
	if (token.length === 0) return [];
	const grams = new Set<NGram>();
	const maxGramLength = Math.min(3, token.length);
	for (let gramLength = 1; gramLength <= maxGramLength; gramLength++) {
		for (let index = 0; index <= token.length - gramLength; index++) {
			grams.add(asNGram(token.slice(index, index + gramLength)));
		}
	}
	return Array.from(grams);
}

function queryGrams(query: NormalizedEmojiQuery): ReadonlyArray<NGram> {
	if (query.length === 0) return [];
	const gramLength = Math.min(3, query.length);
	const grams = new Set<NGram>();
	for (let index = 0; index <= query.length - gramLength; index++) {
		grams.add(asNGram(query.slice(index, index + gramLength)));
	}
	return Array.from(grams);
}

function includesOrdinal(postings: Uint32Array, ordinal: number): boolean {
	let low = 0;
	let high = postings.length - 1;
	while (low <= high) {
		const mid = (low + high) >>> 1;
		const value = postings[mid];
		if (value === ordinal) return true;
		if (value < ordinal) {
			low = mid + 1;
		} else {
			high = mid - 1;
		}
	}
	return false;
}

function insertBoundedResult<TEmoji extends FlatEmoji>(
	results: Array<SearchResult<TEmoji>>,
	result: SearchResult<TEmoji>,
	limit: number,
): void {
	if (limit <= 0) {
		results.push(result);
		return;
	}
	if (results.length < limit) {
		results.push(result);
		results.sort(compareSearchResults);
		return;
	}
	const lastIndex = results.length - 1;
	if (compareSearchResults(result, results[lastIndex]) >= 0) {
		return;
	}
	results[lastIndex] = result;
	results.sort(compareSearchResults);
}

export class EmojiSearchIndex<TEmoji extends FlatEmoji = FlatEmoji> {
	private readonly metas: ReadonlyArray<EmojiSearchMeta<TEmoji>>;
	private readonly gramsToOrdinals: ReadonlyMap<NGram, Uint32Array>;
	private readonly stats: EmojiSearchIndexStats;

	constructor(emojis: ReadonlyArray<TEmoji>) {
		this.metas = Object.freeze(
			emojis.map((emoji, order) => {
				const names = getEmojiNames(emoji);
				const lowerNames = names.map((name) => name.toLowerCase());
				const primaryName = names[0] ?? emoji.name;
				return {
					emoji,
					primaryName,
					lowerPrimaryName: primaryName.toLowerCase(),
					lowerNames,
					compactNames: lowerNames.map(compactName),
					compactKeywords: emoji.keywords?.map((keyword) => compactName(keyword.toLowerCase())) ?? [],
					order,
				} satisfies EmojiSearchMeta<TEmoji>;
			}),
		);
		const postings = new Map<NGram, Set<EmojiOrdinal>>();
		for (const meta of this.metas) {
			const ordinal = asOrdinal(meta.order);
			const indexedGrams = new Set<NGram>();
			for (const token of [...meta.compactNames, ...meta.compactKeywords]) {
				for (const gram of uniqueGramsForToken(token)) {
					indexedGrams.add(gram);
				}
			}
			for (const gram of indexedGrams) {
				let gramPostings = postings.get(gram);
				if (!gramPostings) {
					gramPostings = new Set<EmojiOrdinal>();
					postings.set(gram, gramPostings);
				}
				gramPostings.add(ordinal);
			}
		}
		let postingCount = 0;
		const frozenPostings = new Map<NGram, Uint32Array>();
		for (const [gram, ordinals] of postings) {
			const packedOrdinals = Uint32Array.from(ordinals);
			postingCount += packedOrdinals.length;
			frozenPostings.set(gram, packedOrdinals);
		}
		this.gramsToOrdinals = frozenPostings;
		this.stats = {
			emojiCount: this.metas.length,
			gramCount: this.gramsToOrdinals.size,
			postingCount,
		};
	}

	getStats(): EmojiSearchIndexStats {
		return this.stats;
	}

	search(query: string, options: EmojiSearchOptions<TEmoji> = {}): ReadonlyArray<TEmoji> {
		const normalizedQuery = normalizeQuery(query);
		if (!normalizedQuery) return this.metas.map((meta) => meta.emoji);
		const results: Array<SearchResult<TEmoji>> = [];
		const limit = options.count ?? 0;
		const addResult = (meta: EmojiSearchMeta<TEmoji>): void => {
			if (options.canUse && !options.canUse(meta.emoji)) return;
			const usageScore = options.getUsageScore?.(meta.emoji) ?? 0;
			insertBoundedResult(
				results,
				{
					emoji: meta.emoji,
					points: getMatchPoints(meta, normalizedQuery) * Math.max(1, usageScore / USAGE_SCORE_PER_BOOST),
					primaryName: meta.primaryName,
					order: meta.order,
				},
				limit,
			);
		};
		if (normalizedQuery.startsWith('-')) {
			for (const meta of this.metas) {
				if (meta.lowerNames.includes(normalizedQuery)) addResult(meta);
			}
		} else {
			const compactQuery = compactName(normalizedQuery);
			if (!compactQuery) return [];
			for (const ordinal of this.getCandidateOrdinals(compactQuery as NormalizedEmojiQuery)) {
				const meta = this.metas[ordinal];
				if (meta && matchesQuery(meta, compactQuery)) addResult(meta);
			}
		}
		if (limit <= 0) {
			results.sort(compareSearchResults);
		}
		return results.map((result) => result.emoji);
	}

	private getCandidateOrdinals(query: NormalizedEmojiQuery): Uint32Array {
		const grams = queryGrams(query);
		if (grams.length === 0) return EMPTY_POSTINGS;
		let rarestPostings: Uint32Array | null = null;
		const remainingPostings: Array<Uint32Array> = [];
		for (const gram of grams) {
			const postings = this.gramsToOrdinals.get(gram);
			if (!postings) return EMPTY_POSTINGS;
			if (!rarestPostings || postings.length < rarestPostings.length) {
				if (rarestPostings) remainingPostings.push(rarestPostings);
				rarestPostings = postings;
			} else {
				remainingPostings.push(postings);
			}
		}
		if (!rarestPostings) return EMPTY_POSTINGS;
		if (remainingPostings.length === 0) return rarestPostings;
		const intersection: Array<number> = [];
		for (const ordinal of rarestPostings) {
			let appearsInAllPostings = true;
			for (const postings of remainingPostings) {
				if (!includesOrdinal(postings, ordinal)) {
					appearsInAllPostings = false;
					break;
				}
			}
			if (appearsInAllPostings) intersection.push(ordinal);
		}
		return Uint32Array.from(intersection);
	}
}

export function createEmojiSearchIndex<const TEmoji extends FlatEmoji>(
	emojis: ReadonlyArray<TEmoji>,
): EmojiSearchIndex<TEmoji> {
	return new EmojiSearchIndex(emojis);
}
