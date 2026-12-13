// SPDX-License-Identifier: AGPL-3.0-or-later

const EXTEND = String.raw`\p{M}\u200C\uFE0E\uFE0F\u{1F3FB}-\u{1F3FF}\u{E0020}-\u{E007F}`;
const LINKING_VIRAMA = String.raw`[\u094D\u09CD\u0ACD\u0B4D\u0C4D\u0D4D]`;
const LINKING_CONSONANT = String.raw`(?=\p{Lo})[\p{sc=Deva}\p{sc=Beng}\p{sc=Gujr}\p{sc=Orya}\p{sc=Telu}\p{sc=Mlym}]`;
const HANGUL_L = String.raw`[\u1100-\u115F\uA960-\uA97C]`;
const HANGUL_V = String.raw`[\u1160-\u11A7\uD7B0-\uD7C6]`;
const HANGUL_T = String.raw`[\u11A8-\u11FF\uD7CB-\uD7FB]`;
const HANGUL_VOWEL_RUN = String.raw`[\uAC00-\uD7A3\u1160-\u11A7\uD7B0-\uD7C6]${HANGUL_V}*${HANGUL_T}*`;
const HANGUL_SYLLABLE = `${HANGUL_L}+(?:${HANGUL_VOWEL_RUN})?|${HANGUL_VOWEL_RUN}|${HANGUL_T}+`;
const LINKED_CONSONANTS = String.raw`${LINKING_CONSONANT}(?:[\p{M}\u200D]*${LINKING_VIRAMA}[\p{M}\u200D]*${LINKING_CONSONANT})*`;
const CLUSTER_TAIL = String.raw`[${EXTEND}\u200D]*`;
const EMOJI_TAIL = String.raw`(?:[${EXTEND}]|\u200D(?:\p{Extended_Pictographic})?)*`;
const FALLBACK_CLUSTER_SOURCE = String.raw`\r\n|\p{Cc}|\p{Extended_Pictographic}${EMOJI_TAIL}|(?:\p{RI}{2}|${HANGUL_SYLLABLE}|${LINKED_CONSONANTS}|[^])${CLUSTER_TAIL}`;

let segmenter: Intl.Segmenter | null | undefined;
let fallbackCluster: RegExp | undefined;

function getSegmenter(): Intl.Segmenter | null {
	if (segmenter === undefined) {
		segmenter =
			typeof Intl !== 'undefined' && typeof Intl.Segmenter === 'function'
				? new Intl.Segmenter('en', {granularity: 'grapheme'})
				: null;
	}
	return segmenter;
}

export function splitGraphemes(value: string): Array<string> {
	const graphemeSegmenter = getSegmenter();
	if (graphemeSegmenter !== null) {
		return Array.from(graphemeSegmenter.segment(value), ({segment}) => segment);
	}
	fallbackCluster ??= new RegExp(FALLBACK_CLUSTER_SOURCE, 'gu');
	return value.match(fallbackCluster) ?? [];
}

export function countGraphemes(value: string): number {
	return splitGraphemes(value).length;
}
