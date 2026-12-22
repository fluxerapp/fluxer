// SPDX-License-Identifier: AGPL-3.0-or-later

import {analyzeComposerMarkdown, type SourceRange} from '@app/features/lexical/composer/markdownSpans';

const TYPED_EMOJI_SHORTCODE_PATTERN = /:([\p{L}\p{N}_+~.-]{2,}):/u;

export interface TypedEmojiMatch {
	start: number;
	end: number;
	name: string;
}

export interface TypedEmojiSource {
	source: string;
	textRanges: ReadonlyArray<SourceRange>;
	escapes: ReadonlySet<number>;
}

export function readTypedEmojiSource(source: string, parserFlags?: number): TypedEmojiSource {
	const analysis = analyzeComposerMarkdown(source, parserFlags);
	return {source, textRanges: analysis.textRanges, escapes: analysis.escapes};
}

export function findTypedEmojiShortcode(typed: TypedEmojiSource, startIndex = 0): TypedEmojiMatch | null {
	if (!typed.source.includes(':')) {
		return null;
	}
	for (const range of typed.textRanges) {
		if (range.end <= startIndex) {
			continue;
		}
		const pattern = new RegExp(TYPED_EMOJI_SHORTCODE_PATTERN.source, 'gu');
		pattern.lastIndex = Math.max(range.start, startIndex);
		const text = typed.source.slice(0, range.end);
		let match = pattern.exec(text);
		while (match != null) {
			if (!typed.escapes.has(match.index - 1)) {
				return {start: match.index, end: match.index + match[0].length, name: match[1]!};
			}
			match = pattern.exec(text);
		}
	}
	return null;
}

export function findTypedEmojiShortcodes(typed: TypedEmojiSource): Array<TypedEmojiMatch> {
	const matches: Array<TypedEmojiMatch> = [];
	let match = findTypedEmojiShortcode(typed);
	while (match != null) {
		matches.push(match);
		match = findTypedEmojiShortcode(typed, match.end);
	}
	return matches;
}
