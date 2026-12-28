// SPDX-License-Identifier: AGPL-3.0-or-later

import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

export interface TextReplacement {
	from: string;
	to: string;
}

export const MAX_REPLACEMENTS = 50;
export const MAX_FROM_LENGTH = 60;
export const MAX_TO_LENGTH = 300;

// Code, links, mentions and custom emoji have to reach the chat exactly as they were typed.
const LEFT_ALONE = '```[\\s\\S]*?```|`[^`\\n]+`|https?://\\S+|<[^>\\s]+>';
const WORD_CHARACTER = /[\p{L}\p{N}_]/u;

export function parseTextReplacements(value: unknown): Array<TextReplacement> {
	if (!Array.isArray(value)) return [];
	const replacements: Array<TextReplacement> = [];
	for (const entry of value.slice(0, MAX_REPLACEMENTS)) {
		if (!isRecord(entry) || typeof entry.from !== 'string' || typeof entry.to !== 'string') continue;
		const from = entry.from.trim().slice(0, MAX_FROM_LENGTH);
		if (from !== '') replacements.push({from, to: entry.to.slice(0, MAX_TO_LENGTH)});
	}
	return replacements;
}

function toPattern(from: string): string {
	const before = WORD_CHARACTER.test([...from][0] ?? '') ? '(?<![\\p{L}\\p{N}_])' : '';
	const after = WORD_CHARACTER.test([...from].at(-1) ?? '') ? '(?![\\p{L}\\p{N}_])' : '';
	return `${before}${from.replace(/[\\^$.*+?()[\]{}|/-]/g, '\\$&')}${after}`;
}

/** Swaps whole words in a single pass, so that one replacement never sets off another. */
export function applyTextReplacements(text: string, replacements: ReadonlyArray<TextReplacement>): string {
	if (replacements.length === 0 || text === '') return text;
	const byText = new Map(replacements.map(({from, to}) => [from.toLowerCase(), to]));
	const patterns = [...replacements].sort((a, b) => b.from.length - a.from.length).map(({from}) => toPattern(from));
	const matcher = new RegExp(`(${LEFT_ALONE})|${patterns.join('|')}`, 'giu');
	return text.replace(matcher, (match, leftAlone?: string) => {
		if (leftAlone !== undefined) return match;
		return byText.get(match.toLowerCase()) ?? match;
	});
}
