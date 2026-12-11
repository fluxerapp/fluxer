// SPDX-License-Identifier: AGPL-3.0-or-later

import UnicodeEmojis from '@app/features/expressions/utils/UnicodeEmojis';
import {analyzeComposerMarkdown, isInsideRange} from '@app/features/lexical/composer/markdownSpans';

function hasLeadingBoundary(content: string, index: number): boolean {
	return index === 0 || /\s/u.test(content[index - 1] ?? '');
}

function hasTrailingBoundary(content: string, index: number): boolean {
	return index >= content.length || content[index] === ' ';
}

function shortcutToEmoji(shortcut: string): string | null {
	const name = UnicodeEmojis.convertShortcutToName(shortcut, false);
	if (!name) {
		return null;
	}
	const surrogate = UnicodeEmojis.surrogateForName(name);
	return surrogate || null;
}

function matchEmoticonAt(content: string, index: number, end: number): {shortcut: string; emoji: string} | null {
	if (!hasLeadingBoundary(content, index)) {
		return null;
	}
	const match = UnicodeEmojis.EMOTICON_PREFIX_RE.exec(content.slice(index, end));
	if (match == null) {
		return null;
	}
	const shortcut = match[1] ?? match[0];
	if (!hasTrailingBoundary(content, index + shortcut.length)) {
		return null;
	}
	const emoji = shortcutToEmoji(shortcut);
	return emoji == null ? null : {shortcut, emoji};
}

export function convertEmoticonsToEmoji(content: string): string {
	if (content.length === 0) {
		return content;
	}
	const analysis = analyzeComposerMarkdown(content);
	const pieces: Array<string> = [];
	let cursor = 0;
	for (const range of analysis.textRanges) {
		let index = range.start;
		while (index < range.end) {
			const match = isInsideRange(analysis.links, index) ? null : matchEmoticonAt(content, index, range.end);
			if (match == null) {
				index++;
				continue;
			}
			pieces.push(content.slice(cursor, index), match.emoji);
			index += match.shortcut.length;
			cursor = index;
		}
	}
	pieces.push(content.slice(cursor));
	return pieces.join('');
}
