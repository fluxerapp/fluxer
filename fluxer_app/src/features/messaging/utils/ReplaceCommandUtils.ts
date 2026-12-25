// SPDX-License-Identifier: AGPL-3.0-or-later

import {escapeRegex} from '@app/features/messaging/utils/RegexUtils';

const TRAILING_LINE_BREAKS_REGEX = /[\r\n]+$/;

interface ReplaceCommand {
	source: string;
	replacement: string;
	global: boolean;
}

function readReplaceSegment(text: string, start: number): {value: string; end: number} {
	let value = '';
	for (let i = start; i < text.length; i++) {
		const char = text[i];
		const next = text[i + 1];
		if (char === '\\' && (next === '/' || next === '\\')) {
			value += next;
			i++;
		} else if (char === '/') {
			return {value, end: i};
		} else {
			value += char;
		}
	}
	return {value, end: -1};
}

export function parseReplaceCommand(content: string): ReplaceCommand | null {
	const text = content.trimStart().replace(TRAILING_LINE_BREAKS_REGEX, '');
	if (!text.startsWith('s/')) {
		return null;
	}
	const source = readReplaceSegment(text, 2);
	if (source.end === -1 || !source.value) {
		return null;
	}
	const replacement = readReplaceSegment(text, source.end + 1);
	if (replacement.end === -1) {
		// text is "s/<source>/<replacement>"
		return {
			source: source.value,
			replacement: replacement.value,
			global: false,
		};
	}
	const flag = text.slice(replacement.end + 1);
	if (flag !== '' && flag !== 'g') {
		return null;
	}
	// text is "s/<source>/<replacement>/[g]"
	return {
		source: source.value,
		replacement: replacement.value,
		global: flag === 'g',
	};
}

const REPLACE_PATTERN_CACHE = new Map<string, RegExp>();
const REPLACE_PATTERN_LIMIT = 64;
const REPLACE_PATTERN_KEY_SEPARATOR = '\u0000';

function getReplacePattern(source: string, global: boolean): RegExp {
	const key = `${global ? 'g' : ''}${REPLACE_PATTERN_KEY_SEPARATOR}${source}`;
	const cached = REPLACE_PATTERN_CACHE.get(key);
	if (cached) return cached;
	const compiled = new RegExp(escapeRegex(source), global ? 'g' : '');
	if (REPLACE_PATTERN_CACHE.size >= REPLACE_PATTERN_LIMIT) REPLACE_PATTERN_CACHE.clear();
	REPLACE_PATTERN_CACHE.set(key, compiled);
	return compiled;
}

export function executeReplaceCommand(text: string, command: ReplaceCommand): string {
	const regex = getReplacePattern(command.source, command.global);
	return text.replace(regex, command.replacement.replace(/\$/g, '$$$$'));
}

export function isReplaceCommand(content: string): boolean {
	return parseReplaceCommand(content) !== null;
}
