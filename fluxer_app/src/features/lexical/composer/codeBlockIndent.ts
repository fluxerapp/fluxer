// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	closeOpenCodeFence,
	computeMarkdownHighlightSpans,
	DEFAULT_COMPOSER_MARKDOWN_FLAGS,
	findMarkdownCodeBlocks,
	MarkdownHl,
} from '@app/features/lexical/composer/markdownSpans';

const INDENT = '\t';
const SPACE_INDENT_WIDTH = 4;
const LEADING_SPACE_RE = /^[ \t\r]+/;
const INVISIBLE_RE =
	/[\p{White_Space}\0\u00ad\u061c\u115f\u1160\u180e\u200b-\u200f\u202a-\u202e\u2060-\u2069\u2800\u3164\ufeff\uffa0]|\u034f|\u17b4|\u17b5|[\ufe00-\ufe0f]|[\u{e0100}-\u{e01ef}]/gu;

interface CodeIndentEdit {
	start: number;
	end: number;
	text: string;
}

interface CodeIndentPlan {
	edits: Array<CodeIndentEdit>;
	selectionStart: number;
	selectionEnd: number;
}

export interface CodeBlockBody {
	start: number;
	end: number;
}

interface PhysicalLine {
	start: number;
	end: number;
	contentStart: number;
	text: string;
	isCodeContent: boolean;
}

function trimStart(text: string): string {
	return text.replace(LEADING_SPACE_RE, '');
}

export function hasVisibleContent(text: string): boolean {
	return text.replace(INVISIBLE_RE, '') !== '';
}

export function findCodeBlockBodies(text: string, parserFlags = DEFAULT_COMPOSER_MARKDOWN_FLAGS): Array<CodeBlockBody> {
	const bodies: Array<CodeBlockBody> = findMarkdownCodeBlocks(text, parserFlags).map((block) => ({
		start: block.bodyStart,
		end: block.contentEnd,
	}));
	if (!text.includes('`')) {
		return bodies;
	}
	for (const block of findMarkdownCodeBlocks(closeOpenCodeFence(text), parserFlags)) {
		if (block.contentEnd > text.length) {
			bodies.push({start: block.bodyStart, end: text.length});
		}
	}
	return bodies;
}

export function isOffsetInsideCodeBlock(text: string, offset: number): boolean {
	return findCodeBlockBodies(text).some((body) => body.start <= offset && offset <= body.end);
}

function quoteContentStarts(text: string): Array<number> {
	const starts: Array<number> = [];
	for (const span of computeMarkdownHighlightSpans(text)) {
		if (
			span.role === 'marker' &&
			(span.format & MarkdownHl.blockquoteMarker) !== 0 &&
			(span.start === 0 || text[span.start - 1] === '\n')
		) {
			starts.push(span.end);
		}
	}
	return starts;
}

function scanLines(text: string): Array<PhysicalLine> {
	const bodies = findCodeBlockBodies(text);
	const quoteStarts = quoteContentStarts(text);
	const lines: Array<PhysicalLine> = [];
	let start = 0;
	for (const content of text.split('\n')) {
		const end = start + content.length;
		const contentStart = quoteStarts.reduce(
			(current, offset) => (current <= offset && offset <= end ? offset : current),
			start,
		);
		lines.push({
			start,
			end,
			contentStart,
			text: text.slice(contentStart, end),
			isCodeContent: bodies.some(
				(body) =>
					contentStart >= body.start && (end <= body.end || trimStart(text.slice(contentStart, body.end)) !== ''),
			),
		});
		start = end + 1;
	}
	return lines;
}

function lineAt(lines: Array<PhysicalLine>, offset: number): number {
	for (let i = 0; i < lines.length; i += 1) {
		if (offset >= lines[i]!.start && offset <= lines[i]!.end) {
			return i;
		}
	}
	return lines.length - 1;
}

export function analyzeCodeIndent(
	text: string,
	selectionStart: number,
	selectionEnd: number,
	unindent: boolean,
): CodeIndentPlan | null {
	const lines = scanLines(text);
	const startLine = lineAt(lines, selectionStart);
	let endLine = lineAt(lines, selectionEnd);
	if (selectionEnd > selectionStart && selectionEnd === lines[endLine]!.start && endLine > 0) {
		endLine -= 1;
	}
	for (let i = startLine; i <= endLine; i += 1) {
		if (!lines[i]!.isCodeContent) {
			return null;
		}
	}
	if (!unindent && selectionStart === selectionEnd) {
		return {
			edits: [{start: selectionStart, end: selectionStart, text: INDENT}],
			selectionStart: selectionStart + INDENT.length,
			selectionEnd: selectionStart + INDENT.length,
		};
	}
	const rangeStart = Math.max(selectionStart, lines[startLine]!.contentStart);
	const rangeEnd = Math.max(rangeStart, selectionEnd);
	const edits: Array<CodeIndentEdit> = [];
	let startDelta = 0;
	let endDelta = 0;
	for (let i = startLine; i <= endLine; i += 1) {
		const line = lines[i]!;
		if (unindent) {
			let removed = 0;
			if (line.text.startsWith(INDENT)) {
				removed = 1;
			} else {
				while (removed < SPACE_INDENT_WIDTH && line.text[removed] === ' ') {
					removed += 1;
				}
			}
			if (removed === 0) {
				continue;
			}
			edits.push({start: line.contentStart, end: line.contentStart + removed, text: ''});
			startDelta -= Math.min(removed, Math.max(0, rangeStart - line.contentStart));
			endDelta -= Math.min(removed, Math.max(0, rangeEnd - line.contentStart));
		} else {
			edits.push({start: line.contentStart, end: line.contentStart, text: INDENT});
			if (line.contentStart <= rangeStart) {
				startDelta += INDENT.length;
			}
			if (line.contentStart <= rangeEnd) {
				endDelta += INDENT.length;
			}
		}
	}
	if (edits.length === 0) {
		return null;
	}
	return {
		edits,
		selectionStart: Math.max(0, rangeStart + startDelta),
		selectionEnd: Math.max(0, rangeEnd + endDelta),
	};
}
