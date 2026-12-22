// SPDX-License-Identifier: AGPL-3.0-or-later

import {hasVisibleContent} from '@app/features/lexical/composer/codeBlockIndent';
import {
	findMarkdownCodeBlocks,
	longestBacktickRun,
	type MarkdownCodeBlock,
} from '@app/features/lexical/composer/markdownSpans';

const MIN_FENCE_LENGTH = 3;

interface CodeBlockWrapEdit {
	start: number;
	end: number;
	text: string;
}

export interface CodeBlockWrapPlan {
	wrapped: boolean;
	opening: CodeBlockWrapEdit;
	closing: CodeBlockWrapEdit;
	selectionStart: number;
	selectionEnd: number;
}

interface FencedBlock {
	start: number;
	contentStart: number;
	contentEnd: number;
	end: number;
}

function isLineStart(text: string, offset: number): boolean {
	return offset === 0 || text[offset - 1] === '\n';
}

function isLineEnd(text: string, offset: number): boolean {
	return offset === text.length || text[offset] === '\n';
}

function closingLineEnd(text: string, offset: number): number {
	let end = offset;
	while (text[end] === ' ' || text[end] === '\t' || text[end] === '\r') {
		end += 1;
	}
	return isLineEnd(text, end) ? end : -1;
}

function isInsideBlock(blocks: ReadonlyArray<MarkdownCodeBlock>, offset: number): boolean {
	return blocks.some((block) => block.bodyStart <= offset && offset <= block.contentEnd);
}

function findFencedBlocks(text: string, blocks: ReadonlyArray<MarkdownCodeBlock>): Array<FencedBlock> {
	return blocks.flatMap((block) => {
		const end = closingLineEnd(text, block.end);
		const fenced =
			end >= 0 &&
			isLineStart(text, block.start) &&
			block.contentStart > block.bodyStart &&
			block.contentEnd > block.contentStart &&
			text[block.contentEnd - 1] === '\n';
		return fenced
			? [{start: block.start, contentStart: block.contentStart, contentEnd: block.contentEnd - 1, end}]
			: [];
	});
}

function fenceFor(content: string): string {
	return '`'.repeat(Math.max(MIN_FENCE_LENGTH, longestBacktickRun(content) + 1));
}

export function planCodeBlockWrap(text: string, start: number, end: number): CodeBlockWrapPlan | null {
	let contentStart = start;
	while (contentStart < end && text[contentStart] === '\n') {
		contentStart += 1;
	}
	let contentEnd = end;
	while (contentEnd > contentStart && text[contentEnd - 1] === '\n') {
		contentEnd -= 1;
	}
	if (contentStart === contentEnd) {
		return null;
	}
	const blocks = findMarkdownCodeBlocks(text);
	const block = findFencedBlocks(text, blocks).find(
		(candidate) =>
			(candidate.contentStart === contentStart && candidate.contentEnd === contentEnd) ||
			(candidate.start === contentStart && candidate.end === contentEnd),
	);
	if (block != null) {
		return {
			wrapped: true,
			opening: {start: block.start, end: block.contentStart, text: ''},
			closing: {start: block.contentEnd, end: block.end, text: ''},
			selectionStart: block.start,
			selectionEnd: block.start + block.contentEnd - block.contentStart,
		};
	}
	const content = text.slice(contentStart, contentEnd);
	if (
		!text.slice(start, end).includes('\n') ||
		!hasVisibleContent(content) ||
		isInsideBlock(blocks, contentStart) ||
		isInsideBlock(blocks, contentEnd)
	) {
		return null;
	}
	const fence = fenceFor(content);
	const opening = `${isLineStart(text, contentStart) ? '' : '\n'}${fence}\n`;
	const closing = `\n${fence}${isLineEnd(text, contentEnd) ? '' : '\n'}`;
	return {
		wrapped: false,
		opening: {start: contentStart, end: contentStart, text: opening},
		closing: {start: contentEnd, end: contentEnd, text: closing},
		selectionStart: contentStart + opening.length,
		selectionEnd: contentEnd + opening.length,
	};
}
