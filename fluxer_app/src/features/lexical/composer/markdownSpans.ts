// SPDX-License-Identifier: AGPL-3.0-or-later

import {ParserFlags} from '@app/features/messaging/utils/markdown/parser/Enums';
import {
	isMarkdownParserReady,
	parseMarkdownAstWithSpans,
} from '@app/features/messaging/utils/markdown/parser/MarkdownParserWasm';
import type {Node} from '@app/features/messaging/utils/markdown/parser/Nodes';
import {parseSilentMessagePrefix} from '@app/features/messaging/utils/SilentMessagePrefix';
import {LRUMap} from '@app/lib/list/ListLruMap';

export const MarkdownHl = {
	none: 0,
	bold: 1 << 0,
	italic: 1 << 1,
	underline: 1 << 2,
	strike: 1 << 3,
	spoiler: 1 << 4,
	code: 1 << 5,
	heading: 1 << 6,
	blockquote: 1 << 7,
	subtext: 1 << 8,
	link: 1 << 9,
	codeBlock: 1 << 10,
	silent: 1 << 11,
	blockquoteMarker: 1 << 12,
} as const;

export type MarkdownHlFormat = number;

export interface MarkdownSpan {
	start: number;
	end: number;
	role: 'marker' | 'content';
	format: MarkdownHlFormat;
}

export interface SourceRange {
	start: number;
	end: number;
}

export interface MarkdownCodeBlock {
	start: number;
	bodyStart: number;
	contentStart: number;
	contentEnd: number;
	end: number;
}

export interface MarkdownToken extends SourceRange {
	node: Extract<Node, {type: 'Mention' | 'Emoji' | 'Timestamp'}>;
}

interface ComposerMarkdownAnalysis {
	nodes: ReadonlyArray<Node>;
	spans: ReadonlyArray<MarkdownSpan>;
	codeBlocks: ReadonlyArray<MarkdownCodeBlock>;
	links: ReadonlyArray<SourceRange>;
	tokens: ReadonlyArray<MarkdownToken>;
	textRanges: ReadonlyArray<SourceRange>;
	escapes: ReadonlySet<number>;
}

export const DEFAULT_COMPOSER_MARKDOWN_FLAGS =
	ParserFlags.ALLOW_SPOILERS |
	ParserFlags.ALLOW_HEADINGS |
	ParserFlags.ALLOW_CODE_BLOCKS |
	ParserFlags.ALLOW_BLOCKQUOTES |
	ParserFlags.ALLOW_MULTILINE_BLOCKQUOTES |
	ParserFlags.ALLOW_SUBTEXT |
	ParserFlags.ALLOW_LISTS |
	ParserFlags.ALLOW_MASKED_LINKS |
	ParserFlags.ALLOW_AUTOLINKS |
	ParserFlags.ALLOW_USER_MENTIONS |
	ParserFlags.ALLOW_ROLE_MENTIONS |
	ParserFlags.ALLOW_CHANNEL_MENTIONS |
	ParserFlags.ALLOW_EVERYONE_MENTIONS |
	ParserFlags.ALLOW_COMMAND_MENTIONS |
	ParserFlags.ALLOW_GUILD_NAVIGATIONS |
	ParserFlags.ALLOW_TABLES |
	ParserFlags.ALLOW_ALERTS |
	ParserFlags.ALLOW_CHECKBOX;

const ANALYSIS_CACHE_CAPACITY = 32;
const ROLE_CONTENT = 0;
const ROLE_MARKER = 1;
const BACKTICK = '`';

const EMPTY_ANALYSIS: ComposerMarkdownAnalysis = {
	nodes: [],
	spans: [],
	codeBlocks: [],
	links: [],
	tokens: [],
	textRanges: [],
	escapes: new Set(),
};

const WRAPPER_BITS: Partial<Record<Node['type'], number>> = {
	Strong: MarkdownHl.bold,
	Emphasis: MarkdownHl.italic,
	Underline: MarkdownHl.underline,
	Strikethrough: MarkdownHl.strike,
	Spoiler: MarkdownHl.spoiler,
};

const analysisCache = new LRUMap<string, ComposerMarkdownAnalysis>(ANALYSIS_CACHE_CAPACITY);

interface PaintContext {
	source: string;
	roles: Uint8Array;
	formats: Int32Array;
	covered: Uint8Array;
	codeBlocks: Array<MarkdownCodeBlock>;
	links: Array<SourceRange>;
	tokens: Array<MarkdownToken>;
	textRanges: Array<SourceRange>;
	escapes: Set<number>;
}

interface NodeSpan extends SourceRange {
	innerStart: number;
	innerEnd: number;
	hasInner: boolean;
}

export function analyzeComposerMarkdown(
	source: string,
	parserFlags = DEFAULT_COMPOSER_MARKDOWN_FLAGS,
): ComposerMarkdownAnalysis {
	if (source.length === 0) {
		return EMPTY_ANALYSIS;
	}
	const flags = parserFlags & DEFAULT_COMPOSER_MARKDOWN_FLAGS;
	const key = `${flags}\u0000${source}`;
	const cached = analysisCache.get(key);
	if (cached !== undefined) {
		return cached;
	}
	const analysis = buildAnalysis(source, flags);
	if (isMarkdownParserReady()) {
		analysisCache.set(key, analysis);
	}
	return analysis;
}

function buildAnalysis(source: string, flags: number): ComposerMarkdownAnalysis {
	let nodes: Array<Node>;
	try {
		nodes = parseMarkdownAstWithSpans(source, flags).nodes;
	} catch {
		nodes = [];
	}
	const ctx: PaintContext = {
		source,
		roles: new Uint8Array(source.length),
		formats: new Int32Array(source.length),
		covered: new Uint8Array(source.length),
		codeBlocks: [],
		links: [],
		tokens: [],
		textRanges: [],
		escapes: new Set(),
	};
	walk(nodes, MarkdownHl.none, 0, source.length, ctx);
	return {
		nodes,
		spans: collectSpans(ctx),
		codeBlocks: ctx.codeBlocks,
		links: ctx.links,
		tokens: ctx.tokens,
		textRanges: mergeRanges(ctx.textRanges),
		escapes: ctx.escapes,
	};
}

export function computeMarkdownHighlightSpans(
	source: string,
	parserFlags = DEFAULT_COMPOSER_MARKDOWN_FLAGS,
): ReadonlyArray<MarkdownSpan> {
	return analyzeComposerMarkdown(source, parserFlags).spans;
}

export function findMarkdownCodeBlocks(
	source: string,
	parserFlags = DEFAULT_COMPOSER_MARKDOWN_FLAGS,
): ReadonlyArray<MarkdownCodeBlock> {
	return analyzeComposerMarkdown(source, parserFlags).codeBlocks;
}

export function isCoveredByCode(spans: ReadonlyArray<MarkdownSpan>, start: number, end: number): boolean {
	return spans.some(
		(span) =>
			span.role === 'content' && (span.format & MarkdownHl.code) !== 0 && span.start <= start && span.end >= end,
	);
}

export function isInsideRange(ranges: ReadonlyArray<SourceRange>, index: number): boolean {
	return ranges.some((range) => index >= range.start && index < range.end);
}

export function longestBacktickRun(text: string): number {
	let longest = 0;
	let run = 0;
	for (const character of text) {
		run = character === BACKTICK ? run + 1 : 0;
		longest = Math.max(longest, run);
	}
	return longest;
}

export function closeOpenCodeFence(source: string): string {
	return `${source}\n${BACKTICK.repeat(Math.max(3, longestBacktickRun(source)))}`;
}

export function isInsideMarkdownCode(source: string, start: number, end: number, parserFlags?: number): boolean {
	if (!source.includes(BACKTICK)) {
		return false;
	}
	if (isCoveredByCode(computeMarkdownHighlightSpans(closeOpenCodeFence(source), parserFlags), start, end)) {
		return true;
	}
	const lineStart = source.lastIndexOf('\n', start - 1) + 1;
	if (!source.slice(lineStart, start).includes(BACKTICK)) {
		return false;
	}
	return isCoveredByCode(computeMarkdownHighlightSpans(`${source.slice(0, end)}${BACKTICK}`, parserFlags), start, end);
}

export function splitSpansByLine(
	spans: ReadonlyArray<MarkdownSpan>,
	lineSources: ReadonlyArray<string>,
): Array<Array<MarkdownSpan>> {
	const result: Array<Array<MarkdownSpan>> = [];
	let first = 0;
	let lineStart = 0;
	for (const lineSource of lineSources) {
		const lineEnd = lineStart + lineSource.length;
		while (first < spans.length && spans[first]!.end <= lineStart) {
			first += 1;
		}
		const lineSpans: Array<MarkdownSpan> = [];
		for (let index = first; index < spans.length && spans[index]!.start < lineEnd; index += 1) {
			const span = spans[index]!;
			const start = Math.max(span.start, lineStart) - lineStart;
			const end = Math.min(span.end, lineEnd) - lineStart;
			if (end > start) {
				lineSpans.push({...span, start, end});
			}
		}
		result.push(lineSpans);
		lineStart = lineEnd + 1;
	}
	return result;
}

export function markSilentMessagePrefix(
	spans: ReadonlyArray<MarkdownSpan>,
	source: string,
): ReadonlyArray<MarkdownSpan> {
	const prefix = parseSilentMessagePrefix(source);
	if (prefix == null) {
		return spans;
	}
	const pieces: Array<MarkdownSpan> = [];
	for (const span of spans) {
		const tokenStart = Math.min(Math.max(prefix.tokenStart, span.start), span.end);
		const tokenEnd = Math.min(Math.max(prefix.tokenEnd, span.start), span.end);
		pieces.push(
			{...span, end: tokenStart},
			{...span, start: tokenStart, end: tokenEnd, format: span.format | MarkdownHl.silent},
			{...span, start: tokenEnd},
		);
	}
	return coalesce(pieces);
}

function readNodeSpan(node: Node, limit: number): NodeSpan | null {
	const span = (node as {span?: unknown}).span;
	if (!Array.isArray(span) || (span.length !== 2 && span.length !== 4)) {
		return null;
	}
	if (!span.every((value) => typeof value === 'number' && Number.isInteger(value))) {
		return null;
	}
	const [start, end, innerStart = start, innerEnd = end] = span as Array<number>;
	if (
		start! < 0 ||
		end! > limit ||
		start! > end! ||
		innerStart! < start! ||
		innerEnd! > end! ||
		innerStart! > innerEnd!
	) {
		return null;
	}
	return {start: start!, end: end!, innerStart: innerStart!, innerEnd: innerEnd!, hasInner: span.length === 4};
}

function childNodes(node: Node): ReadonlyArray<Node> {
	switch (node.type) {
		case 'List':
			return node.items.flatMap((item) => item.children);
		case 'Table':
			return [node.header, ...node.rows];
		case 'TableRow':
			return node.cells;
		case 'Link':
			return node.text == null ? [] : [node.text];
		default:
			return 'children' in node ? node.children : [];
	}
}

function firstSpanStart(node: Node, limit: number): number | null {
	const span = readNodeSpan(node, limit);
	if (span != null) {
		return span.start;
	}
	for (const child of childNodes(node)) {
		const start = firstSpanStart(child, limit);
		if (start != null) {
			return start;
		}
	}
	return null;
}

function walk(
	nodes: ReadonlyArray<Node>,
	format: MarkdownHlFormat,
	from: number,
	to: number,
	ctx: PaintContext,
): number {
	let cursor = from;
	for (let index = 0; index < nodes.length; index += 1) {
		let limit = to;
		for (let next = index + 1; next < nodes.length; next += 1) {
			const start = firstSpanStart(nodes[next]!, ctx.source.length);
			if (start != null) {
				limit = Math.min(limit, start);
				break;
			}
		}
		cursor = visit(nodes[index]!, format, cursor, Math.max(cursor, limit), ctx);
	}
	return cursor;
}

function visit(node: Node, format: MarkdownHlFormat, from: number, to: number, ctx: PaintContext): number {
	const span = readNodeSpan(node, ctx.source.length);
	if (span == null) {
		return visitUnspanned(node, format, from, to, ctx);
	}
	switch (node.type) {
		case 'Mention':
		case 'Timestamp':
			paintCovered(ctx, span.start, span.end, ROLE_CONTENT, format);
			ctx.tokens.push({start: span.start, end: span.end, node});
			break;
		case 'Emoji':
			paintCovered(ctx, span.start, span.end, ROLE_CONTENT, format);
			ctx.tokens.push({start: span.start, end: span.end, node});
			if (node.kind.kind === 'Standard') {
				ctx.textRanges.push({start: span.start, end: span.end});
			}
			break;
		case 'InlineCode':
			paintInlineCode(ctx, span, format | MarkdownHl.code);
			break;
		case 'CodeBlock':
			paintCodeBlock(ctx, span, node.language != null, format | MarkdownHl.code | MarkdownHl.codeBlock);
			break;
		case 'Link':
			paintLink(ctx, node, span, format);
			break;
		case 'Blockquote':
		case 'Alert':
			paintBlockquote(ctx, node, span, format | MarkdownHl.blockquote, node.type === 'Alert');
			break;
		case 'Text':
			alignText(ctx, node.content, span.start, span.end, format);
			break;
		default:
			paintWrapper(ctx, node, span, format | (WRAPPER_BITS[node.type] ?? MarkdownHl.none));
			break;
	}
	return span.end;
}

function visitUnspanned(node: Node, format: MarkdownHlFormat, from: number, to: number, ctx: PaintContext): number {
	switch (node.type) {
		case 'Text':
			return alignText(ctx, node.content, from, to, format);
		case 'Heading':
			return walk(node.children, format | MarkdownHl.heading, from, to, ctx);
		case 'Subtext': {
			const end = walk(node.children, format | MarkdownHl.subtext, from, to, ctx);
			paintUncoveredMarkers(ctx, skipNewlines(ctx.source, from, end), end, format | MarkdownHl.subtext, false);
			return end;
		}
		case 'Table':
		case 'TableRow': {
			const end = walk(childNodes(node), format, from, to, ctx);
			paintUncoveredMarkers(ctx, skipNewlines(ctx.source, from, end), end, format, true);
			return end;
		}
		default:
			return walk(childNodes(node), nodeChildFormat(node, format), from, to, ctx);
	}
}

function skipNewlines(source: string, from: number, to: number): number {
	let position = from;
	while (position < to && source[position] === '\n') {
		position += 1;
	}
	return position;
}

function nodeChildFormat(node: Node, format: MarkdownHlFormat): MarkdownHlFormat {
	switch (node.type) {
		case 'Blockquote':
		case 'Alert':
			return format | MarkdownHl.blockquote;
		case 'Link':
			return format | MarkdownHl.link;
		default:
			return format | (WRAPPER_BITS[node.type] ?? MarkdownHl.none);
	}
}

function paint(ctx: PaintContext, start: number, end: number, role: number, format: MarkdownHlFormat): void {
	ctx.roles.fill(role, start, end);
	ctx.formats.fill(format, start, end);
}

function paintCovered(ctx: PaintContext, start: number, end: number, role: number, format: MarkdownHlFormat): void {
	paint(ctx, start, end, role, format);
	ctx.covered.fill(1, start, end);
}

function isLineWhitespace(character: string | undefined): boolean {
	return character === ' ' || character === '\t' || character === '\r' || character === '\n';
}

function paintUncoveredMarkers(
	ctx: PaintContext,
	start: number,
	end: number,
	format: MarkdownHlFormat,
	includeWhitespace: boolean,
): void {
	for (let position = start; position < end; position += 1) {
		const character = ctx.source[position];
		if (ctx.covered[position] === 0 && character !== '\n' && (includeWhitespace || !isLineWhitespace(character))) {
			paint(ctx, position, position + 1, ROLE_MARKER, format);
		}
	}
	ctx.covered.fill(1, start, end);
}

function paintWrapper(ctx: PaintContext, node: Node, span: NodeSpan, format: MarkdownHlFormat): void {
	paint(ctx, span.start, span.end, ROLE_CONTENT, format);
	walk(childNodes(node), format, span.innerStart, span.innerEnd, ctx);
	if (span.hasInner) {
		paintDelimiter(ctx, span.start, span.innerStart, format);
		paintDelimiter(ctx, span.innerEnd, span.end, format);
		ctx.covered.fill(1, span.start, span.end);
		return;
	}
	paintUncoveredMarkers(ctx, span.start, span.end, format, false);
}

function paintDelimiter(ctx: PaintContext, start: number, end: number, format: MarkdownHlFormat): void {
	for (let position = start; position < end; position += 1) {
		if (!isLineWhitespace(ctx.source[position])) {
			paint(ctx, position, position + 1, ROLE_MARKER, format);
		}
	}
}

function alignText(ctx: PaintContext, content: string, from: number, to: number, format: MarkdownHlFormat): number {
	const {source} = ctx;
	let position = from;
	let index = 0;
	let runStart = -1;
	const closeRun = (end: number) => {
		if (runStart >= 0 && end > runStart) {
			ctx.textRanges.push({start: runStart, end});
		}
		runStart = -1;
	};
	const take = (length: number, role: number) => {
		if (runStart < 0) {
			runStart = position;
		}
		paintCovered(ctx, position, position + length, role, format);
		position += length;
	};
	while (index < content.length && position < to) {
		const current = source[position];
		const expected = content[index];
		if (current === '\\' && position + 1 < to && source[position + 1] === expected && expected !== '\\') {
			ctx.escapes.add(position);
			take(1, ROLE_MARKER);
			take(1, ROLE_CONTENT);
			index += 1;
			continue;
		}
		if (current === '\\' && expected === '\\' && source[position + 1] === '\\') {
			ctx.escapes.add(position);
			take(1, ROLE_MARKER);
			take(1, ROLE_CONTENT);
			index += 1;
			continue;
		}
		if (current === expected || (isLineWhitespace(current) && isLineWhitespace(expected))) {
			take(1, ROLE_CONTENT);
			index += 1;
			continue;
		}
		if (current === '\\') {
			ctx.escapes.add(position);
			take(1, ROLE_MARKER);
			continue;
		}
		const found = source.indexOf(expected!, position);
		if (found < 0 || found >= to) {
			index += 1;
			continue;
		}
		closeRun(position);
		position += 1;
	}
	closeRun(position);
	return position;
}

function countRun(source: string, start: number, step: 1 | -1, limit: number): number {
	let length = 0;
	let position = step === 1 ? start : start - 1;
	while ((step === 1 ? position < limit : position >= limit) && source[position] === BACKTICK) {
		length += 1;
		position += step;
	}
	return length;
}

function paintInlineCode(ctx: PaintContext, span: NodeSpan, format: MarkdownHlFormat): void {
	paintCovered(ctx, span.start, span.end, ROLE_CONTENT, format);
	const opening = span.hasInner ? span.innerStart - span.start : countRun(ctx.source, span.start, 1, span.end);
	const closing = span.hasInner
		? span.end - span.innerEnd
		: Math.min(countRun(ctx.source, span.end, -1, span.start + opening), opening);
	paint(ctx, span.start, span.start + opening, ROLE_MARKER, format);
	paint(ctx, span.end - closing, span.end, ROLE_MARKER, format);
}

function paintCodeBlock(ctx: PaintContext, span: NodeSpan, hasLanguage: boolean, format: MarkdownHlFormat): void {
	const {source} = ctx;
	paintCovered(ctx, span.start, span.end, ROLE_CONTENT, format);
	let fenceStart = span.start;
	while (fenceStart < span.end && isLineWhitespace(source[fenceStart])) {
		fenceStart += 1;
	}
	const bodyStart = fenceStart + countRun(source, fenceStart, 1, span.end);
	let closingEnd = span.end;
	while (closingEnd > bodyStart && isLineWhitespace(source[closingEnd - 1])) {
		closingEnd -= 1;
	}
	const closing = countRun(source, closingEnd, -1, bodyStart);
	if (bodyStart - fenceStart < 3 || closing === 0) {
		return;
	}
	const openingLineEnd = source.indexOf('\n', bodyStart);
	const fallbackContentEnd = closingEnd - closing;
	const multiline = openingLineEnd >= 0 && openingLineEnd < fallbackContentEnd;
	const info = multiline ? source.slice(bodyStart, openingLineEnd) : '';
	const fallbackContentStart = multiline && (hasLanguage || info.trim() === '') ? openingLineEnd + 1 : bodyStart;
	const contentStart = span.hasInner ? Math.max(span.innerStart, bodyStart) : fallbackContentStart;
	const contentEnd = span.hasInner ? Math.min(span.innerEnd, fallbackContentEnd) : fallbackContentEnd;
	paint(ctx, span.start, contentStart, ROLE_MARKER, format);
	paint(ctx, contentEnd, closingEnd, ROLE_MARKER, format);
	paint(ctx, closingEnd, span.end, ROLE_CONTENT, format & ~(MarkdownHl.code | MarkdownHl.codeBlock));
	ctx.codeBlocks.push({start: fenceStart, bodyStart, contentStart, contentEnd, end: closingEnd});
}

function paintLink(
	ctx: PaintContext,
	node: Extract<Node, {type: 'Link'}>,
	span: NodeSpan,
	format: MarkdownHlFormat,
): void {
	ctx.links.push({start: span.start, end: span.end});
	if (node.text != null) {
		paint(ctx, span.start, span.end, ROLE_MARKER, format);
		const textStart = span.hasInner ? span.innerStart : span.start;
		const textEnd = span.hasInner ? span.innerEnd : span.end;
		walk([node.text], format | MarkdownHl.link, textStart, textEnd, ctx);
		ctx.covered.fill(1, span.start, span.end);
		return;
	}
	paintCovered(ctx, span.start, span.end, ROLE_CONTENT, format | MarkdownHl.link);
	if (span.hasInner) {
		paint(ctx, span.start, span.innerStart, ROLE_CONTENT, format);
		paint(ctx, span.innerEnd, span.end, ROLE_CONTENT, format);
	} else if (ctx.source[span.start] === '<' && ctx.source[span.end - 1] === '>' && span.end - span.start > 2) {
		paint(ctx, span.start, span.start + 1, ROLE_CONTENT, format);
		paint(ctx, span.end - 1, span.end, ROLE_CONTENT, format);
	}
}

function quoteArrowCount(ctx: PaintContext, position: number, end: number): number {
	if (position >= end || ctx.covered[position] === 1 || ctx.source[position] !== '>') {
		return 0;
	}
	return ctx.source.startsWith('>>>', position) ? 3 : 1;
}

function paintBlockquote(
	ctx: PaintContext,
	node: Node,
	span: NodeSpan,
	format: MarkdownHlFormat,
	alert: boolean,
): void {
	const {source} = ctx;
	paint(ctx, span.start, span.end, ROLE_CONTENT, format);
	walk(childNodes(node), format, span.innerStart, span.innerEnd, ctx);
	let position = span.start;
	while (position < span.end) {
		if (ctx.covered[position] === 1) {
			position += 1;
			continue;
		}
		if (position === 0 || source[position - 1] === '\n') {
			let quote = position;
			while (quote < span.end && ctx.covered[quote] === 0 && (source[quote] === ' ' || source[quote] === '\t')) {
				quote += 1;
			}
			const arrows = quoteArrowCount(ctx, quote, span.end);
			if (arrows > 0) {
				let markerEnd = quote + arrows;
				if (markerEnd < span.end && source[markerEnd] === ' ' && ctx.covered[markerEnd] === 0) {
					markerEnd += 1;
				}
				const quoteBit = alert && arrows === 3 ? MarkdownHl.none : MarkdownHl.blockquoteMarker;
				paint(ctx, position, markerEnd, ROLE_MARKER, format | quoteBit);
				position = markerEnd;
				continue;
			}
		}
		if (!isLineWhitespace(source[position])) {
			paint(ctx, position, position + 1, ROLE_MARKER, format);
		}
		position += 1;
	}
	ctx.covered.fill(1, span.start, span.end);
}

function collectSpans(ctx: PaintContext): Array<MarkdownSpan> {
	const spans: Array<MarkdownSpan> = [];
	const length = ctx.source.length;
	let runStart = 0;
	for (let position = 1; position <= length; position += 1) {
		if (
			position < length &&
			ctx.roles[position] === ctx.roles[runStart] &&
			ctx.formats[position] === ctx.formats[runStart]
		) {
			continue;
		}
		spans.push({
			start: runStart,
			end: position,
			role: ctx.roles[runStart] === ROLE_MARKER ? 'marker' : 'content',
			format: ctx.formats[runStart]!,
		});
		runStart = position;
	}
	return spans;
}

function mergeRanges(ranges: Array<SourceRange>): Array<SourceRange> {
	const sorted = [...ranges].sort((left, right) => left.start - right.start);
	const merged: Array<SourceRange> = [];
	for (const range of sorted) {
		const last = merged[merged.length - 1];
		if (last != null && range.start <= last.end) {
			last.end = Math.max(last.end, range.end);
		} else {
			merged.push({...range});
		}
	}
	return merged;
}

function coalesce(spans: Array<MarkdownSpan>): Array<MarkdownSpan> {
	const out: Array<MarkdownSpan> = [];
	for (const span of spans) {
		if (span.end <= span.start) {
			continue;
		}
		const last = out[out.length - 1];
		if (last != null && last.role === span.role && last.format === span.format && last.end === span.start) {
			last.end = span.end;
		} else {
			out.push({...span});
		}
	}
	return out;
}
