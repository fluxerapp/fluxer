// SPDX-License-Identifier: AGPL-3.0-or-later

import {convertToCodePoints} from '@app/features/expressions/utils/EmojiCodepointUtils';
import {flattenAST} from '@app/features/messaging/utils/markdown/parser/AstUtils';
import {getEmojiParserConfig} from '@app/features/messaging/utils/markdown/parser/EmojiParsers';
import type {Node} from '@app/features/messaging/utils/markdown/parser/Nodes';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {LRUMap} from '@app/lib/list/ListLruMap';
import type {ContentRefs} from '@fluxer/markdown_parser/ts/ContentRefs';
import {resolveLinkUrl} from '@fluxer/markdown_parser/ts/ResolveLinkUrl';
import markdownParserWasmUrl from '@pkgs/markdown_parser/markdown_parser.wasm';
import {observable, runInAction} from 'mobx';

type ParseExport = (
	inputPtr: number,
	inputLen: number,
	flags: number,
	emojiContextPtr: number,
	emojiContextLen: number,
	outPtr: number,
) => number;

interface WasmExports {
	memory: {buffer: ArrayBuffer};
	markdown_alloc(len: number): number;
	markdown_free(ptr: number, len: number): void;
	parse_markdown_ast: ParseExport;
	parse_markdown_ast_with_spans: ParseExport;
	analyze_markdown: ParseExport;
	parse_markdown_single_token(inputPtr: number, inputLen: number, flags: number, outPtr: number): number;
}

type WasmFunctionExportName = Exclude<keyof WasmExports, 'memory'>;
type CleanedTextNode = Extract<Node, {type: 'Text'}> & {__cleanedLinkText?: boolean};
type CleanableListItem = Omit<Extract<Node, {type: 'List'}>['items'][number], 'children'> & {
	children: Array<CleanableNode>;
};
type CleanableNode = Node & {
	content?: unknown;
	rawUrl?: unknown;
	source?: unknown;
	url?: unknown;
	text?: CleanableNode;
	children?: Array<CleanableNode>;
	items?: Array<CleanableListItem>;
	header?: CleanableNode;
	rows?: Array<CleanableNode>;
	cells?: Array<CleanableNode>;
};

const RESULT_HEADER_BYTES = 16;
const MAX_RETAINED_WASM_MEMORY_BYTES = 64 * 1024 * 1024;
const LINK_URL_CACHE_CAPACITY = 512;
const LOAD_RETRY_DELAY_MS = 2000;
const logger = new Logger('MarkdownParserWasm');
const textEncoder = new TextEncoder();
const lenientTextDecoder = new TextDecoder('utf-8', {ignoreBOM: true, fatal: false});

let textDecoder = new TextDecoder('utf-8', {ignoreBOM: true, fatal: true});
let wasm: WasmExports | null = null;
let wasmModule: WebAssembly.Module | null = null;
let cachedMemory: Uint8Array | null = null;
let replacingOversizedInstance = false;
let loadPromise: Promise<void> | null = null;
const parserReady = observable.box(false);

function getWasmMemory(exports: Record<string, unknown>): WasmExports['memory'] {
	const memory = exports.memory;
	if (memory && typeof memory === 'object' && 'buffer' in memory && memory.buffer instanceof ArrayBuffer) {
		return memory as WasmExports['memory'];
	}
	throw new Error('markdown parser wasm memory export is missing');
}

function getWasmFunctionExport<TName extends WasmFunctionExportName>(
	exports: Record<string, unknown>,
	name: TName,
): WasmExports[TName] {
	const exportedValue = exports[name];
	if (typeof exportedValue === 'function') {
		return exportedValue as WasmExports[TName];
	}
	throw new Error(`markdown parser wasm function export "${name}" is missing`);
}

function createWasmExports(exports: Record<string, unknown>): WasmExports {
	return {
		memory: getWasmMemory(exports),
		markdown_alloc: getWasmFunctionExport(exports, 'markdown_alloc'),
		markdown_free: getWasmFunctionExport(exports, 'markdown_free'),
		parse_markdown_ast: getWasmFunctionExport(exports, 'parse_markdown_ast'),
		parse_markdown_ast_with_spans: getWasmFunctionExport(exports, 'parse_markdown_ast_with_spans'),
		analyze_markdown: getWasmFunctionExport(exports, 'analyze_markdown'),
		parse_markdown_single_token: getWasmFunctionExport(exports, 'parse_markdown_single_token'),
	};
}

function setWasmInstance(instance: WebAssembly.Instance): WasmExports {
	wasm = createWasmExports(instance.exports);
	cachedMemory = null;
	return wasm;
}

async function compileMarkdownParserWasm(): Promise<WebAssembly.Module> {
	const response = await fetch(markdownParserWasmUrl);
	if (!response.ok) {
		throw new Error(`markdown parser wasm request failed with status ${response.status}`);
	}
	if (response.headers.get('content-type')?.split(';')[0]?.trim() === 'application/wasm') {
		return WebAssembly.compileStreaming(response);
	}
	return WebAssembly.compile(await response.arrayBuffer());
}

async function instantiateMarkdownParserWasm(): Promise<void> {
	wasmModule ??= await compileMarkdownParserWasm();
	const instance = await WebAssembly.instantiate(wasmModule, {});
	setWasmInstance(instance);
	runInAction(() => {
		parserReady.set(true);
	});
}

export function loadMarkdownParserWasm(): Promise<void> {
	loadPromise ??= instantiateMarkdownParserWasm().catch((error: unknown) => {
		logger.warn('Failed to load the markdown parser:', error);
		setTimeout(() => {
			loadPromise = null;
		}, LOAD_RETRY_DELAY_MS);
	});
	return loadPromise;
}

export function isMarkdownParserReady(): boolean {
	return parserReady.get();
}

function getWasm(): WasmExports {
	if (wasm) return wasm;
	throw new Error('markdown parser wasm is not loaded');
}

function releaseOversizedWasmMemory(): void {
	if (
		replacingOversizedInstance ||
		wasmModule == null ||
		(wasm?.memory.buffer.byteLength ?? 0) <= MAX_RETAINED_WASM_MEMORY_BYTES
	) {
		return;
	}
	const oversized = wasm;
	replacingOversizedInstance = true;
	WebAssembly.instantiate(wasmModule, {})
		.then((instance) => {
			if (wasm === oversized) setWasmInstance(instance);
		})
		.catch(() => {})
		.finally(() => {
			replacingOversizedInstance = false;
		});
}

function memoryU8(): Uint8Array {
	const exports = getWasm();
	if (!cachedMemory || cachedMemory.buffer !== exports.memory.buffer) {
		cachedMemory = new Uint8Array(exports.memory.buffer);
	}
	return cachedMemory;
}

function alloc(len: number): number {
	if (len === 0) return 0;
	const ptr = getWasm().markdown_alloc(len >>> 0);
	if (ptr === 0) throw new Error('markdown parser wasm allocation failed');
	return ptr >>> 0;
}

function free(ptr: number, len: number): void {
	if (ptr !== 0 && len !== 0) getWasm().markdown_free(ptr >>> 0, len >>> 0);
}

function passString(value: string): {ptr: number; len: number} {
	if (!value) return {ptr: 0, len: 0};
	const bytes = textEncoder.encode(value);
	const ptr = alloc(bytes.byteLength);
	memoryU8().set(bytes, ptr);
	return {ptr, len: bytes.byteLength};
}

function decodeText(ptr: number, len: number): string {
	if (len === 0) return '';
	try {
		return textDecoder.decode(memoryU8().subarray(ptr, ptr + len));
	} catch {
		textDecoder = lenientTextDecoder;
		return textDecoder.decode(memoryU8().subarray(ptr, ptr + len));
	}
}

function decodeJsonByteArray(value: ReadonlyArray<unknown>): string {
	const bytes = new Uint8Array(value.length);
	for (let index = 0; index < value.length; index++) {
		const byte = value[index];
		bytes[index] = typeof byte === 'number' && Number.isInteger(byte) ? byte & 0xff : 0;
	}
	return lenientTextDecoder.decode(bytes);
}

function coerceWasmString(value: unknown): string {
	if (typeof value === 'string') return value;
	if (Array.isArray(value)) return decodeJsonByteArray(value);
	if (value == null) return '';
	return String(value);
}

function readStringResult(outPtr: number): string {
	const header = new DataView(getWasm().memory.buffer, outPtr, RESULT_HEADER_BYTES);
	const dataPtr = header.getUint32(0, true);
	const dataLen = header.getUint32(4, true);
	const errPtr = header.getUint32(8, true);
	const errLen = header.getUint32(12, true);
	if (errPtr !== 0 || errLen !== 0) {
		const message = decodeText(errPtr, errLen) || 'markdown parser wasm call failed';
		free(errPtr, errLen);
		throw new Error(message);
	}
	const value = decodeText(dataPtr, dataLen);
	free(dataPtr, dataLen);
	return value;
}

class Utf8OffsetTracker {
	private index = 0;
	private byteOffset = 0;

	offsetFor(input: string, index: number): number {
		if (index < this.index) {
			this.index = 0;
			this.byteOffset = 0;
		}
		if (index > this.index) {
			this.byteOffset += textEncoder.encode(input.slice(this.index, index)).byteLength;
			this.index = index;
		}
		return this.byteOffset;
	}

	advance(characters: number, bytes: number): void {
		this.index += characters;
		this.byteOffset += bytes;
	}
}

const PLAINTEXT_SYMBOLS = new Set(['™', '™️', '©', '©️', '®', '®️']);
const SPECIAL_SHORTCODES: Record<string, string> = {
	tm: '™',
	copyright: '©',
	registered: '®',
};

function appendContextLine(parts: Array<string>): string {
	return `${parts.join('\t')}\n`;
}

let bareLinkBaseSource: () => ReadonlyArray<string> = () => [];
let bareLinkBaseKey = '';
let bareLinkContext = '';

export function setBareLinkBaseSource(source: () => ReadonlyArray<string>): void {
	bareLinkBaseSource = source;
}

function buildBareLinkContext(): string {
	const bases = bareLinkBaseSource();
	const key = bases.join('\n');
	if (key !== bareLinkBaseKey) {
		bareLinkBaseKey = key;
		bareLinkContext = bases.map((base) => appendContextLine(['L', base])).join('');
	}
	return bareLinkContext;
}

function buildEmojiContext(input: string): string {
	const config = getEmojiParserConfig();
	const provider = config?.emojiProvider;
	let context = buildBareLinkContext();
	if (!provider) return context;
	const offsetTracker = new Utf8OffsetTracker();
	for (const match of provider.matchEmojiSurrogates(input)) {
		const candidate = input.slice(match.start, match.end);
		if (PLAINTEXT_SYMBOLS.has(candidate)) continue;
		const name = match.name;
		if (!name) continue;
		const candidateBytes = textEncoder.encode(candidate).byteLength;
		const byteOffset = offsetTracker.offsetFor(input, match.start);
		context += appendContextLine([
			'S',
			String(byteOffset),
			String(candidateBytes),
			candidate,
			name,
			convertToCodePoints(candidate),
		]);
		offsetTracker.advance(candidate.length, candidateBytes);
	}
	const shortcodeRegex = /:([\p{L}\p{N}_+-]+):/gu;
	const seen = new Set<string>();
	let shortcodeMatch: RegExpExecArray | null;
	while ((shortcodeMatch = shortcodeRegex.exec(input)) !== null) {
		const name = shortcodeMatch[1];
		if (!name || SPECIAL_SHORTCODES[name]) continue;
		if (!seen.has(`C:${name}`)) {
			seen.add(`C:${name}`);
			const emoji = provider.findEmojiByName(name);
			if (emoji) {
				context += appendContextLine(['C', name, emoji.surrogates, convertToCodePoints(emoji.surrogates)]);
			}
		}
		if (config.skinToneSurrogates) {
			for (let tone = 1; tone <= 5; tone++) {
				const key = `K:${name}:${tone}`;
				if (seen.has(key)) continue;
				seen.add(key);
				const skinToneEmoji = provider.findEmojiWithSkinTone(name, config.skinToneSurrogates[tone - 1]);
				if (skinToneEmoji) {
					context += appendContextLine([
						'K',
						name,
						String(tone),
						skinToneEmoji.surrogates,
						convertToCodePoints(skinToneEmoji.surrogates),
					]);
				}
			}
		}
	}
	return context;
}

function textFromNode(node: Node | undefined): string {
	if (!node) return '';
	if (node.type === 'Text') return coerceWasmString(node.content);
	if ('children' in node && Array.isArray(node.children))
		return node.children.map((child) => textFromNode(child)).join('');
	return '';
}

const linkUrlCache = new LRUMap<string, string | null>(LINK_URL_CACHE_CAPACITY);

function cleanLinkUrl(rawUrl: string, linkText: string): string | null {
	const key = `${rawUrl.length}:${rawUrl}${linkText}`;
	const cached = linkUrlCache.get(key);
	if (cached !== undefined) return cached;
	const url = resolveLinkUrl(rawUrl, linkText);
	linkUrlCache.set(key, url);
	return url;
}

function makeCleanedTextNode(content: string): CleanedTextNode {
	return {type: 'Text', content, __cleanedLinkText: true};
}

function cleanNode(node: CleanableNode): Node {
	if (node.type === 'Text') {
		node.content = coerceWasmString(node.content);
		return node as Node;
	}
	if (node.type === 'CodeBlock' || node.type === 'InlineCode') {
		node.content = coerceWasmString(node.content);
	}
	if (node.type === 'Link') {
		const rawUrl = coerceWasmString(node.rawUrl ?? node.url);
		const source = coerceWasmString(node.source ?? rawUrl);
		const url = cleanLinkUrl(rawUrl, textFromNode(node.text));
		if (url == null) {
			return makeCleanedTextNode(source);
		}
		return {
			type: 'Link',
			url,
			escaped: Boolean(node.escaped),
			text: node.text ? cleanNode(node.text) : undefined,
			...(node.span ? {span: node.span} : {}),
			...(node.inner ? {inner: node.inner} : {}),
		};
	}
	if (node.type === 'CodeBlock' && !('language' in node)) {
		node.language = undefined;
	}
	if (node.type === 'Mention' && node.kind?.kind === 'Command') {
		if (!('subcommandGroup' in node.kind)) node.kind.subcommandGroup = undefined;
		if (!('subcommand' in node.kind)) node.kind.subcommand = undefined;
	}
	if (
		node.type === 'Mention' &&
		node.kind?.kind === 'GuildNavigation' &&
		node.kind.navigationType === 'LinkedRoles' &&
		!('id' in node.kind)
	) {
		node.kind.id = undefined;
	}
	if ('children' in node && Array.isArray(node.children)) {
		node.children = node.children.map((child) => cleanNode(child));
	}
	if (node.type === 'List' && Array.isArray(node.items)) {
		node.items = node.items.map((item) => ({
			...item,
			children: item.children.map((child) => cleanNode(child)),
		}));
	}
	if (node.type === 'Table') {
		node.header = cleanNode(node.header) as Extract<CleanableNode, {type: 'TableRow'}>;
		node.rows = node.rows.map((row) => cleanNode(row)) as Array<Extract<CleanableNode, {type: 'TableRow'}>>;
	}
	if (node.type === 'TableRow') {
		node.cells = node.cells.map((cell) => cleanNode(cell)) as Array<Extract<CleanableNode, {type: 'TableCell'}>>;
	}
	if (node.type === 'TableCell') {
		node.children = node.children.map((child) => cleanNode(child));
	}
	if (node.type === 'Sequence') {
		node.children = node.children.map((child) => cleanNode(child));
	}
	return node as Node;
}

function shouldKeepCleanedTextBoundary(left: string, right: string): boolean {
	return (
		isMalformedCleanedBlockText(left) ||
		isMalformedCleanedBlockText(right) ||
		(left.trim() === '' && left.includes('\n')) ||
		(right.trim() === '' && right.includes('\n')) ||
		(left.endsWith('\n') && right.startsWith('\n')) ||
		left.endsWith('\n\n') ||
		right.startsWith('\n\n') ||
		(right.includes('\n\n') && (left.endsWith('\n') || right.startsWith('\n')))
	);
}

function isMalformedCleanedBlockText(content: string): boolean {
	if (!content || (content[0] !== '#' && !(content[0] === '-' && content[1] === '#'))) return false;
	const trimmed = content.trim();
	return trimmed.startsWith('#') || trimmed.startsWith('-#');
}

function mergeCleanedTextNodes(nodes: Array<Node>): void {
	if (nodes.length <= 1) {
		for (const node of nodes) {
			if (node.type === 'Text') delete (node as CleanedTextNode).__cleanedLinkText;
		}
		return;
	}
	const merged: Array<Node> = [];
	for (const node of nodes) {
		const previous = merged[merged.length - 1];
		const shouldMergeCleanedText =
			previous?.type === 'Text' &&
			node.type === 'Text' &&
			((previous as CleanedTextNode).__cleanedLinkText || (node as CleanedTextNode).__cleanedLinkText) &&
			!shouldKeepCleanedTextBoundary(previous.content, node.content);
		if (shouldMergeCleanedText) {
			previous.content += node.content;
			(previous as CleanedTextNode).__cleanedLinkText ||= (node as CleanedTextNode).__cleanedLinkText;
		} else {
			merged.push(node);
		}
	}
	for (const node of merged) {
		if (node.type === 'Text') delete (node as CleanedTextNode).__cleanedLinkText;
	}
	nodes.length = 0;
	nodes.push(...merged);
}

type PassedString = {ptr: number; len: number};
type PassedStrings<Inputs extends ReadonlyArray<string>> = {[Index in keyof Inputs]: PassedString};

function withWasmCall<const Inputs extends ReadonlyArray<string>, T>(
	inputs: Inputs,
	call: (passed: PassedStrings<Inputs>, outPtr: number) => number,
	read: (value: string) => T,
): T {
	const passed = inputs.map((value) => passString(value)) as unknown as PassedStrings<Inputs>;
	const outPtr = alloc(RESULT_HEADER_BYTES);
	try {
		const status = call(passed, outPtr);
		const value = readStringResult(outPtr);
		if (status !== 0) throw new Error('markdown parser wasm call failed');
		return read(value);
	} finally {
		try {
			for (const {ptr, len} of passed as ReadonlyArray<PassedString>) free(ptr, len);
			free(outPtr, RESULT_HEADER_BYTES);
		} finally {
			releaseOversizedWasmMemory();
		}
	}
}

function parseWithExport(input: string, parserFlags: number, parse: ParseExport): {nodes: Array<Node>} {
	return withWasmCall(
		[input, buildEmojiContext(input)],
		([text, context], outPtr) => parse(text.ptr, text.len, parserFlags >>> 0, context.ptr, context.len, outPtr),
		(json) => {
			const result = JSON.parse(json) as {nodes: Array<CleanableNode>};
			const nodes = result.nodes.map((node) => cleanNode(node));
			mergeCleanedTextNodes(nodes);
			flattenAST(nodes);
			return {nodes};
		},
	);
}

export function parseMarkdownAstWithWasm(input: string, parserFlags: number): {nodes: Array<Node>} {
	if (wasm == null) {
		void loadMarkdownParserWasm();
		return {nodes: input ? [{type: 'Text', content: input}] : []};
	}
	return parseWithExport(input, parserFlags, getWasm().parse_markdown_ast);
}

export function parseMarkdownAstWithSpans(input: string, parserFlags: number): {nodes: Array<Node>} {
	if (wasm == null) {
		void loadMarkdownParserWasm();
		return {nodes: input ? [{type: 'Text', content: input}] : []};
	}
	return parseWithExport(input, parserFlags, getWasm().parse_markdown_ast_with_spans);
}

function emptyContentRefs(): ContentRefs {
	return {
		mentions: {users: [], roles: [], channels: [], everyone: false, here: false},
		mention_tokens: [],
		links: [],
		custom_emoji: [],
		standard_emoji: [],
		timestamps: [],
	};
}

export function analyzeMarkdown(input: string, parserFlags: number): ContentRefs {
	if (wasm == null) {
		void loadMarkdownParserWasm();
		return emptyContentRefs();
	}
	if (!input) return emptyContentRefs();
	const analyze = getWasm().analyze_markdown;
	return withWasmCall(
		[input, buildEmojiContext(input)],
		([text, context], outPtr) => analyze(text.ptr, text.len, parserFlags >>> 0, context.ptr, context.len, outPtr),
		(json) => {
			const refs = JSON.parse(json) as ContentRefs;
			refs.links = refs.links.flatMap((link) => {
				const url = cleanLinkUrl(link.raw_url, link.text_plain ?? '');
				return url == null ? [] : [{...link, url}];
			});
			return refs;
		},
	);
}

export function parseSingleToken(input: string, parserFlags: number): Node | null {
	if (wasm == null) {
		void loadMarkdownParserWasm();
		return null;
	}
	const parse = getWasm().parse_markdown_single_token;
	return withWasmCall(
		[input],
		([text], outPtr) => parse(text.ptr, text.len, parserFlags >>> 0, outPtr),
		(json) => {
			const [node] = (JSON.parse(json) as {nodes: Array<CleanableNode>}).nodes;
			return node ? cleanNode(node) : null;
		},
	);
}
