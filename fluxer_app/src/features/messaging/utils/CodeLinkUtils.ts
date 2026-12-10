// SPDX-License-Identifier: AGPL-3.0-or-later

import type {MarkdownLinkRef} from '@app/features/messaging/utils/markdown/MarkdownRefs';
import * as RegexUtils from '@app/features/messaging/utils/RegexUtils';
import {isDesktopLocalAppDocument} from '@app/features/platform/DesktopLocalAppRuntime';

export interface CodeLinkConfig {
	path: string;
	urlBases: ReadonlyArray<string | null | undefined>;
}

export interface CodeLinkMatch {
	code: string;
	matchedText: string;
}

const patternCache = new Map<string, RegExp>();
export const MAX_CODES_PER_MESSAGE = 10;
const CODE_REGEX = '([a-zA-Z0-9\\-]{2,32})(?![a-zA-Z0-9\\-])';

function normalizeUrlBase(urlBase: string | null | undefined): string | null {
	if (!urlBase) return null;
	const trimmed = urlBase.trim().replace(/\/+$/, '');
	if (!trimmed) return null;
	try {
		const parsed = new URL(trimmed);
		const normalizedPath = parsed.pathname === '/' ? '' : parsed.pathname.replace(/\/+$/, '');
		return `${parsed.host}${normalizedPath}`;
	} catch {
		return trimmed.replace(/^https?:\/\//i, '');
	}
}

const basesCache = new Map<string, ReadonlyArray<string>>();

function documentHost(): string {
	return typeof location !== 'undefined' && location.host && !isDesktopLocalAppDocument() ? location.host : '';
}

function cacheKey(config: CodeLinkConfig): string {
	return [config.path, documentHost(), ...config.urlBases].join('\u0000');
}

export function codeLinkBases(config: CodeLinkConfig): ReadonlyArray<string> {
	const inputKey = cacheKey(config);
	const cached = basesCache.get(inputKey);
	if (cached) {
		return cached;
	}
	const normalizedBases = new Set<string>();
	for (const urlBase of config.urlBases) {
		const normalized = normalizeUrlBase(urlBase);
		if (normalized) {
			normalizedBases.add(normalized);
		}
	}
	const host = documentHost();
	if (host) {
		normalizedBases.add(`${host}/${config.path}`);
	}
	const bases = Array.from(normalizedBases).sort((a, b) => b.length - a.length || a.localeCompare(b));
	basesCache.set(inputKey, bases);
	return bases;
}

function createPattern(config: CodeLinkConfig): RegExp {
	const inputKey = cacheKey(config);
	let pattern = patternCache.get(inputKey);
	if (pattern) {
		return pattern;
	}
	const branches: Array<string> = [];
	for (const base of codeLinkBases(config)) {
		const slashIndex = base.indexOf('/');
		const host = slashIndex === -1 ? base : base.slice(0, slashIndex);
		const path = slashIndex === -1 ? '' : base.slice(slashIndex);
		branches.push(`${RegexUtils.escapeRegex(host)}(?:\\/#)?${RegexUtils.escapeRegex(path)}`);
	}
	pattern = new RegExp(['(?:https?:\\/\\/)?', '(?:', branches.join('|'), ')\\/', CODE_REGEX].join(''), 'i');
	patternCache.set(inputKey, pattern);
	return pattern;
}

export function findCodes(links: ReadonlyArray<MarkdownLinkRef>, config: CodeLinkConfig): Array<string> {
	const codes = new Set<string>();
	for (const link of links) {
		const code = findCodeAtUrlStart(link.url, config);
		if (code) codes.add(code);
		if (codes.size >= MAX_CODES_PER_MESSAGE) break;
	}
	return Array.from(codes);
}

export function findCode(value: string | null, config: CodeLinkConfig): string | null {
	if (!value) return null;
	return createPattern(config).exec(value)?.[1] ?? null;
}

export function findCodeAtUrlStart(url: string | null, config: CodeLinkConfig): string | null {
	if (!url) return null;
	const match = createPattern(config).exec(url);
	if (match?.index !== 0) return null;
	return match[1] ?? null;
}

export function findSpoileredCodeMatches(
	links: ReadonlyArray<MarkdownLinkRef>,
	config: CodeLinkConfig,
): Array<CodeLinkMatch> {
	const matches: Array<CodeLinkMatch> = [];
	for (const link of links) {
		if (!link.inSpoiler) continue;
		const code = findCodeAtUrlStart(link.url, config);
		if (code) matches.push({code, matchedText: link.url});
	}
	return matches;
}
