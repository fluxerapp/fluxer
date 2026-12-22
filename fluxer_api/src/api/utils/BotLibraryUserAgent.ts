// SPDX-License-Identifier: AGPL-3.0-or-later

type BotLibrary = 'fluxer_py' | 'fluxerjs' | 'java' | 'dpy_fork' | 'djs_fork' | 'official_client' | 'other';

interface BotLibraryLabels {
	library: BotLibrary;
	version: string;
}

const MAX_USER_AGENT_LENGTH = 256;
const MAX_VERSIONS_PER_LIBRARY = 16;
const VERSION_PATTERN = /(?<![\d.])(\d{1,3})\.(\d{1,3})(?!\d)/;
const JAVA_PATTERN = /\bjava\b|\/j[fd]a\b/;
const OFFICIAL_CLIENT_PATTERN = /^(?:mozilla\/|fluxer (?:android|ios|oxygen|client)\b)/;

const seenVersions = new Map<BotLibrary, Set<string>>();

function classify(userAgent: string): BotLibrary {
	if (userAgent.startsWith('fluxer.py/')) return 'fluxer_py';
	if (userAgent.startsWith('fluxerjs')) return 'fluxerjs';
	if (JAVA_PATTERN.test(userAgent)) return 'java';
	if (userAgent.includes('aiohttp/') && userAgent.includes('python/')) return 'dpy_fork';
	if (userAgent.includes('.js.org') || userAgent.includes('node.js')) return 'djs_fork';
	if (OFFICIAL_CLIENT_PATTERN.test(userAgent)) return 'official_client';
	return 'other';
}

function cappedVersion(library: BotLibrary, userAgent: string): string {
	const match = VERSION_PATTERN.exec(userAgent);
	if (match === null) return 'unknown';
	const version = `${Number(match[1])}.${Number(match[2])}`;
	let versions = seenVersions.get(library);
	if (versions === undefined) {
		versions = new Set();
		seenVersions.set(library, versions);
	}
	if (versions.has(version)) return version;
	if (versions.size >= MAX_VERSIONS_PER_LIBRARY) return 'other';
	versions.add(version);
	return version;
}

export function botLibraryFromUserAgent(userAgent: string | undefined): BotLibraryLabels {
	const normalized = (userAgent ?? '').slice(0, MAX_USER_AGENT_LENGTH).trim().toLowerCase();
	const library = classify(normalized);
	if (library === 'official_client' || library === 'other') {
		return {library, version: 'none'};
	}
	return {library, version: cappedVersion(library, normalized)};
}
