// SPDX-License-Identifier: AGPL-3.0-or-later

import {readOptionalEnv} from '@app/api/utils/IntegerOptions';

interface LegacyWebOrigin {
	legacy: string;
	target: string;
}

const SETTING = 'FLUXER_LEGACY_WEB_ORIGINS';

let parsedFrom: string | null = null;
let parsed: ReadonlyArray<LegacyWebOrigin> = [];

function originOf(value: string | undefined): string | null {
	if (!value) return null;
	try {
		const url = new URL(value.trim());
		if (url.protocol !== 'https:' && url.protocol !== 'http:') return null;
		return url.origin === value.trim().replace(/\/$/, '') ? url.origin : null;
	} catch {
		return null;
	}
}

function parseLegacyWebOrigins(raw: string): ReadonlyArray<LegacyWebOrigin> {
	const entries = raw
		.split(',')
		.map((entry) => entry.trim())
		.filter((entry) => entry.length > 0);
	return entries.map((entry, index) => {
		const parts = entry.split('=');
		const legacy = originOf(parts[0]);
		const target = originOf(parts[1]);
		if (parts.length !== 2 || legacy === null || target === null) {
			throw new Error(`${SETTING} entry ${index + 1} must be an old web app origin and its new origin joined by =`);
		}
		return {legacy, target};
	});
}

function legacyWebOrigins(): ReadonlyArray<LegacyWebOrigin> {
	const raw = readOptionalEnv(SETTING)?.trim() ?? '';
	if (raw !== parsedFrom) {
		parsed = parseLegacyWebOrigins(raw);
		parsedFrom = raw;
	}
	return parsed;
}

legacyWebOrigins();

export function movedWebOrigins(): Array<{source: string; target: string}> {
	return legacyWebOrigins().map((pair) => ({source: pair.legacy, target: pair.target}));
}

export function movedWebOriginHostnames(): Array<string> {
	return legacyWebOrigins().flatMap((pair) => [new URL(pair.legacy).hostname, new URL(pair.target).hostname]);
}

export function legacyOriginForTarget(target: string): string | null {
	return legacyWebOrigins().find((pair) => pair.target === target)?.legacy ?? null;
}

export function allowedOriginsForLegacyHost(host: string): ReadonlySet<string> | null {
	const pair = legacyWebOrigins().find((entry) => new URL(entry.legacy).host === host);
	return pair ? new Set([pair.legacy, pair.target]) : null;
}

export function webOriginKind(origin: string): 'legacy' | 'target' | null {
	for (const pair of legacyWebOrigins()) {
		if (pair.legacy === origin) return 'legacy';
		if (pair.target === origin) return 'target';
	}
	return null;
}
