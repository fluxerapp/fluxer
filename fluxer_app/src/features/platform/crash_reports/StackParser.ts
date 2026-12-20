// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	CRASH_FRAME_FILE_PATTERN,
	CRASH_REPORT_MAX_FRAMES,
	type CrashReportFrame,
} from '@app/features/platform/crash_reports/CrashReportPayload';

const V8_FRAME = /^\s*at (?:async )?(?:(.+?) \()?(.+?):(\d+):(\d+)\)?\s*$/u;
const GECKO_FRAME = /^\s*(.*?)@(.+?):(\d+):(\d+)\s*$/u;
const ASSETS_SEGMENT = 'assets';
const ANONYMOUS_FUNCTION = '<anonymous>';
const EXTENSION_PROTOCOLS: ReadonlySet<string> = new Set([
	'chrome-extension:',
	'moz-extension:',
	'safari-extension:',
	'safari-web-extension:',
	'webkit-masked-url:',
]);

function appScriptFile(location: string): string | null {
	let url: URL;
	try {
		url = new URL(location);
	} catch {
		return null;
	}
	if (EXTENSION_PROTOCOLS.has(url.protocol)) return null;
	const segments = url.pathname.split('/').filter(Boolean);
	if (segments.length < 2 || segments[segments.length - 2] !== ASSETS_SEGMENT) return null;
	const file = segments[segments.length - 1];
	return file !== undefined && CRASH_FRAME_FILE_PATTERN.test(file) ? file : null;
}

function cleanFunctionName(name: string | undefined): string {
	const cleaned = (name ?? '')
		.replace(/^async\*/u, '')
		.replace(/[^\w$.<>[\] -]/gu, '')
		.slice(0, 128)
		.trim();
	return cleaned.length > 0 ? cleaned : ANONYMOUS_FUNCTION;
}

function parseLine(line: string): CrashReportFrame | null {
	const match = V8_FRAME.exec(line) ?? GECKO_FRAME.exec(line);
	if (match === null) return null;
	const [, name, location, lineText, columnText] = match;
	if (location === undefined || location.includes('(eval at') || location.startsWith('eval')) return null;
	const file = appScriptFile(location);
	if (file === null) return null;
	const lineNumber = Number(lineText);
	const column = Number(columnText);
	if (!Number.isSafeInteger(lineNumber) || lineNumber < 1 || lineNumber > 10_000_000) return null;
	if (!Number.isSafeInteger(column) || column < 0 || column > 10_000_000) return null;
	return {file, function: cleanFunctionName(name), line: lineNumber, column};
}

export function parseCrashStack(stack: string | undefined): Array<CrashReportFrame> {
	if (!stack) return [];
	const frames: Array<CrashReportFrame> = [];
	for (const line of stack.split('\n')) {
		const frame = parseLine(line);
		if (frame === null) continue;
		frames.push(frame);
		if (frames.length >= CRASH_REPORT_MAX_FRAMES) break;
	}
	return frames;
}
