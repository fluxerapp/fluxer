// SPDX-License-Identifier: AGPL-3.0-or-later

const REDACTED_HOST = 'instance';
const REDACTED_ID = ':id';
const REDACTED_VALUE = ':value';
const REDACTED_EMAIL = 'email';

const SEGMENTS_BEFORE_VALUE: ReadonlySet<string> = new Set([
	'invite',
	'invites',
	'gift',
	'gifts',
	'template',
	'templates',
	'reactions',
	'vanity-url',
]);

const FILE_EXTENSIONS: ReadonlySet<string> = new Set([
	'aab',
	'apk',
	'arb',
	'cc',
	'cpp',
	'css',
	'dart',
	'db',
	'dll',
	'dylib',
	'exe',
	'framework',
	'gif',
	'html',
	'ipa',
	'java',
	'jpeg',
	'jpg',
	'js',
	'json',
	'kt',
	'log',
	'm4a',
	'mjs',
	'mov',
	'mp3',
	'mp4',
	'plist',
	'png',
	'so',
	'sqlite',
	'svg',
	'swift',
	'ts',
	'tsx',
	'txt',
	'wasm',
	'webp',
	'xml',
	'yaml',
	'yml',
	'zip',
]);

const ROUTE_WORD = /^(?:[a-z][a-z-]*|@me|v\d+)$/u;
const DIGITS_ONLY = /^\d+$/u;
const URL_PATTERN =
	/\b([a-z][a-z0-9+.-]*):\/\/([^\s/?#'"<>()[\]{}|\\^`]+)([^\s?#'"<>()[\]{}|\\^`]*)(?:\?[^\s#'"<>()]*)?(?:#[^\s'"<>()]*)?/giu;
const EMAIL_PATTERN = /[a-z0-9._%+-]+@[a-z0-9.-]+\.[a-z]{2,}/giu;
const HOST_AFTER_LABEL = /(host lookup: '|address = |host: |CN=)([^\s',)/]+)/giu;
const IPV4_PATTERN = /(?<![\d.])(?:\d{1,3}\.){3}\d{1,3}(?![\d.])/gu;
const IPV6_PATTERN = /(?<![\w.:])\[?(?=[0-9a-f:]*::)[0-9a-f]{0,4}(?::[0-9a-f]{0,4}){2,7}\]?(?![\w.:])/giu;
const HOSTNAME_PATTERN =
	/(?<![\w./@:-])((?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?\.)+[a-z][a-z0-9-]{0,61}[a-z0-9])(?![\w([-]|\.[\w])/gu;
const SNOWFLAKE_PATTERN = /(?<!\d)\d{15,20}(?!\d)/gu;

function scrubCrashReportPath(path: string): string {
	const scrubbed: Array<string> = [];
	let previous: string | null = null;
	for (const segment of path.split('/')) {
		if (segment.length === 0) {
			scrubbed.push(segment);
		} else if (previous !== null && SEGMENTS_BEFORE_VALUE.has(previous)) {
			scrubbed.push(REDACTED_VALUE);
		} else if (DIGITS_ONLY.test(segment)) {
			scrubbed.push(REDACTED_ID);
		} else if (ROUTE_WORD.test(segment)) {
			scrubbed.push(segment);
		} else {
			scrubbed.push(REDACTED_VALUE);
		}
		previous = segment;
	}
	return scrubbed.join('/');
}

export function scrubCrashReportText(value: string): string {
	if (value.length === 0) {
		return value;
	}
	return value
		.replace(
			URL_PATTERN,
			(_match, scheme: string, _host: string, path: string | undefined) =>
				`${scheme.toLowerCase()}://${REDACTED_HOST}${scrubCrashReportPath(path ?? '')}`,
		)
		.replace(EMAIL_PATTERN, REDACTED_EMAIL)
		.replace(HOST_AFTER_LABEL, (_match, label: string) => `${label}${REDACTED_HOST}`)
		.replace(IPV4_PATTERN, REDACTED_HOST)
		.replace(IPV6_PATTERN, REDACTED_HOST)
		.replace(HOSTNAME_PATTERN, (match, host: string) => {
			const lastLabel = host.slice(host.lastIndexOf('.') + 1);
			return FILE_EXTENSIONS.has(lastLabel) ? match : REDACTED_HOST;
		})
		.replace(SNOWFLAKE_PATTERN, REDACTED_ID);
}
