// SPDX-License-Identifier: AGPL-3.0-or-later

export type AuthTokenKind = 'session' | 'bot' | 'oauth2';

const SESSION_TOKEN_PATTERN = /(?<![A-Za-z0-9_-])flx_[A-Za-z0-9]{36}(?![A-Za-z0-9_-])/u;

const BOT_TOKEN_PATTERN = /(?<![A-Za-z0-9_.+/-])[1-9]\d{14,19}\.[A-Za-z0-9_-]{43}(?![A-Za-z0-9_+/=-]|\.[A-Za-z0-9_-])/u;

const OAUTH2_TOKEN_PATTERN =
	/(?<![A-Za-z0-9_.+/-])(?=(?:[a-z0-9_-]*[A-Z]){5})(?=(?:[A-Z0-9_-]*[a-z]){3})(?=(?:[A-Za-z]*[0-9_-]){3}|(?=(?:[A-Za-z]*[0-9_-]){2})(?:[A-Za-z0-9_-]*?[A-Z](?=[A-Z0-9_-])){2}|(?:[A-Za-z0-9_-]*?[A-Z](?=[A-Z0-9_-])){4})[A-Za-z0-9_-]{43}(?![A-Za-z0-9_+/=-]|\.[A-Za-z0-9_-])/u;

const AUTH_TOKEN_PATTERNS: ReadonlyArray<readonly [AuthTokenKind, RegExp]> = [
	['session', SESSION_TOKEN_PATTERN],
	['bot', BOT_TOKEN_PATTERN],
	['oauth2', OAUTH2_TOKEN_PATTERN],
];

export function detectAuthTokenKind(text: string): AuthTokenKind | null {
	for (const [kind, pattern] of AUTH_TOKEN_PATTERNS) {
		if (pattern.test(text)) return kind;
	}
	return null;
}
