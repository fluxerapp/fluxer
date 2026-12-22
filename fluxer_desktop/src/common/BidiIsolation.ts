// SPDX-License-Identifier: AGPL-3.0-or-later

const BIDI_FIRST_STRONG_ISOLATE = '\u2068';
const BIDI_POP_DIRECTIONAL_ISOLATE = '\u2069';

const BIDI_CONTROL_PATTERN = /[\u202a-\u202e\u2066-\u2069]/gu;
const LINE_BREAK_PATTERN = /[\p{Cc}\u2028\u2029]+/gu;

export function singleLineText(value: string): string {
	return value.replace(LINE_BREAK_PATTERN, ' ');
}

export function isolateBidiText(value: string): string {
	return `${BIDI_FIRST_STRONG_ISOLATE}${singleLineText(value).replace(BIDI_CONTROL_PATTERN, '')}${BIDI_POP_DIRECTIONAL_ISOLATE}`;
}
