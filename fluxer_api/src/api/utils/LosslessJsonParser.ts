// SPDX-License-Identifier: AGPL-3.0-or-later

const MAX_SAFE_INTEGER_DECIMAL = Number.MAX_SAFE_INTEGER.toString();
const UNSAFE_INTEGER_DIGIT_RUN = new RegExp(String.raw`\d{${MAX_SAFE_INTEGER_DECIMAL.length}}`);

function isDigit(char: string): boolean {
	return char >= '0' && char <= '9';
}

function isUnsafeIntegerToken(token: string): boolean {
	if (!/^-?(?:0|[1-9]\d*)$/.test(token)) return false;
	const digits = token[0] === '-' ? token.slice(1) : token;
	return digits.length === MAX_SAFE_INTEGER_DECIMAL.length
		? digits > MAX_SAFE_INTEGER_DECIMAL
		: digits.length > MAX_SAFE_INTEGER_DECIMAL.length;
}

function isFollowedByColon(jsonText: string, index: number): boolean {
	while (index < jsonText.length && ' \t\r\n'.includes(jsonText[index]!)) index++;
	return jsonText[index] === ':';
}

export function coerceUnsafeIntegersToStrings(jsonText: string): string {
	let inString = false;
	let escaped = false;
	let i = 0;
	let lastCopyIndex = 0;
	let outputParts: Array<string> | null = null;
	while (i < jsonText.length) {
		const char = jsonText[i]!;
		if (inString) {
			if (escaped) {
				escaped = false;
			} else if (char === '\\') {
				escaped = true;
			} else if (char === '"') {
				inString = false;
			}
			i++;
			continue;
		}
		if (char === '"') {
			inString = true;
			i++;
			continue;
		}
		if (char === '-' || isDigit(char)) {
			const start = i;
			i++;
			while (i < jsonText.length) {
				const c = jsonText[i]!;
				if (isDigit(c) || c === '.' || c === 'e' || c === 'E' || c === '+' || c === '-') {
					i++;
					continue;
				}
				break;
			}
			const token = jsonText.slice(start, i);
			if (isUnsafeIntegerToken(token) && !isFollowedByColon(jsonText, i)) {
				if (!outputParts) {
					outputParts = [];
				}
				outputParts.push(jsonText.slice(lastCopyIndex, start), `"${token}"`);
				lastCopyIndex = i;
			}
			continue;
		}
		i++;
	}
	if (!outputParts) {
		return jsonText;
	}
	outputParts.push(jsonText.slice(lastCopyIndex));
	return outputParts.join('');
}

const MAX_JSON_NESTING_DEPTH = 64;
const MAX_JSON_VALUES = 1_000_000;
const QUOTE = 0x22;
const BACKSLASH = 0x5c;
const OPEN_BRACKET = 0x5b;
const CLOSE_BRACKET = 0x5d;
const OPEN_BRACE = 0x7b;
const CLOSE_BRACE = 0x7d;
const COMMA = 0x2c;

function assertJsonComplexity(jsonText: string): void {
	if (jsonText.length <= MAX_JSON_NESTING_DEPTH) return;
	let depth = 0;
	let values = 1;
	let inString = false;
	for (let i = 0; i < jsonText.length; i++) {
		const code = jsonText.charCodeAt(i);
		if (inString) {
			if (code === BACKSLASH) i++;
			else if (code === QUOTE) inString = false;
		} else if (code === QUOTE) {
			inString = true;
		} else if (code === OPEN_BRACKET || code === OPEN_BRACE) {
			if (++depth > MAX_JSON_NESTING_DEPTH) throw new SyntaxError('JSON nesting is too deep');
			if (++values > MAX_JSON_VALUES) throw new SyntaxError('JSON has too many values');
		} else if (code === CLOSE_BRACKET || code === CLOSE_BRACE) {
			depth--;
		} else if (code === COMMA) {
			if (++values > MAX_JSON_VALUES) throw new SyntaxError('JSON has too many values');
		}
	}
}

export function parseUntrustedJson(jsonText: string): unknown {
	assertJsonComplexity(jsonText);
	const parsed: unknown = JSON.parse(jsonText);
	return parsed;
}

export function parseJsonPreservingLargeIntegers(jsonText: string): unknown {
	const processed = UNSAFE_INTEGER_DIGIT_RUN.test(jsonText) ? coerceUnsafeIntegersToStrings(jsonText) : jsonText;
	return parseUntrustedJson(processed);
}
