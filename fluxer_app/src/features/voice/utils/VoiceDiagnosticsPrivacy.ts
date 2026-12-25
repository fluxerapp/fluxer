// SPDX-License-Identifier: AGPL-3.0-or-later

const PRIVATE_WORDS: ReadonlySet<string> = new Set([
	'erb',
	'keyboard',
	't60',
	'reverb',
	'recording',
	'recordings',
	'rms',
	'psd',
	'spectrum',
]);

const QUALIFIED_WORDS: ReadonlySet<string> = new Set(['profile', 'level', 'levels', 'floor', 'template']);

const QUALIFIERS: ReadonlySet<string> = new Set([
	'noise',
	'calibration',
	'room',
	'speech',
	'input',
	'output',
	'band',
	'bands',
	'speaker',
	'user',
	'mic',
	'microphone',
	'filter',
]);

function keyWords(key: string): Array<string> {
	return key
		.split(/_|(?=[A-Z])/)
		.filter((word) => word.length > 0)
		.map((word) => word.toLowerCase());
}

export function isPrivateVoiceField(key: string): boolean {
	const words = keyWords(key);
	return (
		words.some((word) => PRIVATE_WORDS.has(word)) ||
		(words.some((word) => QUALIFIED_WORDS.has(word)) && words.some((word) => QUALIFIERS.has(word)))
	);
}

function isPlainRecord(value: unknown): value is Record<string, unknown> {
	if (value === null || typeof value !== 'object') return false;
	const prototype: unknown = Object.getPrototypeOf(value);
	return prototype === Object.prototype || prototype === null;
}

export function withoutPrivateVoiceFields<Value>(value: Value): Value {
	if (Array.isArray(value)) {
		return value.map((entry: unknown) => withoutPrivateVoiceFields(entry)) as Value;
	}
	if (!isPlainRecord(value)) return value;
	const kept: Record<string, unknown> = {};
	for (const [key, entry] of Object.entries(value)) {
		if (!isPrivateVoiceField(key)) kept[key] = withoutPrivateVoiceFields(entry);
	}
	return kept as Value;
}
