// SPDX-License-Identifier: AGPL-3.0-or-later

export const MAX_LINUX_AUDIO_RULE_PATTERNS = 64;

type LinuxAudioRulePattern = Record<string, string>;

const COLLAPSE_KEYS = ['application.name', 'application.process.binary'] as const;

function patternKey(pattern: LinuxAudioRulePattern): string {
	return JSON.stringify(
		Object.keys(pattern)
			.sort()
			.map((key) => [key, pattern[key]]),
	);
}

function uniquePatterns(patterns: ReadonlyArray<LinuxAudioRulePattern>): Array<LinuxAudioRulePattern> {
	const seen = new Set<string>();
	const result: Array<LinuxAudioRulePattern> = [];
	for (const pattern of patterns) {
		const key = patternKey(pattern);
		if (seen.has(key)) continue;
		seen.add(key);
		result.push(pattern);
	}
	return result;
}

function collapsePattern(pattern: LinuxAudioRulePattern): LinuxAudioRulePattern {
	for (const key of COLLAPSE_KEYS) {
		const value = pattern[key];
		if (value) return {[key]: value};
	}
	return pattern;
}

function fitPatterns(patterns: ReadonlyArray<LinuxAudioRulePattern>, room: number): Array<LinuxAudioRulePattern> {
	const unique = uniquePatterns(patterns);
	if (unique.length <= room) return unique;
	return uniquePatterns(unique.map(collapsePattern)).slice(0, Math.max(0, room));
}

export function capLinuxAudioRulePatterns(
	patterns: ReadonlyArray<LinuxAudioRulePattern>,
	max: number = MAX_LINUX_AUDIO_RULE_PATTERNS,
): Array<LinuxAudioRulePattern> {
	return fitPatterns(patterns, max);
}

export function capLinuxAudioRuleExcludes(
	userExclude: ReadonlyArray<LinuxAudioRulePattern>,
	ownExclude: ReadonlyArray<LinuxAudioRulePattern>,
	max: number = MAX_LINUX_AUDIO_RULE_PATTERNS,
): Array<LinuxAudioRulePattern> {
	const own = uniquePatterns(ownExclude).slice(0, max);
	const ownKeys = new Set(own.map(patternKey));
	const user = userExclude.filter((pattern) => !ownKeys.has(patternKey(pattern)));
	return [...fitPatterns(user, max - own.length), ...own];
}
