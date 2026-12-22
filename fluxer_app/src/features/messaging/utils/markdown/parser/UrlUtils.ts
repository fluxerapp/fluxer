// SPDX-License-Identifier: AGPL-3.0-or-later

const PERCENT_ENCODED_NON_ASCII_RUN_REGEX = /(?:%[89a-f][\da-f])+/gi;
const UNSAFE_DISPLAY_CHARACTER_REGEX = /[\p{C}\p{Z}]/u;

export function decodeNonAsciiForDisplay(url: string): string {
	return url.replace(PERCENT_ENCODED_NON_ASCII_RUN_REGEX, (run) => {
		try {
			const decoded = decodeURIComponent(run);
			return UNSAFE_DISPLAY_CHARACTER_REGEX.test(decoded) ? run : decoded;
		} catch {
			return run;
		}
	});
}
