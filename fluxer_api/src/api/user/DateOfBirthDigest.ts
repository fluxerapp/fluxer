// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHmac} from 'node:crypto';
import {Config} from '@app/api/Config';

const DIGEST_KEY_LABEL = 'fluxer-date-of-birth-digest-v1';
const DIGEST_HEX_CHARS = 32;
const DAY_MS = 86_400_000;
const PLACEHOLDER_DATES: ReadonlySet<string> = new Set(['2000-01-01']);

function monthDay(ms: number): string {
	return new Date(ms).toISOString().slice(5, 10);
}

function isPickerStart(dateOfBirth: string, nowMs: number): boolean {
	const day = dateOfBirth.slice(5, 10);
	return [nowMs - DAY_MS, nowMs, nowMs + DAY_MS].some((ms) => monthDay(ms) === day);
}

export function dateOfBirthDigest(dateOfBirth: string | null): string | null {
	if (dateOfBirth === null || PLACEHOLDER_DATES.has(dateOfBirth) || isPickerStart(dateOfBirth, Date.now())) {
		return null;
	}
	const key = createHmac('sha256', Config.auth.sudoModeSecret).update(DIGEST_KEY_LABEL).digest();
	return createHmac('sha256', key).update(dateOfBirth).digest('hex').slice(0, DIGEST_HEX_CHARS);
}
