// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	formatRecoveryKeyInput,
	generateRecoveryKey,
	normalizeRecoveryKey,
} from '@fluxer/constants/src/RecoveryKeyUtils';
import {describe, expect, it} from 'vitest';

describe('generateRecoveryKey', () => {
	it('returns the raw key and its display form', () => {
		const {key, formatted} = generateRecoveryKey(new Uint8Array(20).fill(0xa5));
		expect(formatted).toHaveLength(39);
		expect(formatted.split('-')).toHaveLength(8);
		expect(formatted.replaceAll('-', '')).toBe(key);
		expect(normalizeRecoveryKey(formatted)).toBe(key);
	});
});

describe('normalizeRecoveryKey', () => {
	const key = 'ABCD0123EFGH4567JKMN89PQRSTVWXYZ';

	it('maps O to 0 and I or L to 1', () => {
		expect(normalizeRecoveryKey('OOOO-IIII-LLLL-oooo-iiii-llll-0000-1111')).toBe(
			`${'0'.repeat(4)}${'1'.repeat(8)}${'0'.repeat(4)}${'1'.repeat(8)}${'0'.repeat(4)}${'1'.repeat(4)}`,
		);
	});

	it('rejects U, other symbols and the wrong length', () => {
		expect(normalizeRecoveryKey(`U${key.slice(1)}`)).toBeNull();
		expect(normalizeRecoveryKey(`!${key.slice(1)}`)).toBeNull();
		expect(normalizeRecoveryKey(key.slice(1))).toBeNull();
		expect(normalizeRecoveryKey(`${key}0`)).toBeNull();
	});

	it('rejects characters whose uppercase form is two letters', () => {
		expect(normalizeRecoveryKey(`\uFB06${key.slice(1)}`)).toBeNull();
		expect(normalizeRecoveryKey(`\uFB05${key.slice(1)}`)).toBeNull();
	});
});

describe('formatRecoveryKeyInput', () => {
	it('groups partial input as the user types', () => {
		expect(formatRecoveryKeyInput('abcd0')).toBe('ABCD-0');
		expect(formatRecoveryKeyInput('ab-cd 01o')).toBe('ABCD-010');
		expect(formatRecoveryKeyInput('abcu')).toBe('ABC');
	});
});
