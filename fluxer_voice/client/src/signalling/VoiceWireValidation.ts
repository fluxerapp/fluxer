// SPDX-License-Identifier: AGPL-3.0-or-later

import invariant from 'tiny-invariant';
import {UINT32_MAX} from '../internal/UnsignedIntegerBounds';
import type {SSRC} from '../protocol/MediaEngineTypes';

export function isRecord(value: unknown): value is Record<string, unknown> {
	return typeof value === 'object' && value != null;
}

export function requireNonEmptyString(value: unknown, context: string): string {
	invariant(typeof value === 'string' && value.length > 0, `${context} must be a non-empty string`);
	return value;
}

export function requireFiniteNonNegativeNumber(value: unknown, context: string): number {
	invariant(typeof value === 'number' && Number.isFinite(value), `${context} must be finite`);
	invariant(value >= 0, `${context} must be non-negative`);
	if (value === 0) {
		return 0;
	}
	return value;
}

export function requireSafeUnsignedInteger(value: unknown, context: string): number {
	invariant(typeof value === 'number' && Number.isSafeInteger(value), `${context} must be a safe integer`);
	invariant(value >= 0, `${context} must be non-negative`);
	return value;
}

export function requireSSRC(value: unknown, context: string): SSRC {
	invariant(typeof value === 'number' && Number.isSafeInteger(value), `${context} SSRC must be a safe integer`);
	invariant(value > 0, `${context} SSRC must be positive`);
	invariant(value <= UINT32_MAX, `${context} SSRC must fit uint32`);
	return value;
}

export function requireSSRCOrZero(value: unknown, context: string): SSRC {
	invariant(typeof value === 'number' && Number.isSafeInteger(value), `${context} SSRC must be a safe integer`);
	invariant(value >= 0, `${context} SSRC must be non-negative`);
	invariant(value <= UINT32_MAX, `${context} SSRC must fit uint32`);
	return value;
}
