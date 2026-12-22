// SPDX-License-Identifier: AGPL-3.0-or-later

import type React from 'react';
import {useLayoutEffect, useRef} from 'react';

export interface ApiErrorDetails {
	readonly status: number | null;
	readonly code: string | null;
	readonly errors: ReadonlyArray<{readonly path: string; readonly code: string | null; readonly message: string}>;
}

function readString(record: Record<string, unknown>, key: string): string | null {
	const value = record[key];
	return typeof value === 'string' ? value : null;
}

export function readApiError(error: unknown): ApiErrorDetails {
	const record = error != null && typeof error === 'object' ? (error as Record<string, unknown>) : {};
	const status = typeof record.status === 'number' ? record.status : null;
	const body = record.body != null && typeof record.body === 'object' ? (record.body as Record<string, unknown>) : {};
	const rawErrors = Array.isArray(body.errors) ? body.errors : [];
	const errors = rawErrors.flatMap((entry) => {
		if (entry == null || typeof entry !== 'object') return [];
		const item = entry as Record<string, unknown>;
		const path = readString(item, 'path');
		const message = readString(item, 'message');
		return path == null || message == null ? [] : [{path, message, code: readString(item, 'code')}];
	});
	return {status, code: readString(body, 'code'), errors};
}

export const REMOVE_TARGET_ATTRIBUTE = 'data-self-assignable-remove-id';

export function useFocusAfterRemove(
	ids: ReadonlyArray<string>,
	listRef: React.RefObject<HTMLElement | null>,
	fallbackRef: React.RefObject<HTMLButtonElement | null>,
): (removedId: string) => void {
	const pending = useRef<ReadonlyArray<string> | null>(null);
	useLayoutEffect(() => {
		const candidates = pending.current;
		if (candidates == null) return;
		pending.current = null;
		for (const id of candidates) {
			const button = listRef.current?.querySelector<HTMLButtonElement>(
				`[${REMOVE_TARGET_ATTRIBUTE}="${CSS.escape(id)}"]`,
			);
			if (button != null && !button.disabled) {
				button.focus();
				return;
			}
		}
		const fallback = fallbackRef.current;
		if (fallback != null && !fallback.disabled) fallback.focus();
	}, [ids, listRef, fallbackRef]);
	return (removedId) => {
		const index = ids.indexOf(removedId);
		pending.current = [ids[index + 1], ids[index - 1]].filter((id): id is string => id != null);
	};
}
