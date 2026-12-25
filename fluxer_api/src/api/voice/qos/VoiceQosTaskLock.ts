// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export type VoiceQosLockedRun<T> = {ran: false} | {ran: true; value: T};

export interface VoiceQosLockTimers {
	setInterval(callback: () => void, intervalMs: number): unknown;
	clearInterval(handle: unknown): void;
}

const SYSTEM_TIMERS: VoiceQosLockTimers = {
	setInterval: (callback, intervalMs) => {
		const handle = setInterval(callback, intervalMs);
		handle.unref?.();
		return handle;
	},
	clearInterval: (handle) => clearInterval(handle as ReturnType<typeof setInterval>),
};

export async function runWithVoiceQosLock<T>(
	kv: Pick<IKVProvider, 'acquireLock' | 'extendLock' | 'releaseLock'>,
	key: string,
	ttlSeconds: number,
	run: (signal: AbortSignal) => Promise<T>,
	timers: VoiceQosLockTimers = SYSTEM_TIMERS,
): Promise<VoiceQosLockedRun<T>> {
	const token = randomUUID();
	if (!(await kv.acquireLock(key, token, ttlSeconds))) return {ran: false};
	const controller = new AbortController();
	const renew = () => {
		if (controller.signal.aborted) return;
		kv.extendLock(key, token, ttlSeconds).then(
			(held) => {
				if (!held) controller.abort(new Error(`lost the lock ${key}`));
			},
			(error: unknown) => controller.abort(error),
		);
	};
	const handle = timers.setInterval(renew, Math.max(1, Math.floor((ttlSeconds * 1000) / 3)));
	try {
		return {ran: true, value: await run(controller.signal)};
	} finally {
		timers.clearInterval(handle);
		await kv.releaseLock(key, token);
	}
}
