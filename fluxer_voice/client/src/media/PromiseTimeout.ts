// SPDX-License-Identifier: AGPL-3.0-or-later

export interface TimeoutScheduler {
	setTimeout(callback: () => void, timeoutMs: number): number;
	clearTimeout(timeout: number): void;
}

export interface PromiseWithTimeoutRequest<T> {
	readonly scheduler: TimeoutScheduler;
	readonly promise: Promise<T>;
	readonly timeoutMs: number;
	readonly timeoutError: Error;
}

export async function promiseWithTimeout<T>({
	scheduler,
	promise,
	timeoutMs,
	timeoutError,
}: PromiseWithTimeoutRequest<T>): Promise<T> {
	let timeout: number | null = null;
	const deadlineSignal = new Promise<Error>((resolve) => {
		timeout = scheduler.setTimeout(() => resolve(timeoutError), timeoutMs);
	});
	const deadline = deadlineSignal.then<never>((error) => {
		throw error;
	});
	try {
		return await Promise.race([promise, deadline]);
	} finally {
		if (timeout != null) scheduler.clearTimeout(timeout);
	}
}
