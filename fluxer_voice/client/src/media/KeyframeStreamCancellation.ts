// SPDX-License-Identifier: AGPL-3.0-or-later

import {promiseWithTimeout, type TimeoutScheduler} from './PromiseTimeout';

const KEYFRAME_STREAM_CANCELLATION_TIMEOUT_MS = 5_000;

export class KeyframeStreamCancellationTimeoutError extends Error {
	constructor() {
		super('WebTransport keyframe stream cancellation timed out');
		this.name = 'KeyframeStreamCancellationTimeoutError';
	}
}

export interface KeyframeStreamCancellationTarget {
	cancel(reason: unknown): PromiseLike<unknown>;
}

export interface KeyframeStreamCancellationRequest {
	readonly scheduler: TimeoutScheduler;
	readonly target: KeyframeStreamCancellationTarget;
	readonly reason: unknown;
}

export async function cancelKeyframeStreamWithDeadline({
	scheduler,
	target,
	reason,
}: KeyframeStreamCancellationRequest): Promise<void> {
	await promiseWithTimeout({
		scheduler,
		promise: Promise.resolve(target.cancel(reason)),
		timeoutMs: KEYFRAME_STREAM_CANCELLATION_TIMEOUT_MS,
		timeoutError: new KeyframeStreamCancellationTimeoutError(),
	});
}
