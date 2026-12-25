// SPDX-License-Identifier: AGPL-3.0-or-later

import {isSameVoiceCallTarget, type VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';

export const DOUBLE_ACTIVATION_MS = 500;
export const RESTORE_STALE_CONNECTION_WAIT_MS = 5000;

export type VoiceJoinInputEvent = Pick<Event, 'timeStamp'>;

export interface VoiceJoinActivation {
	readonly target: VoiceCallTarget;
	readonly at: number;
}

export function isRepeatedJoinActivation(
	last: VoiceJoinActivation | null,
	target: VoiceCallTarget,
	at: number,
): boolean {
	return last !== null && isSameVoiceCallTarget(last.target, target) && at - last.at < DOUBLE_ACTIVATION_MS;
}

export interface StaleVoiceConnectionHost {
	holds(): boolean;
	release(): void;
	observe(onChange: () => void): () => void;
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
	readonly signal: AbortSignal;
}

export type StaleVoiceConnectionOutcome = 'absent' | 'gone' | 'timedOut' | 'cancelled';

export function waitForStaleVoiceConnection(host: StaleVoiceConnectionHost): Promise<StaleVoiceConnectionOutcome> {
	if (host.signal.aborted) return Promise.resolve('cancelled');
	if (!host.holds()) return Promise.resolve('absent');
	host.release();
	return new Promise((resolve) => {
		let settled = false;
		let stopObserving: () => void = () => {};
		const finish = (outcome: StaleVoiceConnectionOutcome) => {
			if (settled) return;
			settled = true;
			host.clearTimeout(timer);
			stopObserving();
			host.signal.removeEventListener('abort', onAbort);
			resolve(outcome);
		};
		const onAbort = () => finish('cancelled');
		const timer = host.setTimeout(() => finish('timedOut'), RESTORE_STALE_CONNECTION_WAIT_MS);
		host.signal.addEventListener('abort', onAbort);
		stopObserving = host.observe(() => {
			if (!host.holds()) finish('gone');
		});
		if (!host.holds()) finish('gone');
	});
}
