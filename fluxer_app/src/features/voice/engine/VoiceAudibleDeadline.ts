// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	isAwaitingCallKeys,
	isAwaitingMediaConnect,
	isTransportReady,
	type VoiceAudibleInput,
} from '@app/features/voice/engine/VoiceAudible';
import {AUDIBLE_DEADLINE_MS} from '@app/features/voice/presentation/VoicePresentationTimings';

export interface VoiceAudibleDeadlineHost {
	now(): number;
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
}

export const browserVoiceAudibleDeadlineHost: VoiceAudibleDeadlineHost = {
	now: () => performance.now(),
	setTimeout: (callback, delayMs) => globalThis.setTimeout(callback, delayMs),
	clearTimeout: (handle) => globalThis.clearTimeout(handle as ReturnType<typeof setTimeout>),
};

interface ArmedDeadline {
	readonly attemptId: number;
	readonly supersededSession: object | null;
	readonly onExpire: () => void;
	remainingMs: number;
	runningSince: number | null;
	handle: unknown;
}

export class VoiceAudibleDeadline {
	private armed: ArmedDeadline | null = null;

	private readonly host: VoiceAudibleDeadlineHost;

	constructor(host: VoiceAudibleDeadlineHost = browserVoiceAudibleDeadlineHost) {
		this.host = host;
	}

	arm(attemptId: number, supersededSession: object | null, onExpire: () => void): void {
		this.clear();
		const armed: ArmedDeadline = {
			attemptId,
			supersededSession,
			onExpire,
			remainingMs: AUDIBLE_DEADLINE_MS,
			runningSince: null,
			handle: null,
		};
		this.armed = armed;
		this.run(armed);
	}

	observe(attemptId: number, session: object | null, input: VoiceAudibleInput, callKeysExpected: boolean): void {
		if (session !== null && isTransportReady(input)) {
			this.settle(attemptId, session);
			return;
		}
		this.hold(attemptId, isAwaitingMediaConnect(input) || (callKeysExpected && isAwaitingCallKeys(input)));
	}

	private settle(attemptId: number, session: object): void {
		const armed = this.armed;
		if (armed === null || armed.attemptId !== attemptId || armed.supersededSession === session) return;
		this.clear();
	}

	private hold(attemptId: number, held: boolean): void {
		const armed = this.armed;
		if (armed === null || armed.attemptId !== attemptId) return;
		if (held) {
			if (armed.runningSince === null) return;
			armed.remainingMs = Math.max(0, armed.remainingMs - (this.host.now() - armed.runningSince));
			armed.runningSince = null;
			this.host.clearTimeout(armed.handle);
			armed.handle = null;
			return;
		}
		if (armed.runningSince === null) this.run(armed);
	}

	clear(): void {
		const armed = this.armed;
		if (armed === null) return;
		this.armed = null;
		if (armed.handle !== null) this.host.clearTimeout(armed.handle);
	}

	private run(armed: ArmedDeadline): void {
		armed.runningSince = this.host.now();
		armed.handle = this.host.setTimeout(() => {
			if (this.armed !== armed) return;
			this.armed = null;
			armed.onExpire();
		}, armed.remainingMs);
	}
}
