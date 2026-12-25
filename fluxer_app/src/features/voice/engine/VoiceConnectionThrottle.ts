// SPDX-License-Identifier: AGPL-3.0-or-later

import {Store} from '@app/features/voice/engine/Store';

export const CONNECT_THROTTLE_MS = 1000;

export interface ConnectionThrottleState {
	lastConnectRequestAt: number | null;
	inFlightConnect: boolean;
}

export interface VoiceConnectionAttemptSource {
	currentAttemptId(): number;
	isLiveAttempt(attemptId: number): boolean;
}

const initialThrottleState: ConnectionThrottleState = {
	lastConnectRequestAt: null,
	inFlightConnect: false,
};

export class VoiceConnectionThrottle extends Store {
	throttleState: ConnectionThrottleState = initialThrottleState;

	constructor(private readonly attempts: VoiceConnectionAttemptSource) {
		super();
	}

	get connectAttemptId(): number {
		return this.attempts.currentAttemptId();
	}

	remainingMs(): number {
		const last = this.throttleState.lastConnectRequestAt;
		if (last === null) return 0;
		return Math.max(0, last + CONNECT_THROTTLE_MS - Date.now());
	}

	isLatestAttempt(id: number): boolean {
		return this.attempts.isLiveAttempt(id);
	}

	recordConnectRequest(): void {
		this.update(() => {
			this.throttleState = {
				...this.throttleState,
				lastConnectRequestAt: Date.now(),
			};
		});
	}

	setInFlightConnect(value: boolean): void {
		this.update(() => {
			this.throttleState = {
				...this.throttleState,
				inFlightConnect: value,
			};
		});
	}

	reset(): void {
		this.update(() => {
			this.throttleState = initialThrottleState;
		});
	}
}
