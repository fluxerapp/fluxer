// SPDX-License-Identifier: AGPL-3.0-or-later

export interface VoiceConnectRequestGateHost {
	remainingMs(): number;
	isLiveAttempt(attemptId: number): boolean;
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
}

export type VoiceConnectRequestDrop = 'replaced' | 'ended';

interface HeldConnectRequest {
	readonly attemptId: number;
	readonly timer: unknown;
	readonly dropped: (drop: VoiceConnectRequestDrop) => void;
}

export class VoiceConnectRequestGate {
	private held: HeldConnectRequest | null = null;
	private readonly host: VoiceConnectRequestGateHost;

	constructor(host: VoiceConnectRequestGateHost) {
		this.host = host;
	}

	get heldAttemptId(): number | null {
		return this.held?.attemptId ?? null;
	}

	submit(
		attemptId: number,
		send: () => void,
		dropped: (drop: VoiceConnectRequestDrop) => void,
		throttled = true,
	): 'sent' | 'held' {
		this.drop('replaced');
		const waitMs = throttled ? this.host.remainingMs() : 0;
		if (waitMs <= 0) {
			send();
			return 'sent';
		}
		const held: HeldConnectRequest = {
			attemptId,
			dropped,
			timer: this.host.setTimeout(() => {
				if (this.held !== held) return;
				this.held = null;
				if (this.host.isLiveAttempt(attemptId)) send();
				else dropped('ended');
			}, waitMs),
		};
		this.held = held;
		return 'held';
	}

	cancel(): void {
		this.drop('ended');
	}

	private drop(drop: VoiceConnectRequestDrop): void {
		const held = this.held;
		if (held === null) return;
		this.held = null;
		this.host.clearTimeout(held.timer);
		held.dropped(drop);
	}
}
