// SPDX-License-Identifier: AGPL-3.0-or-later

export type PushToTalkCue = 'activate' | 'deactivate';

export interface PushToTalkCueHost {
	connectedConnectionId(): string | null;
	play(cue: PushToTalkCue): void;
}

export interface PushToTalkCues {
	activated(): void;
	released(): void;
	reset(): void;
}

export function createPushToTalkCues(host: PushToTalkCueHost): PushToTalkCues {
	let activeConnectionId: string | null = null;
	return {
		activated() {
			const connectionId = host.connectedConnectionId();
			if (connectionId === null || connectionId === activeConnectionId) return;
			activeConnectionId = connectionId;
			host.play('activate');
		},
		released() {
			const wasActive = activeConnectionId;
			activeConnectionId = null;
			if (wasActive === null || host.connectedConnectionId() !== wasActive) return;
			host.play('deactivate');
		},
		reset() {
			activeConnectionId = null;
		},
	};
}
