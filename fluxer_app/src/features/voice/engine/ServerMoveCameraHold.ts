// SPDX-License-Identifier: AGPL-3.0-or-later

interface HeldCamera {
	readonly channelId: string;
	readonly connectionId: string;
}

export class ServerMoveCameraHold {
	private held: HeldCamera | null = null;

	begin(channelId: string, connectionId: string, selfVideo: boolean): void {
		const holding = selfVideo || this.held?.connectionId === connectionId;
		this.held = holding ? {channelId, connectionId} : null;
	}

	takeCamera(channelId: string, connectionId: string | null): boolean {
		const held = this.held;
		if (held === null || held.channelId !== channelId || held.connectionId !== connectionId) return false;
		this.held = null;
		return true;
	}

	clear(): void {
		this.held = null;
	}
}
