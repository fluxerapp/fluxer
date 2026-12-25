// SPDX-License-Identifier: AGPL-3.0-or-later

interface HeldPreviousRoom<R> {
	readonly room: R;
	readonly stopTracks: boolean;
}

export class VoiceRoomAttempt<R> {
	private room: R | null = null;
	private isSuperseded = false;
	private previous: HeldPreviousRoom<R> | null;
	readonly connectionAttemptId: number;

	constructor(connectionAttemptId: number, previous: HeldPreviousRoom<R> | null) {
		this.connectionAttemptId = connectionAttemptId;
		this.previous = previous;
	}

	get superseded(): boolean {
		return this.isSuperseded;
	}

	get connectingRoom(): R | null {
		return this.room;
	}

	takePrevious(): HeldPreviousRoom<R> | null {
		const previous = this.previous;
		this.previous = null;
		return previous;
	}

	connecting(room: R): boolean {
		if (this.isSuperseded) return false;
		this.room = room;
		return true;
	}

	supersede(): R | null {
		this.isSuperseded = true;
		const room = this.room;
		this.room = null;
		return room;
	}
}

export interface VoiceRoomAbandonment<R> {
	readonly supersededRoom: R | null;
	readonly releasedPrevious: HeldPreviousRoom<R> | null;
}

export interface VoiceRoomSupersession<R> extends VoiceRoomAbandonment<R> {
	readonly attempt: VoiceRoomAttempt<R>;
}

export class VoiceRoomAttempts<R> {
	private current: VoiceRoomAttempt<R> | null = null;

	get pendingAttemptId(): number | null {
		return this.current?.connectionAttemptId ?? null;
	}

	connectingRoom(connectionAttemptId: number): R | null {
		const current = this.current;
		if (current === null || current.connectionAttemptId !== connectionAttemptId) return null;
		return current.connectingRoom;
	}

	abandon(): VoiceRoomAbandonment<R> {
		const current = this.current;
		this.current = null;
		if (current === null) return {supersededRoom: null, releasedPrevious: null};
		return {supersededRoom: current.supersede(), releasedPrevious: current.takePrevious()};
	}

	open(
		connectionAttemptId: number,
		previous: HeldPreviousRoom<R> | null,
		takesOverPrevious: boolean,
	): VoiceRoomSupersession<R> {
		const older = this.current;
		const supersededRoom = older?.supersede() ?? null;
		const olderPrevious = older?.takePrevious() ?? null;
		const handedOver = previous === null && takesOverPrevious ? olderPrevious : null;
		const attempt = new VoiceRoomAttempt<R>(connectionAttemptId, previous ?? handedOver);
		this.current = attempt;
		return {attempt, supersededRoom, releasedPrevious: handedOver === null ? olderPrevious : null};
	}

	settle(attempt: VoiceRoomAttempt<R>): boolean {
		if (this.current === attempt) this.current = null;
		return !attempt.superseded;
	}
}
