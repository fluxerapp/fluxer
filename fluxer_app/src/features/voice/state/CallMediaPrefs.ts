// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

function sortedKeys(record: Readonly<Record<string, true>>): Array<string> {
	return Object.keys(record).sort();
}

class CallMediaPrefs {
	private disabledVideoByUserId: Record<string, true> = {};
	private hiddenStreamTileByUserId: Record<string, true> = {};
	private liveKitDisabledVideoByCall: Record<string, Record<string, true>> = {};

	constructor() {
		makeAutoObservable(
			this,
			{
				isVideoDisabled: false,
				isLiveKitVideoDisabled: false,
				disabledVideoUserIds: false,
				hiddenStreamTileUserIds: false,
			},
			{autoBind: true},
		);
	}

	isVideoDisabled(userId: string): boolean {
		return this.disabledVideoByUserId[userId] === true;
	}

	disabledVideoUserIds(): ReadonlyArray<string> {
		return sortedKeys(this.disabledVideoByUserId);
	}

	setVideoDisabled(userId: string, disabled: boolean): void {
		if (this.isVideoDisabled(userId) === disabled) return;
		const next = {...this.disabledVideoByUserId};
		if (disabled) next[userId] = true;
		else delete next[userId];
		this.disabledVideoByUserId = next;
	}

	isLiveKitVideoDisabled(callId: string, identity: string): boolean {
		return this.liveKitDisabledVideoByCall[callId]?.[identity] === true;
	}

	setLiveKitVideoDisabled(callId: string, identity: string, disabled: boolean): void {
		if (this.isLiveKitVideoDisabled(callId, identity) === disabled) return;
		const next = {...this.liveKitDisabledVideoByCall[callId]};
		if (disabled) next[identity] = true;
		else delete next[identity];
		this.liveKitDisabledVideoByCall = {...this.liveKitDisabledVideoByCall, [callId]: next};
	}

	hiddenStreamTileUserIds(): ReadonlyArray<string> {
		return sortedKeys(this.hiddenStreamTileByUserId);
	}

	setStreamTileHidden(userId: string, hidden: boolean): void {
		if ((this.hiddenStreamTileByUserId[userId] === true) === hidden) return;
		const next = {...this.hiddenStreamTileByUserId};
		if (hidden) next[userId] = true;
		else delete next[userId];
		this.hiddenStreamTileByUserId = next;
	}

	showHiddenStreamTiles(): void {
		this.hiddenStreamTileByUserId = {};
	}

	retainHiddenStreamTiles(watchedUserIds: ReadonlySet<string>): void {
		const hidden = Object.keys(this.hiddenStreamTileByUserId);
		if (hidden.every((userId) => watchedUserIds.has(userId))) return;
		this.hiddenStreamTileByUserId = Object.fromEntries(
			hidden.filter((userId) => watchedUserIds.has(userId)).map((userId) => [userId, true as const]),
		);
	}

	reset(): void {
		this.disabledVideoByUserId = {};
		this.hiddenStreamTileByUserId = {};
		this.liveKitDisabledVideoByCall = {};
	}
}

export default new CallMediaPrefs();
