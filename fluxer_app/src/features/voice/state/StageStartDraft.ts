// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

class StageStartDraft {
	channelId: string | null = null;
	ownsConnection = false;
	confirming = false;
	revealed = false;
	heldListeners: {channelId: string; count: number} | null = null;
	heldSelfMute = false;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	begin(channelId: string, ownsConnection: boolean, listeners: number, selfMute: boolean): void {
		this.channelId = channelId;
		this.ownsConnection = ownsConnection;
		this.heldSelfMute = selfMute;
		this.confirming = false;
		this.revealed = false;
		if (ownsConnection) this.heldListeners = {channelId, count: this.listeners(channelId, listeners)};
	}

	end(): void {
		this.channelId = null;
		this.ownsConnection = false;
		this.confirming = false;
		this.revealed = false;
	}

	setConfirming(channelId: string, confirming: boolean): void {
		if (!this.isDrafting(channelId)) return;
		this.confirming = confirming;
		if (!confirming) this.revealed = false;
	}

	reveal(channelId: string): void {
		if (this.confirming && this.isDrafting(channelId)) this.revealed = true;
	}

	releaseListeners(channelId: string): void {
		if (this.heldListeners?.channelId === channelId && !this.isDrafting(channelId)) this.heldListeners = null;
	}

	listeners(channelId: string, count: number): number {
		return this.heldListeners?.channelId === channelId ? this.heldListeners.count : count;
	}

	hidesStage(channelId: string | null | undefined): boolean {
		return !this.revealed && this.isDrafting(channelId);
	}

	isDrafting(channelId: string | null | undefined): boolean {
		return channelId != null && this.channelId === channelId;
	}

	hidesConnection(channelId: string | null | undefined): boolean {
		return this.ownsConnection && !this.revealed && this.isDrafting(channelId);
	}

	get silencesVoice(): boolean {
		return this.ownsConnection;
	}
}

export default new StageStartDraft();
