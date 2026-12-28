// SPDX-License-Identifier: AGPL-3.0-or-later

import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {makeAutoObservable} from 'mobx';

/** Remembers when you joined the call you are in. */
class CallClock {
	joinedAt: number | null = null;
	private channelId: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	start(): () => void {
		const unsubscribe = MediaEngine.subscribe(this.followCall);
		this.followCall();
		return unsubscribe;
	}

	private followCall(): void {
		// A brief reconnect is still the same call.
		if (!MediaEngine.connected && MediaEngine.reconnecting) return;
		const channelId = MediaEngine.connected ? MediaEngine.channelId : null;
		if (channelId === this.channelId) return;
		this.channelId = channelId;
		this.joinedAt = channelId === null ? null : Date.now();
	}
}

export default new CallClock();
