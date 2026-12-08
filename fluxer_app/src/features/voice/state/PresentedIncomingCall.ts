// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

class PresentedIncomingCall {
	channelId: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	present(channelId: string): void {
		this.channelId = channelId;
	}

	withdraw(channelId: string): void {
		if (this.channelId === channelId) this.channelId = null;
	}
}

export default new PresentedIncomingCall();
