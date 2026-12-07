// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

class ChannelChatReveal {
	channelId: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	request(channelId: string): void {
		this.channelId = channelId;
	}

	isRequested(channelId: string): boolean {
		return this.channelId === channelId;
	}

	consume(channelId: string): void {
		if (this.channelId === channelId) {
			this.channelId = null;
		}
	}
}

export default new ChannelChatReveal();
