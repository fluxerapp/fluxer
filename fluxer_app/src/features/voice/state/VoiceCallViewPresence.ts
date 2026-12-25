// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

class VoiceCallViewPresence {
	private shownByChannel: Record<string, number> = {};

	constructor() {
		makeAutoObservable(this, {isShown: false}, {autoBind: true});
	}

	enter(channelId: string): void {
		this.shownByChannel[channelId] = (this.shownByChannel[channelId] ?? 0) + 1;
	}

	leave(channelId: string): void {
		const count = (this.shownByChannel[channelId] ?? 0) - 1;
		if (count > 0) {
			this.shownByChannel[channelId] = count;
		} else {
			delete this.shownByChannel[channelId];
		}
	}

	isShown(channelId: string): boolean {
		return (this.shownByChannel[channelId] ?? 0) > 0;
	}
}

export default new VoiceCallViewPresence();
