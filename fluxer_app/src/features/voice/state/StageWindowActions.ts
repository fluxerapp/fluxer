// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

export interface StageWindowActionSet {
	readonly channelId: string;
	readonly popOut: (() => void) | null;
	readonly fullscreen: (() => void) | null;
}

class StageWindowActions {
	current: StageWindowActionSet | null = null;

	constructor() {
		makeAutoObservable(this, undefined, {autoBind: true});
	}

	get(channelId: string): StageWindowActionSet | null {
		return this.current?.channelId === channelId ? this.current : null;
	}

	set(actions: StageWindowActionSet): void {
		this.current = actions;
	}

	clear(channelId: string): void {
		if (this.current?.channelId === channelId) this.current = null;
	}
}

export default new StageWindowActions();
