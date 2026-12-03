// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable, runInAction} from 'mobx';

const ANNOUNCEMENT_RESET_DELAY_MS = 100;

class ScreenReaderAnnouncements {
	message = '';
	private pendingTimer: number | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	announce(text: string): void {
		if (!text) return;
		if (this.pendingTimer != null) window.clearTimeout(this.pendingTimer);
		this.message = '';
		this.pendingTimer = window.setTimeout(() => {
			runInAction(() => {
				this.pendingTimer = null;
				this.message = text;
			});
		}, ANNOUNCEMENT_RESET_DELAY_MS);
	}
}

export default new ScreenReaderAnnouncements();
