// SPDX-License-Identifier: AGPL-3.0-or-later

import {makeAutoObservable} from 'mobx';

class LocationSplit {
	visibleChannelId: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	setVisibleChannelId(channelId: string | null): void {
		this.visibleChannelId = channelId;
	}
}

export default new LocationSplit();
