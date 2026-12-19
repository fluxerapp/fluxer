// SPDX-License-Identifier: AGPL-3.0-or-later

import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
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

const locationSplit = new LocationSplit();

export function isChannelOnScreen(channelId: string): boolean {
	return SelectedChannel.currentChannelId === channelId || locationSplit.visibleChannelId === channelId;
}

export default locationSplit;
