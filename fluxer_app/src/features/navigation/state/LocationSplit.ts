// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import {makeAutoObservable} from 'mobx';

interface SplitPanes {
	readonly visibleChannelId: string | null;
	readonly mainHidden: boolean;
	readonly mainCovered: boolean;
	readonly rightFocused: boolean;
}

class LocationSplit {
	visibleChannelId: string | null = null;
	mainHidden = false;
	mainCovered = false;
	rightFocused = false;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	get visibleGuildId(): string | null {
		const channelId = this.visibleChannelId;
		return channelId === null ? null : (Channels.getChannel(channelId)?.guildId ?? null);
	}

	get focusedChannelId(): string | null {
		return this.rightFocused ? this.visibleChannelId : SelectedChannel.currentChannelId;
	}

	setPanes({visibleChannelId, mainHidden, mainCovered, rightFocused}: SplitPanes): void {
		this.visibleChannelId = visibleChannelId;
		this.mainHidden = mainHidden;
		this.mainCovered = mainCovered;
		this.rightFocused = rightFocused;
	}
}

const locationSplit = new LocationSplit();

export function isChannelOnScreen(channelId: string): boolean {
	return SelectedChannel.currentChannelId === channelId || locationSplit.visibleChannelId === channelId;
}

export default locationSplit;
