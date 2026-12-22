// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelService} from '@app/api/channel/services/ChannelService';
import {SavedMessageService} from '@app/api/saved_messages/SavedMessageService';

let channelServiceRef: ChannelService | null = null;
let cached: SavedMessageService | null = null;

export function getSavedMessages(channel?: ChannelService): SavedMessageService {
	if (channel && channelServiceRef === null) channelServiceRef = channel;
	cached ??= new SavedMessageService(() => {
		if (channelServiceRef === null) throw new Error('Bookmarks need a channel service to read messages');
		return channelServiceRef;
	});
	return cached;
}

export function resetSavedMessagesForTesting(): void {
	channelServiceRef = null;
	cached = null;
}
