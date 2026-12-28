// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import * as MessageCommands from '@app/features/messaging/commands/MessageCommands';
import SelectedChannel from '@app/features/navigation/state/SelectedChannel';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import * as SnowflakeUtils from '@fluxer/snowflake/src/SnowflakeUtils';

/** The chat that is open behind the quest. Read it while rendering an observer. */
export function useShareChannel(): {id: string; place: string} | null {
	const channelId = SelectedChannel.currentChannelId;
	const channel = channelId ? Channels.getChannel(channelId) : undefined;
	if (!channel) return null;
	return {id: channel.id, place: channel.name ? `#${channel.name}` : 'this chat'};
}

export async function shareInChat(channelId: string, content: string): Promise<void> {
	try {
		await MessageCommands.send(channelId, {content, nonce: SnowflakeUtils.fromTimestamp(Date.now())});
	} catch {
		ToastCommands.error("Fluxer couldn't send that. Try again.");
	}
}
