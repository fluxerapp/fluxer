// SPDX-License-Identifier: AGPL-3.0-or-later

import * as MessageCommands from '@app/features/messaging/commands/MessageCommands';
import {Message} from '@app/features/messaging/models/MessagingMessage';
import Users from '@app/features/user/state/Users';
import {MessageStates, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import * as SnowflakeUtils from '@fluxer/snowflake/src/SnowflakeUtils';
import {action, observable} from 'mobx';

interface RaiseHandLine {
	readonly channelId: string;
	readonly userId: string;
}

const lines = observable.map<string, RaiseHandLine>();

export function isLocalRaiseHandLine(messageId: string): boolean {
	return lines.has(messageId);
}

export function postRaiseHandLine(channelId: string, userId: string): void {
	const user = Users.getUser(userId);
	if (!user) return;
	const id = SnowflakeUtils.fromTimestamp(Date.now());
	const message = new Message({
		id,
		channel_id: channelId,
		author: user.toJSON(),
		type: MessageTypes.STAGE_RAISE_HAND,
		flags: 0,
		pinned: false,
		mention_everyone: false,
		content: '',
		timestamp: new Date().toISOString(),
		state: MessageStates.SENT,
		nonce: id,
		attachments: [],
	});
	if (MessageCommands.createLocal(channelId, message.toJSON())) lines.set(id, {channelId, userId});
}

export function dismissRaiseHandLine(channelId: string, messageId: string): void {
	lines.delete(messageId);
	MessageCommands.deleteOptimistic(channelId, messageId);
}

export const retireRaiseHandLines = action(function retireRaiseHandLines(
	channelId: string | null,
	raisedUsers: ReadonlySet<string>,
): void {
	for (const [messageId, line] of [...lines]) {
		if (line.channelId !== channelId || !raisedUsers.has(line.userId)) lines.delete(messageId);
	}
});
