// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import * as MessageCommands from '@app/features/messaging/commands/MessageCommands';
import {Message} from '@app/features/messaging/models/MessagingMessage';
import Users from '@app/features/user/state/Users';
import {resolveStageRole} from '@app/features/voice/utils/StageUtils';
import {MessageStates, MessageTypes} from '@fluxer/constants/src/ChannelConstants';
import * as SnowflakeUtils from '@fluxer/snowflake/src/SnowflakeUtils';
import {action, observable} from 'mobx';

interface RaiseHandLine {
	readonly channelId: string;
	readonly userId: string;
}

export interface RaisedHand {
	readonly userId: string;
	readonly raisedAt: string;
}

const lines = observable.map<string, RaiseHandLine>();
let watched: {readonly channelId: string; readonly seen: Set<string>} | null = null;

function raiseKey(hand: RaisedHand): string {
	return `${hand.userId}:${hand.raisedAt}`;
}

export function raisedHandsOf(voiceStates: Iterable<VoiceState>): Array<RaisedHand> {
	const hands: Array<RaisedHand> = [];
	for (const voiceState of voiceStates) {
		const raisedAt = voiceState.request_to_speak_timestamp;
		if (!voiceState.user_id || !raisedAt || resolveStageRole(voiceState) !== 'requesting') continue;
		hands.push({userId: voiceState.user_id, raisedAt});
	}
	return hands;
}

export function isLocalRaiseHandLine(messageId: string): boolean {
	return lines.has(messageId);
}

function postRaiseHandLine(channelId: string, userId: string): void {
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

export const syncRaisedHands = action(function syncRaisedHands(
	channelId: string | null,
	hands: ReadonlyArray<RaisedHand>,
): void {
	const raisedUsers = new Set(hands.map((hand) => hand.userId));
	for (const [messageId, line] of [...lines]) {
		if (line.channelId !== channelId || !raisedUsers.has(line.userId)) lines.delete(messageId);
	}
	if (channelId === null) {
		watched = null;
		return;
	}
	const current = watched?.channelId === channelId ? watched : {channelId, seen: new Set<string>()};
	const baseline = current !== watched;
	watched = current;
	for (const hand of hands) {
		const key = raiseKey(hand);
		if (current.seen.has(key)) continue;
		current.seen.add(key);
		if (!baseline) postRaiseHandLine(channelId, hand.userId);
	}
});

export function noteRaisedHandsSnapshot(channelId: string, voiceStates: ReadonlyArray<VoiceState>): void {
	if (watched?.channelId !== channelId) return;
	for (const hand of raisedHandsOf(voiceStates)) watched.seen.add(raiseKey(hand));
}
