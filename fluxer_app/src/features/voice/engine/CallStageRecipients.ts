// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import Users from '@app/features/user/state/Users';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import CallInitiator from '@app/features/voice/state/CallInitiator';
import CallState from '@app/features/voice/state/CallState';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';

export interface CallAwaitingInput {
	readonly isDirect: boolean;
	readonly recipientIds: ReadonlyArray<string>;
	readonly currentUserId: string | null;
	readonly callExists: boolean;
	readonly serverRinging: ReadonlyArray<string>;
	readonly callerId: string | null;
	readonly initiatedRecipients: ReadonlyArray<string>;
}

export function callAwaitingUserIds(input: CallAwaitingInput): Array<string> {
	const others = input.recipientIds.filter((userId) => userId !== input.currentUserId);
	if (input.isDirect) return others;
	const awaiting: Array<string> = [];
	const add = (userId: string | null) => {
		if (userId === null || userId === input.currentUserId || awaiting.includes(userId)) return;
		if (!others.includes(userId)) return;
		awaiting.push(userId);
	};
	add(input.callerId);
	if (!input.callExists) for (const userId of input.initiatedRecipients) add(userId);
	for (const userId of input.serverRinging) add(userId);
	return awaiting;
}

export interface CallRingingStyleInput {
	readonly ringbackRecipients: ReadonlyArray<string> | null;
	readonly callExists: boolean;
	readonly serverRinging: ReadonlyArray<string>;
	readonly initiatedHere: boolean;
}

export function isCallRecipientRingingStyled(input: CallRingingStyleInput, userId: string): boolean {
	if (input.ringbackRecipients?.includes(userId)) return !input.callExists || input.serverRinging.includes(userId);
	if (input.ringbackRecipients !== null) return input.callExists && input.serverRinging.includes(userId);
	return !input.initiatedHere && input.serverRinging.includes(userId);
}

export interface CallRingOfferInput {
	readonly awaiting: boolean;
	readonly ringing: boolean;
	readonly callExists: boolean;
	readonly inCallHere: boolean;
}

export function offersCallRing(input: CallRingOfferInput): boolean {
	return input.awaiting && !input.ringing && input.callExists && input.inCallHere;
}

export function selectCallRingOffer(channelId: string, awaiting: boolean, ringing: boolean): boolean {
	return offersCallRing({
		awaiting,
		ringing,
		callExists: CallState.getCall(channelId) !== undefined,
		inCallHere: VoiceRuntime.isInDirectCall(channelId),
	});
}

export function selectCallAwaitingUserIds(channelId: string): Array<string> {
	const channel = Channels.getChannel(channelId);
	if (channel === undefined) return [];
	if (channel.type !== ChannelTypes.DM && channel.type !== ChannelTypes.GROUP_DM) return [];
	const call = CallState.getCall(channelId) ?? null;
	return callAwaitingUserIds({
		isDirect: channel.type === ChannelTypes.DM,
		recipientIds: channel.recipientIds,
		currentUserId: Users.currentUserId,
		callExists: call !== null,
		serverRinging: call?.ringing ?? [],
		callerId: CallState.getCallerId(channelId),
		initiatedRecipients: CallInitiator.getInitiatedRecipients(channelId),
	});
}

export function selectCallRecipientRinging(channelId: string, userId: string): boolean {
	const call = CallState.getCall(channelId) ?? null;
	return isCallRecipientRingingStyled(
		{
			ringbackRecipients: VoiceRuntime.callRingback.ringingRecipients(channelId),
			callExists: call !== null,
			serverRinging: call?.ringing ?? [],
			initiatedHere: CallInitiator.hasInitiated(channelId),
		},
		userId,
	);
}
