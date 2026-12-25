// SPDX-License-Identifier: AGPL-3.0-or-later

import Authentication from '@app/features/auth/state/Authentication';
import type {Channel} from '@app/features/channel/models/Channel';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {
	LOBBY_VOICE_STAGE_PHASE,
	selectVoiceStagePhase,
	type VoiceStagePhase,
} from '@app/features/voice/presentation/VoiceStagePhase';
import CallInitiator from '@app/features/voice/state/CallInitiator';
import CallState, {type Call} from '@app/features/voice/state/CallState';

export type CallHeaderControlsVariant = 'hidden' | 'inCall' | 'incoming' | 'joining' | 'join';

export interface CallHeaderState {
	call: Call | null;
	callExistsAndOngoing: boolean;
	controlsVariant: CallHeaderControlsVariant;
	isCallTargetHere: boolean;
	isCallRevealedHere: boolean;
	isCallFailedHere: boolean;
	isDeviceInRoomForChannelCall: boolean;
}

export interface CallHeaderInput {
	readonly call: Call | null;
	readonly participantIds: ReadonlyArray<string>;
	readonly currentUserId: string | null;
	readonly initiatedHere: boolean;
	readonly ringingForCurrentUser: boolean;
	readonly stagePhase: VoiceStagePhase;
	readonly targetHere: boolean;
	readonly roomHere: boolean;
}

export function selectCallHeaderState(input: CallHeaderInput): CallHeaderState {
	const {call, stagePhase} = input;
	const isCallTargetHere = input.targetHere;
	const isCallRevealedHere = stagePhase.revealed;
	const hasParticipants = input.participantIds.length > 0;
	const callHasPendingRinging = Boolean(call && call.ringing.length > 0);
	const callExistsAndOngoing =
		isCallTargetHere || Boolean(call && (hasParticipants || callHasPendingRinging || input.initiatedHere));
	const isCurrentUserParticipantInCall = Boolean(
		input.currentUserId && input.participantIds.includes(input.currentUserId),
	);
	let controlsVariant: CallHeaderControlsVariant;
	if (!callExistsAndOngoing) controlsVariant = 'hidden';
	else if (isCallRevealedHere) controlsVariant = 'inCall';
	else if (isCallTargetHere) controlsVariant = 'joining';
	else if (input.ringingForCurrentUser && !input.initiatedHere) controlsVariant = 'incoming';
	else if (isCurrentUserParticipantInCall) controlsVariant = 'inCall';
	else controlsVariant = 'join';
	return {
		call,
		callExistsAndOngoing,
		controlsVariant,
		isCallTargetHere,
		isCallRevealedHere,
		isCallFailedHere: stagePhase.status === 'failed',
		isDeviceInRoomForChannelCall: isCallRevealedHere && input.roomHere,
	};
}

export function useCallHeaderState(channel?: Channel | null): CallHeaderState {
	const channelId = channel?.id ?? null;
	const guildId = channel?.guildId ?? null;
	const call = channelId ? (CallState.getCall(channelId) ?? null) : null;
	const currentUserId = Authentication.currentUserId;
	const presentation = VoiceRuntime.presentation;
	const stagePhase = channelId ? selectVoiceStagePhase(presentation, guildId, channelId) : LOBBY_VOICE_STAGE_PHASE;
	const target = presentation.target;
	return selectCallHeaderState({
		call,
		participantIds: channelId && call ? CallState.getParticipants(channelId) : [],
		currentUserId,
		initiatedHere: Boolean(channelId && CallInitiator.hasInitiated(channelId)),
		ringingForCurrentUser: Boolean(
			currentUserId && channelId && CallState.isUserPendingRinging(channelId, currentUserId),
		),
		stagePhase,
		targetHere: Boolean(
			channelId && target !== null && target.channelId === channelId && (target.guildId ?? null) === guildId,
		),
		roomHere: Boolean(
			channelId &&
				VoiceRuntime.channelId === channelId &&
				(VoiceRuntime.guildId ?? null) === guildId &&
				VoiceRuntime.room,
		),
	});
}
