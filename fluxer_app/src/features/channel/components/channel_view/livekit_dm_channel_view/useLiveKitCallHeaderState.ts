// SPDX-License-Identifier: AGPL-3.0-or-later

import Authentication from '@app/features/auth/state/Authentication';
import type {Channel} from '@app/features/channel/models/Channel';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import CallInitiator from '@app/features/voice/state/CallInitiator';
import CallState, {type Call} from '@app/features/voice/state/CallState';

export type LiveKitCallHeaderControlsVariant = 'hidden' | 'inCall' | 'incoming' | 'connecting' | 'join';

export interface LiveKitCallHeaderState {
	call: Call | null;
	callExistsAndOngoing: boolean;
	controlsVariant: LiveKitCallHeaderControlsVariant;
	isDeviceInRoomForChannelCall: boolean;
	isDeviceConnectingToChannelCall: boolean;
}

export function useLiveKitCallHeaderState(channel?: Channel | null): LiveKitCallHeaderState {
	const channelId = channel?.id ?? null;
	const call = channelId ? (CallState.getCall(channelId) ?? null) : null;
	const participantIds = channelId && call ? CallState.getParticipants(channelId) : [];
	const hasParticipants = participantIds.length > 0;
	const callHasPendingRinging = Boolean(call && call.ringing.length > 0);
	const callWasStartedOnThisDevice = Boolean(channelId && CallInitiator.hasInitiated(channelId));
	const callExistsAndOngoing = Boolean(
		call && (hasParticipants || callHasPendingRinging || callWasStartedOnThisDevice),
	);
	const currentUserId = Authentication.currentUserId;
	const isCurrentUserParticipantInCall = Boolean(currentUserId && channelId && participantIds.includes(currentUserId));
	const isRingingForCurrentUserOnThisDevice = Boolean(
		currentUserId &&
			channelId &&
			CallState.isUserPendingRinging(channelId, currentUserId) &&
			!CallInitiator.hasInitiated(channelId),
	);
	const normalizedGuildId = channel?.guildId ?? null;
	const matchesConnectionContext = Boolean(
		channelId && VoiceRuntime.channelId === channelId && (VoiceRuntime.guildId ?? null) === normalizedGuildId,
	);
	const isDeviceInRoomForChannelCall = Boolean(matchesConnectionContext && VoiceRuntime.room);
	const isDeviceConnectingToChannelCall =
		matchesConnectionContext && (VoiceRuntime.connecting || (VoiceRuntime.connected && !isDeviceInRoomForChannelCall));
	let controlsVariant: LiveKitCallHeaderControlsVariant;
	if (!callExistsAndOngoing) {
		controlsVariant = 'hidden';
	} else if (isDeviceInRoomForChannelCall) {
		controlsVariant = 'inCall';
	} else if (isRingingForCurrentUserOnThisDevice) {
		controlsVariant = 'incoming';
	} else if (isDeviceConnectingToChannelCall) {
		controlsVariant = 'connecting';
	} else if (isCurrentUserParticipantInCall) {
		controlsVariant = 'inCall';
	} else {
		controlsVariant = 'join';
	}
	return {
		call,
		callExistsAndOngoing,
		controlsVariant,
		isDeviceInRoomForChannelCall,
		isDeviceConnectingToChannelCall,
	};
}
