// SPDX-License-Identifier: AGPL-3.0-or-later

import GatewaySessions from '@app/features/gateway/transport/GatewaySessionPool';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import GuildMembers from '@app/features/member/state/GuildMembers';
import Users from '@app/features/user/state/Users';
import {type PendingSelfVoiceState, SELF_VOICE_MEMBER_KEY} from '@app/features/voice/engine/PendingSelfVoiceState';
import type {NormalizedVoiceState} from '@app/features/voice/engine/VoiceGatewayStateMachine';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import {ME} from '@fluxer/constants/src/AppConstants';

export interface ChannelVoiceMember {
	readonly key: string;
	readonly userId: string;
	readonly connectionId: string | null;
	readonly voiceState: VoiceState;
	readonly isSelf: boolean;
	readonly pending: boolean;
}

export interface PendingSelfFlags {
	readonly mute: boolean;
	readonly deaf: boolean;
	readonly selfMute: boolean;
	readonly selfDeaf: boolean;
}

export interface ChannelVoiceMembersInput {
	readonly channelId: string;
	readonly guildId: string | null;
	readonly states: Readonly<Record<string, NormalizedVoiceState>>;
	readonly currentUserId: string | null;
	readonly localConnectionId: string | null;
	readonly localSessionId: string | null;
	readonly pendingSelf: PendingSelfVoiceState | null;
	readonly supersededConnectionId: string | null;
	readonly pendingSelfFlags: PendingSelfFlags;
}

function isOwnConnection(input: ChannelVoiceMembersInput, voiceState: NormalizedVoiceState, connectionId: string) {
	if (voiceState.user_id !== input.currentUserId) return false;
	if (input.localConnectionId !== null && connectionId === input.localConnectionId) return true;
	if (
		input.localConnectionId === null &&
		input.localSessionId !== null &&
		voiceState.session_id === input.localSessionId
	) {
		return true;
	}
	return input.pendingSelf !== null && connectionId === input.supersededConnectionId;
}

function pendingSelfVoiceState(input: ChannelVoiceMembersInput, userId: string): VoiceState {
	const flags = input.pendingSelfFlags;
	return {
		guild_id: input.guildId ?? ME,
		channel_id: input.channelId,
		user_id: userId,
		connection_id: '',
		mute: flags.mute,
		deaf: flags.deaf,
		self_mute: flags.selfMute,
		self_deaf: flags.selfDeaf,
		self_video: false,
		self_stream: false,
		suppress: false,
	};
}

export function buildChannelVoiceMembers(input: ChannelVoiceMembersInput): Array<ChannelVoiceMember> {
	const pending = input.pendingSelf;
	const pendingHere = pending !== null && pending.channelId === input.channelId;
	const members: Array<ChannelVoiceMember> = [];
	let self: ChannelVoiceMember | null = null;
	for (const [connectionId, voiceState] of Object.entries(input.states)) {
		if (!voiceState.user_id) continue;
		if (isOwnConnection(input, voiceState, connectionId)) {
			if (pending !== null && !pendingHere) continue;
			if (self !== null && connectionId !== input.localConnectionId) continue;
			self = {
				key: SELF_VOICE_MEMBER_KEY,
				userId: voiceState.user_id,
				connectionId,
				voiceState,
				isSelf: true,
				pending: false,
			};
			continue;
		}
		members.push({
			key: connectionId || `${voiceState.user_id}:-`,
			userId: voiceState.user_id,
			connectionId: connectionId || null,
			voiceState,
			isSelf: false,
			pending: false,
		});
	}
	if (self === null && pendingHere && input.currentUserId !== null) {
		self = {
			key: SELF_VOICE_MEMBER_KEY,
			userId: input.currentUserId,
			connectionId: null,
			voiceState: pendingSelfVoiceState(input, input.currentUserId),
			isSelf: true,
			pending: true,
		};
	}
	if (self !== null) members.push(self);
	return members;
}

function readPendingSelfFlags(guildId: string | null, userId: string | null): PendingSelfFlags {
	const member = guildId !== null && userId !== null ? GuildMembers.getMember(guildId, userId) : null;
	return {
		mute: member?.mute ?? false,
		deaf: member?.deaf ?? false,
		selfMute: LocalVoiceState.getSelfMute(),
		selfDeaf: LocalVoiceState.getSelfDeaf(),
	};
}

export function selectChannelVoiceMembers(channelId: string, guildId: string | null): Array<ChannelVoiceMember> {
	const currentUserId = Users.currentUserId;
	return buildChannelVoiceMembers({
		channelId,
		guildId,
		states: VoiceRuntime.getAllVoiceStatesInChannel(guildId ?? ME, channelId),
		currentUserId,
		localConnectionId: VoiceRuntime.connectionId,
		localSessionId: GatewaySessions.foregroundConnection.sessionId,
		pendingSelf: VoiceRuntime.pendingSelfVoiceState,
		supersededConnectionId: VoiceRuntime.pendingSelfSupersededConnectionId,
		pendingSelfFlags: readPendingSelfFlags(guildId, currentUserId),
	});
}

export function selectChannelVoiceUserCount(channelId: string, guildId: string | null): number {
	if (!isFluxerVoiceSwitchOn())
		return Object.keys(VoiceRuntime.getAllVoiceStatesInChannel(guildId ?? ME, channelId)).length;
	return selectChannelVoiceMembers(channelId, guildId).length;
}

export function isVoiceSpeakingShown(channelId: string | null): boolean {
	if (!isFluxerVoiceSwitchOn()) return true;
	if (channelId === null || !VoiceRuntime.isPresentedTarget(channelId)) return true;
	return VoiceRuntime.presentation.speakingLive;
}
