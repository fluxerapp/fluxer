// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import Guilds from '@app/features/guild/state/Guilds';
import Permission from '@app/features/permissions/state/Permission';
import Users from '@app/features/user/state/Users';
import voiceEngineV2AppVoiceStateAdapter from '@app/features/voice/engine/v2/VoiceEngineV2AppVoiceStateAdapter';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import StageChannels from '@app/features/voice/state/StageChannels';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import {isStageChannelId, isStageSpeakerState} from '@app/features/voice/utils/StageUtils';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';

export interface VoiceChannelPermissions {
	canSpeak: boolean;
	canStream: boolean;
	canUseVideo: boolean;
	canConnect: boolean;
	canPrioritySpeaker: boolean;
	canUseVad: boolean;
}

type VoicePermissionMuteReason = 'server_suppress' | 'missing_speak_permission' | null;

interface VoicePermissionMuteState {
	muted: boolean;
	reason: VoicePermissionMuteReason;
}

function getLocalStageVoiceState(guildId: string, channelId: string): VoiceState | null {
	const userId = Users.getCurrentUser()?.id;
	if (!userId) return null;
	const states = voiceEngineV2AppVoiceStateAdapter.getAllVoiceStatesInChannel(guildId, channelId);
	return Object.values(states).find((state) => state.user_id === userId) ?? null;
}

function isLocalStageSpeaker(guildId: string | null | undefined, channelId: string | null | undefined): boolean {
	if (!guildId || !channelId) return false;
	return isStageSpeakerState(getLocalStageVoiceState(guildId, channelId));
}

export function isStageVideoAllowed(guildId: string, channelId: string): boolean {
	if (getLocalStageVoiceState(guildId, channelId)?.fluxer_voice === true) return true;
	const maxVideoUsers = Guilds.getGuild(guildId)?.maxStageVideoChannelUsers ?? STAGE_LIMITS.DEFAULT_MAX_VIDEO_USERS;
	const videoEnabled = StageChannels.getCounts(channelId).videoEnabled;
	if (videoEnabled !== null) return videoEnabled;
	const counts = StageChannels.getStageCounts(guildId, channelId);
	return counts.listeners + counts.speakers <= maxVideoUsers;
}

function getStageChannelPermissions(guildId: string, channelId: string, permissions: bigint): VoiceChannelPermissions {
	const speaker = isLocalStageSpeaker(guildId, channelId);
	const canStream =
		speaker &&
		((permissions & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR ||
			(permissions & Permissions.STREAM) === Permissions.STREAM) &&
		isStageVideoAllowed(guildId, channelId);
	return {
		canSpeak: speaker,
		canStream,
		canUseVideo: canStream,
		canConnect: (permissions & Permissions.CONNECT) === Permissions.CONNECT,
		canPrioritySpeaker: false,
		canUseVad: true,
	};
}

type StageRoleVoiceState = Parameters<typeof StageOptimisticRoles.roleOf>[0];

export function isStageSpeakerPending(
	channelId: string | null | undefined,
	voiceState: (StageRoleVoiceState & {channel_id?: string | null}) | null | undefined,
): boolean {
	if (!channelId || !isStageChannelId(channelId)) return false;
	const ownState = voiceState?.channel_id === channelId ? voiceState : null;
	return StageOptimisticRoles.roleOf(ownState) === 'speaker' && !isStageSpeakerState(ownState);
}

export function canStreamInVoiceChannel(
	guildId: string | null | undefined,
	channelId: string | null | undefined,
	voiceState: (StageRoleVoiceState & {channel_id?: string | null}) | null | undefined,
): boolean {
	if (!guildId || !channelId) return true;
	if (!isStageChannelId(channelId)) return Permission.can(Permissions.STREAM, {channelId});
	if (isStageSpeakerPending(channelId, voiceState)) {
		return Permission.can(Permissions.STREAM, {channelId}) && isStageVideoAllowed(guildId, channelId);
	}
	return getVoiceChannelPermissions(channelId)?.canStream ?? false;
}

export function getVoiceChannelPermissions(channelId: string | null | undefined): VoiceChannelPermissions | null {
	if (!channelId) return null;
	const permissions = Permission.getChannelPermissions(channelId);
	if (permissions === undefined) return null;
	const channel = Channels.getChannel(channelId);
	if (channel?.type === ChannelTypes.GUILD_STAGE_VOICE && channel.guildId) {
		return getStageChannelPermissions(channel.guildId, channelId, permissions);
	}
	const isAfkChannel =
		isFluxerVoiceSwitchOn() && channel?.guildId != null && Guilds.getGuild(channel.guildId)?.afkChannelId === channelId;
	return {
		canSpeak: !isAfkChannel && (permissions & Permissions.SPEAK) === Permissions.SPEAK,
		canStream: (permissions & Permissions.STREAM) === Permissions.STREAM,
		canUseVideo: (permissions & Permissions.STREAM) === Permissions.STREAM,
		canConnect: (permissions & Permissions.CONNECT) === Permissions.CONNECT,
		canPrioritySpeaker: (permissions & Permissions.PRIORITY_SPEAKER) === Permissions.PRIORITY_SPEAKER,
		canUseVad: (permissions & Permissions.USE_VAD) === Permissions.USE_VAD,
	};
}

function getGuildVoiceChannelPermissions(
	guildId: string | null | undefined,
	channelId: string | null | undefined,
): VoiceChannelPermissions | null {
	if (!channelId) return null;
	const channel = Channels.getChannel(channelId);
	const effectiveGuildId = guildId ?? channel?.guildId ?? null;
	if (!effectiveGuildId || channel?.guildId !== effectiveGuildId) return null;
	return getVoiceChannelPermissions(channelId);
}

export function isVoiceSpeakPermissionDenied(
	guildId: string | null | undefined,
	channelId: string | null | undefined,
): boolean {
	const voicePermissions = getGuildVoiceChannelPermissions(guildId, channelId);
	return voicePermissions !== null && !voicePermissions.canSpeak;
}

export function isVoiceActivityPermissionDenied(
	guildId: string | null | undefined,
	channelId: string | null | undefined,
): boolean {
	const voicePermissions = getGuildVoiceChannelPermissions(guildId, channelId);
	return voicePermissions !== null && !voicePermissions.canUseVad;
}

function getVoicePermissionMuteState(
	voiceState: Pick<VoiceState, 'suppress' | 'request_to_speak_timestamp'> | null | undefined,
	guildId: string | null | undefined,
	channelId: string | null | undefined,
): VoicePermissionMuteState {
	if (isStageChannel(channelId)) {
		return isStageSpeakerState(voiceState) ? {muted: false, reason: null} : {muted: true, reason: 'server_suppress'};
	}
	if (voiceState?.suppress ?? false) return {muted: true, reason: 'server_suppress'};
	if (isVoiceSpeakPermissionDenied(guildId, channelId)) return {muted: true, reason: 'missing_speak_permission'};
	return {muted: false, reason: null};
}

export function isVoicePermissionMuteActive(
	voiceState: Pick<VoiceState, 'suppress' | 'request_to_speak_timestamp'> | null | undefined,
	guildId: string | null | undefined,
	channelId: string | null | undefined,
): boolean {
	return getVoicePermissionMuteState(voiceState, guildId, channelId).muted;
}

export function isVoiceServerMuteActive(
	voiceState: Pick<VoiceState, 'mute' | 'suppress' | 'request_to_speak_timestamp'> | null | undefined,
	guildId: string | null | undefined,
	channelId: string | null | undefined,
): boolean {
	return (voiceState?.mute ?? false) || isVoicePermissionMuteActive(voiceState, guildId, channelId);
}

export function isParticipantVoicePermissionMuted({
	voiceState,
	guildId,
	channelId,
	isCurrentUser,
}: {
	voiceState: Pick<VoiceState, 'suppress'> | null | undefined;
	guildId: string | null | undefined;
	channelId: string | null | undefined;
	isCurrentUser: boolean;
}): boolean {
	if (isStageChannel(channelId)) return false;
	return (voiceState?.suppress ?? false) || (isCurrentUser && isVoiceSpeakPermissionDenied(guildId, channelId));
}

function isStageChannel(channelId: string | null | undefined): boolean {
	return Boolean(channelId) && Channels.getChannel(channelId as string)?.type === ChannelTypes.GUILD_STAGE_VOICE;
}

export function applyVoiceSpeakPermissionToSelfMute(
	guildId: string | null | undefined,
	channelId: string | null | undefined,
	selfMute: boolean,
): boolean {
	return isVoiceSpeakPermissionDenied(guildId, channelId) || selfMute;
}

export function shouldPrepareMicrophoneForVoiceConnect({
	guildId,
	channelId,
	selfMute,
	selfDeaf,
}: {
	guildId: string | null | undefined;
	channelId: string | null | undefined;
	selfMute: boolean;
	selfDeaf: boolean;
}): boolean {
	return !selfMute && !selfDeaf && !isVoiceSpeakPermissionDenied(guildId, channelId);
}

export function resolveVoiceStateSelfMute({
	guildId,
	channelId,
	requestedSelfMute,
	effectiveSelfMute,
}: {
	guildId: string | null | undefined;
	channelId: string | null | undefined;
	requestedSelfMute?: boolean;
	effectiveSelfMute: boolean;
}): boolean {
	if (isVoiceSpeakPermissionDenied(guildId, channelId)) return true;
	return requestedSelfMute ?? effectiveSelfMute;
}
