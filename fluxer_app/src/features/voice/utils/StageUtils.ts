// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import type {VoiceState} from '@app/features/gateway/types/GatewayVoiceTypes';
import Permission from '@app/features/permissions/state/Permission';
import {ChannelTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {canManageStageSpeakers as canManageSpeakers, isStageModerator} from '@fluxer/constants/src/StageConstants';

export type StageRole = 'speaker' | 'invited' | 'requesting' | 'audience';

type StageVoiceStateFields = Pick<VoiceState, 'suppress' | 'request_to_speak_timestamp'>;

export function isStageChannelId(channelId: string | null | undefined): boolean {
	if (!channelId) return false;
	return Channels.getChannel(channelId)?.type === ChannelTypes.GUILD_STAGE_VOICE;
}

export function resolveStageRole(voiceState: StageVoiceStateFields | null | undefined): StageRole {
	if (!voiceState) return 'audience';
	const hasRequest = voiceState.request_to_speak_timestamp != null;
	if (voiceState.suppress === false) return hasRequest ? 'invited' : 'speaker';
	return hasRequest ? 'requesting' : 'audience';
}

export function isStageSpeakerState(voiceState: StageVoiceStateFields | null | undefined): boolean {
	return resolveStageRole(voiceState) === 'speaker';
}

export function serverKeepsViewerStreamKeys(
	voiceState: (StageVoiceStateFields & Pick<VoiceState, 'channel_id'>) | null | undefined,
): boolean {
	if (!voiceState) return false;
	return !isStageChannelId(voiceState.channel_id) || isStageSpeakerState(voiceState);
}

export function toStoredStageVoiceState<T extends VoiceState>(
	voiceState: T,
	currentUserId: string | null | undefined,
): T {
	if (!voiceState.channel_id || voiceState.user_id === currentUserId) return voiceState;
	if (!isStageChannelId(voiceState.channel_id)) return voiceState;
	if (resolveStageRole(voiceState) !== 'audience') return voiceState;
	return {...voiceState, channel_id: null};
}

function stagePermissions(channel: Channel | null | undefined): bigint | undefined {
	if (!channel || channel.type !== ChannelTypes.GUILD_STAGE_VOICE) return undefined;
	return Permission.getChannelPermissions(channel.id);
}

export function canModerateStage(channel: Channel | null | undefined): boolean {
	const permissions = stagePermissions(channel);
	return permissions !== undefined && isStageModerator(permissions);
}

export function canManageStageSpeakers(channel: Channel | null | undefined): boolean {
	const permissions = stagePermissions(channel);
	return permissions !== undefined && canManageSpeakers(permissions);
}

export function canRequestToSpeak(channel: Channel | null | undefined): boolean {
	if (!channel || channel.type !== ChannelTypes.GUILD_STAGE_VOICE) return false;
	return Permission.can(Permissions.REQUEST_TO_SPEAK, channel);
}

export function canMentionEveryoneInStage(channel: Channel | null | undefined): boolean {
	if (!channel) return false;
	return Permission.can(Permissions.MENTION_EVERYONE, channel);
}
