// SPDX-License-Identifier: AGPL-3.0-or-later

import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';

export const StageInstancePrivacyLevel = {
	PUBLIC: 1,
	GUILD_ONLY: 2,
} as const;

export const STAGE_LIMITS = {
	TOPIC_MIN: 1,
	TOPIC_MAX: 120,
	MIN_BITRATE: 8000,
	MAX_BITRATE: 64000,
	DEFAULT_BITRATE: 64000,
	MAX_USER_LIMIT: 10000,
	MAX_PARTICIPANTS: 100_000,
	DEFAULT_MAX_PARTICIPANTS: 50_000,
	MAX_SPEAKERS: 50,
	DEFAULT_MAX_VIDEO_USERS: 300,
	REQUEST_TO_SPEAK_FUTURE_MS: 7 * 24 * 60 * 60 * 1000,
	SPEAKER_MESSAGE_INTERVAL_MS: 60_000,
} as const;

export function resolveStageChannelBitrate(bitrate: number | null | undefined): number {
	if (typeof bitrate !== 'number' || !Number.isFinite(bitrate) || bitrate <= 0) {
		return STAGE_LIMITS.DEFAULT_BITRATE;
	}
	return Math.min(Math.max(Math.round(bitrate), STAGE_LIMITS.MIN_BITRATE), STAGE_LIMITS.MAX_BITRATE);
}

export const STAGE_CHANNELS_CLIENT_FEATURE = 'stage_channels';

const STAGE_MODERATOR_PERMISSIONS = Permissions.MANAGE_CHANNELS | Permissions.MUTE_MEMBERS | Permissions.MOVE_MEMBERS;

export function isStageModerator(permissions: bigint): boolean {
	if ((permissions & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR) return true;
	return (permissions & STAGE_MODERATOR_PERMISSIONS) === STAGE_MODERATOR_PERMISSIONS;
}

export const StageVoiceTransitions = {
	NONE: 'none',
	RAISE: 'raise',
	LOWER: 'lower',
	INVITE: 'invite',
	ACCEPT: 'accept',
	DECLINE: 'decline',
	DEMOTE: 'demote',
	PROMOTE: 'promote',
} as const;

export type StageVoiceTransition = ValueOf<typeof StageVoiceTransitions>;

export const StageInstanceRemoveReasons = {
	DELETE: 'delete',
	AUTO: 'auto',
	CHANNEL_DELETE: 'channel_delete',
} as const;

export type StageInstanceRemoveReason = ValueOf<typeof StageInstanceRemoveReasons>;

export const StageParticipantRoles = {
	SPEAKER: 'speaker',
	AUDIENCE: 'audience',
} as const;

export type StageParticipantRole = ValueOf<typeof StageParticipantRoles>;

export const STAGE_ROLE_PARTICIPANT_ATTRIBUTE = 'fluxer.stage_role';
