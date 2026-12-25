// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import type {GuildID, UserID} from '@app/api/BrandedTypes';
import type {UserRow} from '@app/api/database/types/UserTypes';
import {
	currentProductEventActor,
	emitProductEvent,
	type ProductEventCause,
} from '@app/api/infrastructure/events/ProductEvents';
import type {Guild} from '@app/api/models/Guild';
import type {Invite} from '@app/api/models/Invite';
import {enqueueVoiceQos} from '@app/api/voice/qos/VoiceQosHooks';

function timeMs(value: Date | null | undefined): number | null {
	return value ? value.getTime() : null;
}

export function emitUserStateChanged(previous: UserRow | null, updated: UserRow, cause?: ProductEventCause): void {
	if (!previous) return;
	const state = {
		user_id: updated.user_id.toString(),
		flags: (updated.flags ?? 0n).toString(),
		flags_before: (previous.flags ?? 0n).toString(),
		temp_banned_until_ms: timeMs(updated.temp_banned_until),
		pending_deletion_at_ms: timeMs(updated.pending_deletion_at),
		deletion_reason_code: updated.deletion_reason_code ?? null,
		content_hidden_since_ms: timeMs(updated.content_hidden_since),
	};
	if (
		state.flags === state.flags_before &&
		state.temp_banned_until_ms === timeMs(previous.temp_banned_until) &&
		state.pending_deletion_at_ms === timeMs(previous.pending_deletion_at) &&
		state.deletion_reason_code === (previous.deletion_reason_code ?? null) &&
		state.content_hidden_since_ms === timeMs(previous.content_hidden_since)
	) {
		return;
	}
	const digest = createHash('sha256').update(JSON.stringify(state)).digest('base64url').slice(0, 16);
	emitProductEvent(
		'user.state.changed',
		{...state, ...currentProductEventActor()},
		{naturalId: `${state.user_id}:${updated.version}:${digest}`, cause},
	);
}

export function emitAdminAction(
	adminId: bigint,
	targetId: bigint,
	action: string,
	details: {
		reasonCode?: number | null;
		durationHours?: number | null;
		targetType?: 'user' | 'guild' | 'ip';
		flagsBefore?: bigint | null;
		flagsAfter?: bigint | null;
	} = {},
): void {
	emitProductEvent('admin.action', {
		admin_id: adminId.toString(),
		target_id: targetId.toString(),
		action,
		reason_code: details.reasonCode ?? null,
		duration_h: details.durationHours ?? null,
		...currentProductEventActor(),
		target_type: details.targetType ?? 'user',
		flags_before: details.flagsBefore?.toString() ?? null,
		flags_after: details.flagsAfter?.toString() ?? null,
	});
}

export function emitGuildCreated(guild: Guild): void {
	emitProductEvent(
		'guild.created',
		{guild_id: guild.id.toString(), owner_id: guild.ownerId.toString()},
		{naturalId: guild.id.toString()},
	);
}

export function emitGuildUpdated(params: {previous: Guild; updated: Guild; actorId: UserID | null}): void {
	const before = [...params.previous.features].sort();
	const after = [...params.updated.features].sort();
	if (before.join('\n') === after.join('\n')) return;
	const guildId = params.updated.id.toString();
	enqueueVoiceQos({kind: 'guild', guildId});
	emitProductEvent(
		'guild.updated',
		{guild_id: guildId, actor_id: params.actorId?.toString() ?? null, features_before: before, features_after: after},
		{naturalId: `${guildId}:${params.updated.version}`},
	);
}

export function emitInviteCreated(invite: Invite): void {
	if (!invite.guildId) return;
	emitProductEvent(
		'invite.created',
		{code: invite.code, guild_id: invite.guildId.toString(), inviter_id: invite.inviterId?.toString() ?? null},
		{naturalId: invite.code},
	);
}

export function emitInviteDeleted(invite: Invite): void {
	if (!invite.guildId) return;
	emitProductEvent(
		'invite.deleted',
		{code: invite.code, guild_id: invite.guildId.toString(), inviter_id: invite.inviterId?.toString() ?? null},
		{naturalId: invite.code},
	);
}

export function emitGuildMemberRemoved(params: {
	guildId: GuildID;
	userId: UserID;
	actorId: UserID | null;
	kind: 'left' | 'kicked';
}): void {
	emitProductEvent('guild.member.removed', {
		user_id: params.userId.toString(),
		guild_id: params.guildId.toString(),
		moderator_id: params.actorId?.toString() ?? null,
		reason: params.kind,
	});
}

export function emitGuildJoinRefused(params: {guildId: GuildID; userId: UserID; joinSource: string}): void {
	emitProductEvent('guild.member.join_refused', {
		user_id: params.userId.toString(),
		guild_id: params.guildId.toString(),
		source: params.joinSource,
		reason: 'invites_paused',
	});
}

export function emitGuildMemberBanned(params: {
	guildId: GuildID;
	userId: UserID;
	moderatorId: UserID;
	bannedAt: Date;
	expiresAt: Date | null;
	memberCount: number;
	targetModerator: boolean;
}): void {
	const userId = params.userId.toString();
	emitProductEvent(
		'guild.member.banned',
		{
			user_id: userId,
			guild_id: params.guildId.toString(),
			moderator_id: params.moderatorId.toString(),
			expires_at_ms: params.expiresAt?.getTime() ?? null,
			guild_member_count: Math.max(0, Math.trunc(params.memberCount)),
			target_moderator: params.targetModerator,
		},
		{naturalId: `${params.guildId}:${userId}:${params.bannedAt.getTime()}`},
	);
}

export function emitGuildMemberUnbanned(params: {guildId: GuildID; userId: UserID; moderatorId: UserID}): void {
	emitProductEvent('guild.member.unbanned', {
		user_id: params.userId.toString(),
		guild_id: params.guildId.toString(),
		moderator_id: params.moderatorId.toString(),
	});
}
