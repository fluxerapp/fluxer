// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {ChannelOverwriteTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {ThreadPermissionFlags} from '@fluxer/constants/src/ThreadPermissionUtils';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';

const SELF_ASSIGNABLE_BLOCKED_PERMISSIONS =
	Permissions.KICK_MEMBERS |
	Permissions.BAN_MEMBERS |
	Permissions.ADMINISTRATOR |
	Permissions.MANAGE_CHANNELS |
	Permissions.MANAGE_GUILD |
	Permissions.VIEW_AUDIT_LOG |
	Permissions.MANAGE_MESSAGES |
	Permissions.MENTION_EVERYONE |
	Permissions.MUTE_MEMBERS |
	Permissions.DEAFEN_MEMBERS |
	Permissions.MOVE_MEMBERS |
	Permissions.MANAGE_NICKNAMES |
	Permissions.MANAGE_ROLES |
	Permissions.MANAGE_WEBHOOKS |
	Permissions.MANAGE_EXPRESSIONS |
	Permissions.MODERATE_MEMBERS |
	Permissions.PIN_MESSAGES |
	Permissions.BYPASS_SLOWMODE |
	Permissions.MODERATE_STAGE |
	Permissions.PRIORITY_SPEAKER |
	Permissions.CREATE_EXPRESSIONS |
	Permissions.UPDATE_RTC_REGION |
	ThreadPermissionFlags.MANAGE_THREADS;

const MODERATOR_PERMISSIONS =
	Permissions.ADMINISTRATOR |
	Permissions.KICK_MEMBERS |
	Permissions.BAN_MEMBERS |
	Permissions.MODERATE_MEMBERS |
	Permissions.MANAGE_NICKNAMES |
	Permissions.MANAGE_ROLES;

export const SelfAssignableRoleBlock = {
	ELEVATED_PERMISSIONS: 'ELEVATED_PERMISSIONS',
	ABOVE_MODERATOR_ROLES: 'ABOVE_MODERATOR_ROLES',
} as const;

export type SelfAssignableRoleBlock = ValueOf<typeof SelfAssignableRoleBlock>;

interface RankedRole {
	readonly id: bigint;
	readonly position: number;
	readonly permissions: bigint;
}

interface SelfAssignableRoleContext {
	readonly lowestModeratorRole: RankedRole | null;
	readonly roleIdsWithBlockedOverwrites: ReadonlySet<bigint>;
}

function canRoleBeSelfAssignable(permissions: bigint): boolean {
	return (permissions & SELF_ASSIGNABLE_BLOCKED_PERMISSIONS) === 0n;
}

function ranksAtOrAbove(role: RankedRole, other: RankedRole): boolean {
	return role.position > other.position || (role.position === other.position && role.id <= other.id);
}

function toRankedRole(role: GuildRole): RankedRole {
	return {id: BigInt(role.id), position: role.position, permissions: role.permissions};
}

export function getSelfAssignableRoleContext(guild: Guild): SelfAssignableRoleContext {
	const everyoneRoleId = BigInt(guild.id);
	let lowestModeratorRole: RankedRole | null = null;
	for (const role of Object.values(guild.roles).map(toRankedRole)) {
		if (role.id === everyoneRoleId || (role.permissions & MODERATOR_PERMISSIONS) === 0n) continue;
		if (lowestModeratorRole == null || ranksAtOrAbove(lowestModeratorRole, role)) lowestModeratorRole = role;
	}
	const roleIdsWithBlockedOverwrites = new Set<bigint>();
	for (const channel of Channels.getGuildChannels(guild.id)) {
		for (const overwrite of Object.values(channel.permissionOverwrites)) {
			if (overwrite.type === ChannelOverwriteTypes.ROLE && !canRoleBeSelfAssignable(overwrite.allow)) {
				roleIdsWithBlockedOverwrites.add(BigInt(overwrite.id));
			}
		}
	}
	return {lowestModeratorRole, roleIdsWithBlockedOverwrites};
}

export function getRoleSelfAssignableBlock(
	guildRole: GuildRole,
	context: SelfAssignableRoleContext,
): SelfAssignableRoleBlock | null {
	const role = toRankedRole(guildRole);
	if (!canRoleBeSelfAssignable(role.permissions) || context.roleIdsWithBlockedOverwrites.has(role.id)) {
		return SelfAssignableRoleBlock.ELEVATED_PERMISSIONS;
	}
	const lowest = context.lowestModeratorRole;
	if (lowest != null && ranksAtOrAbove(role, lowest)) return SelfAssignableRoleBlock.ABOVE_MODERATOR_ROLES;
	return null;
}
