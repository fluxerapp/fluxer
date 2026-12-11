// SPDX-License-Identifier: AGPL-3.0-or-later

import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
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

function canRoleBeSelfAssignable(permissions: bigint): boolean {
	return (permissions & SELF_ASSIGNABLE_BLOCKED_PERMISSIONS) === 0n;
}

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

export interface SelfAssignableRoleContext {
	readonly lowestModeratorRole: RankedRole | null;
	readonly roleIdsWithBlockedOverwrites: ReadonlySet<bigint>;
}

function ranksAtOrAbove(role: RankedRole, other: RankedRole): boolean {
	return role.position > other.position || (role.position === other.position && role.id <= other.id);
}

export function buildSelfAssignableRoleContext(input: {
	readonly roles: Iterable<RankedRole>;
	readonly everyoneRoleId: bigint;
	readonly roleOverwrites: Iterable<{readonly roleId: bigint; readonly allow: bigint}>;
}): SelfAssignableRoleContext {
	let lowestModeratorRole: RankedRole | null = null;
	for (const role of input.roles) {
		if (role.id === input.everyoneRoleId || (role.permissions & MODERATOR_PERMISSIONS) === 0n) continue;
		if (lowestModeratorRole == null || ranksAtOrAbove(lowestModeratorRole, role)) lowestModeratorRole = role;
	}
	const roleIdsWithBlockedOverwrites = new Set<bigint>();
	for (const overwrite of input.roleOverwrites) {
		if (!canRoleBeSelfAssignable(overwrite.allow)) roleIdsWithBlockedOverwrites.add(overwrite.roleId);
	}
	return {lowestModeratorRole, roleIdsWithBlockedOverwrites};
}

export function getSelfAssignableRoleBlock(
	role: RankedRole,
	context: SelfAssignableRoleContext,
): SelfAssignableRoleBlock | null {
	if (!canRoleBeSelfAssignable(role.permissions) || context.roleIdsWithBlockedOverwrites.has(role.id)) {
		return SelfAssignableRoleBlock.ELEVATED_PERMISSIONS;
	}
	const lowest = context.lowestModeratorRole;
	if (lowest != null && ranksAtOrAbove(role, lowest)) return SelfAssignableRoleBlock.ABOVE_MODERATOR_ROLES;
	return null;
}

export function holdsRoleOutside<RoleId>(
	memberRoleIds: Iterable<RoleId>,
	excludedRoleIds: ReadonlySet<RoleId>,
): boolean {
	for (const roleId of memberRoleIds) {
		if (!excludedRoleIds.has(roleId)) return true;
	}
	return false;
}

export function guildOffersSelfAssignableRoles(features: {has(feature: string): boolean}): boolean {
	return features.has(GuildFeatures.SELF_ASSIGNABLE_ROLES_ENABLED);
}

export function canUseSelfAssignableRoleSection<RoleId>(
	requiredRoleIds: ReadonlyArray<RoleId>,
	memberRoleIds: {has(roleId: RoleId): boolean} | null | undefined,
): boolean {
	return requiredRoleIds.length === 0 || requiredRoleIds.some((roleId) => memberRoleIds?.has(roleId) === true);
}

export type SelfAssignableRolePick<RoleId> =
	| {readonly allowed: true; readonly replacedRoleIds: ReadonlyArray<RoleId>}
	| {readonly allowed: false; readonly maxRoles: number};

export function evaluateSelfAssignableRolePick<RoleId>(input: {
	readonly sectionRoleIds: ReadonlyArray<RoleId>;
	readonly maxRoles: number | null;
	readonly roleId: RoleId;
	readonly hasRole: (roleId: RoleId) => boolean;
}): SelfAssignableRolePick<RoleId> {
	const heldOthers = input.sectionRoleIds.filter((id) => id !== input.roleId && input.hasRole(id));
	if (input.maxRoles === 1) return {allowed: true, replacedRoleIds: heldOthers};
	if (input.maxRoles != null && !input.hasRole(input.roleId) && heldOthers.length >= input.maxRoles) {
		return {allowed: false, maxRoles: input.maxRoles};
	}
	return {allowed: true, replacedRoleIds: []};
}
