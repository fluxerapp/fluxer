// SPDX-License-Identifier: AGPL-3.0-or-later

import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {ThreadPermissionFlags} from '@fluxer/constants/src/ThreadPermissionUtils';

export const SELF_ASSIGNABLE_DANGEROUS_PERMISSION_LIST: ReadonlyArray<bigint> = [
	Permissions.KICK_MEMBERS,
	Permissions.BAN_MEMBERS,
	Permissions.ADMINISTRATOR,
	Permissions.MANAGE_CHANNELS,
	Permissions.MANAGE_GUILD,
	Permissions.MANAGE_ROLES,
	Permissions.MANAGE_MESSAGES,
	ThreadPermissionFlags.MANAGE_THREADS,
	Permissions.MODERATE_MEMBERS,
];

export function getSelfAssignableDangerousPermissions(permissions: bigint): bigint {
	return SELF_ASSIGNABLE_DANGEROUS_PERMISSION_LIST.reduce(
		(bits, permission) => ((permissions & permission) !== 0n ? bits | permission : bits),
		0n,
	);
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

export function widensSelfAssignableRoleAccess<RoleId>(
	previous: ReadonlyArray<RoleId>,
	next: ReadonlyArray<RoleId>,
): boolean {
	if (previous.length === 0) return false;
	const previousSet = new Set(previous);
	return next.length === 0 || next.some((roleId) => !previousSet.has(roleId));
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
