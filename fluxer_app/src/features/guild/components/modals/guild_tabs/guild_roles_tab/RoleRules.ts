// SPDX-License-Identifier: AGPL-3.0-or-later

import {sortRolesByPosition} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import GuildMembers from '@app/features/member/state/GuildMembers';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {withImplicitThreadBits} from '@fluxer/constants/src/ThreadPermissionUtils';

export interface RoleEditorActor {
	readonly userId: string;
	readonly isOwner: boolean;
	readonly canManageRoles: boolean;
	readonly memberRoleIds: ReadonlySet<string>;
	readonly highestRole: GuildRole | null;
	readonly permissions: bigint;
}

export function resolveRoleEditorActor(guild: Guild, userId: string): RoleEditorActor {
	const memberRoleIds = GuildMembers.getMember(guild.id, userId)?.roles ?? new Set<string>();
	const guildJson = guild.toJSON();
	return {
		userId,
		isOwner: guild.isOwner(userId),
		canManageRoles: PermissionUtils.can(Permissions.MANAGE_ROLES, userId, guildJson),
		memberRoleIds,
		highestRole:
			sortRolesByPosition(Object.values(guild.roles).filter((role) => memberRoleIds.has(role.id)))[0] ?? null,
		permissions: withImplicitThreadBits(PermissionUtils.computePermissions(userId, guildJson)),
	};
}

type RolePermissionBlock = 'MISSING_PERMISSION' | 'WOULD_REMOVE_OWN';

function isRoleAbove(a: GuildRole, b: GuildRole): boolean {
	if (a.position !== b.position) return a.position > b.position;
	return BigInt(a.id) < BigInt(b.id);
}

export function isRoleLockedFor(actor: RoleEditorActor, role: GuildRole): boolean {
	if (actor.isOwner) return false;
	if (!actor.canManageRoles) return true;
	if (role.isEveryone) return false;
	if (actor.highestRole == null) return true;
	return !isRoleAbove(actor.highestRole, role);
}

function wouldRemoveOwnPermission(
	guild: Guild,
	actor: RoleEditorActor,
	roleId: string,
	permission: bigint,
	pendingPermissions: (roleId: string) => bigint,
): boolean {
	if (actor.isOwner) return false;
	const holdsRole = roleId === guild.id || actor.memberRoleIds.has(roleId);
	if (!holdsRole) return false;
	if ((pendingPermissions(roleId) & permission) !== permission) return false;
	let others = roleId === guild.id ? 0n : pendingPermissions(guild.id);
	for (const memberRoleId of actor.memberRoleIds) {
		if (memberRoleId === roleId) continue;
		if (guild.roles[memberRoleId]) others |= pendingPermissions(memberRoleId);
	}
	const remaining = others | (pendingPermissions(roleId) & ~permission);
	if ((remaining & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR) return false;
	return (others & permission) !== permission;
}

export function roleRemovalLoss(
	guild: Guild,
	actor: RoleEditorActor,
	roleId: string,
	savedPermissions: (roleId: string) => bigint,
	pendingPermissions: (roleId: string) => bigint,
): bigint {
	if (actor.isOwner || roleId === guild.id || !actor.memberRoleIds.has(roleId)) return 0n;
	const lowest = (id: string) => savedPermissions(id) & pendingPermissions(id);
	let others = lowest(guild.id);
	for (const memberRoleId of actor.memberRoleIds) {
		if (memberRoleId !== roleId && guild.roles[memberRoleId]) others |= lowest(memberRoleId);
	}
	if ((others & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR) return 0n;
	return (savedPermissions(roleId) | pendingPermissions(roleId)) & ~others;
}

export function getRolePermissionBlock(
	guild: Guild,
	actor: RoleEditorActor,
	role: GuildRole,
	permission: bigint,
	pendingPermissions: (roleId: string) => bigint,
): RolePermissionBlock | null {
	if (actor.isOwner) return null;
	const isOn = (pendingPermissions(role.id) & permission) === permission;
	if (!isOn && (actor.permissions & permission) !== permission) return 'MISSING_PERMISSION';
	if (isOn && wouldRemoveOwnPermission(guild, actor, role.id, permission, pendingPermissions)) {
		return 'WOULD_REMOVE_OWN';
	}
	return null;
}

export function moveRoleIds(ids: ReadonlyArray<string>, id: string, toIndex: number): Array<string> {
	const next = ids.filter((candidate) => candidate !== id);
	next.splice(Math.max(0, Math.min(toIndex, next.length)), 0, id);
	return next;
}

export function actorPermissionLoss(
	guild: Guild,
	actor: RoleEditorActor,
	savedPermissions: (roleId: string) => bigint,
	pendingPermissions: (roleId: string) => bigint,
): bigint {
	if (actor.isOwner) return 0n;
	const total = (permissionsOf: (roleId: string) => bigint) => {
		let value = permissionsOf(guild.id);
		for (const roleId of actor.memberRoleIds) if (guild.roles[roleId]) value |= permissionsOf(roleId);
		return value;
	};
	const before = total(savedPermissions);
	const after = total(pendingPermissions);
	if ((after & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR) return 0n;
	if ((before & Permissions.ADMINISTRATOR) === Permissions.ADMINISTRATOR) return Permissions.ADMINISTRATOR;
	return before & ~after;
}
