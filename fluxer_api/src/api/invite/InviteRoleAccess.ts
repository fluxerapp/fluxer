// SPDX-License-Identifier: AGPL-3.0-or-later

import {type GuildID, guildIdToRoleId, type RoleID, type UserID} from '@app/api/BrandedTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {GuildRole} from '@app/api/models/GuildRole';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import {MissingPermissionsError} from '@fluxer/errors/src/domains/core/MissingPermissionsError';
import {ManagedRoleAssignmentError} from '@fluxer/errors/src/domains/guild/ManagedRoleAssignmentError';

interface InviteRoleAccessDeps {
	guildRepository: GuildRepository;
	gateway: IGatewayService;
}

export function dedupeRoleIds(roleIds: ReadonlyArray<RoleID> | undefined): Array<RoleID> {
	return Array.from(new Set(roleIds ?? []));
}

async function loadGuildRoles(
	guildRepository: GuildRepository,
	guildId: GuildID,
	roleIds: ReadonlyArray<RoleID>,
): Promise<Map<RoleID, GuildRole>> {
	const roles = await guildRepository.listRolesByIds([...roleIds], guildId);
	return new Map(roles.map((role) => [role.id, role]));
}

/**
 * Validates that `inviterId` may attach `roleIds` to a new invite in `guildId`.
 * Throws an input validation, managed role, or missing permissions error.
 */
export async function assertCanAttachInviteRoles(
	{guildRepository, gateway}: InviteRoleAccessDeps,
	params: {guildId: GuildID; inviterId: UserID; ownerId: UserID; roleIds: ReadonlyArray<RoleID>},
): Promise<void> {
	const {guildId, inviterId, ownerId, roleIds} = params;
	const everyoneRoleId = guildIdToRoleId(guildId);
	const rolesById = await loadGuildRoles(guildRepository, guildId, roleIds);
	roleIds.forEach((roleId, index) => {
		if (roleId === everyoneRoleId || !rolesById.has(roleId)) {
			throw InputValidationError.fromCode(`role_ids.${index}`, ValidationErrorCodes.INVALID_ROLE_ID);
		}
	});
	if (roleIds.some((roleId) => rolesById.get(roleId)?.isManaged === true)) {
		throw new ManagedRoleAssignmentError();
	}
	if (inviterId === ownerId) return;
	const canManageRoles = await gateway.checkPermission({
		guildId,
		userId: inviterId,
		permission: Permissions.MANAGE_ROLES,
	});
	if (!canManageRoles) throw new MissingPermissionsError();
	const checks = await Promise.all(
		roleIds.map((roleId) => gateway.canManageRole({guildId, userId: inviterId, roleId})),
	);
	if (checks.some((ok) => !ok)) throw new MissingPermissionsError();
}

/**
 * Resolves the roles a joining member should actually receive. Roles that no
 * longer exist, became managed, or that the inviter can no longer grant are
 * skipped; this never throws because of roles.
 */
export async function resolveInviteJoinRoleIds(
	{guildRepository, gateway}: InviteRoleAccessDeps,
	params: {guildId: GuildID; inviterId: UserID | null; roleIds: ReadonlySet<RoleID>; ownerId: UserID},
): Promise<Array<RoleID>> {
	const {guildId, inviterId, roleIds, ownerId} = params;
	if (roleIds.size === 0 || inviterId === null) return [];
	const everyoneRoleId = guildIdToRoleId(guildId);
	const rolesById = await loadGuildRoles(guildRepository, guildId, [...roleIds]);
	const candidates = [...roleIds].filter((roleId) => {
		const role = rolesById.get(roleId);
		return role !== undefined && !role.isManaged && roleId !== everyoneRoleId;
	});
	if (candidates.length === 0 || inviterId === ownerId) return candidates;
	const canManageRoles = await gateway.checkPermission({
		guildId,
		userId: inviterId,
		permission: Permissions.MANAGE_ROLES,
	});
	if (!canManageRoles) return [];
	const checks = await Promise.all(
		candidates.map((roleId) => gateway.canManageRole({guildId, userId: inviterId, roleId})),
	);
	return candidates.filter((_, index) => checks[index]);
}
