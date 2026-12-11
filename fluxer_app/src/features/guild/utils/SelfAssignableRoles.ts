// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import type {Guild, GuildSelfAssignableRole, GuildSelfAssignableRoleSection} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import SelfAssignableRolesRollout from '@app/features/guild/state/SelfAssignableRolesRollout';
import GuildMembers from '@app/features/member/state/GuildMembers';
import Permission from '@app/features/permissions/state/Permission';
import Users from '@app/features/user/state/Users';
import {ChannelOverwriteTypes, Permissions} from '@fluxer/constants/src/ChannelConstants';
import {
	buildSelfAssignableRoleContext,
	canUseSelfAssignableRoleSection,
	getSelfAssignableRoleBlock,
	guildOffersSelfAssignableRoles,
	type SelfAssignableRoleBlock,
	type SelfAssignableRoleContext,
} from '@fluxer/constants/src/SelfAssignableRoleRules';

export interface AvailableSelfAssignableRole {
	readonly role: GuildRole;
	readonly description: string;
}

export interface AvailableSelfAssignableRoleSection {
	readonly section: GuildSelfAssignableRoleSection;
	readonly roles: ReadonlyArray<AvailableSelfAssignableRole>;
}

export function resolveSelfAssignableRoles(
	guild: Guild,
	roles: ReadonlyArray<GuildSelfAssignableRole>,
): Array<AvailableSelfAssignableRole> {
	return roles.flatMap(({id, description}) => {
		const role = guild.roles[id];
		return role != null && !role.isEveryone ? [{role, description}] : [];
	});
}

function toRankedRole(role: GuildRole): {readonly id: bigint; readonly position: number; readonly permissions: bigint} {
	return {id: BigInt(role.id), position: role.position, permissions: role.permissions};
}

export function getSelfAssignableRoleContext(guild: Guild): SelfAssignableRoleContext {
	return buildSelfAssignableRoleContext({
		roles: Object.values(guild.roles).map(toRankedRole),
		everyoneRoleId: BigInt(guild.id),
		roleOverwrites: Channels.getGuildChannels(guild.id).flatMap((channel) =>
			Object.values(channel.permissionOverwrites)
				.filter((overwrite) => overwrite.type === ChannelOverwriteTypes.ROLE)
				.map((overwrite) => ({roleId: BigInt(overwrite.id), allow: overwrite.allow})),
		),
	});
}

export function getRoleSelfAssignableBlock(
	role: GuildRole,
	context: SelfAssignableRoleContext,
): SelfAssignableRoleBlock | null {
	return getSelfAssignableRoleBlock(toRankedRole(role), context);
}

export function getAvailableSelfAssignableRoleSections(guild: Guild): Array<AvailableSelfAssignableRoleSection> {
	return guild.selfAssignableRoleSections.map((section) => ({
		section,
		roles: resolveSelfAssignableRoles(guild, section.roles),
	}));
}

export function getSelfAssignableRoleIds(guild: Guild): ReadonlySet<string> {
	const roleIds = new Set<string>();
	for (const section of guild.selfAssignableRoleSections) {
		for (const role of section.roles) {
			roleIds.add(role.id);
		}
	}
	return roleIds;
}

export function isRoleSelfAssignable(guild: Guild, roleId: string): boolean {
	return selfAssignableRolesOffered(guild) && getSelfAssignableRoleIds(guild).has(roleId);
}

export function getVisibleSelfAssignableRoleSections(
	guild: Guild,
	memberRoleIds: ReadonlySet<string>,
): Array<AvailableSelfAssignableRoleSection> {
	const context = getSelfAssignableRoleContext(guild);
	return getAvailableSelfAssignableRoleSections(guild)
		.filter((entry) => canUseSelfAssignableRoleSection(entry.section.requiredRoleIds, memberRoleIds))
		.map((entry) => ({
			...entry,
			roles: entry.roles.filter(({role}) => getRoleSelfAssignableBlock(role, context) == null),
		}))
		.filter((entry) => entry.roles.length > 0);
}

function currentMemberRoleIds(guildId: string): ReadonlySet<string> {
	const userId = Users.currentUserId;
	return (userId ? GuildMembers.getMember(guildId, userId)?.roles : null) ?? new Set<string>();
}

export function hasAvailableSelfAssignableRoles(guild: Guild): boolean {
	return getVisibleSelfAssignableRoleSections(guild, currentMemberRoleIds(guild.id)).length > 0;
}

export function selfAssignableRolesOffered(guild: Guild): boolean {
	return guildOffersSelfAssignableRoles(guild.features);
}

export function canManageSelfAssignableRoles(guildId: string): boolean {
	return Permission.can(Permissions.MANAGE_GUILD | Permissions.MANAGE_ROLES, {guildId});
}

export function canEditSelfAssignableRoles(guildId: string): boolean {
	return SelfAssignableRolesRollout.isActiveIn(guildId) && canManageSelfAssignableRoles(guildId);
}

export function shouldShowSelfAssignableRolesEntry(guild: Guild): boolean {
	if (!selfAssignableRolesOffered(guild) || guild.visiting) return false;
	return canEditSelfAssignableRoles(guild.id) || hasAvailableSelfAssignableRoles(guild);
}
