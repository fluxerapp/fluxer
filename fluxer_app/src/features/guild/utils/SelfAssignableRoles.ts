// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Guild, GuildSelfAssignableRole, GuildSelfAssignableRoleSection} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import SelfAssignableRolesRollout from '@app/features/guild/state/SelfAssignableRolesRollout';
import GuildMembers from '@app/features/member/state/GuildMembers';
import Permission from '@app/features/permissions/state/Permission';
import Users from '@app/features/user/state/Users';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION} from '@fluxer/constants/src/GuildConstants';
import {
	canUseSelfAssignableRoleSection,
	guildOffersSelfAssignableRoles,
	widensSelfAssignableRoleAccess,
} from '@fluxer/constants/src/SelfAssignableRoleRules';

export type SelfAssignableRoleReason =
	| {readonly kind: 'MANAGED'}
	| {readonly kind: 'NOT_MANAGEABLE'; readonly editorTopRoleId: string | null}
	| {readonly kind: 'IN_OTHER_SECTION'; readonly sectionIndex: number}
	| {readonly kind: 'SECTION_FULL'};

export type SelfAssignableRoleRowReason = Exclude<SelfAssignableRoleReason, {readonly kind: 'IN_OTHER_SECTION'}>;

interface AvailableSelfAssignableRole {
	readonly role: GuildRole;
	readonly description: string;
}

export interface AvailableSelfAssignableRoleSection {
	readonly section: GuildSelfAssignableRoleSection;
	readonly roles: ReadonlyArray<AvailableSelfAssignableRole>;
}

function resolveSelfAssignableRoles(
	guild: Guild,
	roles: ReadonlyArray<GuildSelfAssignableRole>,
): Array<AvailableSelfAssignableRole> {
	return roles.flatMap(({id, description}) => {
		const role = guild.roles[id];
		return role != null && !role.isEveryone ? [{role, description}] : [];
	});
}

interface SelfAssignableRoleEditorScope {
	readonly canManageRole: (role: GuildRole) => boolean;
	readonly editorTopRoleId: string | null;
	readonly isOwner: boolean;
}

export function getSelfAssignableRolePickerReason(input: {
	readonly role: GuildRole;
	readonly scope: SelfAssignableRoleEditorScope;
	readonly otherSectionIndex: number | null;
	readonly sectionRoleCount: number;
	readonly savedRequiredRoleIds: ReadonlyArray<string> | undefined;
	readonly targetRequiredRoleIds: ReadonlyArray<string>;
}): SelfAssignableRoleReason | null {
	const {role, scope} = input;
	if (role.managed) return {kind: 'MANAGED'};
	const opens =
		input.savedRequiredRoleIds === undefined ||
		widensSelfAssignableRoleAccess(input.savedRequiredRoleIds, input.targetRequiredRoleIds);
	if (!scope.isOwner && opens && !scope.canManageRole(role)) {
		return {kind: 'NOT_MANAGEABLE', editorTopRoleId: scope.editorTopRoleId};
	}
	if (input.sectionRoleCount >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION) return {kind: 'SECTION_FULL'};
	if (input.otherSectionIndex != null) return {kind: 'IN_OTHER_SECTION', sectionIndex: input.otherSectionIndex};
	return null;
}

export function getSelfAssignableRoleSectionIndex(guild: Guild, roleId: string): number | null {
	const index = guild.selfAssignableRoleSections.findIndex((section) =>
		section.roles.some((role) => role.id === roleId),
	);
	return index === -1 ? null : index;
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
	return getAvailableSelfAssignableRoleSections(guild)
		.map((entry) => {
			const usable = canUseSelfAssignableRoleSection(entry.section.requiredRoleIds, memberRoleIds);
			return {...entry, roles: entry.roles.filter(({role}) => usable || memberRoleIds.has(role.id))};
		})
		.filter((entry) => entry.roles.length > 0);
}

function currentMemberRoleIds(guildId: string): ReadonlySet<string> {
	const userId = Users.currentUserId;
	return (userId ? GuildMembers.getMember(guildId, userId)?.roles : null) ?? new Set<string>();
}

function hasAvailableSelfAssignableRoles(guild: Guild): boolean {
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

export function canOpenSelfAssignableRolesPage(guild: Guild): boolean {
	return shouldShowSelfAssignableRolesEntry(guild) || (!guild.visiting && canEditSelfAssignableRoles(guild.id));
}
