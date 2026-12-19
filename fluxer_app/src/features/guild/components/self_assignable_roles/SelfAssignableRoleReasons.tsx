// SPDX-License-Identifier: AGPL-3.0-or-later

import {GuildSettingsModal} from '@app/features/app/components/dialogs/LoadableSettingsModals';
import type {Guild} from '@app/features/guild/models/Guild';
import GuildSettingsModalState from '@app/features/guild/state/GuildSettingsModal';
import SelfAssignableRoleEditor from '@app/features/guild/state/SelfAssignableRoleEditor';
import type {SelfAssignableRoleRowReason} from '@app/features/guild/utils/SelfAssignableRoles';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION} from '@fluxer/constants/src/GuildConstants';
import {SELF_ASSIGNABLE_DANGEROUS_PERMISSION_LIST} from '@fluxer/constants/src/SelfAssignableRoleRules';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const MANAGED_DESCRIPTOR = msg({
	message: "{role} belongs to a bot, so it can't be on the Roles page.",
	comment:
		'Reason a role cannot be added to a self-assignable role section: the role was created for a bot and is managed automatically. {role} is the role name.',
});
const NOT_MANAGEABLE_DESCRIPTOR = msg({
	message: '{role} is at or above your highest role, {yourRole}. Someone with a higher role, or the owner, can add it.',
	comment:
		'Reason the current user cannot add a role to a self-assignable role section. {role} is the role name. {yourRole} is the name of their highest role.',
});
const SECTION_FULL_DESCRIPTOR = msg({
	message: 'This section has {count} roles, the most a section can hold.',
	comment: 'Shown when a self-assignable role section is full. {count} is the limit, 25.',
});
const DANGEROUS_PERMISSIONS_DESCRIPTOR = msg({
	message: 'Anyone who picks this role gets {permissionList}.',
	comment:
		'Warning shown with a role that members can pick for themselves, when the role has potentially dangerous permissions. Saving still works and members can still pick it. {permissionList} is a list of permission names joined with "and", for example "Ban members and Manage messages".',
});
export function formatRoleNameList(i18n: I18n, names: ReadonlyArray<string>): string {
	return new Intl.ListFormat(i18n.locale, {style: 'long', type: 'disjunction'}).format(names);
}

export function getDangerousPermissionLabels(i18n: I18n, permissions: bigint): Array<string> {
	return SELF_ASSIGNABLE_DANGEROUS_PERMISSION_LIST.filter((permission) => (permissions & permission) !== 0n).map(
		(permission) => PermissionUtils.formatPermissionLabel(i18n, permission),
	);
}

export function formatDangerousPermissionList(i18n: I18n, permissions: bigint): string {
	return new Intl.ListFormat(i18n.locale, {style: 'long', type: 'conjunction'}).format(
		getDangerousPermissionLabels(i18n, permissions),
	);
}

export function describeDangerousPermissions(i18n: I18n, permissions: bigint): string {
	return i18n._(DANGEROUS_PERMISSIONS_DESCRIPTOR, {permissionList: formatDangerousPermissionList(i18n, permissions)});
}

function roleName(guild: Guild, roleId: string | null): string {
	if (roleId == null) return guild.roles[guild.id]?.name ?? '@everyone';
	return guild.roles[roleId]?.name ?? roleId;
}

export function describeSelfAssignableRoleReason(
	i18n: I18n,
	guild: Guild,
	role: {readonly name: string},
	reason: SelfAssignableRoleRowReason,
): string {
	switch (reason.kind) {
		case 'MANAGED':
			return i18n._(MANAGED_DESCRIPTOR, {role: role.name});
		case 'NOT_MANAGEABLE':
			return i18n._(NOT_MANAGEABLE_DESCRIPTOR, {role: role.name, yourRole: roleName(guild, reason.editorTopRoleId)});
		case 'SECTION_FULL':
			return i18n._(SECTION_FULL_DESCRIPTOR, {count: MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION});
	}
}

export function openRoleSettings(guildId: string, roleId: string): void {
	SelfAssignableRoleEditor.requestFocus({guildId, roleId});
	if (GuildSettingsModalState.navigateToTab(guildId, 'roles')) return;
	ModalCommands.push(
		modal(
			() => (
				<GuildSettingsModal
					guildId={guildId}
					initialTab="roles"
					data-flx="guild.self-assignable-roles.self-assignable-role-reasons.open-role-settings.guild-settings-modal"
				/>
			),
			'guild-settings',
		),
	);
}
