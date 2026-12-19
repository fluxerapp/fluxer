// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	describeDangerousPermissions,
	formatDangerousPermissionList,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleReasons';
import {
	confirmRemoveRoleFromSection,
	REMOVE_FROM_SECTION_DESCRIPTOR,
	ROLE_IS_SELF_ASSIGNABLE_DESCRIPTOR,
	SELF_ASSIGNABLE_ROLE_GRANT_DESCRIPTOR,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleSectionRemoval';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {
	canManageSelfAssignableRoles,
	getSelfAssignableRoleSectionIndex,
	isRoleSelfAssignable,
} from '@app/features/guild/utils/SelfAssignableRoles';
import {Button} from '@app/features/ui/button/Button';
import {InfoAlert} from '@app/features/ui/info_alert/InfoAlert';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {getSelfAssignableDangerousPermissions} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

interface SelfAssignableRoleNoticesProps {
	readonly guild: Guild;
	readonly role: GuildRole;
	readonly roleWithUpdates: GuildRole;
}

export const SelfAssignableRoleNotices = observer(function SelfAssignableRoleNotices({
	guild,
	role,
	roleWithUpdates,
}: SelfAssignableRoleNoticesProps) {
	const {i18n} = useLingui();
	if (!isRoleSelfAssignable(guild, role.id)) return null;
	const sectionIndex = getSelfAssignableRoleSectionIndex(guild, role.id);
	if (sectionIndex == null) return null;
	const dangerous = getSelfAssignableDangerousPermissions(roleWithUpdates.permissions);
	const granted = dangerous & ~getSelfAssignableDangerousPermissions(role.permissions);
	const inSection = i18n._(ROLE_IS_SELF_ASSIGNABLE_DESCRIPTOR, {sectionNumber: sectionIndex + 1});
	if (dangerous === 0n)
		return (
			<InfoAlert data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-role-notices.info-alert">
				{inSection}
			</InfoAlert>
		);
	const text =
		granted !== 0n
			? i18n._(SELF_ASSIGNABLE_ROLE_GRANT_DESCRIPTOR, {
					role: roleWithUpdates.name,
					permissionList: formatDangerousPermissionList(i18n, granted),
				})
			: `${inSection} ${describeDangerousPermissions(i18n, dangerous)}`;
	return (
		<WarningAlert
			actions={
				canManageSelfAssignableRoles(guild.id) ? (
					<Button
						variant="secondary"
						small={true}
						onClick={() => confirmRemoveRoleFromSection(i18n, guild.id, role)}
						data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-role-notices.button.confirm-remove-role-from-section"
					>
						{i18n._(REMOVE_FROM_SECTION_DESCRIPTOR)}
					</Button>
				) : undefined
			}
			data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-role-notices.warning-alert"
		>
			{text}
		</WarningAlert>
	);
});
