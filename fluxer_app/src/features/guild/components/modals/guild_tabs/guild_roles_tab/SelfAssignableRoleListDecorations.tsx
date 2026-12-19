// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import {describeDangerousPermissions} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleReasons';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import SelfAssignableRolesRollout from '@app/features/guild/state/SelfAssignableRolesRollout';
import {getSelfAssignableRoleSectionIndex} from '@app/features/guild/utils/SelfAssignableRoles';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {getSelfAssignableDangerousPermissions} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ListChecksIcon, WarningCircleIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const IN_SECTION_DESCRIPTOR = msg({
	message: 'On the Roles page, in section {sectionNumber}',
	comment:
		'Tooltip on the icon next to a role in the community role list. Members can pick the role on the Roles page. {sectionNumber} is the 1-based section number.',
});

export const SelfAssignableRoleIndicator: React.FC<{readonly guild: Guild; readonly role: GuildRole}> = observer(
	function SelfAssignableRoleIndicator({guild, role}) {
		const {i18n} = useLingui();
		if (!SelfAssignableRolesRollout.isActiveIn(guild.id)) return null;
		const sectionIndex = getSelfAssignableRoleSectionIndex(guild, role.id);
		if (sectionIndex == null) return null;
		const dangerous = getSelfAssignableDangerousPermissions(role.permissions);
		const inSection = i18n._(IN_SECTION_DESCRIPTOR, {sectionNumber: sectionIndex + 1});
		const text = dangerous === 0n ? inSection : `${inSection}. ${describeDangerousPermissions(i18n, dangerous)}`;
		const Icon = dangerous === 0n ? ListChecksIcon : WarningCircleIcon;
		return (
			<Tooltip text={text} maxWidth="xl" data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-indicator.tooltip">
				<span
					role="img"
					aria-label={text}
					className={styles.selfAssignableIndicatorWrap}
					data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-indicator.icon-label"
				>
					<Icon
						className={dangerous === 0n ? styles.selfAssignableIndicator : styles.selfAssignableIndicatorWarning}
						weight="fill"
						aria-hidden={true}
						data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-indicator.icon"
					/>
				</span>
			</Tooltip>
		);
	},
);
