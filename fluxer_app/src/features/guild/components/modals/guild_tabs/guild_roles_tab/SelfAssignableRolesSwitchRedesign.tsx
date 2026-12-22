// SPDX-License-Identifier: AGPL-3.0-or-later

import {openSelfAssignableRolesPage} from '@app/features/guild/commands/SelfAssignableRoleCommands';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import {GUILD_ROLES_TAB_ID} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import {
	EDIT_SECTIONS_DESCRIPTOR,
	OFF_WITH_SECTIONS_DESCRIPTOR,
	OFF_WITHOUT_SECTIONS_DESCRIPTOR,
	ON_WITH_SECTIONS_DESCRIPTOR,
	ON_WITHOUT_SECTIONS_DESCRIPTOR,
	SWITCH_LABEL_DESCRIPTOR,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import {useGuildFeatureToggle} from '@app/features/guild/hooks/useGuildFeatureToggle';
import Guilds from '@app/features/guild/state/Guilds';
import {
	canEditSelfAssignableRoles,
	canManageSelfAssignableRoles,
	selfAssignableRolesOffered,
} from '@app/features/guild/utils/SelfAssignableRoles';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {useUnsavedChangesFlash} from '@app/features/user/hooks/useUnsavedChangesFlash';
import {extractErrorMessage} from '@app/lib/forms';
import {GuildFeatures} from '@fluxer/constants/src/GuildConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PencilSimpleIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useId} from 'react';

const SWITCH_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Members pick roles for themselves on the Roles page, from sections you set up.',
	comment:
		'Help text under the "Let members pick roles" switch in the community roles settings. "Roles page" is the page where members give themselves roles.',
});

export const SelfAssignableRolesSwitchRedesign: React.FC<{guildId: string}> = observer(
	function SelfAssignableRolesSwitchRedesign({guildId}) {
		const {i18n} = useLingui();
		const descriptionId = useId();
		const guild = Guilds.getGuild(guildId);
		const canEdit = canEditSelfAssignableRoles(guildId);
		const {saving, setEnabled} = useGuildFeatureToggle(guildId, GuildFeatures.SELF_ASSIGNABLE_ROLES_ENABLED, (error) =>
			ToastCommands.error(extractErrorMessage(i18n, error)),
		);
		const {checkUnsavedChanges} = useUnsavedChangesFlash(GUILD_ROLES_TAB_ID);
		if (!guild) return null;
		const enabled = selfAssignableRolesOffered(guild);
		if (!enabled && !canEdit) return null;
		const canChange = enabled ? canManageSelfAssignableRoles(guildId) : canEdit;
		const sectionCount = guild.selfAssignableRoleSections.length;
		const handleEditSections = () => {
			if (checkUnsavedChanges()) return;
			ModalCommands.pop();
			openSelfAssignableRolesPage(guildId, {edit: true});
		};
		let status: string;
		if (!enabled) {
			status =
				sectionCount > 0
					? i18n._(OFF_WITH_SECTIONS_DESCRIPTOR, {count: sectionCount})
					: i18n._(OFF_WITHOUT_SECTIONS_DESCRIPTOR);
		} else if (sectionCount === 0) status = i18n._(ON_WITHOUT_SECTIONS_DESCRIPTOR);
		else status = i18n._(ON_WITH_SECTIONS_DESCRIPTOR, {count: sectionCount});
		return (
			<div
				className={styles.selfAssignableSwitch}
				data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-roles-switch.self-assignable-switch"
			>
				<Switch
					className={styles.selfAssignableSwitchRow}
					compact={true}
					label={i18n._(SWITCH_LABEL_DESCRIPTOR)}
					ariaDescribedBy={descriptionId}
					value={enabled}
					onChange={setEnabled}
					disabled={!canChange || saving}
					data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-roles-switch.switch.change"
				/>
				<p
					id={descriptionId}
					className={styles.selfAssignableStatus}
					data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-roles-switch.description"
				>
					{i18n._(SWITCH_DESCRIPTION_DESCRIPTOR)}
				</p>
				<p
					className={styles.selfAssignableStatus}
					role="status"
					data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-roles-switch.status"
				>
					{status}
				</p>
				{canEdit && (
					<Button
						variant="secondary"
						leftIcon={
							<PencilSimpleIcon
								size={remFromPx(16)}
								weight="fill"
								data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-roles-switch.pencil-simple-icon"
							/>
						}
						onClick={handleEditSections}
						data-flx="guild.guild-tabs.guild-roles-tab.self-assignable-roles-switch.button.edit-sections"
					>
						{i18n._(EDIT_SECTIONS_DESCRIPTOR)}
					</Button>
				)}
			</div>
		);
	},
);
