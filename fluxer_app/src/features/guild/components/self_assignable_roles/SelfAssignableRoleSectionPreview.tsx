// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import {SelfAssignableRoleSectionBody} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleSectionBody';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import type {Guild} from '@app/features/guild/models/Guild';
import type {SelfAssignableRoleDraftSection} from '@app/features/guild/state/SelfAssignableRoleEditor';
import {evaluateSelfAssignableRolePick} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

const PREVIEW_LABEL_DESCRIPTOR = msg({
	message: 'Preview of {section}',
	comment:
		'Accessible name of the preview of a self-assignable role section in the editor. It shows the section the way members see it on the Roles page. {section} is the section, for example "section 2 (What do you make?)".',
});
const PREVIEW_NOTE_DESCRIPTOR = msg({
	message: "This is how members see it. Picks here aren't saved.",
	comment:
		'Line at the top of the preview of a self-assignable role section in the editor. The preview can be clicked, but nothing is saved and no roles change.',
});

interface SelfAssignableRoleSectionPreviewProps {
	readonly guild: Guild;
	readonly section: SelfAssignableRoleDraftSection;
	readonly sectionReference: string;
}

export const SelfAssignableRoleSectionPreview: React.FC<SelfAssignableRoleSectionPreviewProps> = observer(
	function SelfAssignableRoleSectionPreview({guild, section, sectionReference}) {
		const {i18n} = useLingui();
		const [picks, setPicks] = useState<ReadonlyArray<string>>([]);
		const roles = section.roles.flatMap(({id, description}) => {
			const role = guild.roles[id];
			return role == null || role.managed ? [] : [{role, description: description.trim()}];
		});
		const roleIds = roles.map(({role}) => role.id);
		const single = section.maxRoles === 1;
		const current = picks.filter((roleId) => roleIds.includes(roleId));
		const picked = new Set(single ? current.slice(-1) : current);
		const hasRole = (roleId: string) => picked.has(roleId);
		const requiredRoleIds = section.restricted ? section.requiredRoleIds : [];
		return (
			<div
				className={styles.preview}
				role="group"
				aria-label={i18n._(PREVIEW_LABEL_DESCRIPTOR, {section: sectionReference})}
				data-flx="guild.self-assignable-roles.section-preview"
			>
				<SettingNote
					tone="plain"
					data-flx="guild.self-assignable-roles.self-assignable-role-section-preview.setting-note"
				>
					{i18n._(PREVIEW_NOTE_DESCRIPTOR)}
				</SettingNote>
				<SelfAssignableRoleSectionBody
					guildId={guild.id}
					sectionReference={sectionReference}
					content={section.content}
					roles={roles}
					maxRoles={section.maxRoles}
					requiredRoleCount={requiredRoleIds.length}
					requiredRoleNames={requiredRoleIds.flatMap((roleId) => {
						const role = guild.roles[roleId];
						return role == null ? [] : [role.name];
					})}
					usable={true}
					pickingBlockedBy={null}
					showGateNote={true}
					hasRole={hasRole}
					canPick={(role) =>
						evaluateSelfAssignableRolePick({
							sectionRoleIds: roleIds,
							maxRoles: section.maxRoles,
							roleId: role.id,
							hasRole,
						}).allowed
					}
					onToggle={(roleId) => {
						if (single) setPicks([roleId]);
						else if (picked.has(roleId)) setPicks(current.filter((id) => id !== roleId));
						else setPicks([...current, roleId]);
					}}
					onRemoveAll={() => setPicks([])}
					data-flx="guild.self-assignable-roles.section-preview.body"
				/>
			</div>
		);
	},
);
