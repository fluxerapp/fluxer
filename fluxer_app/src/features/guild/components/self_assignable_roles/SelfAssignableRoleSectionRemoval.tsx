// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import * as GuildCommands from '@app/features/guild/commands/GuildCommands';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import Guilds from '@app/features/guild/state/Guilds';
import SelfAssignableRoleEditor from '@app/features/guild/state/SelfAssignableRoleEditor';
import {getSelfAssignableRoleSectionIndex} from '@app/features/guild/utils/SelfAssignableRoles';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {extractErrorMessage} from '@app/lib/forms';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {observer} from 'mobx-react-lite';

export const ROLE_IS_SELF_ASSIGNABLE_DESCRIPTOR = msg({
	message: 'Members can pick this role on the Roles page, in section {sectionNumber}.',
	comment:
		'Info note at the top of the role editor in community settings when the role is a self-assignable role. {sectionNumber} is the 1-based section number.',
});
export const SELF_ASSIGNABLE_ROLE_GRANT_DESCRIPTOR = msg({
	message: 'Everyone who picked {role} on the Roles page gets {permissionList} when you save.',
	comment:
		'Warning at the top of the role editor when unsaved changes give a self-assignable role potentially dangerous permissions. Members already have the role because they picked it themselves. {role} is the role name. {permissionList} is a list of permission names joined with "and".',
});
const DISCARD_DRAFT_TITLE_DESCRIPTOR = msg({
	message: 'You have unsaved section changes',
	comment:
		'Title of the dialog shown when removing a role from its self-assignable role section while the section editor on the Roles page has unsaved changes.',
});
const DISCARD_DRAFT_BODY_DESCRIPTOR = msg({
	message:
		"Your changes to the sections on the Roles page haven't been saved. Removing {role} from its section discards them.",
	comment:
		'Body of the dialog shown when removing a role from its self-assignable role section while the section editor has unsaved changes. {role} is the role name.',
});
const DISCARD_AND_REMOVE_DESCRIPTOR = msg({
	message: 'Discard changes and remove',
	comment:
		'Confirm button that throws away unsaved changes in the self-assignable role section editor and then takes the role out of its section.',
});
export const REMOVE_FROM_SECTION_DESCRIPTOR = msg({
	message: 'Remove from section',
	comment: 'Button in the role editor that takes the role out of its self-assignable role section.',
});
const REMOVE_FROM_SECTION_TITLE_DESCRIPTOR = msg({
	message: 'Remove {role} from section {sectionNumber}?',
	comment:
		'Title of the dialog that confirms taking a role out of its self-assignable role section. {role} is the role name. {sectionNumber} is the 1-based section number.',
});
const REMOVE_FROM_SECTION_BODY_DESCRIPTOR = msg({
	message:
		"Members won't see it on the Roles page anymore. Members who have the role keep it. This is saved right away.",
	comment: 'Body of the dialog that confirms taking a role out of its self-assignable role section.',
});
const REMOVE_LAST_ROLE_BODY_DESCRIPTOR = msg({
	message:
		"It's the only role in section {sectionNumber}, and removing it deletes the section. Members who have the role keep it. This is saved right away.",
	comment:
		'Body of the dialog that confirms taking the last role out of a self-assignable role section. {sectionNumber} is the 1-based section number.',
});
const REMOVE_DESCRIPTOR = msg({
	message: 'Remove',
	comment: 'Confirm button of the dialog that takes a role out of its self-assignable role section.',
});
const REMOVE_AND_DELETE_SECTION_DESCRIPTOR = msg({
	message: 'Remove and delete section',
	comment:
		'Confirm button of the dialog that takes the last role out of a self-assignable role section and deletes it.',
});

async function removeRoleFromSections(i18n: I18n, guildId: string, roleId: string): Promise<void> {
	const guild = Guilds.getGuild(guildId);
	if (guild == null || getSelfAssignableRoleSectionIndex(guild, roleId) == null) return;
	try {
		await GuildCommands.updateSelfAssignableRoleSections(
			guildId,
			guild.selfAssignableRoleSections.flatMap((section) => {
				const roles = section.roles.filter((role) => role.id !== roleId);
				if (roles.length === 0) return [];
				return [
					{
						id: section.id,
						content: section.content,
						roles: roles.map((role) => ({id: role.id, description: role.description})),
						max_roles: section.maxRoles,
						required_role_ids: [...section.requiredRoleIds],
					},
				];
			}),
		);
	} catch (error) {
		ToastCommands.error(extractErrorMessage(i18n, error));
	}
}

interface RemoveRoleConfirmProps {
	readonly i18n: I18n;
	readonly guildId: string;
	readonly role: GuildRole;
}

const DiscardDraftAndRemoveConfirm = observer(function DiscardDraftAndRemoveConfirm({
	i18n,
	guildId,
	role,
}: RemoveRoleConfirmProps) {
	const roleName = Guilds.getGuild(guildId)?.roles[role.id]?.name ?? role.name;
	return (
		<ConfirmModal
			title={i18n._(DISCARD_DRAFT_TITLE_DESCRIPTOR)}
			description={i18n._(DISCARD_DRAFT_BODY_DESCRIPTOR, {role: roleName})}
			primaryText={i18n._(DISCARD_AND_REMOVE_DESCRIPTOR)}
			primaryVariant="danger"
			secondaryText={i18n._(CANCEL_DESCRIPTOR)}
			onPrimary={() => {
				SelfAssignableRoleEditor.resetDraft(guildId);
				return removeRoleFromSections(i18n, guildId, role.id);
			}}
			data-flx="guild.self-assignable-roles.section-removal.discard-draft-confirm"
		/>
	);
});

const RemoveFromSectionConfirm = observer(function RemoveFromSectionConfirm({
	i18n,
	guildId,
	role,
}: RemoveRoleConfirmProps) {
	const guild = Guilds.getGuild(guildId);
	const roleName = guild?.roles[role.id]?.name ?? role.name;
	const sectionIndex = guild == null ? null : getSelfAssignableRoleSectionIndex(guild, role.id);
	const section = sectionIndex == null ? undefined : guild?.selfAssignableRoleSections[sectionIndex];
	const deletesSection = section?.roles.every((sectionRole) => sectionRole.id === role.id) === true;
	const sectionNumber = (sectionIndex ?? 0) + 1;
	return (
		<ConfirmModal
			title={i18n._(REMOVE_FROM_SECTION_TITLE_DESCRIPTOR, {role: roleName, sectionNumber})}
			description={i18n._(deletesSection ? REMOVE_LAST_ROLE_BODY_DESCRIPTOR : REMOVE_FROM_SECTION_BODY_DESCRIPTOR, {
				sectionNumber,
			})}
			primaryText={i18n._(deletesSection ? REMOVE_AND_DELETE_SECTION_DESCRIPTOR : REMOVE_DESCRIPTOR)}
			primaryVariant="danger"
			secondaryText={i18n._(CANCEL_DESCRIPTOR)}
			onPrimary={() => removeRoleFromSections(i18n, guildId, role.id)}
			data-flx="guild.self-assignable-roles.section-removal.confirm"
		/>
	);
});

export function confirmRemoveRoleFromSection(i18n: I18n, guildId: string, role: GuildRole): void {
	if (SelfAssignableRoleEditor.getDraft(guildId) != null) {
		ModalCommands.push(
			modal(() => (
				<DiscardDraftAndRemoveConfirm
					i18n={i18n}
					guildId={guildId}
					role={role}
					data-flx="guild.self-assignable-roles.section-removal.discard-draft"
				/>
			)),
		);
		return;
	}
	ModalCommands.push(
		modal(() => (
			<RemoveFromSectionConfirm
				i18n={i18n}
				guildId={guildId}
				role={role}
				data-flx="guild.self-assignable-roles.section-removal.remove"
			/>
		)),
	);
}
