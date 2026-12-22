// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import {DELETED_ROLE_NAME_DESCRIPTOR} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {
	REMOVE_TARGET_ATTRIBUTE,
	useFocusAfterRemove,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesShared';
import type {Guild} from '@app/features/guild/models/Guild';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION} from '@fluxer/constants/src/GuildConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {PlusIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useId, useRef} from 'react';

const ONLY_SHOW_DESCRIPTOR = msg({
	message: 'Only show this section to members with certain roles',
	comment:
		'Switch in the Advanced settings of a self-assignable role section. When on, the chosen roles are listed under it and only members with at least one of them can see the section and pick its roles.',
});
const ACCESS_HINT_DESCRIPTOR = msg({
	message: 'Members need at least one of these roles to see this section and pick from it.',
	comment:
		'Help text under the "Only show this section to members with certain roles" switch in the Advanced settings of a self-assignable role section. Shown only while the switch is on, above the list of roles.',
});
const STOP_REQUIRING_ROLE_DESCRIPTOR = msg({
	message: 'Stop requiring {roleName}',
	comment:
		'Accessible label of the button that removes a role from the roles members need to see a self-assignable role section. {roleName} is the role name.',
});
const PICK_A_ROLE_DESCRIPTOR = msg({
	message: 'Pick at least one role, or turn this off.',
	comment:
		'Problem shown when "Only show this section to members with certain roles" is on for a self-assignable role section but no role is picked.',
});
const ONLY_DELETED_DESCRIPTOR = msg({
	message:
		'The role this section needed was deleted. No one can see this section until you pick another role or turn this off.',
	comment: 'Shown when every role a self-assignable role section requires was deleted, so no member can see it.',
});
const REQUIRED_ROLE_DELETED_DESCRIPTOR = msg({
	message: 'This role was deleted. Remove it before you save.',
	comment:
		'Problem under the roles members need to see a self-assignable role section, when one of the roles added in this edit was deleted in the meantime.',
});
const REQUIRED_ROLES_DELETED_DESCRIPTOR = msg({
	message: 'Some of these roles were deleted. Remove them before you save.',
	comment:
		'Problem under the roles members need to see a self-assignable role section, when several roles added in this edit were deleted in the meantime.',
});
const CANT_WIDEN_DESCRIPTOR = msg({
	message:
		"{role} is at or above your highest role, {yourRole}. You can't show this section to more members. Someone with a higher role, or the owner, can.",
	comment:
		'Shown under "Only show this section to members with certain roles" when the section has a role the current user cannot manage. {role} is that role and {yourRole} is their highest role.',
});
const ADD_REQUIRED_ROLE_VISIBLE_DESCRIPTOR = msg({
	message: 'Add role',
	comment:
		'Button under "Only show this section to members with certain roles" in a self-assignable role section. Opens a picker for the roles members need to see the section.',
});
const ADD_REQUIRED_ROLE_DESCRIPTOR = msg({
	message: 'Add role that members need to see {section}',
	comment:
		'Accessible label of the "Add role" button under "Only show this section to members with certain roles" in a self-assignable role section. It must start with the same words as the visible button text. {section} is the section, for example "section 2 (What do you make?)".',
});

export interface CantWidenAccess {
	readonly roleName: string;
	readonly yourRoleName: string;
	readonly allowedRoleIds: ReadonlyArray<string>;
}

interface SelfAssignableRoleAccessFieldProps {
	readonly guild: Guild;
	readonly sectionReference: string;
	readonly restricted: boolean;
	readonly requiredRoleIds: ReadonlyArray<string>;
	readonly savedRequiredRoleIds: ReadonlyArray<string>;
	readonly cantWiden: CantWidenAccess | null;
	readonly disabled: boolean;
	readonly problemId: string;
	readonly showProblems: boolean;
	readonly serverErrors: ReadonlyMap<number, string>;
	readonly onRestrictedChange: (restricted: boolean) => void;
	readonly onAdd: (target: HTMLElement) => void;
	readonly onRemove: (roleId: string) => void;
}

export function accessServerProblemId(problemId: string, key: number): string {
	return `${problemId}-server-${key}`;
}

export function requiredDeletedProblemId(problemId: string): string {
	return `${problemId}-deleted`;
}

export function getUnsavedDeletedRequiredRoleIds(
	guild: Guild,
	restricted: boolean,
	requiredRoleIds: ReadonlyArray<string>,
	savedRequiredRoleIds: ReadonlyArray<string>,
): ReadonlyArray<string> {
	if (!restricted) return [];
	return requiredRoleIds.filter((roleId) => guild.roles[roleId] == null && !savedRequiredRoleIds.includes(roleId));
}

export function getAccessProblem(restricted: boolean, requiredRoleIds: ReadonlyArray<string>): boolean {
	return restricted && requiredRoleIds.length === 0;
}

export const SelfAssignableRoleAccessField: React.FC<SelfAssignableRoleAccessFieldProps> = observer(
	function SelfAssignableRoleAccessField({
		guild,
		sectionReference,
		restricted,
		requiredRoleIds,
		savedRequiredRoleIds,
		cantWiden,
		disabled,
		problemId,
		showProblems,
		serverErrors,
		onRestrictedChange,
		onAdd,
		onRemove,
	}) {
		const {i18n} = useLingui();
		const cantWidenId = useId();
		const listRef = useRef<HTMLUListElement>(null);
		const addRef = useRef<HTMLButtonElement>(null);
		const focusAfterRemove = useFocusAfterRemove(requiredRoleIds, listRef, addRef);
		const onlyDeleted = requiredRoleIds.length > 0 && requiredRoleIds.every((roleId) => guild.roles[roleId] == null);
		const empty = getAccessProblem(restricted, requiredRoleIds);
		const unsavedDeleted = getUnsavedDeletedRequiredRoleIds(guild, restricted, requiredRoleIds, savedRequiredRoleIds);
		return (
			<div
				className={styles.switchField}
				data-flx="guild.self-assignable-roles.self-assignable-role-access-field.switch-field"
			>
				<Switch
					label={i18n._(ONLY_SHOW_DESCRIPTOR)}
					description={restricted ? i18n._(ACCESS_HINT_DESCRIPTOR) : undefined}
					value={restricted}
					disabled={disabled || (cantWiden != null && restricted)}
					onChange={onRestrictedChange}
					ariaDescribedBy={cantWiden == null ? undefined : cantWidenId}
					data-flx="guild.self-assignable-roles.self-assignable-role-access-field.switch.restricted-change"
				/>
				{cantWiden != null && (
					<SettingNote
						id={cantWidenId}
						tone="reason"
						data-flx="guild.self-assignable-roles.self-assignable-role-access-field.setting-note"
					>
						{i18n._(CANT_WIDEN_DESCRIPTOR, {role: cantWiden.roleName, yourRole: cantWiden.yourRoleName})}
					</SettingNote>
				)}
				{restricted && (
					<div
						className={styles.accessBody}
						data-flx="guild.self-assignable-roles.self-assignable-role-access-field.access-body"
					>
						{(empty || (onlyDeleted && unsavedDeleted.length === 0)) && (
							<SettingNote
								id={problemId}
								tone={onlyDeleted || showProblems ? 'error' : 'plain'}
								tabIndex={-1}
								data-self-assignable-problem={empty ? 'true' : undefined}
								data-flx="guild.self-assignable-roles.self-assignable-role-access-field.setting-note--2"
							>
								{i18n._(empty ? PICK_A_ROLE_DESCRIPTOR : ONLY_DELETED_DESCRIPTOR)}
							</SettingNote>
						)}
						{requiredRoleIds.length > 0 && (
							<ul
								ref={listRef}
								className={styles.requiredList}
								data-flx="guild.self-assignable-roles.self-assignable-role-access-field.required-list"
							>
								{requiredRoleIds.map((roleId, index) => {
									const role = guild.roles[roleId] ?? null;
									const name = role?.name ?? i18n._(DELETED_ROLE_NAME_DESCRIPTOR);
									const serverError = serverErrors.get(index);
									return (
										<li
											key={roleId}
											className={styles.requiredRow}
											data-invalid={serverError != null || unsavedDeleted.includes(roleId) || undefined}
											data-flx="guild.self-assignable-roles.self-assignable-role-access-field.required-row"
										>
											<span
												className={styles.roleDot}
												style={role ? {backgroundColor: getRoleSwatchColor(role)} : undefined}
												aria-hidden={true}
												data-flx="guild.self-assignable-roles.self-assignable-role-access-field.role-dot"
											/>
											<span
												className={clsx(styles.requiredName, role == null && styles.nameDeleted)}
												dir="auto"
												data-flx="guild.self-assignable-roles.self-assignable-role-access-field.required-name"
											>
												{name}
											</span>
											<Button
												variant="ghost"
												small={true}
												square={true}
												icon={
													<XIcon
														size={remFromPx(16)}
														weight="bold"
														data-flx="guild.self-assignable-roles.self-assignable-role-access-field.x-icon"
													/>
												}
												aria-label={i18n._(STOP_REQUIRING_ROLE_DESCRIPTOR, {roleName: name})}
												disabled={cantWiden != null && requiredRoleIds.length === 1}
												aria-describedby={cantWiden != null && requiredRoleIds.length === 1 ? cantWidenId : undefined}
												onClick={() => {
													focusAfterRemove(roleId);
													onRemove(roleId);
												}}
												data-flx="guild.self-assignable-roles.self-assignable-role-access-field.button.focus-after-remove"
												{...{[REMOVE_TARGET_ATTRIBUTE]: roleId}}
											/>
										</li>
									);
								})}
							</ul>
						)}
						{unsavedDeleted.length > 0 && (
							<SettingNote
								id={requiredDeletedProblemId(problemId)}
								tone="error"
								tabIndex={-1}
								data-self-assignable-problem="true"
								data-flx="guild.self-assignable-roles.self-assignable-role-access-field.setting-note--3"
							>
								{i18n._(
									unsavedDeleted.length === 1 ? REQUIRED_ROLE_DELETED_DESCRIPTOR : REQUIRED_ROLES_DELETED_DESCRIPTOR,
								)}
							</SettingNote>
						)}
						<div
							className={styles.addRequired}
							data-flx="guild.self-assignable-roles.self-assignable-role-access-field.add-required"
						>
							<Button
								ref={addRef}
								variant="secondary"
								small={true}
								leftIcon={
									<PlusIcon
										size={remFromPx(16)}
										weight="bold"
										data-flx="guild.self-assignable-roles.self-assignable-role-access-field.plus-icon"
									/>
								}
								aria-label={i18n._(ADD_REQUIRED_ROLE_DESCRIPTOR, {section: sectionReference})}
								disabled={
									requiredRoleIds.length >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION ||
									cantWiden?.allowedRoleIds.every((roleId) => requiredRoleIds.includes(roleId)) === true
								}
								onClick={(event: React.MouseEvent<HTMLButtonElement>) => onAdd(event.currentTarget)}
								data-flx="guild.self-assignable-roles.self-assignable-role-access-field.button.add"
							>
								{i18n._(ADD_REQUIRED_ROLE_VISIBLE_DESCRIPTOR)}
							</Button>
						</div>
					</div>
				)}
				{[...serverErrors].map(([key, message]) => (
					<SettingNote
						key={key}
						id={accessServerProblemId(problemId, key)}
						tone="error"
						role="alert"
						tabIndex={-1}
						data-self-assignable-problem="true"
						data-flx="guild.self-assignable-roles.self-assignable-role-access-field.alert"
					>
						{message}
					</SettingNote>
				))}
			</div>
		);
	},
);
