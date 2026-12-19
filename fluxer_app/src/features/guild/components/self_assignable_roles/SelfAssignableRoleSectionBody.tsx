// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import {
	AT_LIMIT_DESCRIPTOR,
	PICK_ANY_DESCRIPTOR,
	PICK_ONE_DESCRIPTOR,
	PICK_UP_TO_DESCRIPTOR,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import {formatRoleNameList} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleReasons';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {SafeMarkdown} from '@app/features/messaging/components/markdown';
import {MarkdownContext} from '@app/features/messaging/components/markdown/renderers/RendererTypes';
import markupStyles from '@app/features/theme/styles/Markup.module.css';
import {Button} from '@app/features/ui/button/Button';
import {Checkbox} from '@app/features/ui/checkbox/Checkbox';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import {RadioGroup} from '@app/features/ui/radio_group/RadioGroup';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import type React from 'react';
import {useEffect, useId, useRef, useState} from 'react';

const EMPTY_SECTION_HINT_DESCRIPTOR = msg({
	message: "Members can't see this section until it has a role.",
	comment: 'Shown on the Roles page under a self-assignable role section whose roles were all deleted.',
});
const REMOVE_MY_PICK_DESCRIPTOR = msg({
	message: 'Remove my pick',
	comment:
		'Button at the end of the hint line above a self-assignable role section where members can have one role. Removes the role the member picked.',
});
const REMOVE_MY_PICKS_DESCRIPTOR = msg({
	message: 'Remove my picks',
	comment:
		'Button at the end of the hint line above a self-assignable role section where members can have one role, when the member still has several roles from it because the section allowed more before. Removes all of them.',
});
const GATED_SECTION_DESCRIPTOR = msg({
	message:
		'{count, plural, one {Only members with the {roleList} role can see this section.} other {Only members with one of the {roleList} roles can see this section.}}',
	comment:
		'Note for community managers on the Roles page under a self-assignable role section that only some members can see. {roleList} is a list of role names joined with "or", for example "Admin or Mods". {count} is how many roles are in the list.',
});
const GATED_MANAGER_DESCRIPTOR = msg({
	message:
		'{count, plural, one {Only members with the {roleList} role can see and pick from this section.} other {Only members with one of the {roleList} roles can see and pick from this section.}}',
	comment:
		'Hint for community managers on the Roles page above a self-assignable role section that only some members can see, when the manager does not have any of those roles. {roleList} is a list of role names joined with "or", for example "Admin or Mods". {count} is how many roles are in the list.',
});
const EDIT_SECTION_DESCRIPTOR = msg({
	message: 'Edit section',
	comment:
		'Button for community managers next to a problem note under a self-assignable role section on the Roles page. Opens the section editor at this section.',
});
const SECTION_ROLES_LABEL_DESCRIPTOR = msg({
	message: 'Roles in {section}',
	comment:
		'Accessible name of the list of roles in a self-assignable role section that has no text of its own. {section} is the section, for example "section 2".',
});
const GATE_DELETED_DESCRIPTOR = msg({
	message: 'The role this section needs was deleted. No one can see this section.',
	comment:
		'Note for community managers on the Roles page under a self-assignable role section whose required roles were all deleted.',
});
const GATED_HELD_DESCRIPTOR = msg({
	message:
		"{count, plural, =0 {The role this section needs was deleted. You can't pick here anymore.} one {Only members with the {roleList} role can pick here.} other {Only members with one of the {roleList} roles can pick here.}}",
	comment:
		'Hint on the Roles page above a self-assignable role section where members have one role, when the member no longer has a role the section needs. A Remove my pick button is next to it. {roleList} is a list of role names joined with "or", for example "Admin or Mods". {count} is how many roles are in the list, 0 when they were all deleted.',
});
const GATED_HELD_MULTI_DESCRIPTOR = msg({
	message:
		"{count, plural, =0 {The role this section needs was deleted. You can't pick here anymore. Uncheck a role to remove it.} one {Only members with the {roleList} role can pick here. Uncheck a role to remove it.} other {Only members with one of the {roleList} roles can pick here. Uncheck a role to remove it.}}",
	comment:
		'Hint on the Roles page above a self-assignable role section where members can have several roles, when the member no longer has a role the section needs. Unchecking a role they have removes it. {roleList} is a list of role names joined with "or", for example "Admin or Mods". {count} is how many roles are in the list, 0 when they were all deleted.',
});
const REMOVE_MY_PICK_LABEL_DESCRIPTOR = msg({
	message: 'Remove my pick: {roleName}',
	comment:
		'Accessible name of the Remove my pick button under a self-assignable role section where members can have one role. {roleName} is the role the member picked.',
});
const REMOVE_MY_PICKS_LABEL_DESCRIPTOR = msg({
	message: 'Remove my picks from {section}',
	comment:
		'Accessible name of the Remove my picks button under a self-assignable role section, when the member has several roles from it. {section} is the section, for example "section 2 (What do you make?)".',
});
const REMOVE_LOCKED_ROLE_TITLE_DESCRIPTOR = msg({
	message: 'Remove {roleName}?',
	comment:
		"Title of the confirmation shown on the Roles page before a member removes a role from a section they can no longer pick from, or while they can't pick roles yet. {roleName} is the role name.",
});
const REMOVE_LOCKED_ROLES_TITLE_DESCRIPTOR = msg({
	message: 'Remove your roles from this section?',
	comment:
		"Title of the confirmation shown on the Roles page before a member removes several roles from a section they can no longer pick from, or while they can't pick roles yet.",
});
const REMOVE_LOCKED_ROLE_BODY_DESCRIPTOR = msg({
	message: "You can't pick it again in this section.",
	comment:
		'Body of the confirmation shown on the Roles page before a member removes a role from a section they can no longer pick from.',
});
const REMOVE_LOCKED_ROLES_BODY_DESCRIPTOR = msg({
	message: "You can't pick them again in this section.",
	comment:
		'Body of the confirmation shown on the Roles page before a member removes several roles from a section they can no longer pick from.',
});
const REMOVE_BLOCKED_ROLE_BODY_DESCRIPTOR = msg({
	message: "You can't pick it again until you can pick roles.",
	comment:
		"Body of the confirmation shown on the Roles page before a member removes a role while they can't pick roles yet, for example because their account is too new or they are timed out.",
});
const REMOVE_BLOCKED_ROLES_BODY_DESCRIPTOR = msg({
	message: "You can't pick them again until you can pick roles.",
	comment:
		"Body of the confirmation shown on the Roles page before a member removes several roles while they can't pick roles yet, for example because their account is too new or they are timed out.",
});
const REMOVE_LOCKED_CONFIRM_DESCRIPTOR = msg({
	message: 'Remove',
	comment:
		"Confirm button that removes roles on the Roles page from a section the member can no longer pick from, or while they can't pick roles yet.",
});

const REMOVED_PICK_DESCRIPTOR = msg({
	message: 'Removed {roleName}',
	comment:
		'Announced to screen readers on the Roles page after the member used Remove my pick under a self-assignable role section. {roleName} is the role that was removed.',
});
const REMOVED_PICKS_DESCRIPTOR = msg({
	message: 'Removed your picks from {section}',
	comment:
		'Announced to screen readers on the Roles page after the member used Remove my picks under a self-assignable role section. {section} is the section, for example "section 2 (What do you make?)".',
});

const SPLIT_ROLE_OPTIONS_AFTER = 6;
const MAX_FOCUS_RETRY_FRAMES = 120;
const CHOICE_SELECTOR = 'button[role="checkbox"], button[role="radio"]';

function focusWhenInteractive(target: HTMLElement, frame = 0): void {
	if (!target.isConnected) return;
	if (target.closest('[inert]') != null) {
		if (frame < MAX_FOCUS_RETRY_FRAMES) requestAnimationFrame(() => focusWhenInteractive(target, frame + 1));
		return;
	}
	target.focus();
}

type ChoiceColumnsStyle = React.CSSProperties & {'--choice-rows': number};

export interface SelfAssignableRoleSectionBodyRole {
	readonly role: GuildRole;
	readonly description: string;
}

interface SelfAssignableRoleSectionBodyProps {
	readonly guildId: string;
	readonly sectionReference: string;
	readonly content: string;
	readonly roles: ReadonlyArray<SelfAssignableRoleSectionBodyRole>;
	readonly maxRoles: number | null;
	readonly requiredRoleCount: number;
	readonly requiredRoleNames: ReadonlyArray<string>;
	readonly usable: boolean;
	readonly pickingBlockedBy: string | null;
	readonly showGateNote: boolean;
	readonly onEditSection?: () => void;
	readonly error?: string | null;
	readonly hasRole: (roleId: string) => boolean;
	readonly canPick: (role: GuildRole) => boolean;
	readonly onToggle: (roleId: string) => void;
	readonly onRemoveAll: () => void;
}

export function SelfAssignableRoleSectionBody({
	guildId,
	sectionReference,
	content,
	roles,
	maxRoles,
	requiredRoleCount,
	requiredRoleNames,
	usable,
	pickingBlockedBy,
	showGateNote,
	onEditSection,
	error,
	hasRole,
	canPick,
	onToggle,
	onRemoveAll,
}: SelfAssignableRoleSectionBodyProps) {
	const {i18n} = useLingui();
	const id = useId();
	const rootRef = useRef<HTMLDivElement>(null);
	const pendingFocusRef = useRef<{readonly index: number; readonly announcement: string} | null>(null);
	const [announcement, setAnnouncement] = useState('');
	const pickingBlocked = pickingBlockedBy != null;
	const labelId = `${id}-label`;
	const hintId = `${id}-hint`;
	const removePickId = `${id}-remove-pick`;
	const single = maxRoles === 1;
	const limited = maxRoles != null && maxRoles > 1 && maxRoles < roles.length;
	const heldRoles = roles.filter(({role}) => hasRole(role.id)).map(({role}) => role);
	const held = heldRoles.length;
	const atLimit = limited && maxRoles != null && held >= maxRoles;
	const described = roles.some(({description}) => description.length > 0);
	const split = !described && roles.length > SPLIT_ROLE_OPTIONS_AFTER;
	const removeOnly = !usable && held > 0;
	const managerLocked = !usable && held === 0;
	const roleList = formatRoleNameList(i18n, requiredRoleNames);
	const roleListValues = {roleList, count: requiredRoleNames.length};
	const gateDeleted = requiredRoleCount > 0 && requiredRoleNames.length === 0;
	let hint: string | null;
	if (removeOnly) hint = i18n._(single ? GATED_HELD_DESCRIPTOR : GATED_HELD_MULTI_DESCRIPTOR, roleListValues);
	else if (managerLocked && requiredRoleNames.length === 0) hint = i18n._(GATE_DELETED_DESCRIPTOR);
	else if (managerLocked) hint = i18n._(GATED_MANAGER_DESCRIPTOR, roleListValues);
	else if (single) hint = i18n._(PICK_ONE_DESCRIPTOR);
	else if (atLimit) hint = i18n._(AT_LIMIT_DESCRIPTOR, {count: maxRoles ?? 0});
	else if (limited) hint = i18n._(PICK_UP_TO_DESCRIPTOR, {count: maxRoles ?? 0, held});
	else hint = i18n._(PICK_ANY_DESCRIPTOR);
	const removeHeld = (removed: ReadonlyArray<GuildRole>, remove: () => void) => {
		if (!removeOnly && !pickingBlocked) {
			remove();
			return;
		}
		const one = removed.length === 1 ? removed[0] : null;
		const removedBody = one == null ? REMOVE_LOCKED_ROLES_BODY_DESCRIPTOR : REMOVE_LOCKED_ROLE_BODY_DESCRIPTOR;
		const blockedBody = one == null ? REMOVE_BLOCKED_ROLES_BODY_DESCRIPTOR : REMOVE_BLOCKED_ROLE_BODY_DESCRIPTOR;
		ModalCommands.push(
			modal(() => (
				<ConfirmModal
					title={
						one == null
							? i18n._(REMOVE_LOCKED_ROLES_TITLE_DESCRIPTOR)
							: i18n._(REMOVE_LOCKED_ROLE_TITLE_DESCRIPTOR, {roleName: one.name})
					}
					description={i18n._(removeOnly ? removedBody : blockedBody)}
					primaryText={i18n._(REMOVE_LOCKED_CONFIRM_DESCRIPTOR)}
					primaryVariant="danger"
					secondaryText={i18n._(CANCEL_DESCRIPTOR)}
					onPrimary={remove}
					data-flx="guild.self-assignable-roles.section-body.remove-locked-confirm"
				/>
			)),
		);
	};
	const removePicks = () => {
		const index = roles.findIndex(({role}) => hasRole(role.id));
		setAnnouncement('');
		pendingFocusRef.current = {
			index: Math.max(index, 0),
			announcement:
				heldRoles.length === 1
					? i18n._(REMOVED_PICK_DESCRIPTOR, {roleName: heldRoles[0].name})
					: i18n._(REMOVED_PICKS_DESCRIPTOR, {section: sectionReference}),
		};
		onRemoveAll();
	};
	useEffect(() => {
		const pending = pendingFocusRef.current;
		if (pending == null || held > 0) return;
		pendingFocusRef.current = null;
		setAnnouncement(pending.announcement);
		const target = rootRef.current?.querySelectorAll<HTMLElement>(CHOICE_SELECTOR)[pending.index];
		if (target != null) focusWhenInteractive(target);
	}, [held]);
	const trimmed = content.trim();
	const editSectionAction = (broken: boolean) =>
		broken && onEditSection != null ? (
			<Button
				variant="secondary"
				small={true}
				onClick={onEditSection}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-body.edit-section-action.button.edit-section"
			>
				{i18n._(EDIT_SECTION_DESCRIPTOR)}
			</Button>
		) : undefined;
	const removePickAction =
		single && held > 0 ? (
			<Button
				id={removePickId}
				className={styles.removePick}
				variant="secondary"
				small={true}
				aria-label={
					heldRoles.length === 1
						? i18n._(REMOVE_MY_PICK_LABEL_DESCRIPTOR, {roleName: heldRoles[0].name})
						: i18n._(REMOVE_MY_PICKS_LABEL_DESCRIPTOR, {section: sectionReference})
				}
				onClick={() => removeHeld(heldRoles, removePicks)}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-body.button.remove-held"
			>
				{i18n._(held > 1 ? REMOVE_MY_PICKS_DESCRIPTOR : REMOVE_MY_PICK_DESCRIPTOR)}
			</Button>
		) : undefined;
	const groupDescribedBy =
		[hint == null ? null : hintId, single && held > 0 ? removePickId : null]
			.filter((value) => value != null)
			.join(' ') || undefined;
	const choiceState = (role: GuildRole) => {
		const selected = hasRole(role.id);
		const removable = selected && !usable && !single;
		const ruleApplies = hint != null && (removeOnly || (!pickingBlocked && (atLimit || managerLocked) && !selected));
		return {
			selected,
			disabled: selected ? !(usable || removable) : pickingBlocked || !canPick(role),
			describedBy:
				[pickingBlockedBy, ruleApplies ? hintId : null].filter((value) => value != null).join(' ') || undefined,
		};
	};
	const choiceLabel = (role: GuildRole, description: string, disabled: boolean) => (
		<span
			className={clsx(styles.choiceLabel, disabled && styles.choiceLabelDisabled)}
			data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choice-label.choice-label"
		>
			<span
				className={styles.choiceDot}
				style={{backgroundColor: getRoleSwatchColor(role)}}
				aria-hidden={true}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choice-label.choice-dot"
			/>
			<span
				className={styles.choiceText}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choice-label.choice-text"
			>
				<span
					className={styles.choiceName}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choice-label.choice-name"
				>
					{role.name}
				</span>
				{description.length > 0 && (
					<span
						className={styles.choiceDescription}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choice-label.choice-description"
					>
						{description}
					</span>
				)}
			</span>
		</span>
	);
	const toggle = (role: GuildRole) => {
		const selected = hasRole(role.id);
		if (single && selected) return;
		if (selected) removeHeld([role], () => onToggle(role.id));
		else onToggle(role.id);
	};
	const columnsStyle = split ? ({'--choice-rows': Math.ceil(roles.length / 2)} as ChoiceColumnsStyle) : undefined;
	return (
		<div
			ref={rootRef}
			className={styles.memberCard}
			style={columnsStyle}
			data-flx="guild.self-assignable-roles.section-body"
		>
			<span
				className={styles.srOnly}
				role="status"
				aria-live="polite"
				data-flx="guild.self-assignable-roles.self-assignable-role-section-body.sr-only"
			>
				{announcement}
			</span>
			{trimmed.length > 0 ? (
				<div
					id={labelId}
					className={clsx(markupStyles.markup, styles.markdown)}
					data-flx="guild.self-assignable-roles.section-body.content"
				>
					<SafeMarkdown
						content={trimmed}
						options={{context: MarkdownContext.STANDARD_WITHOUT_JUMBO, guildId}}
						data-flx="guild.self-assignable-roles.section-body.safe-markdown"
					/>
				</div>
			) : (
				<span id={labelId} className={styles.srOnly} data-flx="guild.self-assignable-roles.section-body.label">
					{i18n._(SECTION_ROLES_LABEL_DESCRIPTOR, {section: sectionReference})}
				</span>
			)}
			{showGateNote && usable && requiredRoleCount > 0 && (
				<SettingNote
					tone="reason"
					action={editSectionAction(gateDeleted)}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-body.setting-note"
				>
					{gateDeleted ? i18n._(GATE_DELETED_DESCRIPTOR) : i18n._(GATED_SECTION_DESCRIPTOR, roleListValues)}
				</SettingNote>
			)}
			{roles.length > 0 ? (
				<>
					{hint != null && managerLocked && (
						<SettingNote
							id={hintId}
							tone="reason"
							action={editSectionAction(gateDeleted)}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-body.setting-note--2"
						>
							{hint}
						</SettingNote>
					)}
					{hint != null && !managerLocked && (
						<div
							className={styles.hintRow}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-body.hint-row"
						>
							<p
								id={hintId}
								className={styles.hint}
								data-flx="guild.self-assignable-roles.self-assignable-role-section-body.hint"
							>
								{hint}
							</p>
							{removePickAction}
						</div>
					)}
					{single ? (
						<RadioGroup
							className={clsx(styles.choices, split && styles.choicesSplit)}
							aria-labelledby={labelId}
							aria-describedby={groupDescribedBy}
							value={heldRoles[0]?.id ?? null}
							onChange={(roleId: string) => {
								const entry = roles.find(({role}) => role.id === roleId);
								if (entry) toggle(entry.role);
							}}
							options={roles.map(({role, description}) => ({
								value: role.id,
								name: choiceLabel(role, description, choiceState(role).disabled),
								disabled: choiceState(role).disabled,
							}))}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choices"
						/>
					) : (
						<div
							role="group"
							aria-labelledby={labelId}
							aria-describedby={groupDescribedBy}
							className={clsx(styles.choices, split && styles.choicesSplit)}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choices--2"
						>
							{roles.map(({role, description}) => {
								const state = choiceState(role);
								return (
									<Checkbox
										key={role.id}
										checked={state.selected}
										disabled={state.disabled}
										aria-describedby={state.describedBy}
										onChange={() => toggle(role)}
										size="small"
										className={styles.choice}
										data-flx="guild.self-assignable-roles.self-assignable-role-section-body.choice.toggle"
									>
										{choiceLabel(role, description, state.disabled)}
									</Checkbox>
								);
							})}
						</div>
					)}
				</>
			) : (
				<SettingNote
					tone="reason"
					action={editSectionAction(true)}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-body.setting-note--3"
				>
					{i18n._(EMPTY_SECTION_HINT_DESCRIPTOR)}
				</SettingNote>
			)}
			{error != null && (
				<SettingNote
					tone="error"
					role="alert"
					data-flx="guild.self-assignable-roles.self-assignable-role-section-body.alert"
				>
					{error}
				</SettingNote>
			)}
		</div>
	);
}
