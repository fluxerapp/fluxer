// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import {ROLE_MOVED} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {
	accessServerProblemId,
	type CantWidenAccess,
	getAccessProblem,
	getUnsavedDeletedRequiredRoleIds,
	requiredDeletedProblemId,
	SelfAssignableRoleAccessField,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleAccessField';
import {
	hasRoleLimit,
	SelfAssignableRoleLimitField,
	SelfAssignableRoleMultipleField,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleLimitField';
import {
	ADD_ROLE_DESCRIPTOR,
	DELETED_ROLE_NAME_DESCRIPTOR,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import {
	describeSelfAssignableRoleReason,
	formatDangerousPermissionList,
	formatRoleNameList,
	openRoleSettings,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleReasons';
import {SelfAssignableRoleSectionPreview} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleSectionPreview';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import {
	REMOVE_TARGET_ATTRIBUTE,
	useFocusAfterRemove,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRolesShared';
import {
	formatSectionHeading,
	formatSectionReference,
	getSectionName,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableSectionName';
import {
	type RoleRowDropSide,
	useRoleRowReorder,
} from '@app/features/guild/components/self_assignable_roles/useRoleRowReorder';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import type {SelfAssignableRoleDraftSection} from '@app/features/guild/state/SelfAssignableRoleEditor';
import type {SelfAssignableRoleRowReason} from '@app/features/guild/utils/SelfAssignableRoles';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Accordion} from '@app/features/ui/accordion/Accordion';
import {DeleteIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {DataMenuRenderer} from '@app/features/ui/action_menu/DataMenuRenderer';
import {Button} from '@app/features/ui/button/Button';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Input, Textarea} from '@app/features/ui/components/form/FormInput';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import FocusRingContext from '@app/features/ui/focus_ring/FocusRingContext';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {
	MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION,
	SELF_ASSIGNABLE_ROLE_DESCRIPTION_MAX_LENGTH,
	SELF_ASSIGNABLE_ROLE_SECTION_CONTENT_MAX_LENGTH,
} from '@fluxer/constants/src/GuildConstants';
import {getSelfAssignableDangerousPermissions} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {ArrowDownIcon, ArrowUpIcon, DotsSixVerticalIcon, DotsThreeIcon, PlusIcon, XIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useContext, useEffect, useId, useRef, useState} from 'react';

const EMPTY_ROLE_IDS: ReadonlyArray<string> = [];
const MORE_ACTIONS_FOR_SECTION_DESCRIPTOR = msg({
	message: 'More actions for {section}',
	comment:
		'Accessible label of the three-dots button next to a section heading in the self-assignable role section editor. It opens a menu to move or delete the section. {section} is the section, for example "section 2 (What do you make?)".',
});
const MOVE_SECTION_UP_DESCRIPTOR = msg({
	message: 'Move up',
	comment:
		'Menu item that moves a section one place up in the self-assignable role section editor. On phones the sheet title shows the section.',
});
const MOVE_SECTION_DOWN_DESCRIPTOR = msg({
	message: 'Move down',
	comment:
		'Menu item that moves a section one place down in the self-assignable role section editor. On phones the sheet title shows the section.',
});
const DELETE_SECTION_DESCRIPTOR = msg({
	message: 'Delete section',
	comment:
		'Menu item that deletes a section in the self-assignable role section editor. Nothing is saved until Save changes.',
});
const TEXT_LABEL_DESCRIPTOR = msg({
	message: 'Text',
	comment: 'Label of the text box at the top of a self-assignable role section in the editor.',
});
const TEXT_HINT_DESCRIPTOR = msg({
	message: 'Shown above the roles. Markdown works.',
	comment: 'Hint under the text box of a self-assignable role section in the editor.',
});
const SECTION_TEXT_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Tell members what these roles are for',
	comment: 'Placeholder of the text box in a self-assignable role section in the editor.',
});
const ROLES_LABEL_DESCRIPTOR = msg({
	message: 'Roles',
	comment: 'Label above the list of roles in a self-assignable role section in the editor.',
});
const REMOVE_ROLE_FROM_SECTION_DESCRIPTOR = msg({
	message: 'Remove {roleName} from this section',
	comment:
		'Accessible label of the button that takes a role out of a self-assignable role section. {roleName} is the role name.',
});
const MOVE_ROLE_DESCRIPTOR = msg({
	message: 'Move {roleName}',
	comment:
		'Accessible label of the drag handle that moves a role up or down in a self-assignable role section. Alt and the arrow keys move it too. {roleName} is the role name.',
});
const ROLE_DESCRIPTION_LABEL_DESCRIPTOR = msg({
	message: 'Description for {roleName}',
	comment:
		'Accessible label of the text box next to a role in the self-assignable role section editor. {roleName} is the role name.',
});
const ROLE_DESCRIPTION_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Description (optional)',
	comment:
		'Placeholder of the text box next to a role in the self-assignable role section editor. Members see the text with the role when they choose it.',
});
const EDIT_ROLE_DESCRIPTOR = msg({
	message: 'Edit role',
	comment:
		'Button next to the potentially dangerous permissions warning of a role in a self-assignable role section. Opens the role in Community settings.',
});
const DANGEROUS_PERMISSIONS_DESCRIPTOR = msg({
	message: 'Anyone who picks this role gets {permissionList}. You can still offer it.',
	comment:
		'Warning under a role in a self-assignable role section when the role has potentially dangerous permissions. Saving still works and members can still pick it. {permissionList} is a list of permission names joined with "and", for example "Kick members and Manage messages".',
});
const ADVANCED_DESCRIPTOR = msg({
	message: 'Advanced',
	comment:
		'Button that shows or hides more settings of a self-assignable role section: a limit on how many roles members can pick, and which members can see the section.',
});
const LIMIT_SUMMARY_DESCRIPTOR = msg({
	message: 'Up to {count} roles',
	comment:
		'Summary next to the collapsed Advanced button of a self-assignable role section when a limit is set. {count} is the limit and is at least 2.',
});
const VISIBILITY_SUMMARY_DESCRIPTOR = msg({
	message: 'Visible to {roleList}',
	comment:
		'Summary next to the collapsed Advanced button of a self-assignable role section that only some members can see. {roleList} is a list of role names joined with "or".',
});
const LIMIT_AND_VISIBILITY_SUMMARY_DESCRIPTOR = msg({
	message: 'Up to {count} roles, visible to {roleList}',
	comment:
		'Summary next to the collapsed Advanced button of a self-assignable role section with a limit that only some members can see. {count} is the limit. {roleList} is a list of role names joined with "or".',
});
const PREVIEW_DESCRIPTOR = msg({
	message: 'Preview',
	comment:
		'Button that shows or hides a preview of a self-assignable role section, the way members see it on the Roles page. Picks in the preview are not saved.',
});
const ROLE_DELETED_DESCRIPTOR = msg({
	message: 'This role was deleted.',
	comment: 'Problem shown under a role in a self-assignable role section that no longer exists.',
});
const REMOVE_FROM_SECTION_DESCRIPTOR = msg({
	message: 'Remove from section',
	comment: 'Button under a role with a problem in a self-assignable role section. Takes the role out of the section.',
});
const ADD_AT_LEAST_ONE_ROLE_DESCRIPTOR = msg({
	message: 'Add at least one role.',
	comment: 'Shown under a new self-assignable role section that has no roles. The section cannot be saved like this.',
});
const ALL_ROLES_DELETED_DESCRIPTOR = msg({
	message: "All of this section's roles were deleted. Add a role or delete the section.",
	comment: 'Problem shown under a saved self-assignable role section whose roles were all deleted.',
});
const SECTION_FULL_DESCRIPTOR = msg({
	message: 'This section has {count} roles, the most a section can hold.',
	comment: 'Shown under the disabled Add role button of a full self-assignable role section. {count} is the limit.',
});

type DraftSection = SelfAssignableRoleDraftSection;

export function sectionProblemId(sectionKey: string, part: string): string {
	return `self-assignable-section-${sectionKey}-${part}`;
}

interface EditorRoleRowProps {
	readonly guild: Guild;
	readonly role: GuildRole | null;
	readonly description: string;
	readonly reorderable: boolean;
	readonly dragging: boolean;
	readonly dropIndicator: RoleRowDropSide | null;
	readonly canEditRole: boolean;
	readonly reason: SelfAssignableRoleRowReason | null;
	readonly serverMessage: string | null;
	readonly problemId: string;
	readonly rowRef: (node: HTMLElement | null) => void;
	readonly handleProps: React.HTMLAttributes<HTMLSpanElement>;
	readonly onKeyMove: (delta: -1 | 1) => void;
	readonly onDescriptionChange: (description: string) => void;
	readonly roleId: string;
	readonly onRemove: () => void;
}

const EditorRoleRow: React.FC<EditorRoleRowProps> = observer(function EditorRoleRow({
	guild,
	role,
	description,
	reorderable,
	dragging,
	dropIndicator,
	canEditRole,
	reason,
	serverMessage,
	problemId,
	rowRef,
	handleProps,
	onKeyMove,
	onDescriptionChange,
	roleId,
	onRemove,
}) {
	const {i18n} = useLingui();
	const ringContext = useContext(FocusRingContext);
	const name = role?.name ?? i18n._(DELETED_ROLE_NAME_DESCRIPTOR);
	const dangerous = role == null ? 0n : getSelfAssignableDangerousPermissions(role.permissions);
	let line: React.ReactNode = null;
	if (role == null || reason != null || serverMessage != null) {
		let text: string;
		if (role == null) text = i18n._(ROLE_DELETED_DESCRIPTOR);
		else if (reason != null) text = describeSelfAssignableRoleReason(i18n, guild, role, reason);
		else text = serverMessage ?? '';
		line = (
			<SettingNote
				id={problemId}
				tabIndex={-1}
				tone={reason != null ? 'reason' : 'error'}
				data-self-assignable-problem="true"
				action={
					<Button
						variant="secondary"
						small={true}
						onClick={onRemove}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.button.remove"
					>
						{i18n._(REMOVE_FROM_SECTION_DESCRIPTOR)}
					</Button>
				}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.setting-note"
			>
				{text}
			</SettingNote>
		);
	} else if (dangerous !== 0n) {
		line = (
			<SettingNote
				id={problemId}
				tone="warning"
				action={
					canEditRole ? (
						<Button
							variant="secondary"
							small={true}
							onClick={() => openRoleSettings(guild.id, role.id)}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.button.open-role-settings"
						>
							{i18n._(EDIT_ROLE_DESCRIPTOR)}
						</Button>
					) : undefined
				}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.setting-note--2"
			>
				{i18n._(DANGEROUS_PERMISSIONS_DESCRIPTOR, {permissionList: formatDangerousPermissionList(i18n, dangerous)})}
			</SettingNote>
		);
	}
	const describedBy = line != null ? problemId : undefined;
	return (
		<li
			ref={rowRef}
			className={clsx(styles.roleItem, dragging && styles.roleItemDragging)}
			data-flx="guild.self-assignable-roles.section-card.role-row"
		>
			{dropIndicator != null && (
				<span
					className={clsx(styles.dropLine, dropIndicator === 'before' ? styles.dropLineBefore : styles.dropLineAfter)}
					aria-hidden={true}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.drop-line"
				/>
			)}
			<FocusRing offset={-2} data-flx="guild.self-assignable-roles.section-card.role-row.handle-focus-ring">
				<button
					type="button"
					className={clsx(styles.handle, !reorderable && styles.handleHidden)}
					aria-label={i18n._(MOVE_ROLE_DESCRIPTOR, {roleName: name})}
					aria-describedby={describedBy}
					aria-keyshortcuts="Alt+ArrowUp Alt+ArrowDown"
					tabIndex={reorderable ? 0 : -1}
					aria-hidden={reorderable ? undefined : true}
					onKeyDown={(event) => {
						if (!event.altKey || (event.key !== 'ArrowUp' && event.key !== 'ArrowDown')) return;
						event.preventDefault();
						const target = event.currentTarget;
						onKeyMove(event.key === 'ArrowUp' ? -1 : 1);
						window.requestAnimationFrame(() => {
							target.focus();
							ringContext.invalidate();
						});
					}}
					{...(reorderable ? (handleProps as React.HTMLAttributes<HTMLButtonElement>) : {})}
					data-flx="guild.self-assignable-roles.section-card.role-row.handle"
				>
					<DotsSixVerticalIcon weight="bold" data-flx="guild.self-assignable-roles.section-card.role-row.handle-icon" />
				</button>
			</FocusRing>
			<span
				className={styles.roleDot}
				style={role ? {backgroundColor: getRoleSwatchColor(role)} : undefined}
				aria-hidden={true}
				data-flx="guild.self-assignable-roles.section-card.role-row.dot"
			/>
			<span
				className={clsx(styles.roleName, role == null && styles.nameDeleted)}
				dir="auto"
				data-flx="guild.self-assignable-roles.section-card.role-row.name"
			>
				{name}
			</span>
			<div
				className={styles.roleDescription}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.role-description"
			>
				<Input
					aria-label={i18n._(ROLE_DESCRIPTION_LABEL_DESCRIPTOR, {roleName: name})}
					value={description}
					dir="auto"
					placeholder={i18n._(ROLE_DESCRIPTION_PLACEHOLDER_DESCRIPTOR)}
					aria-describedby={describedBy}
					maxLength={SELF_ASSIGNABLE_ROLE_DESCRIPTION_MAX_LENGTH}
					disabled={role == null}
					className={styles.disabledInput}
					onChange={(event) => onDescriptionChange(event.target.value)}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.input.description-change"
				/>
			</div>
			<span
				className={styles.roleRemove}
				data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.role-remove"
			>
				<Button
					variant="ghost"
					small={true}
					square={true}
					icon={
						<XIcon
							size={remFromPx(16)}
							weight="bold"
							data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.x-icon"
						/>
					}
					aria-label={i18n._(REMOVE_ROLE_FROM_SECTION_DESCRIPTOR, {roleName: name})}
					onClick={onRemove}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row.button.remove--2"
					{...{[REMOVE_TARGET_ATTRIBUTE]: roleId}}
				/>
			</span>
			{line != null && (
				<div className={styles.roleLines} data-flx="guild.self-assignable-roles.section-card.role-row.lines">
					{line}
				</div>
			)}
		</li>
	);
});

export interface SelfAssignableRoleSectionCardProps {
	readonly guild: Guild;
	readonly section: DraftSection;
	readonly savedSection: DraftSection | null;
	readonly index: number;
	readonly sectionCount: number;
	readonly rowReasons: ReadonlyMap<string, SelfAssignableRoleRowReason>;
	readonly rowServerMessages: ReadonlyMap<string, string>;
	readonly chipServerMessages: ReadonlyMap<number, string>;
	readonly cantWiden: CantWidenAccess | null;
	readonly canManageRole: (role: GuildRole) => boolean;
	readonly saving: boolean;
	readonly showProblems: boolean;
	readonly onUpdate: (key: string, update: (section: DraftSection) => DraftSection) => void;
	readonly onMove: (key: string, offset: number) => void;
	readonly onDelete: (key: string) => void;
	readonly onOpenPicker: (key: string, target: HTMLElement, mode: 'section' | 'required') => void;
}

export const SelfAssignableRoleSectionCard: React.FC<SelfAssignableRoleSectionCardProps> = observer(
	function SelfAssignableRoleSectionCard({
		guild,
		section,
		savedSection,
		index,
		sectionCount,
		rowReasons,
		rowServerMessages,
		chipServerMessages,
		cantWiden,
		canManageRole,
		saving,
		showProblems,
		onUpdate: onUpdateSection,
		onMove,
		onDelete,
		onOpenPicker,
	}) {
		const {i18n} = useLingui();
		const sectionNumber = index + 1;
		const sectionName = getSectionName(i18n, guild, section.content);
		const heading = formatSectionHeading(i18n, sectionNumber, sectionName);
		const reference = formatSectionReference(i18n, sectionNumber, sectionName);
		const onUpdate = (update: (current: DraftSection) => DraftSection) => onUpdateSection(section.key, update);
		const roleIds = section.roles.map((role) => role.id);
		const roleCount = section.roles.length;
		const full = roleCount >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION;
		const [advancedOpen, setAdvancedOpen] = useState(() => hasRoleLimit(section.maxRoles) || section.restricted);
		const [previewOpen, setPreviewOpen] = useState(false);
		const [sheetOpen, setSheetOpen] = useState(false);
		const rolesLabelId = useId();
		const reorder = useRoleRowReorder({
			ids: roleIds,
			enabled: roleCount > 1 && !saving,
			onMove: (roleId, toIndex) =>
				onUpdate((current) => {
					const byId = new Map(current.roles.map((role) => [role.id, role]));
					const order = current.roles.map((role) => role.id).filter((id) => id !== roleId);
					order.splice(toIndex, 0, roleId);
					return {...current, roles: order.map((id) => byId.get(id)!)};
				}),
			describeMove: (roleId, toIndex) =>
				i18n._(ROLE_MOVED, {
					role: guild.roles[roleId]?.name ?? i18n._(DELETED_ROLE_NAME_DESCRIPTOR),
					position: toIndex + 1,
					total: roleIds.length,
				}),
		});
		const roleListRef = useRef<HTMLUListElement>(null);
		const addRoleRef = useRef<HTMLButtonElement>(null);
		const focusAfterRemove = useFocusAfterRemove(roleIds, roleListRef, addRoleRef);
		const removeRole = (roleId: string) => {
			focusAfterRemove(roleId);
			onUpdate((current) => ({...current, roles: current.roles.filter((role) => role.id !== roleId)}));
		};
		const menuGroups = (close?: () => void): Array<MenuGroupType> => {
			const run = (action: () => void) => () => {
				close?.();
				action();
			};
			return [
				{
					items: [
						{
							icon: <ArrowUpIcon weight="bold" data-flx="guild.self-assignable-roles.section-card.menu.up-icon" />,
							label: i18n._(MOVE_SECTION_UP_DESCRIPTOR),
							onClick: run(() => onMove(section.key, -1)),
							disabled: index === 0,
						},
						{
							icon: <ArrowDownIcon weight="bold" data-flx="guild.self-assignable-roles.section-card.menu.down-icon" />,
							label: i18n._(MOVE_SECTION_DOWN_DESCRIPTOR),
							onClick: run(() => onMove(section.key, 1)),
							disabled: index === sectionCount - 1,
						},
					],
				},
				{
					items: [
						{
							icon: <DeleteIcon data-flx="guild.self-assignable-roles.section-card.menu.delete-icon" />,
							label: i18n._(DELETE_SECTION_DESCRIPTOR),
							onClick: run(() => onDelete(section.key)),
							danger: true,
						},
					],
				},
			];
		};
		const openMenu = (event: React.MouseEvent<HTMLButtonElement>) => {
			if (MobileLayout.enabled) {
				setSheetOpen(true);
				return;
			}
			ContextMenuCommands.openFromElementBottomRight(event, () => (
				<DataMenuRenderer groups={menuGroups()} data-flx="guild.self-assignable-roles.section-card.menu" />
			));
		};
		const accessProblemId = sectionProblemId(section.key, 'access');
		const savedRequiredRoleIds = savedSection?.requiredRoleIds ?? EMPTY_ROLE_IDS;
		const firstChipKey = chipServerMessages.keys().next();
		let accessLockReason: string | undefined;
		if (!firstChipKey.done) accessLockReason = accessServerProblemId(accessProblemId, firstChipKey.value);
		else if (showProblems && getAccessProblem(section.restricted, section.requiredRoleIds)) {
			accessLockReason = accessProblemId;
		} else if (
			getUnsavedDeletedRequiredRoleIds(guild, section.restricted, section.requiredRoleIds, savedRequiredRoleIds)
				.length > 0
		) {
			accessLockReason = requiredDeletedProblemId(accessProblemId);
		}
		const advancedForced = accessLockReason != null;
		useEffect(() => {
			if (advancedForced) setAdvancedOpen(true);
		}, [advancedForced]);
		const advancedExpanded = advancedOpen || advancedForced;
		const multiple = section.maxRoles !== 1;
		const requiredNames = section.restricted
			? section.requiredRoleIds.map((roleId) => guild.roles[roleId]?.name ?? i18n._(DELETED_ROLE_NAME_DESCRIPTOR))
			: [];
		let summary: string | undefined;
		if (hasRoleLimit(section.maxRoles) && requiredNames.length > 0) {
			summary = i18n._(LIMIT_AND_VISIBILITY_SUMMARY_DESCRIPTOR, {
				count: section.maxRoles,
				roleList: formatRoleNameList(i18n, requiredNames),
			});
		} else if (hasRoleLimit(section.maxRoles)) {
			summary = i18n._(LIMIT_SUMMARY_DESCRIPTOR, {count: section.maxRoles});
		} else if (requiredNames.length > 0) {
			summary = i18n._(VISIBILITY_SUMMARY_DESCRIPTOR, {roleList: formatRoleNameList(i18n, requiredNames)});
		}
		const savedMaxRoles = savedSection == null ? undefined : savedSection.maxRoles;
		const highestLimit = Math.max(2, roleCount - 1);
		const restoreLimit = (current: DraftSection): number | null => {
			if (current.lastMaxRoles !== undefined) return hasRoleLimit(current.lastMaxRoles) ? current.lastMaxRoles : null;
			const savedLimit = savedMaxRoles ?? null;
			return hasRoleLimit(savedLimit) ? Math.min(savedLimit, highestLimit) : null;
		};
		const setMultiple = (multiple: boolean) =>
			onUpdate((current) =>
				multiple
					? {...current, maxRoles: restoreLimit(current), lastMaxRoles: undefined}
					: {...current, maxRoles: 1, lastMaxRoles: current.maxRoles},
			);
		const setLimited = (limited: boolean) =>
			onUpdate((current) =>
				limited
					? {...current, maxRoles: restoreLimit(current) ?? 2, lastMaxRoles: undefined}
					: {...current, maxRoles: null, lastMaxRoles: current.maxRoles},
			);
		return (
			<section
				className={styles.card}
				data-self-assignable-section-key={section.key}
				data-flx="guild.self-assignable-roles.section-card"
			>
				<div
					className={styles.cardHeader}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-card.card-header"
				>
					<h3
						className={styles.cardTitle}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.card-title"
					>
						{heading}
					</h3>
					<Button
						variant="ghost"
						small={true}
						square={true}
						icon={
							<DotsThreeIcon
								size={remFromPx(18)}
								weight="bold"
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.dots-three-icon"
							/>
						}
						aria-label={i18n._(MORE_ACTIONS_FOR_SECTION_DESCRIPTOR, {section: reference})}
						aria-haspopup="menu"
						onClick={openMenu}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.button.open-menu"
					/>
				</div>
				<div
					className={styles.editorCard}
					data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-card"
				>
					<Textarea
						label={i18n._(TEXT_LABEL_DESCRIPTOR)}
						placeholder={i18n._(SECTION_TEXT_PLACEHOLDER_DESCRIPTOR)}
						value={section.content}
						dir="auto"
						maxLength={SELF_ASSIGNABLE_ROLE_SECTION_CONTENT_MAX_LENGTH}
						showCharacterCount={section.content.length >= 900}
						minRows={2}
						maxRows={8}
						footer={
							<p
								className={styles.fieldHint}
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.field-hint"
							>
								{i18n._(TEXT_HINT_DESCRIPTOR)}
							</p>
						}
						data-self-assignable-section-text="true"
						onChange={(event) => onUpdate((current) => ({...current, content: event.target.value}))}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.textarea.update"
					/>
					<div
						className={styles.rolesBlock}
						role="group"
						aria-labelledby={rolesLabelId}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.roles-block"
					>
						<span
							id={rolesLabelId}
							className={styles.fieldLabel}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-card.field-label"
						>
							{i18n._(ROLES_LABEL_DESCRIPTOR)}
						</span>
						{roleCount === 0 && section.id != null && (
							<SettingNote
								id={sectionProblemId(section.key, 'empty')}
								tone="error"
								tabIndex={-1}
								data-self-assignable-problem="true"
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.setting-note"
							>
								{i18n._(ALL_ROLES_DELETED_DESCRIPTOR)}
							</SettingNote>
						)}
						{roleCount === 0 && section.id == null && (
							<SettingNote
								id={sectionProblemId(section.key, 'empty')}
								tone={showProblems ? 'error' : 'plain'}
								tabIndex={-1}
								data-self-assignable-problem="true"
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.setting-note--2"
							>
								{i18n._(ADD_AT_LEAST_ONE_ROLE_DESCRIPTOR)}
							</SettingNote>
						)}
						{roleCount > 0 && (
							<ul
								ref={roleListRef}
								className={styles.roleList}
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.role-list"
							>
								{section.roles.map(({id, description}) => {
									const role = guild.roles[id] ?? null;
									return (
										<EditorRoleRow
											key={id}
											guild={guild}
											role={role}
											description={description}
											reorderable={roleCount > 1 && !saving}
											dragging={reorder.draggingId === id}
											dropIndicator={reorder.indicatorFor(id)}
											canEditRole={role != null && canManageRole(role)}
											reason={rowReasons.get(id) ?? null}
											serverMessage={rowServerMessages.get(id) ?? null}
											problemId={sectionProblemId(section.key, `role-${id}`)}
											rowRef={reorder.rowRef(id)}
											handleProps={reorder.handleProps(id)}
											onKeyMove={(delta) => reorder.keyMove(id, delta)}
											onDescriptionChange={(value) =>
												onUpdate((current) => ({
													...current,
													roles: current.roles.map((role) => (role.id === id ? {...role, description: value} : role)),
												}))
											}
											roleId={id}
											onRemove={() => removeRole(id)}
											data-flx="guild.self-assignable-roles.self-assignable-role-section-card.editor-role-row"
										/>
									);
								})}
							</ul>
						)}
						<div
							className={styles.addRole}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-card.add-role"
						>
							<Button
								ref={addRoleRef}
								variant="secondary"
								small={true}
								leftIcon={
									<PlusIcon
										size={remFromPx(16)}
										weight="bold"
										data-flx="guild.self-assignable-roles.self-assignable-role-section-card.plus-icon"
									/>
								}
								disabled={full}
								onClick={(event: React.MouseEvent<HTMLButtonElement>) =>
									onOpenPicker(section.key, event.currentTarget, 'section')
								}
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.button.open-picker"
							>
								{i18n._(ADD_ROLE_DESCRIPTOR)}
							</Button>
						</div>
						{full && (
							<SettingNote
								tone="plain"
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.setting-note--3"
							>
								{i18n._(SECTION_FULL_DESCRIPTOR, {count: MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION})}
							</SettingNote>
						)}
						<span
							className={styles.srOnly}
							role="status"
							aria-live="polite"
							data-flx="guild.self-assignable-roles.self-assignable-role-section-card.sr-only"
						>
							{reorder.announcement}
						</span>
					</div>
					<SelfAssignableRoleMultipleField
						roleCount={roleCount}
						maxRoles={section.maxRoles}
						savedMaxRoles={savedMaxRoles}
						disabled={saving}
						onToggle={setMultiple}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.self-assignable-role-multiple-field"
					/>
					<Accordion
						id={sectionProblemId(section.key, 'advanced')}
						title={i18n._(ADVANCED_DESCRIPTOR)}
						description={advancedExpanded ? undefined : summary}
						compact={true}
						expanded={advancedExpanded}
						onExpandedChange={(expanded) => {
							if (!advancedForced) setAdvancedOpen(expanded);
						}}
						className={styles.disclosure}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.disclosure"
					>
						<div
							className={styles.advancedBody}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-card.advanced-body"
						>
							{multiple && (
								<SelfAssignableRoleLimitField
									roleCount={roleCount}
									maxRoles={section.maxRoles}
									savedMaxRoles={savedMaxRoles}
									disabled={saving}
									onToggle={setLimited}
									onChange={(maxRoles) => onUpdate((current) => ({...current, maxRoles}))}
									data-flx="guild.self-assignable-roles.self-assignable-role-section-card.self-assignable-role-limit-field.update"
								/>
							)}
							<SelfAssignableRoleAccessField
								guild={guild}
								sectionReference={reference}
								restricted={section.restricted}
								requiredRoleIds={section.requiredRoleIds}
								savedRequiredRoleIds={savedRequiredRoleIds}
								cantWiden={cantWiden}
								disabled={saving}
								problemId={accessProblemId}
								showProblems={showProblems}
								serverErrors={chipServerMessages}
								onRestrictedChange={(restricted) => onUpdate((current) => ({...current, restricted}))}
								onAdd={(target) => onOpenPicker(section.key, target, 'required')}
								onRemove={(roleId) =>
									onUpdate((current) => ({
										...current,
										requiredRoleIds: current.requiredRoleIds.filter((id) => id !== roleId),
									}))
								}
								data-flx="guild.self-assignable-roles.self-assignable-role-section-card.self-assignable-role-access-field"
							/>
						</div>
					</Accordion>
					<Accordion
						id={sectionProblemId(section.key, 'preview')}
						title={i18n._(PREVIEW_DESCRIPTOR)}
						compact={true}
						expanded={previewOpen}
						onExpandedChange={setPreviewOpen}
						className={styles.disclosure}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.disclosure--2"
					>
						<SelfAssignableRoleSectionPreview
							guild={guild}
							section={section}
							sectionReference={reference}
							data-flx="guild.self-assignable-roles.self-assignable-role-section-card.self-assignable-role-section-preview"
						/>
					</Accordion>
				</div>
				{sheetOpen && (
					<MenuBottomSheet
						isOpen={true}
						onClose={() => setSheetOpen(false)}
						title={heading}
						groups={menuGroups(() => setSheetOpen(false))}
						fitContent={true}
						mutedDanger={true}
						data-flx="guild.self-assignable-roles.self-assignable-role-section-card.menu-bottom-sheet"
					/>
				)}
			</section>
		);
	},
);
