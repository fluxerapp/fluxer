// SPDX-License-Identifier: AGPL-3.0-or-later

import AppI18n from '@app/app/I18n';
import {
	describeDangerousPermissions,
	describeSelfAssignableRoleReason,
	getDangerousPermissionLabels,
} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleReasons';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import Guilds from '@app/features/guild/state/Guilds';
import {
	getSelfAssignableRolePickerReason,
	type SelfAssignableRoleReason,
} from '@app/features/guild/utils/SelfAssignableRoles';
import {useGuildRoleOptions} from '@app/features/permissions/hooks/useGuildRoleOptions';
import {useRoleHierarchy} from '@app/features/permissions/hooks/useRoleHierarchy';
import {MenuGroup, MenuGroupLabel, MenuItem} from '@app/features/ui/action_menu/ContextMenu';
import itemStyles from '@app/features/ui/action_menu/items/MenuItems.module.css';
import {RoleCheckboxMenuItem, roleCheckboxSheetItem} from '@app/features/ui/action_menu/items/RoleMenuItems';
import {MENU_SEARCH_ROLES_DESCRIPTOR, menuSearch} from '@app/features/ui/action_menu/MenuSearch';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {
	MenuBottomSheet,
	type MenuGroupType,
	type MenuSheetItem,
} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import Users from '@app/features/user/state/Users';
import {MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION} from '@fluxer/constants/src/GuildConstants';
import {getSelfAssignableDangerousPermissions} from '@fluxer/constants/src/SelfAssignableRoleRules';
import type {I18n, MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {WarningCircleIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useRef, useState} from 'react';

const IN_THIS_SECTION_DESCRIPTOR = msg({
	message: 'In this section',
	comment:
		'Heading of the group of roles that are already in this self-assignable role section in the role picker. Unchecking one takes it out.',
});
const CAN_BE_ADDED_DESCRIPTOR = msg({
	message: 'Can be added',
	comment: 'Heading of the group of roles that can be added to a self-assignable role section in the role picker.',
});
const CANT_BE_ADDED_DESCRIPTOR = msg({
	message: "Can't be added",
	comment:
		'Heading of the group of roles that cannot be added to a self-assignable role section. Each role shows why under its name.',
});
const MOVES_HERE_DESCRIPTOR = msg({
	message: 'In {section}. Checking it moves it here.',
	comment:
		'Hint under a role in the self-assignable role picker when the role is in another section. Checking the role takes it out of that section and adds it to this one. Nothing is saved until Save changes. {section} is the other section, for example "section 2 (What do you make?)".',
});
const DANGEROUS_SHORT_DESCRIPTOR = msg({
	message:
		'{more, plural, =0 {Gives {permission}} one {Gives {permission} and # more} other {Gives {permission} and # more}}',
	comment:
		'Short warning under a role in the self-assignable role picker when the role has potentially dangerous permissions. The role can still be added. {permission} is the first permission name, for example "Kick members". {more} is how many other such permissions the role has. Screen readers get the full list.',
});
const LAST_REQUIRED_ROLE_DESCRIPTOR = msg({
	message:
		'Removing it would show this section to more members. Someone with a higher role, or the owner, can remove it.',
	comment:
		'Hint under the last checked role in the picker for "Only show this section to members with certain roles" of a self-assignable role section. The section has a role above the current user, so they cannot let more members see it.',
});
const WOULD_WIDEN_DESCRIPTOR = msg({
	message: 'Adding it would show this section to more members. Someone with a higher role, or the owner, can add it.',
	comment:
		'Hint under a disabled role in the picker for "Only show this section to members with certain roles" of a self-assignable role section. The section has a role above the current user, so they cannot let more members see it.',
});
const OWN_SECTION_ROLE_DESCRIPTOR = msg({
	message: 'This role is in this section. Requiring it would hide the section from everyone who could pick it.',
	comment:
		'Hint under a role in the picker for "Only show this section to members with" of a self-assignable role section, when the role is one of the roles the section offers. Requiring it would hide the section from everyone who could pick it.',
});
const ALL_IN_SECTION_DESCRIPTOR = msg({
	message: 'Every role is already in this section.',
	comment: 'Shown in the role picker of the self-assignable role section editor when every role is already added.',
});
const NO_ROLES_DESCRIPTOR = msg({
	message: 'This community has no roles yet. Create one in Community settings.',
	comment: 'Shown in the role picker of the self-assignable role section editor when the community has no roles.',
});
const NONE_CAN_BE_ADDED_DESCRIPTOR = msg({
	message: "None of this community's roles can be added yet. The reasons are below.",
	comment:
		'Shown in the role picker of the self-assignable role section editor when no role can be added. The list below says why for each role.',
});
const CAN_SEE_SECTION_DESCRIPTOR = msg({
	message: 'Can see this section',
	comment:
		'Heading of the group of roles already chosen in the picker for "Only show this section to members with" of a self-assignable role section. Members with one of these roles can see the section. Unchecking one takes it out.',
});
const OTHER_ROLES_DESCRIPTOR = msg({
	message: 'Other roles',
	comment:
		'Heading of the group of roles not chosen yet in the picker for "Only show this section to members with" of a self-assignable role section.',
});
const ADD_ROLES_DESCRIPTOR = msg({
	message: 'Add roles',
	comment: 'Title of the role picker, a menu or a sheet on phones, that adds roles to a self-assignable role section.',
});
const ADD_REQUIRED_ROLES_DESCRIPTOR = msg({
	message: 'Who can see this section',
	comment:
		'Title of the role picker, a menu or a sheet on phones, that picks the roles a member needs to see a self-assignable role section.',
});

export interface SelfAssignableRolePickerProps {
	readonly guildId: string;
	readonly sectionReferences: ReadonlyArray<string>;
	readonly mode: 'section' | 'required';
	readonly selectedRoleIds: ReadonlyArray<string>;
	readonly sectionRoleIds: ReadonlyArray<string>;
	readonly otherSectionIndexByRoleId: ReadonlyMap<string, number>;
	readonly savedRequiredByRoleId: ReadonlyMap<string, ReadonlyArray<string>>;
	readonly targetRequiredRoleIds: ReadonlyArray<string>;
	readonly allowedRequiredRoleIds: ReadonlyArray<string> | null;
	readonly onToggle: (roleId: string, checked: boolean) => void;
	readonly onMoveHere: (roleId: string) => void;
	readonly onMoveBack: (roleId: string) => void;
	readonly onClose: () => void;
}

type PickerGroup = 'current' | 'addable' | 'locked';

interface PickerWarning {
	readonly short: string;
	readonly full: string;
}

interface PickerEntry {
	readonly role: GuildRole;
	readonly checked: boolean;
	readonly hint: string | undefined;
	readonly warning: PickerWarning | undefined;
	readonly disabled: boolean;
	readonly onChange: () => void;
}

interface PickerModel {
	readonly groups: ReadonlyArray<{readonly group: PickerGroup; readonly entries: ReadonlyArray<PickerEntry>}>;
	readonly note: string | null;
}

function describeReason(
	i18n: I18n,
	guild: Guild,
	role: GuildRole,
	reason: SelfAssignableRoleReason,
	sectionReferences: ReadonlyArray<string>,
): string {
	if (reason.kind === 'IN_OTHER_SECTION') {
		return i18n._(MOVES_HERE_DESCRIPTOR, {section: sectionReferences[reason.sectionIndex] ?? ''});
	}
	return describeSelfAssignableRoleReason(i18n, guild, role, reason);
}

function describeDangerousWarning(i18n: I18n, permissions: bigint): PickerWarning | undefined {
	if (permissions === 0n) return undefined;
	const labels = getDangerousPermissionLabels(i18n, permissions);
	return {
		short: i18n._(DANGEROUS_SHORT_DESCRIPTOR, {permission: labels[0] ?? '', more: labels.length - 1}),
		full: describeDangerousPermissions(i18n, permissions),
	};
}

function useSelfAssignableRolePickerModel({
	guildId,
	mode,
	selectedRoleIds,
	sectionRoleIds,
	otherSectionIndexByRoleId,
	savedRequiredByRoleId,
	targetRequiredRoleIds,
	allowedRequiredRoleIds,
	sectionReferences,
	onToggle,
	onMoveHere,
	onMoveBack,
}: Omit<SelfAssignableRolePickerProps, 'onClose'>): PickerModel | null {
	const {i18n} = useLingui();
	const guild = Guilds.getGuild(guildId);
	const options = useGuildRoleOptions(guild);
	const {canManageRole, currentUserHighestRole} = useRoleHierarchy(guild);
	const [selected, setSelected] = useState<ReadonlySet<string>>(() => new Set(selectedRoleIds));
	const [originSections] = useState(() => new Map(otherSectionIndexByRoleId));
	const [otherSections, setOtherSections] = useState(() => new Map(otherSectionIndexByRoleId));
	const groupByRoleId = useRef<Map<string, PickerGroup> | null>(null);
	if (!guild) return null;
	const currentUserId = Users.currentUserId;
	const scope = {
		canManageRole,
		editorTopRoleId: currentUserHighestRole?.id ?? null,
		isOwner: currentUserId != null && guild.isOwner(currentUserId),
	};
	const toggle = (roleId: string, checked: boolean) => {
		if (checked && selected.size >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION) return;
		const next = new Set(selected);
		if (checked) next.add(roleId);
		else next.delete(roleId);
		setSelected(next);
		const origin = originSections.get(roleId);
		if (!checked && origin != null && !otherSections.has(roleId)) {
			setOtherSections(new Map(otherSections).set(roleId, origin));
			onMoveBack(roleId);
			return;
		}
		onToggle(roleId, checked);
	};
	const moveHere = (roleId: string) => {
		const next = new Map(otherSections);
		next.delete(roleId);
		setOtherSections(next);
		setSelected(new Set([...selected, roleId]));
		onMoveHere(roleId);
	};
	const firstRender = groupByRoleId.current == null;
	const groups = groupByRoleId.current ?? new Map<string, PickerGroup>();
	groupByRoleId.current = groups;
	const entries: Array<{readonly group: PickerGroup; readonly entry: PickerEntry}> = [];
	for (const {role} of options) {
		const checked = selected.has(role.id);
		if (mode === 'required') {
			const full = !checked && selected.size >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION;
			const widens = !checked && allowedRequiredRoleIds != null && !allowedRequiredRoleIds.includes(role.id);
			const lastAllowed = checked && allowedRequiredRoleIds != null && selected.size === 1;
			const ownRole = sectionRoleIds.includes(role.id);
			const locked = (ownRole ? !checked : widens) || lastAllowed;
			let hint: string | undefined;
			if (lastAllowed) hint = i18n._(LAST_REQUIRED_ROLE_DESCRIPTOR);
			else if (ownRole) hint = i18n._(OWN_SECTION_ROLE_DESCRIPTOR);
			else if (widens) hint = i18n._(WOULD_WIDEN_DESCRIPTOR);
			let group: PickerGroup = locked ? 'locked' : 'addable';
			if (firstRender && checked) group = 'current';
			if (!groups.has(role.id)) groups.set(role.id, group);
			entries.push({
				group: groups.get(role.id)!,
				entry: {
					role,
					checked,
					hint,
					warning: undefined,
					disabled: full || locked,
					onChange: () => toggle(role.id, !checked),
				},
			});
			continue;
		}
		const reason = checked
			? null
			: getSelfAssignableRolePickerReason({
					role,
					scope,
					otherSectionIndex: otherSections.get(role.id) ?? null,
					sectionRoleCount: selected.size,
					savedRequiredRoleIds: savedRequiredByRoleId.get(role.id),
					targetRequiredRoleIds,
				});
		const dangerous = describeDangerousWarning(i18n, getSelfAssignableDangerousPermissions(role.permissions));
		let entry: PickerEntry;
		let group: PickerGroup;
		if (reason == null) {
			entry = {
				role,
				checked,
				hint: undefined,
				warning: dangerous,
				disabled: false,
				onChange: () => toggle(role.id, !checked),
			};
			group = 'addable';
		} else if (reason.kind === 'IN_OTHER_SECTION') {
			entry = {
				role,
				checked,
				hint: describeReason(i18n, guild, role, reason, sectionReferences),
				warning: dangerous,
				disabled: false,
				onChange: () => moveHere(role.id),
			};
			group = 'addable';
		} else {
			entry = {
				role,
				checked,
				hint: describeReason(i18n, guild, role, reason, sectionReferences),
				warning: undefined,
				disabled: true,
				onChange: () => {},
			};
			group = 'locked';
		}
		if (firstRender && checked) group = 'current';
		if (!groups.has(role.id)) groups.set(role.id, group);
		entries.push({group: groups.get(role.id)!, entry});
	}
	let note: string | null = null;
	if (options.length === 0) note = i18n._(NO_ROLES_DESCRIPTOR);
	else if (mode === 'section' && options.every(({role}) => selected.has(role.id))) {
		note = i18n._(ALL_IN_SECTION_DESCRIPTOR);
	} else if (mode === 'section' && !entries.some(({entry}) => !entry.checked && !entry.disabled)) {
		note = i18n._(NONE_CAN_BE_ADDED_DESCRIPTOR);
	}
	const order: ReadonlyArray<PickerGroup> = ['current', 'addable', 'locked'];
	return {
		groups: order
			.map((group) => ({group, entries: entries.filter((item) => item.group === group).map((item) => item.entry)}))
			.filter(({entries: groupEntries}) => groupEntries.length > 0),
		note,
	};
}

const GROUP_LABELS: Record<SelfAssignableRolePickerProps['mode'], Record<PickerGroup, MessageDescriptor>> = {
	section: {
		current: IN_THIS_SECTION_DESCRIPTOR,
		addable: CAN_BE_ADDED_DESCRIPTOR,
		locked: CANT_BE_ADDED_DESCRIPTOR,
	},
	required: {
		current: CAN_SEE_SECTION_DESCRIPTOR,
		addable: OTHER_ROLES_DESCRIPTOR,
		locked: CANT_BE_ADDED_DESCRIPTOR,
	},
};

function pickerTitle(i18n: I18n, mode: SelfAssignableRolePickerProps['mode']): string {
	return i18n._(mode === 'section' ? ADD_ROLES_DESCRIPTOR : ADD_REQUIRED_ROLES_DESCRIPTOR);
}

function SelfAssignableRolePickerHint({
	hint,
	warning,
}: {
	readonly hint: string | undefined;
	readonly warning: PickerWarning | undefined;
}) {
	return (
		<span className={styles.pickerHints} data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.hints">
			{hint != null && (
				<span
					className={styles.pickerHint}
					data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.hint"
				>
					{hint}
				</span>
			)}
			{warning != null && (
				<span
					className={styles.pickerWarning}
					data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.warning"
				>
					<WarningCircleIcon
						weight="fill"
						className={styles.pickerWarningIcon}
						aria-hidden={true}
						data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.warning-icon"
					/>
					<span aria-hidden={true} data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.warning-text">
						{warning.short}
					</span>
					<span
						className={styles.srOnly}
						data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.warning-full"
					>
						{warning.full}
					</span>
				</span>
			)}
		</span>
	);
}

const SelfAssignableRolePickerMenu: React.FC<Omit<SelfAssignableRolePickerProps, 'onClose'>> = observer(
	function SelfAssignableRolePickerMenu(props) {
		const {i18n} = useLingui();
		const model = useSelfAssignableRolePickerModel(props);
		if (model == null) return null;
		const labelled = model.groups.length > 1;
		return (
			<>
				<span
					className={itemStyles.pickerWidth}
					aria-hidden={true}
					data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.width"
				/>
				{model.note != null && (
					<MenuGroup data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.note-group">
						<MenuItem
							label={model.note}
							disabled={true}
							data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.note"
						/>
					</MenuGroup>
				)}
				{model.groups.map(({group, entries}) => (
					<MenuGroup key={group} data-flx={`guild.self-assignable-roles.self-assignable-role-picker.menu.${group}`}>
						{labelled && (
							<MenuGroupLabel data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.group-label">
								{i18n._(GROUP_LABELS[props.mode][group])}
							</MenuGroupLabel>
						)}
						{entries.map((entry) => (
							<RoleCheckboxMenuItem
								key={entry.role.id}
								role={entry.role}
								checked={entry.checked}
								disabled={entry.disabled}
								inPicker={true}
								hint={
									entry.hint == null && entry.warning == null ? undefined : (
										<SelfAssignableRolePickerHint
											hint={entry.hint}
											warning={entry.warning}
											data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.role-hint"
										/>
									)
								}
								onToggle={entry.onChange}
								data-flx="guild.self-assignable-roles.self-assignable-role-picker.menu.role"
							/>
						))}
					</MenuGroup>
				))}
			</>
		);
	},
);

export function openSelfAssignableRolePickerPopout(
	target: HTMLElement,
	props: Omit<SelfAssignableRolePickerProps, 'onClose'>,
): void {
	const guild = Guilds.getGuild(props.guildId);
	const roleCount = guild ? Object.values(guild.roles).filter((role) => !role.isEveryone).length : 0;
	ContextMenuCommands.openForElement(
		target,
		() => (
			<SelfAssignableRolePickerMenu
				{...props}
				data-flx="guild.self-assignable-roles.self-assignable-role-picker.open-popout.menu"
			/>
		),
		{
			config: {
				anchorToTarget: true,
				collisionAvoidance: {side: 'flip', align: 'shift', fallbackAxisSide: 'none'},
				title: pickerTitle(AppI18n, props.mode),
				search: menuSearch(AppI18n, MENU_SEARCH_ROLES_DESCRIPTOR, roleCount),
				returnFocusTarget: target,
			},
		},
	);
}

function sheetItems(entries: ReadonlyArray<PickerEntry>): Array<MenuSheetItem> {
	return entries.map((entry) =>
		roleCheckboxSheetItem({
			role: entry.role,
			checked: entry.checked,
			disabled: entry.disabled,
			subtext: entry.hint,
			warning: entry.warning?.short,
			inPicker: true,
			onChange: entry.onChange,
		}),
	);
}

export const SelfAssignableRolePickerSheet: React.FC<SelfAssignableRolePickerProps & {readonly isOpen: boolean}> =
	observer(function SelfAssignableRolePickerSheet({isOpen, onClose, ...props}) {
		const {i18n} = useLingui();
		const model = useSelfAssignableRolePickerModel(props);
		const groups: Array<MenuGroupType> = [];
		if (model?.note != null) {
			groups.push({items: [{label: model.note, disabled: true, onClick: () => {}}]});
		}
		const labelled = (model?.groups.length ?? 0) > 1;
		for (const group of model?.groups ?? []) {
			groups.push({
				title: labelled ? i18n._(GROUP_LABELS[props.mode][group.group]) : undefined,
				items: sheetItems(group.entries),
			});
		}
		return (
			<MenuBottomSheet
				isOpen={isOpen}
				onClose={onClose}
				title={pickerTitle(i18n, props.mode)}
				groups={groups}
				searchPlaceholder={i18n._(MENU_SEARCH_ROLES_DESCRIPTOR)}
				data-flx="guild.self-assignable-roles.self-assignable-role-picker.sheet"
			/>
		);
	});
