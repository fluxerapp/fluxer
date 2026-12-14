// SPDX-License-Identifier: AGPL-3.0-or-later

import {ROLE_ABOVE_MODERATOR_ROLES_DESCRIPTOR} from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoleMessages';
import styles from '@app/features/guild/components/self_assignable_roles/SelfAssignableRoles.module.css';
import type {Guild} from '@app/features/guild/models/Guild';
import Guilds from '@app/features/guild/state/Guilds';
import {getRoleSelfAssignableBlock, getSelfAssignableRoleContext} from '@app/features/guild/utils/SelfAssignableRoles';
import {ROLES_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {type GuildRoleOption, useGuildRoleOptions} from '@app/features/permissions/hooks/useGuildRoleOptions';
import {MenuGroupLabel} from '@app/features/ui/action_menu/ContextMenu';
import {RoleCheckboxMenuItem, roleCheckboxSheetItem} from '@app/features/ui/action_menu/items/RoleMenuItems';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION} from '@fluxer/constants/src/GuildConstants';
import {SelfAssignableRoleBlock} from '@fluxer/constants/src/SelfAssignableRoleRules';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useMemo, useState} from 'react';

const NO_ROLES_TO_ADD_DESCRIPTOR = msg({
	message: 'No roles to add',
	comment:
		'Shown in the role picker of the self-assignable role section editor when every role is already used or none exist.',
});

const ROLE_HAS_MODERATION_PERMISSIONS_DESCRIPTOR = msg({
	message: 'This role has moderation permissions.',
	comment:
		"Reason under a greyed-out role in the self-assignable role section editor's role picker. The role has moderation or admin permissions, in the community or in a channel, so it can't be self-assignable.",
});
const ROLE_RANKED_ABOVE_MODERATOR_ROLE_DESCRIPTOR = msg({
	message: 'Ranked above {roleName}, which can moderate members. Move {roleName} higher to unlock this role.',
	comment:
		"Reason under a greyed-out role in the self-assignable role section editor's role picker. {roleName} is the lowest role in the community's role list that can moderate members. Self-assignable roles must be ranked below it, so moving {roleName} higher in the role list makes this role available.",
});
const MOVE_MODERATOR_ROLE_TO_UNLOCK_DESCRIPTOR = msg({
	message:
		"{roleName} can moderate members, and roles ranked above it can't be self-assignable. Move {roleName} higher in the role list to unlock them.",
	comment:
		"Note at the top of the self-assignable role section editor's role picker when no role can be added. {roleName} is the lowest role in the community's role list that can moderate members.",
});

interface PickerOption extends GuildRoleOption {
	readonly block: SelfAssignableRoleBlock | null;
}

interface PickerOptions {
	readonly options: Array<PickerOption>;
	readonly moderatorRoleName: string | null;
}

function usePickerOptions(guild: Guild | undefined, unavailableRoleIds: ReadonlySet<string>): PickerOptions {
	const options = useGuildRoleOptions(guild);
	const context = guild ? getSelfAssignableRoleContext(guild) : null;
	const blockKey = options
		.map(({role}) => {
			const block =
				context == null ? SelfAssignableRoleBlock.ELEVATED_PERMISSIONS : getRoleSelfAssignableBlock(role, context);
			return `${role.id}:${block ?? ''}`;
		})
		.join(',');
	const moderatorRoleId = context?.lowestModeratorRole?.id;
	const moderatorRoleName = moderatorRoleId == null ? null : (guild?.roles[String(moderatorRoleId)]?.name ?? null);
	const pickerOptions = useMemo(() => {
		const blocks = new Map(
			blockKey.split(',').map((entry) => {
				const [roleId, block] = entry.split(':');
				return [roleId, (block || null) as SelfAssignableRoleBlock | null];
			}),
		);
		return options
			.filter(({role}) => !unavailableRoleIds.has(role.id))
			.map((option) => ({...option, block: blocks.get(option.role.id) ?? null}));
	}, [options, unavailableRoleIds, blockKey]);
	return {options: pickerOptions, moderatorRoleName};
}

function getBlockReason(
	i18n: I18n,
	option: PickerOption,
	moderatorRoleName: string | null,
	allowUnmanageable: boolean,
): string | undefined {
	if (allowUnmanageable || option.block == null) return undefined;
	if (option.block === SelfAssignableRoleBlock.ELEVATED_PERMISSIONS) {
		return i18n._(ROLE_HAS_MODERATION_PERMISSIONS_DESCRIPTOR);
	}
	if (moderatorRoleName == null) return i18n._(ROLE_ABOVE_MODERATOR_ROLES_DESCRIPTOR);
	return i18n._(ROLE_RANKED_ABOVE_MODERATOR_ROLE_DESCRIPTOR, {roleName: moderatorRoleName});
}

function getPickerNote(
	i18n: I18n,
	options: ReadonlyArray<PickerOption>,
	moderatorRoleName: string | null,
	allowUnmanageable: boolean,
): string | null {
	if (allowUnmanageable || moderatorRoleName == null) return null;
	if (options.some((option) => option.block == null)) return null;
	if (!options.some((option) => option.block === SelfAssignableRoleBlock.ABOVE_MODERATOR_ROLES)) return null;
	return i18n._(MOVE_MODERATOR_ROLE_TO_UNLOCK_DESCRIPTOR, {roleName: moderatorRoleName});
}

function isOptionLocked(
	option: PickerOption,
	checked: boolean,
	selectedCount: number,
	allowUnmanageable: boolean,
): boolean {
	if (checked) return false;
	if (allowUnmanageable) return selectedCount >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION;
	return !option.canManage || option.block != null || selectedCount >= MAX_SELF_ASSIGNABLE_ROLES_PER_SECTION;
}

interface PickerProps {
	readonly guildId: string;
	readonly unavailableRoleIds: ReadonlySet<string>;
	readonly allowUnmanageable?: boolean;
	readonly onChange: (roleId: string, checked: boolean) => void;
}

const SelfAssignableRolePickerMenu: React.FC<PickerProps & {readonly initialSelectedRoleIds: ReadonlyArray<string>}> =
	observer(function SelfAssignableRolePickerMenu({
		guildId,
		unavailableRoleIds,
		allowUnmanageable = false,
		initialSelectedRoleIds,
		onChange,
	}) {
		const {i18n} = useLingui();
		const {options, moderatorRoleName} = usePickerOptions(Guilds.getGuild(guildId), unavailableRoleIds);
		const [selected, setSelected] = useState<ReadonlySet<string>>(() => new Set(initialSelectedRoleIds));
		if (options.length === 0) {
			return (
				<MenuGroup data-flx="guild.self-assignable-roles.self-assignable-role-picker.self-assignable-role-picker-menu.menu-group">
					<MenuItem
						disabled={true}
						data-flx="guild.self-assignable-roles.self-assignable-role-picker.self-assignable-role-picker-menu.menu-item"
					>
						{i18n._(NO_ROLES_TO_ADD_DESCRIPTOR)}
					</MenuItem>
				</MenuGroup>
			);
		}
		const note = getPickerNote(i18n, options, moderatorRoleName, allowUnmanageable);
		return (
			<MenuGroup data-flx="guild.self-assignable-roles.self-assignable-role-picker.self-assignable-role-picker-menu.menu-group--2">
				{note != null && (
					<MenuGroupLabel data-flx="guild.self-assignable-roles.self-assignable-role-picker.self-assignable-role-picker-menu.note">
						{note}
					</MenuGroupLabel>
				)}
				{options.map((option) => {
					const checked = selected.has(option.role.id);
					const locked = isOptionLocked(option, checked, selected.size, allowUnmanageable);
					return (
						<RoleCheckboxMenuItem
							key={option.role.id}
							role={option.role}
							checked={checked}
							disabled={locked}
							hint={getBlockReason(i18n, option, moderatorRoleName, allowUnmanageable)}
							onToggle={() => {
								const next = new Set(selected);
								if (checked) {
									next.delete(option.role.id);
								} else {
									next.add(option.role.id);
								}
								setSelected(next);
								onChange(option.role.id, !checked);
							}}
							data-flx="guild.self-assignable-roles.self-assignable-role-picker.self-assignable-role-picker-menu.checkbox-item"
						/>
					);
				})}
			</MenuGroup>
		);
	});

export function openSelfAssignableRolePickerMenu(
	event: React.MouseEvent,
	props: PickerProps & {readonly selectedRoleIds: ReadonlyArray<string>},
): void {
	ContextMenuCommands.openFromEvent(event, () => (
		<SelfAssignableRolePickerMenu
			guildId={props.guildId}
			unavailableRoleIds={props.unavailableRoleIds}
			allowUnmanageable={props.allowUnmanageable}
			initialSelectedRoleIds={props.selectedRoleIds}
			onChange={props.onChange}
			data-flx="guild.self-assignable-roles.self-assignable-role-picker.open-self-assignable-role-picker-menu.self-assignable-role-picker-menu.change"
		/>
	));
}

interface SelfAssignableRolePickerSheetProps extends PickerProps {
	readonly isOpen: boolean;
	readonly onClose: () => void;
	readonly selectedRoleIds: ReadonlyArray<string>;
}

export const SelfAssignableRolePickerSheet: React.FC<SelfAssignableRolePickerSheetProps> = observer(
	function SelfAssignableRolePickerSheet({
		isOpen,
		onClose,
		guildId,
		unavailableRoleIds,
		allowUnmanageable = false,
		selectedRoleIds,
		onChange,
	}) {
		const {i18n} = useLingui();
		const {options, moderatorRoleName} = usePickerOptions(Guilds.getGuild(guildId), unavailableRoleIds);
		const note = getPickerNote(i18n, options, moderatorRoleName, allowUnmanageable);
		const groups: Array<MenuGroupType> = useMemo(() => {
			const selected = new Set(selectedRoleIds);
			if (options.length === 0) {
				return [{items: [{label: i18n._(NO_ROLES_TO_ADD_DESCRIPTOR), onClick: onClose, disabled: true}]}];
			}
			return [
				{
					items: options.map((option) => {
						const checked = selected.has(option.role.id);
						return roleCheckboxSheetItem({
							role: option.role,
							checked,
							disabled: isOptionLocked(option, checked, selected.size, allowUnmanageable),
							subtext: getBlockReason(i18n, option, moderatorRoleName, allowUnmanageable),
							onChange: (value) => onChange(option.role.id, value),
						});
					}),
				},
			];
		}, [options, moderatorRoleName, selectedRoleIds, allowUnmanageable, onChange, onClose, i18n.locale]);
		return (
			<MenuBottomSheet
				isOpen={isOpen}
				onClose={onClose}
				title={i18n._(ROLES_DESCRIPTOR)}
				groups={groups}
				headerContent={
					note == null ? undefined : (
						<p
							className={styles.pickerNote}
							data-flx="guild.self-assignable-roles.self-assignable-role-picker.self-assignable-role-picker-sheet.note"
						>
							{note}
						</p>
					)
				}
				data-flx="guild.self-assignable-roles.self-assignable-role-picker.self-assignable-role-picker-sheet.menu-bottom-sheet"
			/>
		);
	},
);
