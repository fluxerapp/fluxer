// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {CheckboxItem} from '@app/features/ui/action_menu/ContextMenu';
import itemStyles from '@app/features/ui/action_menu/items/MenuItems.module.css';
import type {MenuCheckboxType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {clsx} from 'clsx';
import type React from 'react';

interface RoleMenuItemLabelProps {
	readonly role: GuildRole;
	readonly disabled?: boolean;
	readonly inPicker?: boolean;
	readonly onContextMenu?: (event: React.MouseEvent) => void;
	readonly 'data-flx'?: string;
}

export function RoleMenuItemLabel({
	role,
	disabled = false,
	inPicker = false,
	onContextMenu,
	'data-flx': dataFlx,
}: RoleMenuItemLabelProps): React.ReactElement {
	return (
		<div
			role="group"
			className={itemStyles.roleContainer}
			onContextMenu={onContextMenu}
			data-flx={dataFlx ?? 'ui.action-menu.items.role-menu-items.role-menu-item-label.role-container'}
		>
			{inPicker ? (
				<span
					className={itemStyles.leadingSlot}
					data-flx="ui.action-menu.items.role-menu-items.role-menu-item-label.slot"
				>
					<span
						className={clsx(itemStyles.roleIcon, itemStyles.roleIconOutlined)}
						style={{backgroundColor: getRoleSwatchColor(role)}}
						data-flx="ui.action-menu.items.role-menu-items.role-menu-item-label.swatch"
					/>
				</span>
			) : (
				<div
					className={itemStyles.roleIcon}
					style={{backgroundColor: getRoleSwatchColor(role)}}
					data-flx="ui.action-menu.items.role-menu-items.role-menu-item-label.swatch"
				/>
			)}
			<span
				className={clsx(itemStyles.roleName, disabled && itemStyles.roleDisabled)}
				data-flx="ui.action-menu.items.role-menu-items.role-menu-item-label.name"
			>
				{role.name}
			</span>
		</div>
	);
}

interface RoleCheckboxMenuItemProps {
	readonly role: GuildRole;
	readonly checked: boolean;
	readonly disabled?: boolean;
	readonly hint?: React.ReactNode;
	readonly inPicker?: boolean;
	readonly onToggle: () => void;
	readonly onRoleContextMenu?: (event: React.MouseEvent) => void;
	readonly 'data-flx'?: string;
}

export function RoleCheckboxMenuItem({
	role,
	checked,
	disabled = false,
	hint,
	inPicker = false,
	onToggle,
	onRoleContextMenu,
	'data-flx': dataFlx,
}: RoleCheckboxMenuItemProps): React.ReactElement {
	return (
		<CheckboxItem
			label={role.name}
			checked={checked}
			disabled={disabled}
			hint={
				hint == null ? undefined : (
					<span
						className={itemStyles.roleHint}
						data-flx="ui.action-menu.items.role-menu-items.role-checkbox-menu-item.hint"
					>
						{hint}
					</span>
				)
			}
			closeOnChange={false}
			onCheckedChange={onToggle}
			data-flx={dataFlx ?? 'ui.action-menu.items.role-menu-items.role-checkbox-menu-item.checkbox-item'}
		>
			<RoleMenuItemLabel
				role={role}
				disabled={disabled}
				inPicker={inPicker}
				onContextMenu={onRoleContextMenu}
				data-flx="ui.action-menu.items.role-menu-items.role-checkbox-menu-item.role-menu-item-label"
			/>
		</CheckboxItem>
	);
}

export function roleCheckboxSheetItem({
	role,
	checked,
	disabled,
	subtext,
	warning,
	inPicker = false,
	onChange,
}: {
	readonly role: GuildRole;
	readonly checked: boolean;
	readonly disabled?: boolean;
	readonly subtext?: string;
	readonly warning?: string;
	readonly inPicker?: boolean;
	readonly onChange: (checked: boolean) => void;
}): MenuCheckboxType {
	return {
		label: role.name,
		subtext,
		warning,
		checked,
		disabled,
		onChange,
		icon: (
			<div
				className={clsx(itemStyles.roleIcon, inPicker && itemStyles.roleIconOutlined)}
				style={{backgroundColor: getRoleSwatchColor(role)}}
				data-flx="ui.action-menu.items.role-menu-items.role-checkbox-sheet-item.swatch"
			/>
		),
	};
}
