// SPDX-License-Identifier: AGPL-3.0-or-later

import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {CopyIcon, CopyIdIcon, DeleteIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {DataMenuRenderer} from '@app/features/ui/action_menu/DataMenuRenderer';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import * as TextCopyCommands from '@app/features/ui/commands/TextCopyCommands';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {useLingui} from '@lingui/react/macro';
import {ArrowDownIcon, ArrowUpIcon} from '@phosphor-icons/react';
import type React from 'react';
import {useCallback, useState} from 'react';

interface RoleActionOptions {
	readonly role: GuildRole;
	readonly canManage: boolean;
	readonly canDuplicate: boolean;
	readonly deleteBlockedReason: string | null;
	readonly canMoveUp: boolean;
	readonly canMoveDown: boolean;
	readonly onDuplicate: () => void;
	readonly onDelete: () => void;
	readonly onMoveUp: () => void;
	readonly onMoveDown: () => void;
	readonly onClose?: () => void;
}

export function useRoleActions(): {
	readonly open: (
		event: React.MouseEvent<HTMLElement> | React.KeyboardEvent<HTMLElement>,
		options: RoleActionOptions,
	) => void;
	readonly sheet: React.ReactNode;
} {
	const {i18n} = useLingui();
	const [sheet, setSheet] = useState<{
		title: string;
		groups: Array<MenuGroupType>;
		onClose?: () => void;
	} | null>(null);
	const buildGroups = useCallback(
		(options: RoleActionOptions): Array<MenuGroupType> => {
			const {role} = options;
			const groups: Array<MenuGroupType> = [];
			const first: MenuGroupType['items'] = [
				{
					icon: <CopyIdIcon data-flx="guild.guild-tabs.guild-roles-tab.use-role-actions.build-groups.copy-id-icon" />,
					label: i18n._(M.COPY_ROLE_ID),
					onClick: () => TextCopyCommands.copy(i18n, role.id, true),
				},
			];
			if (!role.isEveryone && options.canDuplicate) {
				first.push({
					icon: <CopyIcon data-flx="guild.guild-tabs.guild-roles-tab.use-role-actions.build-groups.copy-icon" />,
					label: i18n._(M.DUPLICATE_ROLE),
					onClick: options.onDuplicate,
				});
			}
			groups.push({items: first});
			if (!role.isEveryone && options.canManage) {
				groups.push({
					items: [
						{
							icon: (
								<ArrowUpIcon
									weight="bold"
									data-flx="guild.guild-tabs.guild-roles-tab.use-role-actions.build-groups.arrow-up-icon"
								/>
							),
							label: i18n._(M.MOVE_UP),
							onClick: options.onMoveUp,
							disabled: !options.canMoveUp,
						},
						{
							icon: (
								<ArrowDownIcon
									weight="bold"
									data-flx="guild.guild-tabs.guild-roles-tab.use-role-actions.build-groups.arrow-down-icon"
								/>
							),
							label: i18n._(M.MOVE_DOWN),
							onClick: options.onMoveDown,
							disabled: !options.canMoveDown,
						},
					],
				});
				groups.push({
					items: [
						{
							icon: (
								<DeleteIcon data-flx="guild.guild-tabs.guild-roles-tab.use-role-actions.build-groups.delete-icon" />
							),
							label: i18n._(M.DELETE_ROLE),
							onClick: options.onDelete,
							danger: true,
							disabled: options.deleteBlockedReason != null,
							hint: options.deleteBlockedReason ?? undefined,
							subtext: options.deleteBlockedReason ?? undefined,
						},
					],
				});
			}
			return groups;
		},
		[i18n],
	);
	const open = useCallback(
		(event: React.MouseEvent<HTMLElement> | React.KeyboardEvent<HTMLElement>, options: RoleActionOptions) => {
			const groups = buildGroups(options);
			if (MobileLayout.enabled) {
				const closeSheet = () => {
					options.onClose?.();
					setSheet(null);
				};
				const sheetGroups = groups.map((group) => ({
					...group,
					items: group.items.map((item) =>
						'onClick' in item && typeof item.onClick === 'function'
							? {
									...item,
									onClick: () => {
										closeSheet();
										item.onClick();
									},
								}
							: item,
					),
				}));
				setSheet({
					title: options.role.isEveryone ? '@everyone' : options.role.name,
					groups: sheetGroups,
					onClose: options.onClose,
				});
				return;
			}
			const render = () => (
				<DataMenuRenderer
					groups={groups}
					data-flx="guild.guild-tabs.guild-roles-tab.use-role-actions.open.data-menu-renderer"
				/>
			);
			const config = {onClose: options.onClose};
			if ('clientX' in event && event.type === 'contextmenu') {
				ContextMenuCommands.openFromEvent(event, render, config);
				return;
			}
			ContextMenuCommands.openFromElementBottomRight(event as React.MouseEvent<HTMLElement>, render, config);
		},
		[buildGroups],
	);
	const node =
		sheet != null ? (
			<MenuBottomSheet
				isOpen={true}
				onClose={() => {
					sheet.onClose?.();
					setSheet(null);
				}}
				title={sheet.title}
				groups={sheet.groups}
				mutedDanger={true}
				data-flx="guild.guild-tabs.guild-roles-tab.use-role-actions.menu-bottom-sheet"
			/>
		) : null;
	return {open, sheet: node};
}
