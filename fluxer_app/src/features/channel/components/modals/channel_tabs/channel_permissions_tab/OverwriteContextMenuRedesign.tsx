// SPDX-License-Identifier: AGPL-3.0-or-later

import * as M from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import {DeleteIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {CopyRoleIdMenuItem, CopyUserIdMenuItem} from '@app/features/ui/action_menu/items/CopyMenuItems';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import type {User} from '@app/features/user/models/User';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

interface OverwriteContextMenuProps {
	overwrite: PermissionOverwrite;
	roleId: string | null;
	user: User | null;
	canDelete: boolean;
	deleteBlockedReason: string | null;
	onDelete: () => void;
	onClose: () => void;
}

export const OverwriteContextMenuRedesign: React.FC<OverwriteContextMenuProps> = observer(
	({overwrite, roleId, user, canDelete, deleteBlockedReason, onDelete, onClose}) => {
		const {i18n} = useLingui();
		let copyIdMenuItem: React.ReactNode = null;
		if (overwrite.type === 0 && roleId) {
			copyIdMenuItem = (
				<CopyRoleIdMenuItem
					roleId={roleId}
					onClose={onClose}
					data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-context-menu.copy-role-id-menu-item"
				/>
			);
		} else if (user) {
			copyIdMenuItem = (
				<CopyUserIdMenuItem
					user={user}
					onClose={onClose}
					data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-context-menu.copy-user-id-menu-item"
				/>
			);
		}
		return (
			<>
				<MenuGroup data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-context-menu.menu-group">
					{copyIdMenuItem}
				</MenuGroup>
				{canDelete && (
					<MenuGroup data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-context-menu.menu-group--2">
						<MenuItem
							icon={
								<DeleteIcon data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-context-menu.delete-icon" />
							}
							danger
							disabled={deleteBlockedReason != null}
							hint={deleteBlockedReason ?? undefined}
							onClick={onDelete}
							data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-context-menu.menu-item.delete"
						>
							{i18n._(M.REMOVE_OVERRIDE)}
						</MenuItem>
					</MenuGroup>
				)}
			</>
		);
	},
);
