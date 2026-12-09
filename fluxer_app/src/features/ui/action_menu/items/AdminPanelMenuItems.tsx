// SPDX-License-Identifier: AGPL-3.0-or-later

import {OPEN_IN_ADMIN_PANEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {adminUrl} from '@app/features/messaging/utils/MessagingUrlUtils';
import {OpenLinkIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback} from 'react';

export function canOpenUsersInAdminPanel(): boolean {
	const currentUser = Users.currentUser;
	if (!currentUser) return false;
	return currentUser.hasAdminAcl(AdminACLs.AUTHENTICATE) && currentUser.hasAdminAcl(AdminACLs.USER_LOOKUP);
}

export function openUserInAdminPanel(userId: string): void {
	void openExternalUrl(adminUrl(`users/${userId}`));
}

interface OpenUserInAdminPanelMenuItemProps {
	user: Pick<User, 'id'>;
	onClose: () => void;
}

export const OpenUserInAdminPanelMenuItem: React.FC<OpenUserInAdminPanelMenuItemProps> = observer(({user, onClose}) => {
	const {i18n} = useLingui();
	const handleOpen = useCallback(() => {
		onClose();
		openUserInAdminPanel(user.id);
	}, [user.id, onClose]);
	if (!canOpenUsersInAdminPanel()) {
		return null;
	}
	return (
		<MenuItem
			icon={
				<OpenLinkIcon data-flx="ui.action-menu.items.admin-panel-menu-items.open-user-in-admin-panel-menu-item.open-link-icon" />
			}
			onClick={handleOpen}
			data-flx="ui.action-menu.items.admin-panel-menu-items.open-user-in-admin-panel-menu-item.menu-item.open-in-admin-panel"
		>
			{i18n._(OPEN_IN_ADMIN_PANEL_DESCRIPTOR)}
		</MenuItem>
	);
});
