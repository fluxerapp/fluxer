// SPDX-License-Identifier: AGPL-3.0-or-later

import {OPEN_IN_ADMIN_PANEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {adminUrl} from '@app/features/messaging/utils/MessagingUrlUtils';
import {OpenLinkIcon} from '@app/features/ui/action_menu/ContextMenuIcons';
import {MenuGroup} from '@app/features/ui/action_menu/MenuGroup';
import {MenuItem} from '@app/features/ui/action_menu/MenuItem';
import {openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import {AdminACLs} from '@fluxer/constants/src/AdminACLs';
import {FLUXER_EPOCH} from '@fluxer/constants/src/Core';
import {extractTimestamp} from '@fluxer/snowflake/src/SnowflakeUtils';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback} from 'react';

const OPEN_USER_IN_ADMIN_PANEL_DESCRIPTOR = msg({
	message: 'Open user in admin panel',
	comment: 'Action for instance admins that opens the selected ID as a user in the admin panel.',
});
const OPEN_COMMUNITY_IN_ADMIN_PANEL_DESCRIPTOR = msg({
	message: 'Open community in admin panel',
	comment: 'Action for instance admins that opens the selected ID as a community in the admin panel.',
});

const SNOWFLAKE_PATTERN = /^\d{15,20}$/;

function canOpenInAdminPanel(acl: string): boolean {
	const currentUser = Users.currentUser;
	if (!currentUser) return false;
	return currentUser.hasAdminAcl(AdminACLs.AUTHENTICATE) && currentUser.hasAdminAcl(acl);
}

export function canOpenUsersInAdminPanel(): boolean {
	return canOpenInAdminPanel(AdminACLs.USER_LOOKUP);
}

export function canOpenGuildsInAdminPanel(): boolean {
	return canOpenInAdminPanel(AdminACLs.GUILD_LOOKUP);
}

export function openUserInAdminPanel(userId: string): void {
	void openExternalUrl(adminUrl(`users/${userId}`));
}

export function openGuildInAdminPanel(guildId: string): void {
	void openExternalUrl(adminUrl(`guilds/${guildId}`));
}

function isFluxerSnowflake(text: string): boolean {
	if (!SNOWFLAKE_PATTERN.test(text)) return false;
	const timestamp = extractTimestamp(text);
	return timestamp > FLUXER_EPOCH && timestamp <= Date.now();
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

interface OpenGuildInAdminPanelMenuItemProps {
	guildId: string;
	onClose: () => void;
}

export const OpenGuildInAdminPanelMenuItem: React.FC<OpenGuildInAdminPanelMenuItemProps> = observer(
	({guildId, onClose}) => {
		const {i18n} = useLingui();
		const handleOpen = useCallback(() => {
			onClose();
			openGuildInAdminPanel(guildId);
		}, [guildId, onClose]);
		if (!canOpenGuildsInAdminPanel()) {
			return null;
		}
		return (
			<MenuItem
				icon={
					<OpenLinkIcon data-flx="ui.action-menu.items.admin-panel-menu-items.open-guild-in-admin-panel-menu-item.open-link-icon" />
				}
				onClick={handleOpen}
				data-flx="ui.action-menu.items.admin-panel-menu-items.open-guild-in-admin-panel-menu-item.menu-item.open-in-admin-panel"
			>
				{i18n._(OPEN_IN_ADMIN_PANEL_DESCRIPTOR)}
			</MenuItem>
		);
	},
);

interface SelectedIdAdminPanelMenuItemsProps {
	selectionText: string;
	onClose: () => void;
}

export const SelectedIdAdminPanelMenuItems: React.FC<SelectedIdAdminPanelMenuItemsProps> = observer(
	({selectionText, onClose}) => {
		const {i18n} = useLingui();
		const id = selectionText.trim();
		const handleOpenUser = useCallback(() => {
			onClose();
			openUserInAdminPanel(id);
		}, [id, onClose]);
		const handleOpenGuild = useCallback(() => {
			onClose();
			openGuildInAdminPanel(id);
		}, [id, onClose]);
		if (!isFluxerSnowflake(id)) {
			return null;
		}
		const showUser = canOpenUsersInAdminPanel();
		const showGuild = canOpenGuildsInAdminPanel();
		if (!showUser && !showGuild) {
			return null;
		}
		return (
			<MenuGroup data-flx="ui.action-menu.items.admin-panel-menu-items.selected-id-admin-panel-menu-items.menu-group">
				{showUser && (
					<MenuItem
						icon={
							<OpenLinkIcon data-flx="ui.action-menu.items.admin-panel-menu-items.selected-id-admin-panel-menu-items.open-user-icon" />
						}
						onClick={handleOpenUser}
						data-flx="ui.action-menu.items.admin-panel-menu-items.selected-id-admin-panel-menu-items.menu-item.open-user"
					>
						{i18n._(OPEN_USER_IN_ADMIN_PANEL_DESCRIPTOR)}
					</MenuItem>
				)}
				{showGuild && (
					<MenuItem
						icon={
							<OpenLinkIcon data-flx="ui.action-menu.items.admin-panel-menu-items.selected-id-admin-panel-menu-items.open-guild-icon" />
						}
						onClick={handleOpenGuild}
						data-flx="ui.action-menu.items.admin-panel-menu-items.selected-id-admin-panel-menu-items.menu-item.open-guild"
					>
						{i18n._(OPEN_COMMUNITY_IN_ADMIN_PANEL_DESCRIPTOR)}
					</MenuItem>
				)}
			</MenuGroup>
		);
	},
);
