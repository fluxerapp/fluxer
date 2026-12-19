// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign.module.css';
import {AddOverrideButton} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/AddOverrideButton';
import * as M from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import {OverwriteItemRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverwriteItemRedesign';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import type {User} from '@app/features/user/models/User';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

export interface OverrideGroups {
	readonly everyone: PermissionOverwrite | null;
	readonly roles: ReadonlyArray<PermissionOverwrite>;
	readonly members: ReadonlyArray<PermissionOverwrite>;
}

export interface OverrideListProps {
	readonly guildId: string;
	readonly groups: OverrideGroups;
	readonly names: ReadonlyMap<string, string>;
	readonly existingOverwriteIds: ReadonlySet<string>;
	readonly canEdit: boolean;
	readonly summaryOf: (overwrite: PermissionOverwrite) => string;
	readonly getOverwriteColor: (overwrite: PermissionOverwrite) => number | undefined;
	readonly getOverwriteUser: (overwrite: PermissionOverwrite) => User | null;
	readonly removeBlockedReason: (id: string) => string | null;
	readonly onAdd: (id: string, type: 0 | 1) => void;
	readonly onSelect: (id: string) => void;
	readonly onRemove: (id: string) => void;
}

interface ChannelPermissionsSidebarProps extends OverrideListProps {
	readonly selectedOverwriteId: string | null;
}

export const ChannelPermissionsSidebarRedesign: React.FC<ChannelPermissionsSidebarProps> = observer(
	({
		guildId,
		groups,
		names,
		existingOverwriteIds,
		canEdit,
		summaryOf,
		getOverwriteColor,
		getOverwriteUser,
		removeBlockedReason,
		onAdd,
		onSelect,
		onRemove,
		selectedOverwriteId,
	}) => {
		const {i18n} = useLingui();
		const item = (overwrite: PermissionOverwrite) => {
			const isEveryone = overwrite.id === guildId;
			return (
				<OverwriteItemRedesign
					key={overwrite.id}
					overwrite={overwrite}
					name={names.get(overwrite.id) ?? ''}
					summary={summaryOf(overwrite)}
					color={getOverwriteColor(overwrite)}
					user={getOverwriteUser(overwrite)}
					roleId={overwrite.type === 0 ? overwrite.id : null}
					isSelected={selectedOverwriteId === overwrite.id}
					isEveryone={isEveryone}
					canDelete={canEdit && !isEveryone}
					deleteBlockedReason={removeBlockedReason(overwrite.id)}
					onDelete={onRemove}
					onClick={() => onSelect(overwrite.id)}
					guildId={guildId}
					data-flx="channel.channel-tabs.channel-permissions-tab.sidebar-content.overwrite-item.set-selected-overwrite-id"
				/>
			);
		};
		return (
			<div className={styles.sidebar} data-flx="channel.channel-tabs.channel-permissions-tab.sidebar-content.div">
				<div
					className={styles.leftTitle}
					data-flx="channel.channel-tabs.channel-permissions-tab.sidebar-content.left-title"
				>
					<Trans>Access overrides</Trans>
				</div>
				<div
					className={styles.sidebarActions}
					data-flx="channel.channel-tabs.channel-permissions-tab.sidebar-content.div--2"
				>
					<AddOverrideButton
						guildId={guildId}
						existingOverwriteIds={existingOverwriteIds}
						disabled={!canEdit}
						onAdd={onAdd}
						data-flx="channel.channel-tabs.channel-permissions-tab.channel-permissions-sidebar.add-override-button"
					/>
				</div>
				<div
					className={styles.sidebarList}
					data-flx="channel.channel-tabs.channel-permissions-tab.sidebar-content.div--4"
				>
					{groups.everyone != null && item(groups.everyone)}
					{groups.roles.length > 0 && (
						<div
							className={styles.groupLabel}
							data-flx="channel.channel-tabs.channel-permissions-tab.channel-permissions-sidebar.group-label"
						>
							{i18n._(M.GROUP_ROLES)}
						</div>
					)}
					{groups.roles.map(item)}
					{groups.members.length > 0 && (
						<div
							className={styles.groupLabel}
							data-flx="channel.channel-tabs.channel-permissions-tab.channel-permissions-sidebar.group-label--2"
						>
							{i18n._(M.GROUP_MEMBERS)}
						</div>
					)}
					{groups.members.map(item)}
				</div>
			</div>
		);
	},
);
