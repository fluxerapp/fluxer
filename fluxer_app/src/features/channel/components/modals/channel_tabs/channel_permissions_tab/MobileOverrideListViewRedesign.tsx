// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign.module.css';
import {AddOverrideButton} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/AddOverrideButton';
import * as M from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import type {OverrideListProps} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionsSidebarRedesign';
import {MobileOverrideRowRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/MobileOverrideRowRedesign';
import {OverwriteContextMenuRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverwriteContextMenuRedesign';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Trans, useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

interface MobileOverrideListViewProps extends OverrideListProps {
	readonly header: React.ReactNode;
}

export const MobileOverrideListViewRedesign: React.FC<MobileOverrideListViewProps> = observer(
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
		header,
	}) => {
		const {i18n} = useLingui();
		const row = (overwrite: PermissionOverwrite) => {
			const isEveryone = overwrite.id === guildId;
			const user = getOverwriteUser(overwrite);
			return (
				<MobileOverrideRowRedesign
					key={overwrite.id}
					overwrite={overwrite}
					name={names.get(overwrite.id) ?? ''}
					summary={summaryOf(overwrite)}
					color={getOverwriteColor(overwrite)}
					user={user}
					isEveryone={isEveryone}
					guildId={guildId}
					onClick={() => onSelect(overwrite.id)}
					onContextMenu={(event) =>
						ContextMenuCommands.openFromEvent(event, ({onClose}) => (
							<OverwriteContextMenuRedesign
								overwrite={overwrite}
								roleId={overwrite.type === 0 ? overwrite.id : null}
								user={user}
								canDelete={canEdit && !isEveryone}
								deleteBlockedReason={removeBlockedReason(overwrite.id)}
								onDelete={() => onRemove(overwrite.id)}
								onClose={onClose}
								data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-list-view.row.overwrite-context-menu"
							/>
						))
					}
					data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-list-view.mobile-override-row.mobile-overwrite-select"
				/>
			);
		};
		return (
			<div className={styles.container} data-flx="channel.channel-tabs.channel-permissions-tab.container">
				{header}
				<div
					className={styles.mobileOverrideList}
					data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-list"
				>
					<div
						className={styles.mobileListHeader}
						data-flx="channel.channel-tabs.channel-permissions-tab.mobile-list-header"
					>
						<h2
							className={styles.mobileListTitle}
							data-flx="channel.channel-tabs.channel-permissions-tab.mobile-list-title"
						>
							<Trans>Access overrides</Trans>
						</h2>
						<AddOverrideButton
							guildId={guildId}
							existingOverwriteIds={existingOverwriteIds}
							disabled={!canEdit}
							onAdd={onAdd}
							data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-list-view.add-override-button"
						/>
					</div>
					<div
						className={styles.mobileOverrides}
						data-flx="channel.channel-tabs.channel-permissions-tab.mobile-overrides"
					>
						{groups.everyone != null && row(groups.everyone)}
						{groups.roles.length > 0 && (
							<div
								className={styles.groupLabel}
								data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-list-view.group-label"
							>
								{i18n._(M.GROUP_ROLES)}
							</div>
						)}
						{groups.roles.map(row)}
						{groups.members.length > 0 && (
							<div
								className={styles.groupLabel}
								data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-list-view.group-label--2"
							>
								{i18n._(M.GROUP_MEMBERS)}
							</div>
						)}
						{groups.members.map(row)}
					</div>
				</div>
			</div>
		);
	},
);
