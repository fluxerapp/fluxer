// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {useContextMenuHoverState} from '@app/features/app/hooks/useContextMenuHoverState';
import styles from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign.module.css';
import {MORE_ACTIONS_FOR} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import {OverwriteContextMenuRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverwriteContextMenuRedesign';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import type {User} from '@app/features/user/models/User';
import {useLingui} from '@lingui/react/macro';
import {DotsThreeIcon, UsersThreeIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useRef, useState} from 'react';

export const OverwriteLeading = observer(function OverwriteLeading({
	overwrite,
	isEveryone,
	color,
	user,
	guildId,
}: {
	readonly overwrite: Pick<PermissionOverwrite, 'id' | 'type'>;
	readonly isEveryone: boolean;
	readonly color?: number;
	readonly user?: User | null;
	readonly guildId: string;
}) {
	let leading: React.ReactNode;
	if (isEveryone) {
		leading = (
			<UsersThreeIcon
				weight="fill"
				className={styles.overwriteIcon}
				aria-hidden={true}
				data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-icon--2"
			/>
		);
	} else if (overwrite.type === 0) {
		leading = (
			<span
				className={styles.roleDot}
				style={{backgroundColor: getRoleSwatchColor({color: color ?? 0})}}
				aria-hidden={true}
				data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.role-dot"
			/>
		);
	} else if (user) {
		leading = (
			<Avatar
				user={user}
				size={16}
				className={styles.overwriteAvatar}
				guildId={guildId}
				data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-icon"
			/>
		);
	} else {
		leading = (
			<span
				className={styles.roleDot}
				aria-hidden={true}
				data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-leading.role-dot"
			/>
		);
	}
	return (
		<span
			className={styles.overwriteLeading}
			data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.leading"
		>
			{leading}
		</span>
	);
});

interface OverwriteItemProps {
	overwrite: PermissionOverwrite;
	name: string;
	summary: string;
	color?: number;
	user?: User | null;
	roleId?: string | null;
	isSelected: boolean;
	isEveryone: boolean;
	canDelete: boolean;
	deleteBlockedReason: string | null;
	onDelete: (overwriteId: string) => void;
	onClick: () => void;
	guildId: string;
}

export const OverwriteItemRedesign: React.FC<OverwriteItemProps> = observer(
	({
		overwrite,
		name,
		summary,
		color,
		user,
		roleId,
		isSelected,
		isEveryone,
		canDelete,
		deleteBlockedReason,
		onDelete,
		onClick,
		guildId,
	}) => {
		const {i18n} = useLingui();
		const buttonRef = useRef<HTMLButtonElement>(null);
		const contextMenuOpen = useContextMenuHoverState(buttonRef);
		const [menuOpen, setMenuOpen] = useState(false);
		const active = menuOpen || contextMenuOpen;
		const renderMenu = useCallback(
			({onClose}: {onClose: () => void}) => (
				<OverwriteContextMenuRedesign
					overwrite={overwrite}
					roleId={roleId ?? null}
					user={user ?? null}
					canDelete={canDelete}
					deleteBlockedReason={deleteBlockedReason}
					onDelete={() => onDelete(overwrite.id)}
					onClose={onClose}
					data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.handle-context-menu.overwrite-context-menu"
				/>
			),
			[overwrite, roleId, user, canDelete, deleteBlockedReason, onDelete],
		);
		const handleContextMenu = useCallback(
			(event: React.MouseEvent<HTMLButtonElement>) => {
				ContextMenuCommands.openFromEvent(event, renderMenu);
			},
			[renderMenu],
		);
		const handleKeyDown = useCallback(
			(event: React.KeyboardEvent<HTMLButtonElement>) => {
				if (event.key !== 'ContextMenu' && !(event.shiftKey && event.key === 'F10')) return;
				event.preventDefault();
				ContextMenuCommands.openFromElementBottomRight(event as unknown as React.MouseEvent<HTMLElement>, renderMenu);
			},
			[renderMenu],
		);
		return (
			<div
				className={clsx(styles.itemWrap, active && styles.itemWrapActive)}
				data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.item-wrap"
			>
				<button
					ref={buttonRef}
					type="button"
					aria-current={isSelected || undefined}
					className={clsx(styles.overwriteItem, {
						[styles.overwriteItemSelected]: isSelected,
						[styles.overwriteItemContextMenuOpen]: active && !isSelected,
					})}
					onClick={onClick}
					onContextMenu={handleContextMenu}
					onKeyDown={handleKeyDown}
					data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-item.click.button"
				>
					<OverwriteLeading
						overwrite={overwrite}
						isEveryone={isEveryone}
						color={color}
						user={user}
						guildId={guildId}
						data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-leading"
					/>
					<span
						className={styles.overwriteText}
						data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-text"
					>
						<span
							className={styles.overwriteName}
							data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-name"
						>
							{name}
						</span>
						<span
							className={styles.overwriteSummary}
							data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.overwrite-summary"
						>
							{summary}
						</span>
					</span>
				</button>
				<FocusRing offset={-2} data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.focus-ring">
					<button
						type="button"
						className={styles.rowMore}
						aria-label={i18n._(MORE_ACTIONS_FOR, {name})}
						aria-haspopup="menu"
						onClick={(event) => {
							setMenuOpen(true);
							ContextMenuCommands.openFromElementBottomRight(event, renderMenu, {
								onClose: () => setMenuOpen(false),
							});
						}}
						data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.row-more.open-from-element-bottom-right.button"
					>
						<DotsThreeIcon
							weight="bold"
							data-flx="channel.channel-tabs.channel-permissions-tab.overwrite-item.dots-three-icon"
						/>
					</button>
				</FocusRing>
			</div>
		);
	},
);
