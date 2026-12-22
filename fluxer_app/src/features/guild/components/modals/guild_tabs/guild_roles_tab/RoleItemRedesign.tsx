// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {DropIndicator} from '@app/features/app/components/layout/DropIndicator';
import {useContextMenuHoverState} from '@app/features/app/hooks/useContextMenuHoverState';
import {useMergeRefs} from '@app/features/app/hooks/useMergeRefs';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import {
	LOCKED_ROLE_LABEL,
	MEMBER_COUNT,
	MORE_ACTIONS_FOR,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {
	ROLE_DND_TYPE,
	type RoleDragItem,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import type {RoleMovePreview} from '@app/features/guild/components/modals/guild_tabs/RoleMoveOperation';
import {
	canRoleDropOnTarget,
	type RoleReorderAccess,
	type RoleReorderTarget,
	selectRoleReorderResolution,
} from '@app/features/guild/components/modals/guild_tabs/RoleReorderStateMachine';
import {RoleIcon} from '@app/features/guild/components/RoleIcon';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import Guilds from '@app/features/guild/state/Guilds';
import {describeManagedRole} from '@app/features/guild/utils/ManagedRoleUtils';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import FocusRingContext from '@app/features/ui/focus_ring/FocusRingContext';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {useLingui} from '@lingui/react/macro';
import {DotsThreeIcon, LockIcon, RobotIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useContext, useEffect, useMemo, useRef, useState} from 'react';
import type {ConnectableElement} from 'react-dnd';
import {useDrag, useDrop} from 'react-dnd';
import {getEmptyImage} from 'react-dnd-html5-backend';

interface RoleItemProps {
	role: GuildRole;
	isSelected: boolean;
	isLocked: boolean;
	isGuildOwner: boolean;
	isTerminal: boolean;
	canManageRoles: boolean;
	count: number | null;
	menuOpen: boolean;
	keyMoveEnabled: boolean;
	onClick: () => void;
	onOpenActions: (event: React.MouseEvent<HTMLElement> | React.KeyboardEvent<HTMLElement>) => void;
	onKeyMove: (delta: -1 | 1) => void;
	onEvaluateMove: (
		draggedRoleId: string,
		targetRoleId: string | null,
		position: 'before' | 'after',
	) => RoleMovePreview | null;
	onCommitMove: (preview: RoleMovePreview) => void;
	trailing?: React.ReactNode;
}

export const RoleItemRedesign: React.FC<RoleItemProps> = observer(
	({
		role,
		isSelected,
		isLocked,
		isGuildOwner,
		isTerminal,
		canManageRoles,
		count,
		menuOpen,
		keyMoveEnabled,
		onClick,
		onOpenActions,
		onKeyMove,
		onEvaluateMove,
		onCommitMove,
		trailing,
	}) => {
		const {i18n} = useLingui();
		const elementRef = useRef<HTMLButtonElement | null>(null);
		const [dropIndicator, setDropIndicator] = useState<{position: 'top' | 'bottom'; isValid: boolean} | null>(null);
		const contextMenuOpen = useContextMenuHoverState(elementRef, !MobileLayout.enabled);
		const ringContext = useContext(FocusRingContext);
		const guild = Guilds.getGuild(role.guildId);
		const managedLabel = guild != null ? describeManagedRole(i18n, guild, role) : null;
		const handleContextMenu = useCallback(
			(event: React.MouseEvent<HTMLButtonElement>) => {
				event.preventDefault();
				onOpenActions(event);
			},
			[onOpenActions],
		);
		const handleKeyDown = useCallback(
			(event: React.KeyboardEvent<HTMLButtonElement>) => {
				if (event.key === 'ContextMenu' || (event.shiftKey && event.key === 'F10')) {
					event.preventDefault();
					onOpenActions(event);
					return;
				}
				if (!event.altKey || (event.key !== 'ArrowUp' && event.key !== 'ArrowDown')) return;
				event.preventDefault();
				const target = event.currentTarget;
				onKeyMove(event.key === 'ArrowUp' ? -1 : 1);
				window.requestAnimationFrame(() => {
					target.focus();
					ringContext.invalidate();
				});
			},
			[onOpenActions, onKeyMove, ringContext],
		);
		const dragItem = useMemo<RoleDragItem>(
			() => ({type: ROLE_DND_TYPE, id: role.id, isEveryone: role.isEveryone, isLocked}),
			[role.id, role.isEveryone, isLocked],
		);
		const reorderTarget = useMemo<RoleReorderTarget>(
			() => ({
				role: {
					id: role.id,
					isEveryone: role.isEveryone,
					isLocked,
				},
				isTerminal,
			}),
			[role.id, role.isEveryone, isLocked, isTerminal],
		);
		const reorderAccess = useMemo<RoleReorderAccess>(
			() => ({
				canManageRoles,
				isGuildOwner,
			}),
			[canManageRoles, isGuildOwner],
		);
		const canDrag = canManageRoles && !role.isEveryone && !isLocked;
		const [{isDragging}, dragRef, preview] = useDrag(
			() => ({
				type: ROLE_DND_TYPE,
				item: () => dragItem,
				canDrag,
				collect: (monitor) => ({isDragging: monitor.isDragging()}),
				end: () => setDropIndicator(null),
			}),
			[dragItem, canDrag],
		);
		useEffect(() => {
			preview(getEmptyImage(), {captureDraggingState: true});
		}, [preview]);
		const [{isOver}, dropRef] = useDrop(
			() => ({
				accept: ROLE_DND_TYPE,
				canDrop: (item: RoleDragItem) => canRoleDropOnTarget(item, reorderTarget, reorderAccess),
				hover: (item: RoleDragItem, monitor) => {
					const node = elementRef.current;
					if (!node) {
						setDropIndicator(null);
						return;
					}
					const clientOffset = monitor.getClientOffset?.();
					if (!clientOffset) {
						setDropIndicator(null);
						return;
					}
					const resolution = selectRoleReorderResolution(
						item,
						reorderTarget,
						reorderAccess,
						clientOffset,
						node.getBoundingClientRect(),
					);
					if (!resolution.indicator) {
						setDropIndicator(null);
						return;
					}
					const previewResult = resolution.intent
						? onEvaluateMove(item.id, resolution.intent.result.targetRoleId, resolution.intent.result.position)
						: null;
					setDropIndicator({
						position: resolution.indicator.position,
						isValid: resolution.indicator.isValid && previewResult !== null,
					});
				},
				drop: (item: RoleDragItem, monitor) => {
					const node = elementRef.current;
					if (!node) {
						setDropIndicator(null);
						return;
					}
					const clientOffset = monitor.getClientOffset?.();
					if (!clientOffset) {
						setDropIndicator(null);
						return;
					}
					const intent = selectRoleReorderResolution(
						item,
						reorderTarget,
						reorderAccess,
						clientOffset,
						node.getBoundingClientRect(),
					).intent;
					const previewResult = intent
						? onEvaluateMove(item.id, intent.result.targetRoleId, intent.result.position)
						: null;
					if (!previewResult) {
						setDropIndicator(null);
						return;
					}
					onCommitMove(previewResult);
					setDropIndicator(null);
				},
				collect: (monitor) => ({
					isOver: monitor.isOver({shallow: true}),
				}),
			}),
			[onCommitMove, onEvaluateMove, reorderAccess, reorderTarget],
		);
		useEffect(() => {
			if (!isOver) setDropIndicator(null);
		}, [isOver]);
		const dragConnectorRef = useCallback(
			(node: ConnectableElement | null) => {
				dragRef(node);
			},
			[dragRef],
		);
		const dropConnectorRef = useCallback(
			(node: ConnectableElement | null) => {
				dropRef(node);
			},
			[dropRef],
		);
		const mergedRef = useMergeRefs([
			(element: HTMLButtonElement | null) => {
				elementRef.current = element;
			},
			dragConnectorRef,
			dropConnectorRef,
		]);
		const countText = count != null ? new Intl.NumberFormat(getFormattingLocale()).format(count) : null;
		return (
			<div
				className={clsx(styles.itemWrap, (menuOpen || contextMenuOpen) && styles.itemWrapActive)}
				data-role-row-id={role.id}
				data-flx="guild.guild-tabs.guild-roles-tab.role-item.item-wrap"
			>
				{dropIndicator && (
					<DropIndicator
						position={dropIndicator.position}
						isValid={dropIndicator.isValid}
						data-flx="guild.guild-tabs.guild-roles-tab.role-item.drop-indicator"
					/>
				)}
				<FocusRing offset={-2} data-flx="guild.guild-tabs.guild-roles-tab.role-item.row-focus-ring">
					<button
						type="button"
						ref={mergedRef}
						className={clsx(
							styles.overwriteItem,
							styles.roleButton,
							{[styles.overwriteItemSelected]: isSelected},
							(menuOpen || contextMenuOpen) && styles.overwriteItemHovered,
							isDragging && styles.dragging,
							!canDrag && styles.noDrag,
						)}
						aria-current={isSelected || undefined}
						aria-keyshortcuts={keyMoveEnabled && canDrag ? 'Alt+ArrowUp Alt+ArrowDown' : undefined}
						onClick={onClick}
						onContextMenu={handleContextMenu}
						onKeyDown={handleKeyDown}
						data-flx="guild.guild-tabs.guild-roles-tab.role-item.overwrite-item.click.button"
					>
						<span className={styles.roleLeading} data-flx="guild.guild-tabs.guild-roles-tab.role-item.role-leading">
							<RoleIcon
								role={role}
								size={16}
								decorative={true}
								fallback={
									<span
										className={styles.roleDot}
										style={{backgroundColor: getRoleSwatchColor(role)}}
										aria-hidden={true}
										data-flx="guild.guild-tabs.guild-roles-tab.role-item.role-dot"
									/>
								}
								data-flx="guild.guild-tabs.guild-roles-tab.role-item.role-icon"
							/>
						</span>
						<span className={styles.overwriteName} data-flx="guild.guild-tabs.guild-roles-tab.role-item.overwrite-name">
							{role.name || '\u00A0'}
						</span>
						{trailing}
						{managedLabel != null && (
							<Tooltip text={managedLabel} data-flx="guild.guild-tabs.guild-roles-tab.role-item.tooltip">
								<RobotIcon
									weight="fill"
									aria-label={managedLabel}
									className={styles.lockIcon}
									data-flx="guild.guild-tabs.guild-roles-tab.role-item.lock-icon"
								/>
							</Tooltip>
						)}
						{isLocked && (
							<Tooltip
								text={i18n._(LOCKED_ROLE_LABEL)}
								data-flx="guild.guild-tabs.guild-roles-tab.role-item.tooltip--2"
							>
								<LockIcon
									weight="fill"
									aria-label={i18n._(LOCKED_ROLE_LABEL)}
									className={styles.lockIcon}
									data-flx="guild.guild-tabs.guild-roles-tab.role-item.lock-icon--2"
								/>
							</Tooltip>
						)}
						{countText != null && (
							<span className={styles.roleCount} data-flx="guild.guild-tabs.guild-roles-tab.role-item.role-count">
								<span aria-hidden={true} data-flx="guild.guild-tabs.guild-roles-tab.role-item.span">
									{countText}
								</span>
								<span
									className={styles.srOnly}
									data-flx="guild.guild-tabs.guild-roles-tab.role-item.sr-only"
								>{` ${i18n._(MEMBER_COUNT, {count: count ?? 0})}`}</span>
							</span>
						)}
					</button>
				</FocusRing>
				{!MobileLayout.enabled && (
					<FocusRing offset={-2} data-flx="guild.guild-tabs.guild-roles-tab.role-item.focus-ring">
						<button
							type="button"
							className={styles.rowMore}
							aria-label={i18n._(MORE_ACTIONS_FOR, {role: role.name})}
							aria-haspopup="menu"
							onClick={(event) => onOpenActions(event)}
							data-flx="guild.guild-tabs.guild-roles-tab.role-item.row-more.open-actions.button"
						>
							<DotsThreeIcon weight="bold" data-flx="guild.guild-tabs.guild-roles-tab.role-item.dots-three-icon" />
						</button>
					</FocusRing>
				)}
			</div>
		);
	},
);
