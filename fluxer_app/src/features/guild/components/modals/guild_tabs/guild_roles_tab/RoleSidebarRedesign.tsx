// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	ClearableSearchInput,
	matchesSearchQuery,
} from '@app/features/app/components/dialogs/shared/ClearableSearchInput';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import {RoleItemRedesign} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleItemRedesign';
import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {SelfAssignableRoleIndicator} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/SelfAssignableRoleListDecorations';
import {SelfAssignableRolesSwitchRedesign} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/SelfAssignableRolesSwitchRedesign';
import {
	applyRoleListUpdate,
	ROLE_DND_TYPE,
	type RoleUpdate,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import type {RoleMovePreview} from '@app/features/guild/components/modals/guild_tabs/RoleMoveOperation';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import Guilds from '@app/features/guild/state/Guilds';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {useDragAutoScroll} from '@app/features/ui/hooks/useDragAutoScroll';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {useLingui} from '@lingui/react/macro';
import {ArrowsDownUpIcon, PlusIcon, UsersThreeIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useRef, useState} from 'react';
import {DndProvider, useDragLayer} from 'react-dnd';
import {HTML5Backend} from 'react-dnd-html5-backend';

const RoleDragAutoScroll: React.FC<{listRef: React.RefObject<HTMLDivElement | null>}> = ({listRef}) => {
	const isDraggingRole = useDragLayer((monitor) => monitor.isDragging() && monitor.getItemType() === ROLE_DND_TYPE);
	const getScrollElement = useCallback(() => {
		const list = listRef.current;
		if (list == null) return null;
		return list.closest<HTMLElement>('[data-fluxer-scroll-container="true"]');
	}, [listRef]);
	useDragAutoScroll({active: isDraggingRole, getScrollElement});
	return null;
};

type MoveEvaluator = (
	draggedRoleId: string,
	targetRoleId: string | null,
	position: 'before' | 'after',
) => RoleMovePreview | null;

interface RoleSidebarProps {
	guildId: string;
	roles: ReadonlyArray<GuildRole>;
	everyoneRole: GuildRole | null;
	hoistedRoles: ReadonlyArray<GuildRole>;
	selectedRoleId: string | null;
	isGuildOwner: boolean;
	canManageRoles: boolean;
	saving: boolean;
	hoistOrderMode: boolean;
	hasCustomHoistOrder: boolean;
	roleUpdates: ReadonlyMap<string, RoleUpdate>;
	counts: ReadonlyMap<string, number> | null;
	countsFailed: boolean;
	menuRoleId: string | null;
	announcement: string;
	isRoleLocked: (role: GuildRole) => boolean;
	onSelectRole: (roleId: string) => void;
	onCreateRole: () => void;
	onOpenActions: (
		event: React.MouseEvent<HTMLElement> | React.KeyboardEvent<HTMLElement>,
		role: GuildRole,
		searching: boolean,
		hoist: boolean,
	) => void;
	onKeyMove: (roleId: string, delta: -1 | 1) => void;
	onHoistKeyMove: (roleId: string, delta: -1 | 1) => void;
	onRetryCounts: () => void;
	onEnterHoistOrderMode: () => void;
	onExitHoistOrderMode: () => void;
	onResetHoistOrder: () => void;
	onEvaluateRoleMove: MoveEvaluator;
	onRoleDrop: (preview: RoleMovePreview) => void;
	onEvaluateHoistMove: MoveEvaluator;
	onHoistDrop: (preview: RoleMovePreview) => void;
}

export const RoleSidebarRedesign: React.FC<RoleSidebarProps> = observer(
	({
		guildId,
		roles,
		everyoneRole,
		hoistedRoles,
		selectedRoleId,
		isGuildOwner,
		canManageRoles,
		saving,
		hoistOrderMode,
		hasCustomHoistOrder,
		roleUpdates,
		counts,
		countsFailed,
		menuRoleId,
		announcement,
		isRoleLocked,
		onSelectRole,
		onCreateRole,
		onOpenActions,
		onKeyMove,
		onHoistKeyMove,
		onRetryCounts,
		onEnterHoistOrderMode,
		onExitHoistOrderMode,
		onResetHoistOrder,
		onEvaluateRoleMove,
		onRoleDrop,
		onEvaluateHoistMove,
		onHoistDrop,
	}) => {
		const {i18n} = useLingui();
		const listRef = useRef<HTMLDivElement>(null);
		const sidebarRef = useRef<HTMLDivElement>(null);
		const [query, setQuery] = useState('');
		const guild = Guilds.getGuild(guildId);
		const searching = query.trim() !== '';
		const displayRoles = roles.map((role) => applyRoleListUpdate(role, roleUpdates.get(role.id)));
		const visibleRoles = displayRoles.filter((role) => matchesSearchQuery(query, role.name));
		useEffect(() => {
			if (selectedRoleId == null) return;
			sidebarRef.current
				?.querySelector<HTMLElement>(`[data-role-row-id="${CSS.escape(selectedRoleId)}"]`)
				?.scrollIntoView({block: 'nearest'});
		}, [selectedRoleId, hoistOrderMode]);
		const renderRow = (
			role: GuildRole,
			index: number,
			list: ReadonlyArray<GuildRole>,
			evaluate: MoveEvaluator,
			drop: (preview: RoleMovePreview) => void,
			dragEnabled: boolean,
			keyMove: ((roleId: string, delta: -1 | 1) => void) | null,
			hoist: boolean,
		) => (
			<RoleItemRedesign
				key={role.id}
				role={role}
				isSelected={selectedRoleId === role.id}
				isLocked={isRoleLocked(role)}
				isGuildOwner={isGuildOwner}
				isTerminal={index === list.length - 1}
				canManageRoles={canManageRoles && dragEnabled && !saving}
				count={counts == null ? null : (counts.get(role.id) ?? 0)}
				menuOpen={menuRoleId === role.id}
				onClick={() => onSelectRole(role.id)}
				onOpenActions={(event) => onOpenActions(event, role, searching, hoist)}
				keyMoveEnabled={keyMove != null && canManageRoles && !saving}
				onKeyMove={(delta) => {
					if (keyMove != null && canManageRoles && !saving) keyMove(role.id, delta);
				}}
				onEvaluateMove={evaluate}
				onCommitMove={drop}
				trailing={
					guild == null ? null : (
						<SelfAssignableRoleIndicator
							guild={guild}
							role={role}
							data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.render-row.self-assignable-role-indicator"
						/>
					)
				}
				data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.render-row.role-item.select-role"
			/>
		);
		if (hoistOrderMode) {
			return (
				<div
					ref={sidebarRef}
					className={styles.sidebar}
					data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar"
				>
					<div className={styles.leftTitle} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.left-title">
						{i18n._(M.MEMBER_LIST_ORDER)}
					</div>
					<div
						className={styles.sidebarActions}
						data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar-actions"
					>
						<Button
							variant="secondary"
							leftIcon={
								<ArrowLeftIcon
									size={remFromPx(16)}
									data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.back-icon"
								/>
							}
							onClick={onExitHoistOrderMode}
							data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.button.exit-hoist-order-mode"
						>
							{i18n._(M.BACK_TO_ROLES)}
						</Button>
						{hasCustomHoistOrder && (
							<Button
								variant="secondary"
								onClick={onResetHoistOrder}
								disabled={!canManageRoles}
								data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.button.reset-hoist-order"
							>
								{i18n._(M.RESET_MEMBER_LIST_ORDER)}
							</Button>
						)}
					</div>
					<div
						ref={listRef}
						className={styles.sidebarList}
						data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar-list"
					>
						<p className={styles.subtleText} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.subtle-text">
							{i18n._(M.MEMBER_LIST_ORDER_HINT)}
						</p>
						<DndProvider backend={HTML5Backend} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.dnd-provider">
							<RoleDragAutoScroll
								listRef={listRef}
								data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.role-drag-auto-scroll"
							/>
							{hoistedRoles.length > 0 && (
								<div
									className={styles.listColumns}
									aria-hidden={true}
									data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.list-columns--2"
								>
									<span data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.span--3">
										{i18n._(M.ROLES_COUNT_LABEL, {count: hoistedRoles.length})}
									</span>
									{counts != null && (
										<span data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.span--4">
											{i18n._(M.MEMBERS_COLUMN_LABEL)}
										</span>
									)}
								</div>
							)}
							{hoistedRoles.map((role, index) =>
								renderRow(
									applyRoleListUpdate(role, roleUpdates.get(role.id)),
									index,
									hoistedRoles,
									onEvaluateHoistMove,
									onHoistDrop,
									true,
									onHoistKeyMove,
									true,
								),
							)}
							{hoistedRoles.length === 0 && (
								<p
									className={styles.subtleText}
									data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.subtle-text--2"
								>
									{i18n._(M.MEMBER_LIST_ORDER_EMPTY)}
								</p>
							)}
						</DndProvider>
					</div>
					<span
						className={styles.srOnly}
						role="status"
						aria-live="polite"
						data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.hoist-status"
					>
						{announcement}
					</span>
				</div>
			);
		}
		return (
			<div
				ref={sidebarRef}
				className={styles.sidebar}
				data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar--2"
			>
				<div className={styles.leftTitle} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.left-title--2">
					{i18n._(M.ROLE_LIST_LABEL)}
				</div>
				<div
					className={styles.sidebarActions}
					data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar-actions--2"
				>
					<Button
						variant="secondary"
						leftIcon={
							<PlusIcon
								size={remFromPx(18)}
								weight="bold"
								data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.plus-icon"
							/>
						}
						onClick={onCreateRole}
						disabled={!canManageRoles || saving}
						data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.button.create-role"
					>
						{i18n._(M.CREATE_ROLE)}
					</Button>
					{hoistedRoles.length > 0 && canManageRoles && (
						<Button
							variant="secondary"
							leftIcon={
								<ArrowsDownUpIcon
									size={remFromPx(18)}
									weight="bold"
									data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.arrows-down-up-icon"
								/>
							}
							onClick={onEnterHoistOrderMode}
							data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.button.enter-hoist-order-mode"
						>
							{i18n._(M.MEMBER_LIST_ORDER)}
						</Button>
					)}
					<SelfAssignableRolesSwitchRedesign
						guildId={guildId}
						data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.self-assignable-roles-switch"
					/>
				</div>
				{everyoneRole != null && (
					<FocusRing offset={-2} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.default-entry-focus-ring">
						<button
							type="button"
							className={clsx(
								styles.overwriteItem,
								styles.defaultEntry,
								selectedRoleId === everyoneRole.id && styles.overwriteItemSelected,
							)}
							aria-current={selectedRoleId === everyoneRole.id || undefined}
							data-role-row-id={everyoneRole.id}
							onClick={() => onSelectRole(everyoneRole.id)}
							onContextMenu={(event) => {
								event.preventDefault();
								onOpenActions(event, everyoneRole, searching, false);
							}}
							data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.overwrite-item.select-role.button"
						>
							<span
								className={styles.roleLeading}
								data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.role-leading"
							>
								<UsersThreeIcon
									weight="fill"
									className={styles.defaultEntryIcon}
									aria-hidden={true}
									data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.default-entry-icon"
								/>
							</span>
							<span
								className={styles.defaultEntryText}
								data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.default-entry-text"
							>
								<span
									className={styles.overwriteName}
									data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.overwrite-name"
								>
									{i18n._(M.DEFAULT_PERMISSIONS)}
								</span>
								<span
									className={styles.defaultEntryHint}
									data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.default-entry-hint"
								>
									{i18n._(M.DEFAULT_PERMISSIONS_HINT)}
								</span>
							</span>
						</button>
					</FocusRing>
				)}
				{countsFailed && (
					<WarningAlert
						className={styles.sidebarAlert}
						actions={
							<Button
								variant="secondary"
								small={true}
								onClick={onRetryCounts}
								data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.button.retry-counts"
							>
								{i18n._(M.TRY_AGAIN)}
							</Button>
						}
						data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar-alert"
					>
						{i18n._(M.COUNTS_LOAD_FAILED)}
					</WarningAlert>
				)}
				{roles.length > 0 && (
					<div className={styles.sidebarSearch} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar-search">
						<ClearableSearchInput
							value={query}
							onChange={setQuery}
							placeholder={i18n._(M.SEARCH_ROLES)}
							data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.clearable-search-input.set-query"
						/>
						{visibleRoles.length > 0 && (
							<div
								className={styles.listColumns}
								aria-hidden={true}
								data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.list-columns"
							>
								<span data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.span">
									{searching
										? i18n._(M.ROLES_MATCH_COUNT, {shown: visibleRoles.length, count: roles.length})
										: i18n._(M.ROLES_COUNT_LABEL, {count: roles.length})}
								</span>
								{counts != null && (
									<span data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.span--2">
										{i18n._(M.MEMBERS_COLUMN_LABEL)}
									</span>
								)}
							</div>
						)}
					</div>
				)}
				<div
					ref={listRef}
					className={styles.sidebarList}
					data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sidebar-list--2"
				>
					{roles.length === 0 && (
						<p className={styles.emptyState} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.empty-state">
							{i18n._(M.NO_ROLES_YET)}
						</p>
					)}
					{roles.length > 0 && visibleRoles.length === 0 && (
						<p className={styles.emptyState} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.empty-state--2">
							{i18n._(M.NO_ROLES_MATCH)}
						</p>
					)}
					<DndProvider backend={HTML5Backend} data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.dnd-provider--2">
						<RoleDragAutoScroll
							listRef={listRef}
							data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.role-drag-auto-scroll--2"
						/>
						{visibleRoles.map((role, index) =>
							renderRow(
								role,
								index,
								visibleRoles,
								onEvaluateRoleMove,
								onRoleDrop,
								!searching,
								searching ? null : onKeyMove,
								false,
							),
						)}
					</DndProvider>
				</div>
				<span
					className={styles.srOnly}
					role="status"
					aria-live="polite"
					data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar.sr-only"
				>
					{searching ? i18n._(M.ROLE_SEARCH_RESULTS, {count: visibleRoles.length}) : announcement}
				</span>
			</div>
		);
	},
);
