// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	ClearableSearchInput,
	matchesSearchQuery,
} from '@app/features/app/components/dialogs/shared/ClearableSearchInput';
import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {SelfAssignableRoleIndicator} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/SelfAssignableRoleListDecorations';
import {SelfAssignableRolesSwitchRedesign} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/SelfAssignableRolesSwitchRedesign';
import {
	applyRoleListUpdate,
	type RoleUpdate,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import {RoleIcon} from '@app/features/guild/components/RoleIcon';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import Guilds from '@app/features/guild/state/Guilds';
import {describeManagedRole} from '@app/features/guild/utils/ManagedRoleUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {ArrowLeftIcon, CaretRightIcon} from '@app/features/ui/icons/DirectionalIcons';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {useLingui} from '@lingui/react/macro';
import {ArrowsDownUpIcon, DotsThreeIcon, LockIcon, PlusIcon, RobotIcon, UsersThreeIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

interface MobileRoleListProps {
	guildId: string;
	roles: ReadonlyArray<GuildRole>;
	everyoneRole: GuildRole | null;
	hoistedRoles: ReadonlyArray<GuildRole>;
	hoistOrderMode: boolean;
	hasCustomHoistOrder: boolean;
	roleUpdates: ReadonlyMap<string, RoleUpdate>;
	canManageRoles: boolean;
	saving: boolean;
	counts: ReadonlyMap<string, number> | null;
	countsFailed: boolean;
	isRoleLocked: (role: GuildRole) => boolean;
	announcement: string;
	onCreateRole: () => void;
	onSelectRole: (roleId: string) => void;
	onOpenActions: (event: React.MouseEvent<HTMLElement>, role: GuildRole, searching: boolean) => void;
	onOpenHoistActions: (event: React.MouseEvent<HTMLElement>, role: GuildRole) => void;
	onEnterHoistOrderMode: () => void;
	onExitHoistOrderMode: () => void;
	onResetHoistOrder: () => void;
	onRetryCounts: () => void;
}

export const MobileRoleListRedesign: React.FC<MobileRoleListProps> = observer(
	({
		guildId,
		roles,
		everyoneRole,
		hoistedRoles,
		hoistOrderMode,
		hasCustomHoistOrder,
		roleUpdates,
		canManageRoles,
		saving,
		counts,
		countsFailed,
		isRoleLocked,
		announcement,
		onCreateRole,
		onSelectRole,
		onOpenActions,
		onOpenHoistActions,
		onEnterHoistOrderMode,
		onExitHoistOrderMode,
		onResetHoistOrder,
		onRetryCounts,
	}) => {
		const {i18n} = useLingui();
		const guild = Guilds.getGuild(guildId);
		const [query, setQuery] = useState('');
		const searching = query.trim() !== '';
		const numberFormat = new Intl.NumberFormat(getFormattingLocale());
		const visibleRoles = roles
			.map((role) => applyRoleListUpdate(role, roleUpdates.get(role.id)))
			.filter((role) => matchesSearchQuery(query, role.name));
		const status = (
			<span
				className={styles.srOnly}
				role="status"
				aria-live="polite"
				data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.status"
			>
				{searching && !hoistOrderMode ? i18n._(M.ROLE_SEARCH_RESULTS, {count: visibleRoles.length}) : announcement}
			</span>
		);
		if (hoistOrderMode) {
			return (
				<div className={styles.container} data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-container">
					<div
						className={styles.mobileRoleList}
						data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-list"
					>
						<div
							className={styles.mobileListHeader}
							data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-header"
						>
							<h2
								className={styles.mobileListTitle}
								data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-title"
							>
								{i18n._(M.MEMBER_LIST_ORDER)}
							</h2>
							<div
								className={styles.mobileListActions}
								data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-actions"
							>
								{hasCustomHoistOrder && (
									<Button
										variant="secondary"
										small={true}
										onClick={onResetHoistOrder}
										disabled={!canManageRoles}
										data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.button.reset-hoist-order"
									>
										{i18n._(M.RESET_MEMBER_LIST_ORDER)}
									</Button>
								)}
								<Button
									variant="secondary"
									small={true}
									leftIcon={
										<ArrowLeftIcon
											size={remFromPx(16)}
											data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.back-icon"
										/>
									}
									onClick={onExitHoistOrderMode}
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.button.exit-hoist-order-mode"
								>
									{i18n._(M.BACK_TO_ROLES)}
								</Button>
							</div>
						</div>
						<p className={styles.subtleText} data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-hint">
							{i18n._(M.MEMBER_LIST_ORDER_MOBILE_HINT)}
						</p>
						<div
							className={styles.mobileRoles}
							data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-roles"
						>
							{hoistedRoles.map((saved) => {
								const role = applyRoleListUpdate(saved, roleUpdates.get(saved.id));
								return (
									<FocusRing
										key={role.id}
										offset={-2}
										data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-focus-ring"
									>
										<button
											type="button"
											className={styles.mobileRoleItem}
											aria-haspopup="dialog"
											data-role-row-id={role.id}
											onClick={(event) => onOpenHoistActions(event, role)}
											data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-item.open-actions.button"
										>
											<span
												className={styles.roleLeading}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-leading"
											>
												<RoleIcon
													role={role}
													size={16}
													decorative={true}
													fallback={
														<span
															className={styles.roleDot}
															style={{backgroundColor: getRoleSwatchColor(role)}}
															aria-hidden={true}
															data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-dot"
														/>
													}
													data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-role-icon"
												/>
											</span>
											<span
												className={styles.mobileRoleName}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-name"
											>
												{role.name || ' '}
											</span>
											<DotsThreeIcon
												className={styles.mobileRoleChevron}
												size={remFromPx(20)}
												weight="bold"
												aria-hidden={true}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.hoist-more-icon"
											/>
										</button>
									</FocusRing>
								);
							})}
						</div>
					</div>
					{status}
				</div>
			);
		}
		return (
			<div className={styles.container} data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.container">
				<div
					className={styles.mobileRoleList}
					data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-role-list"
				>
					<div
						className={styles.mobileListHeader}
						data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-list-header"
					>
						<h2
							className={styles.mobileListTitle}
							data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-list-title"
						>
							{i18n._(M.ROLE_LIST_LABEL)}
						</h2>
						<div
							className={styles.mobileListActions}
							data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-list-actions"
						>
							{hoistedRoles.length > 0 && canManageRoles && (
								<Button
									variant="secondary"
									small={true}
									leftIcon={
										<ArrowsDownUpIcon
											size={remFromPx(18)}
											weight="bold"
											data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.arrows-down-up-icon"
										/>
									}
									onClick={onEnterHoistOrderMode}
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.button.enter-hoist-order-mode"
								>
									{i18n._(M.MEMBER_LIST_ORDER)}
								</Button>
							)}
							<Button
								variant="secondary"
								small={true}
								leftIcon={
									<PlusIcon
										size={remFromPx(18)}
										weight="bold"
										data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.plus-icon"
									/>
								}
								onClick={onCreateRole}
								disabled={!canManageRoles || saving}
								data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.button.create-role"
							>
								{i18n._(M.CREATE_ROLE)}
							</Button>
						</div>
					</div>
					<SelfAssignableRolesSwitchRedesign
						guildId={guildId}
						data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.self-assignable-roles-switch"
					/>
					{everyoneRole != null && (
						<FocusRing offset={-2} data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.everyone-focus-ring">
							<button
								type="button"
								className={styles.mobileRoleItem}
								data-role-row-id={everyoneRole.id}
								onClick={() => onSelectRole(everyoneRole.id)}
								data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-role-item.select-role.button"
							>
								<span
									className={styles.roleLeading}
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.role-leading"
								>
									<UsersThreeIcon
										weight="fill"
										className={styles.defaultEntryIcon}
										aria-hidden={true}
										data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.default-entry-icon"
									/>
								</span>
								<span
									className={styles.defaultEntryText}
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.default-entry-text"
								>
									<span
										className={styles.mobileRoleName}
										data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-role-name"
									>
										{i18n._(M.DEFAULT_PERMISSIONS)}
									</span>
									<span
										className={styles.defaultEntryHint}
										data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.default-entry-hint"
									>
										{i18n._(M.DEFAULT_PERMISSIONS_HINT)}
									</span>
								</span>
								<CaretRightIcon
									className={styles.mobileRoleChevron}
									size={remFromPx(20)}
									weight="bold"
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-role-chevron"
								/>
							</button>
						</FocusRing>
					)}
					{countsFailed && (
						<WarningAlert
							actions={
								<Button
									variant="secondary"
									small={true}
									onClick={onRetryCounts}
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.button.retry-counts"
								>
									{i18n._(M.TRY_AGAIN)}
								</Button>
							}
							data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.warning-alert"
						>
							{i18n._(M.COUNTS_LOAD_FAILED)}
						</WarningAlert>
					)}
					{roles.length > 0 && (
						<div
							className={styles.mobileSearch}
							data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.sidebar-search"
						>
							<ClearableSearchInput
								value={query}
								onChange={setQuery}
								placeholder={i18n._(M.SEARCH_ROLES)}
								data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.clearable-search-input.set-query"
							/>
							{visibleRoles.length > 0 && (
								<div
									className={styles.mobileListColumns}
									aria-hidden={true}
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.list-columns"
								>
									<span data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.span">
										{searching
											? i18n._(M.ROLES_MATCH_COUNT, {shown: visibleRoles.length, count: roles.length})
											: i18n._(M.ROLES_COUNT_LABEL, {count: roles.length})}
									</span>
									{counts != null && (
										<span data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.span--2">
											{i18n._(M.MEMBERS_COLUMN_LABEL)}
										</span>
									)}
								</div>
							)}
						</div>
					)}
					<div className={styles.mobileRoles} data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-roles">
						{roles.length === 0 && (
							<p className={styles.emptyState} data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.empty-state">
								{i18n._(M.NO_ROLES_YET)}
							</p>
						)}
						{roles.length > 0 && visibleRoles.length === 0 && (
							<p
								className={styles.emptyState}
								data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.empty-state--2"
							>
								{i18n._(M.NO_ROLES_MATCH)}
							</p>
						)}
						{visibleRoles.map((role) => {
							const locked = isRoleLocked(role);
							const managedLabel = guild != null ? describeManagedRole(i18n, guild, role) : null;
							const count = counts == null ? null : (counts.get(role.id) ?? 0);
							return (
								<FocusRing
									key={role.id}
									offset={-2}
									data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.role-focus-ring"
								>
									<button
										type="button"
										className={styles.mobileRoleItem}
										data-role-row-id={role.id}
										onClick={() => onSelectRole(role.id)}
										onContextMenu={(event) => {
											event.preventDefault();
											onOpenActions(event, role, searching);
										}}
										data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-role-item.select-role.button--2"
									>
										<span
											className={styles.roleLeading}
											data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.role-leading--2"
										>
											<RoleIcon
												role={role}
												size={16}
												decorative={true}
												fallback={
													<span
														className={styles.roleDot}
														style={{backgroundColor: getRoleSwatchColor(role)}}
														aria-hidden={true}
														data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.role-dot"
													/>
												}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.role-icon"
											/>
										</span>
										<span
											className={styles.mobileRoleName}
											data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-role-name--2"
										>
											{role.name || ' '}
										</span>
										{guild != null && (
											<SelfAssignableRoleIndicator
												guild={guild}
												role={role}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.self-assignable-role-indicator"
											/>
										)}
										{managedLabel != null && (
											<RobotIcon
												weight="fill"
												aria-label={managedLabel}
												className={styles.lockIcon}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.lock-icon"
											/>
										)}
										{locked && (
											<LockIcon
												weight="fill"
												aria-label={i18n._(M.LOCKED_ROLE_LABEL)}
												className={styles.lockIcon}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.lock-icon--2"
											/>
										)}
										{count != null && (
											<span
												className={styles.roleCount}
												data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.role-count"
											>
												<span aria-hidden={true} data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.span--3">
													{numberFormat.format(count)}
												</span>
												<span
													className={styles.srOnly}
													data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.sr-only"
												>{` ${i18n._(M.MEMBER_COUNT, {count})}`}</span>
											</span>
										)}
										<CaretRightIcon
											className={styles.mobileRoleChevron}
											size={remFromPx(20)}
											weight="bold"
											data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list.mobile-role-chevron--2"
										/>
									</button>
								</FocusRing>
							);
						})}
					</div>
				</div>
				{status}
			</div>
		);
	},
);
