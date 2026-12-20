// SPDX-License-Identifier: AGPL-3.0-or-later

import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import {RoleDisplayPanel} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleDisplayPanel';
import {
	type LocalMembership,
	RoleMembersPanel,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMembersPanel';
import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {RolePermissionsPanel} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RolePermissionsPanel';
import type {RoleEditorActor} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleRules';
import type {RoleUpdate} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import RoleMemberCounts from '@app/features/guild/state/RoleMemberCounts';
import {isManagedRoleOrphan, managedRoleBotName} from '@app/features/guild/utils/ManagedRoleUtils';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import {InfoAlert} from '@app/features/ui/info_alert/InfoAlert';
import {Tabs, tabElementId, tabPanelElementId} from '@app/features/ui/tabs/Tabs';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {useLingui} from '@lingui/react/macro';
import {DotsThreeIcon, UsersThreeIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useId, useRef} from 'react';

export type RoleEditorTab = 'display' | 'permissions' | 'members';

interface RoleEditorProps {
	readonly scrollerKey: string;
	readonly guild: Guild;
	readonly role: GuildRole;
	readonly roleWithUpdates: GuildRole;
	readonly actor: RoleEditorActor;
	readonly locked: boolean;
	readonly tab: RoleEditorTab;
	readonly onTabChange: (tab: RoleEditorTab) => void;
	readonly isMobile: boolean;
	readonly onMobileBack: () => void;
	readonly pendingPermissions: (roleId: string) => bigint;
	readonly nameFocusPending: boolean;
	readonly onNameFocused: () => void;
	readonly saving: boolean;
	readonly removalLoss: (roleId: string) => bigint;
	readonly localMembership: Map<string, LocalMembership>;
	readonly onRoleUpdate: (roleId: string, updates: Partial<RoleUpdate>) => void;
	readonly announcement: string;
	readonly onOpenActions: (event: React.MouseEvent<HTMLElement>) => void;
}

export const RoleEditorRedesign = observer(function RoleEditorRedesign({
	scrollerKey,
	guild,
	role,
	roleWithUpdates,
	actor,
	locked,
	tab,
	onTabChange,
	isMobile,
	onMobileBack,
	pendingPermissions,
	nameFocusPending,
	onNameFocused,
	saving,
	removalLoss,
	localMembership,
	onRoleUpdate,
	announcement,
	onOpenActions,
}: RoleEditorProps) {
	const {i18n} = useLingui();
	const idPrefix = useId();
	const headingRef = useRef<HTMLHeadingElement>(null);
	const focusOnMountRef = useRef(isMobile && !nameFocusPending);
	useEffect(() => {
		if (focusOnMountRef.current) headingRef.current?.focus();
	}, []);
	const count = RoleMemberCounts.countFor(guild.id, role.id);
	const editable = actor.canManageRoles && !locked && !saving;
	const title = role.isEveryone ? i18n._(M.DEFAULT_PERMISSIONS) : roleWithUpdates.name.trim() || role.name;
	let meta: string | null = null;
	if (role.isEveryone) meta = i18n._(M.EVERYONE_EDITOR_DESCRIPTION);
	else if (count != null) meta = i18n._(M.MEMBER_COUNT, {count});
	const activeTab: RoleEditorTab = role.isEveryone ? 'permissions' : tab;
	const notices: Array<React.ReactNode> = [];
	if (!actor.canManageRoles) {
		notices.push(
			<InfoAlert key="no-manage" data-flx="guild.guild-tabs.guild-roles-tab.role-editor.info-alert">
				{i18n._(M.NO_MANAGE_ROLES_NOTICE, {
					permission: PermissionUtils.formatPermissionLabel(i18n, Permissions.MANAGE_ROLES),
				})}
			</InfoAlert>,
		);
	} else if (locked) {
		notices.push(
			<InfoAlert key="locked" data-flx="guild.guild-tabs.guild-roles-tab.role-editor.info-alert--2">
				{i18n._(M.LOCKED_ROLE_NOTICE)}
			</InfoAlert>,
		);
	}
	if (role.managed) {
		notices.push(
			<InfoAlert key="managed" data-flx="guild.guild-tabs.guild-roles-tab.role-editor.info-alert--3">
				{isManagedRoleOrphan(guild, role)
					? i18n._(M.MANAGED_ROLE_ORPHAN_NOTICE)
					: i18n._(M.MANAGED_ROLE_NOTICE, {botName: managedRoleBotName(role) ?? i18n._(M.A_BOT)})}
			</InfoAlert>,
		);
	}
	return (
		<div className={styles.container} data-flx="guild.guild-tabs.guild-roles-tab.role-editor.container">
			<div className={styles.right} data-flx="guild.guild-tabs.guild-roles-tab.role-editor.right">
				<div
					className={styles.rightScroller}
					key={scrollerKey}
					data-flx="guild.guild-tabs.guild-roles-tab.role-editor.right-scroller"
				>
					{isMobile && (
						<div
							className={styles.mobileBackRow}
							data-flx="guild.guild-tabs.guild-roles-tab.role-editor.mobile-back-row"
						>
							<Button
								variant="secondary"
								small={true}
								leftIcon={
									<ArrowLeftIcon
										size={remFromPx(16)}
										data-flx="guild.guild-tabs.guild-roles-tab.role-editor.back-icon"
									/>
								}
								onClick={onMobileBack}
								data-flx="guild.guild-tabs.guild-roles-tab.role-editor.button.mobile-back"
							>
								{i18n._(M.BACK_TO_ROLES)}
							</Button>
						</div>
					)}
					<div className={styles.editorHeader} data-flx="guild.guild-tabs.guild-roles-tab.role-editor.editor-header">
						<div
							className={styles.sectionHeader}
							data-flx="guild.guild-tabs.guild-roles-tab.role-editor.section-header"
						>
							<div
								className={styles.editorTitleRow}
								data-flx="guild.guild-tabs.guild-roles-tab.role-editor.editor-title-row"
							>
								<span
									className={styles.roleLeading}
									data-flx="guild.guild-tabs.guild-roles-tab.role-editor.role-leading"
								>
									{role.isEveryone ? (
										<UsersThreeIcon
											weight="fill"
											className={styles.defaultEntryIcon}
											aria-hidden={true}
											data-flx="guild.guild-tabs.guild-roles-tab.role-editor.everyone-icon"
										/>
									) : (
										<span
											className={styles.roleDot}
											style={{backgroundColor: getRoleSwatchColor(roleWithUpdates)}}
											aria-hidden={true}
											data-flx="guild.guild-tabs.guild-roles-tab.role-editor.role-dot"
										/>
									)}
								</span>
								<h2
									ref={headingRef}
									tabIndex={-1}
									className={styles.sectionTitle}
									data-flx="guild.guild-tabs.guild-roles-tab.role-editor.section-title"
								>
									{title}
								</h2>
							</div>
							{meta != null && (
								<p className={styles.subtleText} data-flx="guild.guild-tabs.guild-roles-tab.role-editor.subtle-text">
									{meta}
								</p>
							)}
						</div>
						<Button
							className={styles.editorMoreActions}
							variant="ghost"
							small={true}
							square={true}
							icon={
								<DotsThreeIcon
									size={remFromPx(18)}
									weight="bold"
									data-flx="guild.guild-tabs.guild-roles-tab.role-editor.dots-three-icon"
								/>
							}
							aria-label={i18n._(M.MORE_ACTIONS_FOR, {role: role.isEveryone ? '@everyone' : title})}
							aria-haspopup="menu"
							onClick={(event: React.MouseEvent<HTMLButtonElement>) => onOpenActions(event)}
							data-flx="guild.guild-tabs.guild-roles-tab.role-editor.button.open-actions"
						/>
					</div>
					{notices.length > 0 && (
						<div className={styles.notices} data-flx="guild.guild-tabs.guild-roles-tab.role-editor.notices">
							{notices}
						</div>
					)}
					{!role.isEveryone && (
						<Tabs
							tabs={[
								{key: 'display', label: i18n._(M.TAB_DISPLAY)},
								{key: 'permissions', label: i18n._(M.TAB_PERMISSIONS)},
								{key: 'members', label: i18n._(M.TAB_MEMBERS)},
							]}
							activeTab={activeTab}
							onTabChange={onTabChange}
							idPrefix={idPrefix}
							data-flx="guild.guild-tabs.guild-roles-tab.role-editor.tabs"
						/>
					)}
					<div
						className={styles.tabPanel}
						data-flx="guild.guild-tabs.guild-roles-tab.role-editor.tab-panel"
						{...(role.isEveryone
							? {}
							: {
									role: 'tabpanel',
									id: tabPanelElementId(idPrefix, activeTab),
									'aria-labelledby': tabElementId(idPrefix, activeTab),
								})}
					>
						{activeTab === 'display' && (
							<RoleDisplayPanel
								guild={guild}
								role={role}
								roleWithUpdates={roleWithUpdates}
								editable={editable}
								nameFocusPending={nameFocusPending}
								onNameFocused={onNameFocused}
								onRoleUpdate={onRoleUpdate}
								data-flx="guild.guild-tabs.guild-roles-tab.role-editor.role-display-panel"
							/>
						)}
						{activeTab === 'permissions' && (
							<RolePermissionsPanel
								guild={guild}
								role={role}
								roleWithUpdates={roleWithUpdates}
								actor={actor}
								editable={editable}
								pendingPermissions={pendingPermissions}
								onRoleUpdate={onRoleUpdate}
								data-flx="guild.guild-tabs.guild-roles-tab.role-editor.role-permissions-panel"
							/>
						)}
						{activeTab === 'members' && (
							<RoleMembersPanel
								guild={guild}
								role={roleWithUpdates}
								editable={editable && !role.managed}
								actor={actor}
								removalLoss={removalLoss}
								localMembership={localMembership}
								data-flx="guild.guild-tabs.guild-roles-tab.role-editor.role-members-panel"
							/>
						)}
					</div>
				</div>
			</div>
			{isMobile && (
				<span
					className={styles.srOnly}
					role="status"
					aria-live="polite"
					data-flx="guild.guild-tabs.guild-roles-tab.role-editor.status"
				>
					{announcement}
				</span>
			)}
		</div>
	);
});
