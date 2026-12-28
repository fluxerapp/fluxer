// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	ClearableSearchInput,
	matchesSearchQuery,
} from '@app/features/app/components/dialogs/shared/ClearableSearchInput';
import {PermissionRoleCategory} from '@app/features/app/components/dialogs/shared/PermissionComponentsRedesign';
import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import {LayoutToggleButtonsRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/LayoutToggleButtonsRedesign';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {
	getRolePermissionBlock,
	type RoleEditorActor,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleRules';
import {SelfAssignableRoleNotices} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/SelfAssignableRoleNotices';
import type {RoleUpdate} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import {isRoleSelfAssignable} from '@app/features/guild/utils/SelfAssignableRoles';
import {withScopedPermissionDescriptions} from '@app/features/permissions/utils/PermissionDescriptionOverrides';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import ThreadGuilds from '@app/features/threads/state/ThreadGuilds';
import {Button} from '@app/features/ui/button/Button';
import {InfoAlert} from '@app/features/ui/info_alert/InfoAlert';
import {SegmentedTabs} from '@app/features/ui/segmented_tabs/SegmentedTabs';
import {isSoundboardGuildActive} from '@app/features/voice/state/SoundboardSwitch';
import StageChannels from '@app/features/voice/state/StageChannels';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {getSelfAssignableDangerousPermissions} from '@fluxer/constants/src/SelfAssignableRoleRules';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useMemo, useRef, useState} from 'react';

type PermissionFilter = 'all' | 'on';

interface RolePermissionsPanelProps {
	readonly guild: Guild;
	readonly role: GuildRole;
	readonly roleWithUpdates: GuildRole;
	readonly actor: RoleEditorActor;
	readonly editable: boolean;
	readonly pendingPermissions: (roleId: string) => bigint;
	readonly onRoleUpdate: (roleId: string, updates: Partial<RoleUpdate>) => void;
}

export const RolePermissionsPanel = observer(function RolePermissionsPanel({
	guild,
	role,
	roleWithUpdates,
	actor,
	editable: canEditRole,
	pendingPermissions,
	onRoleUpdate,
}: RolePermissionsPanelProps) {
	const {i18n} = useLingui();
	const [query, setQuery] = useState('');
	const searchRef = useRef<HTMLInputElement>(null);
	const beyondActor = actor.isOwner ? 0n : role.permissions & ~actor.permissions;
	const editable = canEditRole && beyondActor === 0n;
	const [filter, setFilter] = useState<PermissionFilter>('all');
	const [onSnapshot, setOnSnapshot] = useState<bigint>(0n);
	const threads = ThreadGuilds.isActive(guild.id);
	const stages = StageChannels.isGuildEnabled(guild.id);
	const soundboard = isSoundboardGuildActive(guild.id);
	const specs = useMemo(
		() =>
			withScopedPermissionDescriptions(
				i18n,
				PermissionUtils.generatePermissionSpec(i18n, {threads, stages, soundboard}),
				'community',
			),
		[i18n.locale, threads, stages, soundboard],
	);
	const current = roleWithUpdates.permissions;
	const searching = query.trim() !== '';
	const changeFilter = (next: PermissionFilter) => {
		if (next === 'on') setOnSnapshot(current);
		setFilter(next);
	};
	const changeQuery = (next: string) => {
		if (filter === 'on') setOnSnapshot(current);
		setQuery(next);
	};
	const isOn = (flag: bigint) => (current & flag) === flag;
	const selfAssignable = isRoleSelfAssignable(guild, role.id);
	const visibleSpecs = useMemo(
		() =>
			specs
				.map((spec) => ({
					...spec,
					permissions: spec.permissions.filter(
						(permission) =>
							matchesSearchQuery(query, permission.title, permission.description) &&
							(filter === 'all' || (onSnapshot & permission.flag) === permission.flag),
					),
				}))
				.filter((spec) => spec.permissions.length > 0),
		[specs, query, filter, onSnapshot],
	);
	const visibleCount = visibleSpecs.reduce((total, spec) => total + spec.permissions.length, 0);
	const blockFor = (flag: bigint) =>
		editable ? getRolePermissionBlock(guild, actor, role, flag, pendingPermissions) : null;
	const allFlags = specs.flatMap((spec) => spec.permissions.map((permission) => permission.flag));
	const beyondNames = allFlags
		.filter((flag) => (beyondActor & flag) === flag)
		.map((flag) => PermissionUtils.formatPermissionLabel(i18n, flag));
	const clearable = allFlags.reduce((bits, flag) => (isOn(flag) && blockFor(flag) == null ? bits | flag : bits), 0n);
	const toggle = (flag: bigint) => onRoleUpdate(role.id, {permissions: isOn(flag) ? current & ~flag : current | flag});
	const highestRoleName = actor.highestRole?.name ?? null;
	const canClear = editable && clearable !== 0n && !searching && filter === 'all';
	const extraFor = (flag: bigint, on: boolean) => {
		const notes: Array<React.ReactNode> = [];
		const block = blockFor(flag);
		if (block === 'MISSING_PERMISSION') {
			notes.push(
				<SettingNote
					key="reason"
					tone="reason"
					data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.extra-for.setting-note"
				>
					{i18n._(M.REASON_MISSING_PERMISSION)}
				</SettingNote>,
			);
		} else if (block === 'WOULD_REMOVE_OWN') {
			notes.push(
				<SettingNote
					key="reason"
					tone="reason"
					data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.extra-for.setting-note--2"
				>
					{i18n._(M.REASON_WOULD_REMOVE_OWN)}
				</SettingNote>,
			);
		}
		const savedOn = (role.permissions & flag) === flag;
		if (editable && on && !savedOn && getSelfAssignableDangerousPermissions(flag) !== 0n) {
			notes.push(
				<SettingNote
					key="warning"
					tone="warning"
					data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.extra-for.setting-note--3"
				>
					{i18n._(selfAssignable ? M.SELF_ASSIGNABLE_GRANT : M.SENSITIVE_PERMISSION)}
				</SettingNote>,
			);
		}
		return notes.length > 0 ? notes : null;
	};
	return (
		<div className={styles.panel} data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.panel">
			<SelfAssignableRoleNotices
				guild={guild}
				role={role}
				roleWithUpdates={roleWithUpdates}
				data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.self-assignable-role-notices"
			/>
			{canEditRole && beyondActor !== 0n && (
				<InfoAlert data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.info-alert">
					{beyondNames.length > 0
						? i18n._(M.ROLE_HAS_PERMISSIONS_YOU_LACK, {
								permissions: new Intl.ListFormat(i18n.locale, {style: 'long', type: 'conjunction'}).format(beyondNames),
							})
						: i18n._(M.ROLE_HAS_UNLISTED_PERMISSIONS_YOU_LACK)}
				</InfoAlert>
			)}
			{isOn(Permissions.ADMINISTRATOR) && editable && (
				<InfoAlert data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.info-alert--2">
					{i18n._(M.ADMINISTRATOR_NOTICE)}
				</InfoAlert>
			)}
			{editable && !actor.isOwner && highestRoleName != null && (
				<p className={styles.subtleText} data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.subtle-text">
					{i18n._(M.YOUR_HIGHEST_ROLE_NOTICE, {role: highestRoleName})}
				</p>
			)}
			<div
				className={styles.permSearchRow}
				data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.perm-search-row"
			>
				<ClearableSearchInput
					ref={searchRef}
					value={query}
					onChange={changeQuery}
					placeholder={i18n._(M.SEARCH_PERMISSIONS)}
					className={styles.permSearchInput}
					data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.perm-search-input.change-query"
				/>
				<LayoutToggleButtonsRedesign data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.layout-toggle-buttons" />
			</div>
			<div
				className={styles.permFilterRow}
				data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.perm-filter-row"
			>
				<SegmentedTabs
					tabs={[
						{id: 'all', label: i18n._(M.FILTER_ALL)},
						{id: 'on', label: i18n._(M.FILTER_ON)},
					]}
					selectedTab={filter}
					onTabChange={changeFilter}
					ariaLabel={i18n._(M.PERMISSION_FILTER)}
					semantics="radio"
					className={styles.permFilter}
					data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.perm-filter"
				/>
				{canClear && (
					<Button
						variant="secondary"
						onClick={() => {
							onRoleUpdate(role.id, {permissions: current & ~clearable});
							searchRef.current?.focus();
						}}
						data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.button.role-update"
					>
						{i18n._(M.CLEAR_PERMISSIONS)}
					</Button>
				)}
			</div>
			<span
				className={styles.srOnly}
				role="status"
				aria-live="polite"
				data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.sr-only"
			>
				{searching ? i18n._(M.PERMISSION_RESULTS, {count: visibleCount}) : ''}
			</span>
			{visibleSpecs.length === 0 ? (
				<p className={styles.emptyState} data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.empty-state">
					{filter === 'on' && !searching ? i18n._(M.NO_PERMISSIONS_ON) : i18n._(M.NO_PERMISSIONS_MATCH)}
				</p>
			) : (
				<div
					className={styles.permCategories}
					data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.perm-categories"
				>
					{visibleSpecs.map((spec, index) => {
						const full = specs.find((candidate) => candidate.title === spec.title);
						const onCount = full?.permissions.filter((permission) => isOn(permission.flag)).length ?? 0;
						return (
							<PermissionRoleCategory
								key={spec.title}
								spec={spec}
								rolePermissions={current}
								onPermissionToggle={toggle}
								disabled={!editable}
								isPermissionDisabled={(flag) => blockFor(flag) != null}
								getPermissionExtra={extraFor}
								meta={
									!searching && filter === 'all'
										? i18n._(M.GROUP_COUNT, {on: onCount, total: full?.permissions.length ?? 0})
										: undefined
								}
								isFirst={index === 0}
								data-flx="guild.guild-tabs.guild-roles-tab.role-permissions-panel.permission-role-category"
							/>
						);
					})}
				</div>
			)}
		</div>
	);
});
