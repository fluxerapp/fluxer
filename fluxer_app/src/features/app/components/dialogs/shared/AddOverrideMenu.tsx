// SPDX-License-Identifier: AGPL-3.0-or-later

import AppI18n from '@app/app/I18n';
import {
	getOverrideMemberLabel,
	parseOverrideMemberQuery,
	selectOverrideMembers,
} from '@app/features/app/components/dialogs/shared/AddOverrideMemberSearch';
import {getRoleSwatchColor} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import Guilds from '@app/features/guild/state/Guilds';
import {MEMBERS_DESCRIPTOR, ROLES_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import GuildMembers from '@app/features/member/state/GuildMembers';
import MemberSearch, {type SearchContext} from '@app/features/member/state/MemberSearch';
import {MenuGroup, MenuGroupLabel, MenuItem} from '@app/features/ui/action_menu/ContextMenu';
import itemStyles from '@app/features/ui/action_menu/items/MenuItems.module.css';
import {MENU_SEARCH_MIN_ITEMS, useMenuSearchQuery} from '@app/features/ui/action_menu/MenuSearch';
import {openRoleContextMenu} from '@app/features/ui/action_menu/RoleContextMenu';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useMemo, useRef, useState} from 'react';

const SEARCH_ROLES_OR_MEMBERS_DESCRIPTOR = msg({
	message: 'Search roles or members',
	comment: 'Short label in the menu that adds a role or member override to a channel.',
});

interface AddOverrideMenuProps {
	readonly guildId: string;
	readonly title: string;
	readonly existingOverwriteIds: ReadonlySet<string>;
	readonly onSelect: (id: string, type: 0 | 1) => void;
}

const MEMBERS_LIMIT = 10;
const WORKER_RESULT_LIMIT = 25;
const SERVER_DEBOUNCE_MS = 300;

function useAddOverrideOptions(guildId: string, existingOverwriteIds: ReadonlySet<string>, searchQuery: string) {
	const guild = Guilds.getGuild(guildId);
	const [serverMemberIds, setServerMemberIds] = useState<Array<string>>([]);
	const searchContextRef = useRef<SearchContext | null>(null);
	const debounceTimerRef = useRef<NodeJS.Timeout | null>(null);
	useEffect(() => {
		const context = MemberSearch.getSearchContext((results) => {
			setServerMemberIds(results.map((result) => result.id));
		}, WORKER_RESULT_LIMIT);
		searchContextRef.current = context;
		return () => {
			context.destroy();
			searchContextRef.current = null;
			if (debounceTimerRef.current) {
				clearTimeout(debounceTimerRef.current);
				debounceTimerRef.current = null;
			}
		};
	}, []);
	useEffect(() => {
		const queryForServer = parseOverrideMemberQuery(searchQuery.trim()).usernameQuery.trim();
		if (debounceTimerRef.current) {
			clearTimeout(debounceTimerRef.current);
			debounceTimerRef.current = null;
		}
		const context = searchContextRef.current;
		if (queryForServer.length === 0) {
			context?.cancelSearch();
			setServerMemberIds([]);
			return;
		}
		context?.beginSearch(queryForServer, {guild: guildId});
		if (GuildMembers.isGuildFullyLoaded(guildId)) return;
		debounceTimerRef.current = setTimeout(() => {
			debounceTimerRef.current = null;
			void MemberSearch.fetchMembersInBackground(queryForServer, [guildId], guildId);
		}, SERVER_DEBOUNCE_MS);
	}, [searchQuery, guildId]);
	const roles = useMemo(() => {
		if (!guild) return [];
		return Object.values(guild.roles)
			.filter((role) => !existingOverwriteIds.has(role.id))
			.sort((a, b) => b.position - a.position);
	}, [guild, existingOverwriteIds]);
	const members = useMemo(() => {
		if (!guild) return [];
		return selectOverrideMembers({
			cachedMembers: GuildMembers.getMembers(guildId),
			workerMemberIds: serverMemberIds,
			resolveMember: (userId) => GuildMembers.getMember(guildId, userId),
			excludedIds: existingOverwriteIds,
			guildId,
			query: searchQuery,
			limit: MEMBERS_LIMIT,
		});
	}, [guild, guildId, existingOverwriteIds, searchQuery, serverMemberIds]);
	return {roles, members};
}

const AddOverrideMenu: React.FC<Omit<AddOverrideMenuProps, 'title'>> = observer(function AddOverrideMenu({
	guildId,
	existingOverwriteIds,
	onSelect,
}) {
	const {i18n} = useLingui();
	const {roles, members} = useAddOverrideOptions(guildId, existingOverwriteIds, useMenuSearchQuery());
	return (
		<>
			<span className={itemStyles.pickerWidth} aria-hidden={true} data-flx="app.add-override-menu.width" />
			{roles.length > 0 && (
				<MenuGroup data-flx="app.add-override-menu.roles">
					<MenuGroupLabel data-flx="app.add-override-menu.roles-label">{i18n._(ROLES_DESCRIPTOR)}</MenuGroupLabel>
					{roles.map((role) => (
						<MenuItem
							key={role.id}
							label={role.name}
							onSelect={() => onSelect(role.id, 0)}
							data-flx="app.add-override-menu.role"
						>
							<div
								role="group"
								className={itemStyles.roleContainer}
								onContextMenu={(event) => openRoleContextMenu(event, role.id)}
								data-flx="app.add-override-menu.role-label"
							>
								<span className={itemStyles.leadingSlot} data-flx="app.add-override-menu.role-slot">
									<span
										className={clsx(itemStyles.roleIcon, itemStyles.roleIconOutlined)}
										style={{backgroundColor: getRoleSwatchColor(role)}}
										data-flx="app.add-override-menu.role-swatch"
									/>
								</span>
								<span className={itemStyles.roleName} data-flx="app.add-override-menu.role-name">
									{role.name}
								</span>
							</div>
						</MenuItem>
					))}
				</MenuGroup>
			)}
			{members.length > 0 && (
				<MenuGroup data-flx="app.add-override-menu.members">
					<MenuGroupLabel data-flx="app.add-override-menu.members-label">{i18n._(MEMBERS_DESCRIPTOR)}</MenuGroupLabel>
					{members.map((member) => {
						const displayName = getOverrideMemberLabel(member, guildId);
						return (
							<MenuItem
								key={member.user.id}
								label={[displayName, member.user.username, member.user.tag, member.user.id].join(' ')}
								onSelect={() => onSelect(member.user.id, 1)}
								data-flx="app.add-override-menu.member"
							>
								<div className={itemStyles.roleContainer} data-flx="app.add-override-menu.member-label">
									<span className={itemStyles.leadingSlot} data-flx="app.add-override-menu.member-slot">
										<Avatar
											user={member.user}
											size={16}
											guildId={guildId}
											data-flx="app.add-override-menu.member-avatar"
										/>
									</span>
									<span className={itemStyles.roleName} data-flx="app.add-override-menu.member-name">
										{displayName}
									</span>
								</div>
							</MenuItem>
						);
					})}
				</MenuGroup>
			)}
		</>
	);
});

export function openAddOverrideMenu(target: HTMLElement, {title, ...props}: AddOverrideMenuProps): void {
	ContextMenuCommands.openForElement(
		target,
		() => <AddOverrideMenu {...props} data-flx="app.add-override-menu.open-add-override-menu.menu" />,
		{
			config: {
				anchorToTarget: true,
				collisionAvoidance: {side: 'flip', align: 'shift', fallbackAxisSide: 'none'},
				title,
				search: {placeholder: AppI18n._(SEARCH_ROLES_OR_MEMBERS_DESCRIPTOR), itemCount: MENU_SEARCH_MIN_ITEMS},
				returnFocusTarget: target,
			},
		},
	);
}

export const AddOverrideSheet: React.FC<AddOverrideMenuProps & {readonly onClose: () => void}> = observer(
	function AddOverrideSheet({guildId, title, existingOverwriteIds, onSelect, onClose}) {
		const {i18n} = useLingui();
		const [query, setQuery] = useState('');
		const {roles, members} = useAddOverrideOptions(guildId, existingOverwriteIds, query);
		const groups: Array<MenuGroupType> = [];
		if (roles.length > 0) {
			groups.push({
				title: i18n._(ROLES_DESCRIPTOR),
				items: roles.map((role) => ({
					label: role.name,
					icon: (
						<div
							className={clsx(itemStyles.roleIcon, itemStyles.roleIconOutlined)}
							style={{backgroundColor: getRoleSwatchColor(role)}}
							data-flx="app.add-override-menu.add-override-sheet.role-swatch"
						/>
					),
					onClick: () => {
						onClose();
						onSelect(role.id, 0);
					},
				})),
			});
		}
		if (members.length > 0) {
			groups.push({
				title: i18n._(MEMBERS_DESCRIPTOR),
				items: members.map((member) => ({
					label: getOverrideMemberLabel(member, guildId),
					subtext: member.user.tag,
					icon: (
						<Avatar
							user={member.user}
							size={16}
							guildId={guildId}
							data-flx="app.add-override-menu.add-override-sheet.member-avatar"
						/>
					),
					onClick: () => {
						onClose();
						onSelect(member.user.id, 1);
					},
				})),
			});
		}
		return (
			<MenuBottomSheet
				isOpen={true}
				onClose={onClose}
				title={title}
				groups={groups}
				searchPlaceholder={i18n._(SEARCH_ROLES_OR_MEMBERS_DESCRIPTOR)}
				onSearchQueryChange={setQuery}
				data-flx="app.add-override-menu.add-override-sheet.menu-bottom-sheet"
			/>
		);
	},
);
