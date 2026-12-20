// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	ClearableSearchInput,
	matchesSearchQuery,
} from '@app/features/app/components/dialogs/shared/ClearableSearchInput';
import {Endpoints} from '@app/features/app/constants/Endpoints';
import type {SearchableGuildMember} from '@app/features/channel/components/guild_members_page/GuildMembersPageShared';
import {searchGuildMembers} from '@app/features/channel/components/guild_members_page/SearchApi';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildRolesTabRedesign.module.css';
import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import type {RoleEditorActor} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleRules';
import type {Guild} from '@app/features/guild/models/Guild';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import RoleMemberCounts from '@app/features/guild/state/RoleMemberCounts';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {http} from '@app/features/platform/transport/RestTransport';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import {Checkbox} from '@app/features/ui/checkbox/Checkbox';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import {InfoAlert} from '@app/features/ui/info_alert/InfoAlert';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import {formatUserTag} from '@app/features/user/utils/UserTagUtils';
import {extractErrorMessage} from '@app/lib/forms';
import {useLingui} from '@lingui/react/macro';
import {UserPlusIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useCallback, useEffect, useRef, useState} from 'react';

const LOCAL_MEMBERSHIP_MS = 30_000;

export interface LocalMembership {
	readonly member: boolean;
	readonly at: number;
	readonly entry?: MemberEntry;
}
const PAGE_SIZE = 50;
const SEARCH_DEBOUNCE_MS = 250;

interface MemberEntry {
	readonly id: string;
	readonly label: string;
	readonly user: User;
	readonly tag: string;
}

function toUser(member: SearchableGuildMember): User {
	return (
		Users.getUser(member.user_id) ??
		new User({
			id: member.user_id,
			username: member.username,
			discriminator: member.discriminator,
			global_name: member.global_name,
			avatar: null,
			avatar_color: null,
			flags: 0,
			bot: member.is_bot,
		})
	);
}

function toEntry(member: SearchableGuildMember): MemberEntry {
	const user = toUser(member);
	const name = member.nickname || member.global_name || member.username;
	return {
		id: member.user_id,
		label: name,
		user,
		tag: formatUserTag({username: member.username, discriminator: member.discriminator, bot: member.is_bot}),
	};
}

function useDebounced<T>(value: T, delay: number): T {
	const [debounced, setDebounced] = useState(value);
	useEffect(() => {
		const timer = window.setTimeout(() => setDebounced(value), delay);
		return () => window.clearTimeout(timer);
	}, [value, delay]);
	return debounced;
}

interface RoleMembersPanelProps {
	readonly guild: Guild;
	readonly role: GuildRole;
	readonly editable: boolean;
	readonly actor: RoleEditorActor | null;
	readonly removalLoss: (roleId: string) => bigint;
	readonly localMembership: Map<string, LocalMembership>;
}

export const RoleMembersPanel = observer(function RoleMembersPanel({
	guild,
	role,
	editable,
	actor,
	removalLoss,
	localMembership,
}: RoleMembersPanelProps) {
	const {i18n} = useLingui();
	const [query, setQuery] = useState('');
	const debouncedQuery = useDebounced(query.trim(), SEARCH_DEBOUNCE_MS);
	const [members, setMembers] = useState<ReadonlyArray<MemberEntry>>([]);
	const [total, setTotal] = useState(0);
	const [status, setStatus] = useState<'loading' | 'ready' | 'error'>('loading');
	const [adding, setAdding] = useState(false);
	const [addQuery, setAddQuery] = useState('');
	const debouncedAddQuery = useDebounced(addQuery.trim(), SEARCH_DEBOUNCE_MS);
	const [candidates, setCandidates] = useState<ReadonlyArray<MemberEntry>>([]);
	const [candidatesQuery, setCandidatesQuery] = useState<string | null>(null);
	const [added, setAdded] = useState<ReadonlySet<string>>(new Set());
	const requestRef = useRef(0);
	const listRef = useRef<HTMLUListElement>(null);
	const searchRef = useRef<HTMLInputElement>(null);
	const addButtonRef = useRef<HTMLButtonElement>(null);
	const pendingIds = useRef(new Set<string>());
	const [confirmingId, setConfirmingId] = useState<string | null>(null);
	const confirmRef = useRef<HTMLButtonElement>(null);
	const selfRemovalBlocked = actor != null && removalLoss(role.id) !== 0n;

	const freshLocal = useCallback(
		(userId: string): LocalMembership | undefined => {
			const local = localMembership.get(userId);
			if (!local) return undefined;
			if (Date.now() - local.at > LOCAL_MEMBERSHIP_MS) {
				localMembership.delete(userId);
				return undefined;
			}
			return local;
		},
		[localMembership],
	);
	const localMember = useCallback((userId: string) => freshLocal(userId)?.member, [freshLocal]);
	const load = useCallback(async () => {
		const token = ++requestRef.current;
		setStatus('loading');
		try {
			const response = await searchGuildMembers(guild.id, {
				role_ids: [role.id],
				limit: PAGE_SIZE,
				sort_by: 'joinedAt',
				sort_order: 'desc',
				...(debouncedQuery !== '' ? {query: debouncedQuery} : {}),
			});
			if (token !== requestRef.current) return;
			const entries = response.members.map(toEntry);
			const visible = entries.filter((entry) => localMember(entry.id) !== false);
			const present = new Set(visible.map((entry) => entry.id));
			const injected = [...localMembership.keys()]
				.map((userId) => freshLocal(userId))
				.filter(
					(local): local is LocalMembership & {entry: MemberEntry} => local?.member === true && local.entry != null,
				)
				.map((local) => local.entry)
				.filter(
					(entry) =>
						!present.has(entry.id) &&
						(debouncedQuery === '' || matchesSearchQuery(debouncedQuery, entry.label, entry.tag)),
				);
			setMembers([...injected, ...visible]);
			const complete = entries.length >= response.total_result_count;
			setTotal(
				complete
					? visible.length + injected.length
					: Math.max(visible.length + injected.length, response.total_result_count - (entries.length - visible.length)),
			);
			setStatus('ready');
		} catch {
			if (token === requestRef.current) setStatus('error');
		}
	}, [guild.id, role.id, debouncedQuery, localMember, freshLocal, localMembership]);

	const loadRef = useRef(load);
	loadRef.current = load;

	useEffect(() => {
		void load();
	}, [load]);

	const addedRef = useRef(added);
	addedRef.current = added;

	useEffect(() => {
		if (!adding) return;
		let cancelled = false;
		searchGuildMembers(guild.id, {
			limit: 25,
			sort_by: 'joinedAt',
			sort_order: 'desc',
			...(debouncedAddQuery !== '' ? {query: debouncedAddQuery} : {}),
		})
			.then((response) => {
				if (cancelled) return;
				setCandidatesQuery(debouncedAddQuery);
				setCandidates(
					response.members
						.filter((member) => {
							if (addedRef.current.has(member.user_id)) return true;
							const local = localMember(member.user_id);
							return local === undefined ? !member.role_ids.includes(role.id) : !local;
						})
						.map(toEntry),
				);
			})
			.catch(() => {
				if (cancelled) return;
				setCandidatesQuery(debouncedAddQuery);
				setCandidates([]);
			});
		return () => {
			cancelled = true;
		};
	}, [adding, debouncedAddQuery, guild.id, role.id, localMember]);

	const changeRole = async (userId: string, add: boolean, entry?: MemberEntry): Promise<boolean> => {
		const endpoint = Endpoints.GUILD_MEMBER_ROLE(guild.id, userId, role.id);
		try {
			if (add) await http.put(endpoint);
			else await http.delete(endpoint);
			RoleMemberCounts.adjust(guild.id, role.id, add ? 1 : -1, RoleMemberCounts.reserve());
			localMembership.set(userId, {member: add, at: Date.now(), entry: add ? entry : undefined});
			RoleMemberCounts.invalidate(guild.id);
			return true;
		} catch (error) {
			ToastCommands.error(extractErrorMessage(i18n, error) || i18n._(M.MEMBER_CHANGE_FAILED));
			return false;
		}
	};

	useEffect(() => {
		if (confirmingId != null) confirmRef.current?.focus();
	}, [confirmingId]);

	const cancelRemove = (userId: string) => {
		setConfirmingId(null);
		window.requestAnimationFrame(() =>
			listRef.current?.querySelector<HTMLButtonElement>(`[data-member-id="${CSS.escape(userId)}"]`)?.focus(),
		);
	};

	const removeMember = async (entry: MemberEntry) => {
		const index = members.findIndex((member) => member.id === entry.id);
		const neighbour = members[index + 1] ?? members[index - 1] ?? null;
		const neighbourButton =
			neighbour != null
				? listRef.current?.querySelector<HTMLButtonElement>(`[data-member-id="${CSS.escape(neighbour.id)}"]`)
				: null;
		if (neighbourButton) neighbourButton.focus();
		else searchRef.current?.focus();
		setMembers((current) => current.filter((member) => member.id !== entry.id));
		setTotal((current) => Math.max(0, current - 1));
		const previous = localMembership.get(entry.id);
		localMembership.set(entry.id, {member: false, at: Date.now()});
		if (!(await changeRole(entry.id, false))) {
			if (previous) localMembership.set(entry.id, previous);
			else localMembership.delete(entry.id);
			void loadRef.current();
		}
	};

	const candidateLocked = (entry: MemberEntry) =>
		entry.id === actor?.userId && added.has(entry.id) && removalLoss(role.id) !== 0n;

	const toggleCandidate = async (entry: MemberEntry) => {
		if (!editable || pendingIds.current.has(entry.id) || candidateLocked(entry)) return;
		pendingIds.current.add(entry.id);
		const has = added.has(entry.id);
		const update = (adding: boolean) =>
			setAdded((current) => {
				const next = new Set(current);
				if (adding) next.add(entry.id);
				else next.delete(entry.id);
				return next;
			});
		update(!has);
		const previous = localMembership.get(entry.id);
		localMembership.set(entry.id, {member: !has, at: Date.now(), entry: !has ? entry : undefined});
		if (!(await changeRole(entry.id, !has, entry))) {
			update(has);
			if (previous) localMembership.set(entry.id, previous);
			else localMembership.delete(entry.id);
			void loadRef.current();
		}
		pendingIds.current.delete(entry.id);
	};

	const finishAdding = () => {
		window.requestAnimationFrame(() => (addButtonRef.current ?? searchRef.current)?.focus());
		setAdding(false);
		setAddQuery('');
		setAdded(new Set());
		setCandidates([]);
		setCandidatesQuery(null);
		void load();
	};

	const renderAvatar = (user: User) => (
		<Avatar
			user={user}
			size={32}
			guildId={guild.id}
			data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.render-avatar.avatar"
		/>
	);
	const renderText = (entry: MemberEntry, tag: string) => (
		<span
			className={styles.memberText}
			data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.render-text.member-text"
		>
			<span
				className={styles.memberName}
				data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.render-text.member-name"
			>
				{entry.label}
			</span>
			<span
				className={styles.memberTag}
				data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.render-text.member-tag"
			>
				{tag}
			</span>
		</span>
	);
	const addResultsPending = candidatesQuery !== addQuery.trim();

	return (
		<div className={styles.panel} data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.panel">
			{role.managed && (
				<InfoAlert data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.info-alert">
					{i18n._(M.MANAGED_MEMBERS_NOTICE)}
				</InfoAlert>
			)}
			{!adding && (
				<div
					className={styles.permSearchRow}
					data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.perm-search-row"
				>
					<ClearableSearchInput
						ref={searchRef}
						value={query}
						onChange={setQuery}
						placeholder={i18n._(M.SEARCH_MEMBERS)}
						className={styles.permSearchInput}
						data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.perm-search-input.set-query"
					/>
					{editable && (
						<Button
							ref={addButtonRef}
							variant="secondary"
							leftIcon={
								<UserPlusIcon
									size={remFromPx(16)}
									weight="fill"
									data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.user-plus-icon"
								/>
							}
							onClick={() => setAdding(true)}
							data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.button.set-adding"
						>
							{i18n._(M.ADD_MEMBERS)}
						</Button>
					)}
				</div>
			)}
			{adding && (
				<div className={styles.addMembers} data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.add-members">
					<div
						className={styles.permSearchRow}
						data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.perm-search-row--2"
					>
						<ClearableSearchInput
							value={addQuery}
							onChange={setAddQuery}
							placeholder={i18n._(M.SEARCH_PEOPLE_TO_ADD)}
							className={styles.permSearchInput}
							autoFocus={!MobileLayout.enabled}
							onKeyDown={(event) => {
								if (event.key === 'Escape' && addQuery === '') {
									event.preventDefault();
									finishAdding();
								}
							}}
							data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.perm-search-input.set-add-query"
						/>
						<Button
							variant="secondary"
							onClick={finishAdding}
							data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.button.finish-adding"
						>
							{i18n._(M.DONE)}
						</Button>
					</div>
					<ul
						className={styles.memberList}
						aria-label={i18n._(M.ADD_MEMBERS_LIST)}
						data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.member-list"
					>
						{candidates.map((entry) => {
							const locked = candidateLocked(entry);
							return (
								<li
									key={entry.id}
									className={styles.memberRow}
									data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.member-row"
								>
									<Checkbox
										checked={added.has(entry.id)}
										disabled={locked || !editable}
										onChange={() => void toggleCandidate(entry)}
										className={styles.memberCheckbox}
										data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.member-checkbox"
									>
										<span
											className={styles.memberCheckboxLabel}
											data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.member-checkbox-label"
										>
											{renderAvatar(entry.user)}
											{renderText(entry, locked ? i18n._(M.REMOVAL_WOULD_REMOVE_OWN) : entry.tag)}
										</span>
									</Checkbox>
								</li>
							);
						})}
					</ul>
					{candidates.length === 0 && !addResultsPending && (
						<p className={styles.emptyState} data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.empty-state">
							{i18n._(M.NO_MEMBERS_MATCH)}
						</p>
					)}
					<span
						className={styles.srOnly}
						role="status"
						aria-live="polite"
						data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.sr-only"
					>
						{addQuery.trim() === '' || addResultsPending ? '' : i18n._(M.MEMBER_RESULTS, {count: candidates.length})}
					</span>
				</div>
			)}
			<span
				className={styles.srOnly}
				role="status"
				aria-live="polite"
				data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.sr-only--2"
			>
				{status === 'ready' && debouncedQuery !== '' ? i18n._(M.MEMBER_RESULTS, {count: total}) : ''}
			</span>
			{!adding && status === 'error' && (
				<WarningAlert
					actions={
						<Button
							variant="secondary"
							small={true}
							onClick={() => void load()}
							data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.button"
						>
							{i18n._(M.TRY_AGAIN)}
						</Button>
					}
					data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.warning-alert"
				>
					{i18n._(M.MEMBERS_LOAD_FAILED)}
				</WarningAlert>
			)}
			{!adding && status === 'ready' && members.length === 0 && (
				<p className={styles.emptyState} data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.empty-state--2">
					{debouncedQuery !== '' ? i18n._(M.NO_MEMBERS_MATCH) : i18n._(M.NO_MEMBERS_WITH_ROLE)}
				</p>
			)}
			{!adding && members.length > 0 && (
				<ul
					ref={listRef}
					className={styles.memberList}
					aria-label={i18n._(M.MEMBERS_WITH_ROLE_LIST, {role: role.name})}
					data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.member-list--2"
				>
					{members.map((entry) => {
						const selfBlocked = selfRemovalBlocked && entry.id === actor?.userId;
						const removeLabel = i18n._(M.REMOVE_MEMBER_FROM_ROLE, {name: entry.label, role: role.name});
						return (
							<li
								key={entry.id}
								className={styles.memberRow}
								data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.member-row--2"
							>
								{renderAvatar(entry.user)}
								{renderText(entry, selfBlocked && editable ? i18n._(M.REMOVAL_WOULD_REMOVE_OWN) : entry.tag)}
								{editable && !selfBlocked && confirmingId === entry.id && (
									<div
										role="group"
										aria-label={removeLabel}
										className={styles.memberConfirm}
										onKeyDown={(event) => {
											if (event.key !== 'Escape') return;
											event.preventDefault();
											event.stopPropagation();
											cancelRemove(entry.id);
										}}
										data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.member-confirm"
									>
										<Button
											ref={confirmRef}
											variant="danger"
											small={true}
											onClick={() => {
												setConfirmingId(null);
												void removeMember(entry);
											}}
											data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.button.confirm-remove"
										>
											{i18n._(M.CONFIRM_REMOVE_MEMBER)}
										</Button>
										<Button
											variant="secondary"
											small={true}
											onClick={() => cancelRemove(entry.id)}
											data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.button.cancel-remove"
										>
											{i18n._(CANCEL_DESCRIPTOR)}
										</Button>
									</div>
								)}
								{editable && !selfBlocked && confirmingId !== entry.id && (
									<Tooltip text={removeLabel} data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.tooltip">
										<Button
											variant="ghost"
											small={true}
											square={true}
											icon={
												<XIcon
													size={remFromPx(16)}
													weight="bold"
													data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.x-icon"
												/>
											}
											aria-label={removeLabel}
											data-member-id={entry.id}
											onClick={() => setConfirmingId(entry.id)}
											data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.button--2"
										/>
									</Tooltip>
								)}
							</li>
						);
					})}
				</ul>
			)}
			{!adding && members.length > 0 && total > members.length && (
				<p className={styles.subtleText} data-flx="guild.guild-tabs.guild-roles-tab.role-members-panel.subtle-text">
					{i18n._(M.MEMBERS_SHOWING, {shown: members.length, total})}
				</p>
			)}
		</div>
	);
});
