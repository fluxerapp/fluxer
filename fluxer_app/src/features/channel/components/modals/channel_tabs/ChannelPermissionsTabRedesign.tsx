// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import type {PermissionState} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import * as ChannelCommands from '@app/features/channel/commands/ChannelCommands';
import styles from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign.module.css';
import * as M from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import {ChannelPermissionsSidebarRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionsSidebarRedesign';
import {MobileOverrideListViewRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/MobileOverrideListViewRedesign';
import {
	applyState,
	countBits,
	diffOverwrites,
	grantedBits,
	normaliseOverwrites,
	orderOverwritesForDisplay,
	stateOf,
} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverrideRules';
import {
	type OwnLoss,
	PermissionEditorPanelRedesign,
} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/PermissionEditorPanelRedesign';
import {SyncWithParentBannerRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/SyncWithParentBannerRedesign';
import {
	CHANNEL_PERMISSIONS_TAB_ID,
	channelPermissionsTabLogger,
	type PermissionOverwrite,
} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import {useOverrideNames} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/useOverrideNames';
import Channels from '@app/features/channel/state/Channels';
import Guilds from '@app/features/guild/state/Guilds';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import GuildMembers from '@app/features/member/state/GuildMembers';
import Permission from '@app/features/permissions/state/Permission';
import PermissionLayout from '@app/features/permissions/state/PermissionLayout';
import {withScopedPermissionDescriptions} from '@app/features/permissions/utils/PermissionDescriptionOverrides';
import * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import ThreadGuilds from '@app/features/threads/state/ThreadGuilds';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import * as UnsavedChangesCommands from '@app/features/ui/commands/UnsavedChangesCommands';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {InfoAlert} from '@app/features/ui/info_alert/InfoAlert';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import SettingsSidebar from '@app/features/ui/state/SettingsSidebar';
import Users from '@app/features/user/state/Users';
import {isSoundboardGuildActive} from '@app/features/voice/state/SoundboardSwitch';
import StageChannels from '@app/features/voice/state/StageChannels';
import {extractErrorMessage} from '@app/lib/forms';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {THREAD_PERMISSIONS, withImplicitThreadBits} from '@fluxer/constants/src/ThreadPermissionUtils';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useMemo, useRef, useState} from 'react';

function sameOverwrites(
	everyoneId: string,
	a: ReadonlyArray<PermissionOverwrite>,
	b: ReadonlyArray<PermissionOverwrite>,
) {
	return diffOverwrites(everyoneId, a, b).length === 0;
}

function stateLabel(i18n: I18n, state: PermissionState): string {
	if (state === 'ALLOW') return i18n._(M.STATE_ALLOW);
	if (state === 'DENY') return i18n._(M.STATE_DENY);
	return i18n._(M.STATE_DEFAULT);
}

function toWire(guildId: string, overwrites: ReadonlyArray<PermissionOverwrite>) {
	const retired = ThreadGuilds.isActive(guildId) ? 0n : THREAD_PERMISSIONS;
	return normaliseOverwrites(guildId, overwrites).map((overwrite) => ({
		id: overwrite.id,
		type: overwrite.type,
		allow: (overwrite.allow & ~retired).toString(),
		deny: (overwrite.deny & ~retired).toString(),
	}));
}

const ChannelPermissionsTabRedesign: React.FC<{channelId: string}> = observer(({channelId}) => {
	const {i18n} = useLingui();
	const channel = Channels.getChannel(channelId);
	const guild = Guilds.getGuild(channel?.guildId ?? '');
	const parent = channel?.parentId ? Channels.getChannel(channel.parentId) : undefined;
	const category = parent?.isGuildCategory() ? parent : null;
	const currentUser = Users.currentUser;
	const isMobile = MobileLayout.enabled;
	const overrideOwnerId = useMemo(() => `channel-permissions-${channelId}`, [channelId]);
	const [draft, setDraft] = useState<ReadonlyArray<PermissionOverwrite> | null>(null);
	const [selectedId, setSelectedId] = useState<string | null>(null);
	const [mobileShowEditor, setMobileShowEditor] = useState(false);
	const [saving, setSaving] = useState(false);
	const [saveProblem, setSaveProblem] = useState<string | null>(null);
	const [focusEditor, setFocusEditor] = useState(false);
	const [kept, setKept] = useState<{
		id: string;
		previous: PermissionOverwrite | null;
		added: PermissionOverwrite;
	} | null>(null);

	const everyoneId = guild?.id ?? '';
	const saved = useMemo<Array<PermissionOverwrite>>(() => {
		if (!channel) return [];
		return Object.entries(channel.permissionOverwrites).map(([id, overwrite]) => ({
			id,
			type: overwrite.type as 0 | 1,
			allow: overwrite.allow,
			deny: overwrite.deny,
		}));
	}, [channel]);
	const pending = draft ?? saved;
	const pendingWithEveryone = useMemo(() => {
		if (pending.some((overwrite) => overwrite.id === everyoneId)) return pending;
		return [{id: everyoneId, type: 0 as const, allow: 0n, deny: 0n}, ...pending];
	}, [pending, everyoneId]);
	const hasChanges = draft != null && !sameOverwrites(everyoneId, draft, saved);
	const categoryOverwrites = useMemo<Array<PermissionOverwrite>>(() => {
		if (!category || !guild) return [];
		return Object.entries(category.permissionOverwrites)
			.filter(([id, overwrite]) => overwrite.type !== 0 || id === guild.id || guild.roles[id] != null)
			.map(([id, overwrite]) => ({id, type: overwrite.type as 0 | 1, allow: overwrite.allow, deny: overwrite.deny}));
	}, [category, guild]);
	const namedOverwrites = useMemo(() => {
		const byId = new Map<string, PermissionOverwrite>();
		for (const overwrite of [...categoryOverwrites, ...saved, ...pendingWithEveryone])
			byId.set(overwrite.id, overwrite);
		return [...byId.values()];
	}, [categoryOverwrites, saved, pendingWithEveryone]);
	const names = useOverrideNames(guild, namedOverwrites);

	useEffect(() => {
		if (draft != null && sameOverwrites(everyoneId, draft, saved)) setDraft(null);
	}, [draft, saved, everyoneId]);

	useEffect(() => {
		if (draft == null) {
			setKept(null);
			setSaveProblem(null);
		}
	}, [draft]);

	useEffect(() => {
		if (!guild) return;
		const savedIds = new Set(saved.map((overwrite) => overwrite.id));
		setDraft((current) => {
			if (current == null) return current;
			const next = current.filter(
				(overwrite) =>
					overwrite.type !== 0 ||
					overwrite.id === guild.id ||
					guild.roles[overwrite.id] != null ||
					savedIds.has(overwrite.id),
			);
			return next.length === current.length ? current : next;
		});
	}, [guild, saved]);

	useEffect(() => {
		if (!guild) return;
		const memberIds = namedOverwrites.filter((overwrite) => overwrite.type === 1).map((overwrite) => overwrite.id);
		if (memberIds.length > 0) {
			GuildMembers.hydrateMembers(guild.id, memberIds).catch((error) =>
				channelPermissionsTabLogger.error('Failed to load override members', error),
			);
		}
	}, [guild?.id, namedOverwrites]);

	const canManageChannels = Permission.can(Permissions.MANAGE_CHANNELS, {channelId});
	const canManageRoles = Permission.can(Permissions.MANAGE_ROLES, {channelId});
	const canManage = canManageChannels && canManageRoles;
	const canEdit = canManage && !saving;
	const canEditRef = useRef(canEdit);
	canEditRef.current = canEdit;
	const isOwner = guild != null && currentUser != null && guild.isOwner(currentUser.id);

	const editorMember = guild && currentUser ? GuildMembers.getMember(guild.id, currentUser.id) : null;
	const editorChannelPermissions = useMemo(() => {
		if (!channel || !currentUser) return 0n;
		return withImplicitThreadBits(PermissionUtils.computePermissions(currentUser.id, channel.toJSON()));
	}, [channel, currentUser, guild, editorMember]);

	const missingGrants = useCallback(
		(from: ReadonlyArray<PermissionOverwrite>, to: ReadonlyArray<PermissionOverwrite>) =>
			isOwner ? 0n : grantedBits(from, to) & ~editorChannelPermissions,
		[isOwner, editorChannelPermissions],
	);

	const memberRolesKey = editorMember ? [...editorMember.roles].sort().join(',') : '';
	const lossForOverwrites = useCallback(
		(next: ReadonlyArray<PermissionOverwrite>, from: ReadonlyArray<PermissionOverwrite> = pendingWithEveryone) => {
			if (!channel || !currentUser || !guild || isOwner) return 0n;
			const toMap = (list: ReadonlyArray<PermissionOverwrite>) =>
				Object.fromEntries(list.map((overwrite) => [overwrite.id, overwrite]));
			const base = {...channel.toJSON(), permission_overwrites: []};
			const before = PermissionUtils.computePermissions(currentUser.id, base, toMap(from));
			const after = PermissionUtils.computePermissions(currentUser.id, base, toMap(next));
			return before & ~after;
		},
		[channel, currentUser, guild, isOwner, pendingWithEveryone, memberRolesKey],
	);

	const ownLoss = useCallback<OwnLoss>(
		(target, next) => {
			const rest = pendingWithEveryone.filter((overwrite) => overwrite.id !== target.id);
			return lossForOverwrites(next == null ? rest : [...rest, {...target, ...next}]);
		},
		[pendingWithEveryone, lossForOverwrites],
	);

	const setOverwrite = useCallback(
		(id: string, next: PermissionOverwrite | null) => {
			setSaveProblem(null);
			setDraft((current) => {
				const base = current ?? saved;
				const without = base.filter((overwrite) => overwrite.id !== id);
				return next == null ? without : [...without, next];
			});
		},
		[saved],
	);

	const isPrivate = pendingWithEveryone.some(
		(overwrite) => overwrite.id === everyoneId && (overwrite.deny & Permissions.VIEW_CHANNEL) !== 0n,
	);

	const addOverride = useCallback(
		(id: string, type: 0 | 1) => {
			if (!canEditRef.current) return;
			const existing = pending.find((overwrite) => overwrite.id === id);
			const base = existing ?? {id, type, allow: 0n, deny: 0n};
			setOverwrite(id, isPrivate ? {...base, ...applyState([Permissions.VIEW_CHANNEL], 'ALLOW', base)} : base);
			setSelectedId(id);
			setMobileShowEditor(true);
			setFocusEditor(true);
		},
		[pending, isPrivate, setOverwrite],
	);

	const removeBlockedReason = useCallback(
		(id: string): string | null => {
			const target = pendingWithEveryone.find((overwrite) => overwrite.id === id);
			if (!target) return null;
			if (ownLoss(target, null) !== 0n) return i18n._(M.REMOVE_WOULD_REMOVE_OWN);
			if (missingGrants([target], []) !== 0n) return i18n._(M.REMOVE_NEEDS_PERMISSIONS);
			return null;
		},
		[pendingWithEveryone, ownLoss, missingGrants, i18n],
	);

	const groups = useMemo(
		() => (guild ? orderOverwritesForDisplay(guild, pendingWithEveryone, names) : null),
		[guild, pendingWithEveryone, names],
	);

	const removeOverride = useCallback(
		(id: string) => {
			const target = pendingWithEveryone.find((overwrite) => overwrite.id === id);
			if (!groups || !canEditRef.current || id === everyoneId || !target || removeBlockedReason(id) != null) return;
			setOverwrite(id, null);
			setFocusEditor(false);
			const ordered = [groups.everyone, ...groups.roles, ...groups.members]
				.filter((overwrite): overwrite is PermissionOverwrite => overwrite != null)
				.map((overwrite) => overwrite.id);
			const index = ordered.indexOf(id);
			const next = ordered[index + 1] ?? ordered[index - 1] ?? everyoneId;
			if (isMobile) {
				setMobileShowEditor(false);
				setSelectedId(null);
			} else {
				setSelectedId((current) => (current === id ? next : current));
			}
		},
		[groups, everyoneId, pendingWithEveryone, removeBlockedReason, setOverwrite, isMobile],
	);

	const togglePrivate = useCallback(
		(next: boolean) => {
			if (!guild || !currentUser) return;
			const everyone = pendingWithEveryone.find((overwrite) => overwrite.id === everyoneId);
			if (!everyone) return;
			setSaveProblem(null);
			const nextEveryone = {
				...everyone,
				...applyState([Permissions.VIEW_CHANNEL], next ? 'DENY' : 'NEUTRAL', everyone),
			};
			if (!next) {
				const keptNow = kept != null ? pendingWithEveryone.find((overwrite) => overwrite.id === kept.id) : undefined;
				const untouched =
					kept != null && keptNow != null && keptNow.allow === kept.added.allow && keptNow.deny === kept.added.deny;
				const build = (dropKept: boolean) => [
					...pending.filter((overwrite) => overwrite.id !== everyoneId && !(dropKept && overwrite.id === kept?.id)),
					nextEveryone,
					...(dropKept && kept?.previous != null ? [kept.previous] : []),
				];
				const dropKept = untouched && lossForOverwrites(build(true)) === 0n;
				setDraft(build(dropKept));
				setKept(null);
				return;
			}
			setKept(null);
			const lost = ownLoss(everyone, nextEveryone) & Permissions.VIEW_CHANNEL;
			if (lost === 0n) {
				setOverwrite(everyoneId, nextEveryone);
				return;
			}
			const memberRoleIds = GuildMembers.getMember(guild.id, currentUser.id)?.roles ?? new Set<string>();
			const highest = Object.values(guild.roles)
				.filter((role) => memberRoleIds.has(role.id))
				.sort((a, b) => b.position - a.position || (BigInt(a.id) < BigInt(b.id) ? -1 : 1))[0];
			const keepId = highest?.id ?? currentUser.id;
			const previous = pendingWithEveryone.find((overwrite) => overwrite.id === keepId) ?? null;
			const start = previous ?? {id: keepId, type: highest ? (0 as const) : (1 as const), allow: 0n, deny: 0n};
			const added = {...start, ...applyState([Permissions.VIEW_CHANNEL], 'ALLOW', start)};
			setDraft((current) => [
				...(current ?? saved).filter((overwrite) => overwrite.id !== everyoneId && overwrite.id !== keepId),
				nextEveryone,
				added,
			]);
			setKept({id: keepId, previous, added});
		},
		[
			guild,
			currentUser,
			pending,
			pendingWithEveryone,
			everyoneId,
			ownLoss,
			lossForOverwrites,
			setOverwrite,
			saved,
			kept,
		],
	);

	const handleReset = useCallback(() => {
		setDraft(null);
		setSaveProblem(null);
	}, []);

	const handleSave = useCallback(async () => {
		if (!channel || !guild || !canManage || saving) return;
		if (lossForOverwrites(pendingWithEveryone, saved) !== 0n) {
			setSaveProblem(i18n._(M.SAVE_WOULD_REMOVE_OWN));
			return;
		}
		if (missingGrants(saved, pendingWithEveryone) !== 0n) {
			setSaveProblem(i18n._(M.SAVE_NEEDS_PERMISSIONS));
			return;
		}
		setSaveProblem(null);
		setSaving(true);
		try {
			const sent = draft;
			await ChannelCommands.updatePermissionOverwrites(channel.id, toWire(guild.id, pending));
			setDraft((current) => {
				if (current === sent) return null;
				if (current == null || sent == null) return current;
				const latestRoles = Guilds.getGuild(guild.id)?.roles ?? guild.roles;
				const onlyPruned =
					current.every((overwrite) => sent.includes(overwrite)) &&
					sent.every(
						(overwrite) => current.includes(overwrite) || (overwrite.type === 0 && latestRoles[overwrite.id] == null),
					);
				return onlyPruned ? null : current;
			});
			ToastCommands.success(i18n._(M.SAVED));
		} catch (error) {
			ToastCommands.error(extractErrorMessage(i18n, error) || i18n._(M.SAVE_FAILED));
		} finally {
			setSaving(false);
		}
	}, [
		channel,
		guild,
		canManage,
		saving,
		pending,
		pendingWithEveryone,
		saved,
		lossForOverwrites,
		missingGrants,
		draft,
		i18n,
	]);

	const leaveEditor = useCallback(() => setMobileShowEditor(false), []);

	useEffect(() => {
		if (focusEditor) setFocusEditor(false);
	}, [focusEditor]);

	const differences = useMemo(
		() => (category ? diffOverwrites(everyoneId, pending, categoryOverwrites) : []),
		[category, everyoneId, pending, categoryOverwrites],
	);
	const syncLoss = useMemo(
		() => (category ? lossForOverwrites(categoryOverwrites, saved) : 0n),
		[category, categoryOverwrites, lossForOverwrites, saved],
	);
	const syncMissing = useMemo(
		() => (category ? missingGrants(saved, categoryOverwrites) : 0n),
		[category, categoryOverwrites, missingGrants, saved],
	);
	let syncBlockedReason: string | null = null;
	if (syncLoss !== 0n) syncBlockedReason = i18n._(M.SYNC_WOULD_REMOVE_OWN);
	else if (syncMissing !== 0n) syncBlockedReason = i18n._(M.SYNC_NEEDS_PERMISSIONS);
	const syncStateRef = useRef({syncLoss, syncMissing, categoryOverwrites});
	syncStateRef.current = {syncLoss, syncMissing, categoryOverwrites};

	const syncNow = useCallback(() => {
		if (!channel || !guild || !category || !canEdit || saving || syncLoss !== 0n || syncMissing !== 0n) return;
		const categoryName = category.name ?? '';
		ModalCommands.push(
			modal(() => (
				<ConfirmModal
					title={i18n._(M.SYNC_TITLE, {category: categoryName})}
					description={i18n._(hasChanges ? M.SYNC_BODY_UNSAVED : M.SYNC_BODY, {category: categoryName})}
					primaryText={i18n._(M.SYNC_NOW)}
					secondaryText={i18n._(CANCEL_DESCRIPTOR)}
					onPrimary={async () => {
						const latest = syncStateRef.current;
						if (latest.syncLoss !== 0n || latest.syncMissing !== 0n) {
							ToastCommands.error(i18n._(latest.syncLoss !== 0n ? M.SAVE_WOULD_REMOVE_OWN : M.SAVE_NEEDS_PERMISSIONS));
							return;
						}
						try {
							await ChannelCommands.updatePermissionOverwrites(channel.id, toWire(guild.id, latest.categoryOverwrites));
							setDraft(null);
							ToastCommands.success(i18n._(M.SYNCED_TOAST, {category: categoryName}));
						} catch (error) {
							ToastCommands.error(extractErrorMessage(i18n, error) || i18n._(M.SAVE_FAILED));
						}
					}}
					data-flx="channel.channel-tabs.channel-permissions-tab.sync-now.confirm-modal"
				/>
			)),
		);
	}, [channel, guild, category, canEdit, saving, hasChanges, i18n, syncLoss, syncMissing]);

	const threadsActive = guild != null && ThreadGuilds.isActive(guild.id);
	const stagesActive = guild != null && StageChannels.isGuildEnabled(guild.id);
	const soundboardActive = isSoundboardGuildActive(guild?.id);
	const specs = useMemo(() => {
		if (!channel) return [];
		return withScopedPermissionDescriptions(
			i18n,
			PermissionUtils.generateChannelPermissionSpecs(i18n, channel.type, {
				threads: threadsActive,
				stages: stagesActive,
				soundboard: soundboardActive,
			}),
			'channel',
		);
	}, [channel?.type, threadsActive, stagesActive, soundboardActive, i18n.locale]);
	const allFlags = useMemo(
		() => specs.flatMap((spec) => spec.permissions.map((permission) => permission.flag)),
		[specs],
	);

	const summary = useMemo(() => {
		if (!hasChanges || !draft) return null;
		const empty = {allow: 0n, deny: 0n};
		const savedById = new Map(normaliseOverwrites(everyoneId, saved).map((overwrite) => [overwrite.id, overwrite]));
		const draftById = new Map(normaliseOverwrites(everyoneId, draft).map((overwrite) => [overwrite.id, overwrite]));
		const lines: Array<string> = [];
		for (const id of new Set([...draftById.keys(), ...savedById.keys()])) {
			const before = savedById.get(id);
			const after = draftById.get(id);
			const name = names.get(id) ?? id;
			if (id !== everyoneId && before == null) {
				lines.push(i18n._(M.SUMMARY_ADDED, {name}));
				continue;
			}
			if (id !== everyoneId && after == null) {
				lines.push(i18n._(M.SUMMARY_REMOVED, {name}));
				continue;
			}
			const changed = allFlags.filter((flag) => stateOf(flag, after ?? empty) !== stateOf(flag, before ?? empty));
			const [only] = changed;
			if (changed.length === 1 && only !== undefined) {
				lines.push(
					i18n._(M.SUMMARY_SET, {
						name,
						permission: PermissionUtils.formatPermissionLabel(i18n, only, true),
						state: stateLabel(i18n, stateOf(only, after ?? empty)),
					}),
				);
			} else if (changed.length > 1) lines.push(i18n._(M.SUMMARY_MANY, {name, count: changed.length}));
		}
		const [first, ...rest] = lines;
		if (first === undefined) return null;
		return rest.length === 0 ? first : `${first} ${i18n._(M.SUMMARY_MORE, {count: rest.length})}`;
	}, [hasChanges, draft, saved, everyoneId, names, allFlags, i18n]);

	useEffect(() => {
		UnsavedChangesCommands.setUnsavedChanges(CHANNEL_PERMISSIONS_TAB_ID, hasChanges);
	}, [hasChanges]);
	useEffect(() => {
		UnsavedChangesCommands.setTabData(CHANNEL_PERMISSIONS_TAB_ID, {
			onReset: handleReset,
			onSave: handleSave,
			isSubmitting: saving,
			bannerText: saveProblem ?? summary ?? undefined,
			onBack: () => {
				if (!isMobile || !mobileShowEditor) return false;
				leaveEditor();
				return true;
			},
		});
	}, [handleReset, handleSave, saving, saveProblem, summary, isMobile, mobileShowEditor, leaveEditor]);
	useEffect(() => () => UnsavedChangesCommands.clearUnsavedChanges(CHANNEL_PERMISSIONS_TAB_ID), []);

	const summaryOf = useCallback(
		(overwrite: PermissionOverwrite) => {
			const allowed = countBits(overwrite.allow, allFlags);
			const denied = countBits(overwrite.deny, allFlags);
			const parts: Array<string> = [];
			if (allowed > 0) parts.push(i18n._(M.ALLOWED_COUNT, {count: allowed}));
			if (denied > 0) parts.push(i18n._(M.DENIED_COUNT, {count: denied}));
			return parts.length > 0 ? parts.join(', ') : i18n._(M.SUMMARY_NONE);
		},
		[allFlags, i18n],
	);
	const getOverwriteColor = useCallback(
		(overwrite: PermissionOverwrite) => (overwrite.type === 0 ? guild?.roles[overwrite.id]?.color : undefined),
		[guild],
	);
	const getOverwriteUser = useCallback(
		(overwrite: PermissionOverwrite) => (overwrite.type === 1 ? (Users.getUser(overwrite.id) ?? null) : null),
		[],
	);
	const existingOverwriteIds = useMemo(
		() => new Set(pendingWithEveryone.map((overwrite) => overwrite.id)),
		[pendingWithEveryone],
	);
	const selectOverride = useCallback((id: string) => {
		setSelectedId(id);
		setMobileShowEditor(true);
		setFocusEditor(false);
	}, []);

	const listProps =
		guild && groups
			? {
					guildId: guild.id,
					groups,
					names,
					existingOverwriteIds,
					canEdit,
					summaryOf,
					getOverwriteColor,
					getOverwriteUser,
					removeBlockedReason,
					onAdd: addOverride,
					onSelect: selectOverride,
					onRemove: removeOverride,
				}
			: null;

	const selectionValid = pendingWithEveryone.some((overwrite) => overwrite.id === selectedId);
	let resolvedSelectedId: string | null = selectionValid ? selectedId : null;
	if (!selectionValid && !isMobile) resolvedSelectedId = everyoneId;

	const sidebarContent =
		channel && listProps && currentUser ? (
			<ChannelPermissionsSidebarRedesign
				data-flx="channel.channel-tabs.channel-permissions-tab.channel-permissions-sidebar"
				{...listProps}
				selectedOverwriteId={resolvedSelectedId}
			/>
		) : null;
	useEffect(() => {
		if (isMobile || !channel || !guild || !currentUser) return;
		if (!SettingsSidebar.hasOverride) {
			SettingsSidebar.setOverride(overrideOwnerId, sidebarContent, {defaultOn: true});
		}
		return () => {
			if (SettingsSidebar.ownerId === overrideOwnerId) SettingsSidebar.clearOverride(overrideOwnerId);
		};
	}, [overrideOwnerId, isMobile]);
	useEffect(() => {
		if (isMobile || !channel || !guild || !currentUser) return;
		if (SettingsSidebar.ownerId === overrideOwnerId && sidebarContent) {
			SettingsSidebar.updateOverride(overrideOwnerId, sidebarContent);
		}
	});

	if (!channel || !guild || !currentUser || !listProps) return null;

	const isCategory = channel.isGuildCategory();
	const selected = pendingWithEveryone.find((overwrite) => overwrite.id === resolvedSelectedId) ?? null;
	const privateDisabled = !canEdit || (!isOwner && (editorChannelPermissions & Permissions.VIEW_CHANNEL) === 0n);
	const keptRoleName = kept != null ? (names.get(kept.id) ?? null) : null;
	const header = (
		<div className={styles.pageHeader} data-flx="channel.channel-tabs.channel-permissions-tab.page-header">
			<p className={styles.subtleText} data-flx="channel.channel-tabs.channel-permissions-tab.subtle-text">
				{i18n._(isCategory ? M.CATEGORY_PAGE_DESCRIPTION : M.PAGE_DESCRIPTION)}
			</p>
			{!canManage && (
				<InfoAlert data-flx="channel.channel-tabs.channel-permissions-tab.info-alert">
					{i18n._(M.NO_MANAGE_NOTICE)}
				</InfoAlert>
			)}
			{category != null && (
				<SyncWithParentBannerRedesign
					categoryName={category.name ?? ''}
					differences={differences}
					names={names}
					canSync={canManage}
					syncBlockedReason={syncBlockedReason}
					busy={saving}
					onSync={syncNow}
					data-flx="channel.channel-tabs.channel-permissions-tab.sync-with-parent-banner"
				/>
			)}
			<div className={styles.privateRow} data-flx="channel.channel-tabs.channel-permissions-tab.private-row">
				<Switch
					label={i18n._(isCategory ? M.PRIVATE_CATEGORY : M.PRIVATE_CHANNEL)}
					description={i18n._(isCategory ? M.PRIVATE_CATEGORY_HINT : M.PRIVATE_CHANNEL_HINT)}
					value={isPrivate}
					onChange={togglePrivate}
					disabled={privateDisabled}
					data-flx="channel.channel-tabs.channel-permissions-tab.switch.toggle-private"
				/>
				{keptRoleName != null && (
					<p
						className={styles.privateKept}
						role="status"
						data-flx="channel.channel-tabs.channel-permissions-tab.private-kept"
					>
						{i18n._(M.PRIVATE_KEEPS_YOU, {role: keptRoleName})}
					</p>
				)}
			</div>
		</div>
	);

	if (isMobile && (!mobileShowEditor || selected == null)) {
		return (
			<MobileOverrideListViewRedesign
				data-flx="channel.channel-tabs.channel-permissions-tab.mobile-override-list-view"
				{...listProps}
				header={header}
			/>
		);
	}
	if (selected == null) return null;
	const scrollerKey = `channel-permissions-right-scroller-${PermissionLayout.isComfy ? 'comfy' : 'dense'}-${PermissionLayout.isGrid ? 'grid' : 'single'}`;
	return (
		<div className={styles.container} data-flx="channel.channel-tabs.channel-permissions-tab.container--2">
			{!isMobile && header}
			<div className={styles.grid} data-flx="channel.channel-tabs.channel-permissions-tab.grid">
				<div className={styles.right} data-flx="channel.channel-tabs.channel-permissions-tab.right">
					<div
						className={styles.rightScroller}
						key={scrollerKey}
						data-flx="channel.channel-tabs.channel-permissions-tab.right-scroller"
					>
						<PermissionEditorPanelRedesign
							key={selected.id}
							guild={guild}
							channel={channel}
							target={selected}
							overwrites={pendingWithEveryone}
							name={names.get(selected.id) ?? ''}
							specs={specs}
							canEdit={canEdit}
							isOwner={isOwner}
							editorPermissions={editorChannelPermissions}
							ownLoss={ownLoss}
							onChange={(bits) => setOverwrite(selected.id, {...selected, ...bits})}
							onRemove={() => removeOverride(selected.id)}
							removeBlockedReason={selected.id === everyoneId ? null : removeBlockedReason(selected.id)}
							isMobile={isMobile}
							onMobileBack={leaveEditor}
							focusOnMount={isMobile || focusEditor}
							data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel"
						/>
					</div>
				</div>
			</div>
		</div>
	);
});

export default ChannelPermissionsTabRedesign;
