// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {sortRolesByPosition} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import * as GuildCommands from '@app/features/guild/commands/GuildCommands';
import {MobileRoleListRedesign} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/MobileRoleListRedesign';
import {
	RoleEditorRedesign,
	type RoleEditorTab,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleEditorRedesign';
import type {LocalMembership} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMembersPanel';
import * as M from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleMessages';
import {
	actorPermissionLoss,
	isRoleLockedFor,
	moveRoleIds,
	type RoleEditorActor,
	resolveRoleEditorActor,
	roleRemovalLoss,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleRules';
import {RoleSidebarRedesign} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleSidebarRedesign';
import {buildRoleChangeSummary} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/RoleSummary';
import {
	applyRoleUpdate,
	GUILD_ROLES_TAB_ID,
	type RoleUpdate,
} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/shared';
import {useRoleActions} from '@app/features/guild/components/modals/guild_tabs/guild_roles_tab/useRoleActions';
import {
	createRoleMovePreview,
	type RoleMovePreview,
} from '@app/features/guild/components/modals/guild_tabs/RoleMoveOperation';
import type {GuildRole} from '@app/features/guild/models/GuildRole';
import Guilds from '@app/features/guild/state/Guilds';
import RoleMemberCounts from '@app/features/guild/state/RoleMemberCounts';
import SelfAssignableRoleEditor from '@app/features/guild/state/SelfAssignableRoleEditor';
import {createSubmittableRoleOrderIds} from '@app/features/guild/utils/GuildRoleOrderUtils';
import {managedRoleDeleteBlocked} from '@app/features/guild/utils/ManagedRoleUtils';
import {CANCEL_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import GuildMembers from '@app/features/member/state/GuildMembers';
import PermissionLayout from '@app/features/permissions/state/PermissionLayout';
import {Logger} from '@app/features/platform/utils/AppLogger';
import ThreadGuilds from '@app/features/threads/state/ThreadGuilds';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import * as UnsavedChangesCommands from '@app/features/ui/commands/UnsavedChangesCommands';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import SettingsSidebar from '@app/features/ui/state/SettingsSidebar';
import Users from '@app/features/user/state/Users';
import {extractErrorMessage} from '@app/lib/forms';
import {THREAD_PERMISSIONS} from '@fluxer/constants/src/ThreadPermissionUtils';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useMemo, useRef, useState} from 'react';

const logger = new Logger('GuildRolesTab');

function sameOrder(a: ReadonlyArray<string>, b: ReadonlyArray<string>): boolean {
	return a.length === b.length && a.every((id, index) => id === b[index]);
}

function hasRoleChanges(original: GuildRole, merged: RoleUpdate): boolean {
	return (
		(merged.name !== undefined && merged.name !== original.name) ||
		(merged.color !== undefined && merged.color !== original.color) ||
		(merged.hoist !== undefined && merged.hoist !== original.hoist) ||
		(merged.mentionable !== undefined && merged.mentionable !== original.mentionable) ||
		(merged.permissions !== undefined && merged.permissions !== original.permissions) ||
		(merged.icon !== undefined && merged.icon !== original.icon) ||
		(merged.unicodeEmoji !== undefined && merged.unicodeEmoji !== original.unicodeEmoji)
	);
}

function sortByHoist(roles: ReadonlyArray<GuildRole>): Array<GuildRole> {
	return [...roles].sort((a, b) => {
		if (b.effectiveHoistPosition !== a.effectiveHoistPosition) {
			return b.effectiveHoistPosition - a.effectiveHoistPosition;
		}
		return BigInt(a.id) < BigInt(b.id) ? -1 : 1;
	});
}

const GuildRolesTabRedesign: React.FC<{guildId: string}> = observer(({guildId}) => {
	const {i18n} = useLingui();
	const guild = Guilds.getGuild(guildId);
	const currentUser = Users.currentUser;
	const isMobile = MobileLayout.enabled;
	const overrideOwnerId = useMemo(() => `guild-roles-${guildId}`, [guildId]);
	const [selectedRoleId, setSelectedRoleId] = useState<string | null>(null);
	const [mobileShowEditor, setMobileShowEditor] = useState(false);
	const [editorTab, setEditorTab] = useState<RoleEditorTab>('display');
	const [roleUpdates, setRoleUpdates] = useState<ReadonlyMap<string, RoleUpdate>>(new Map());
	const [pendingOrder, setPendingOrder] = useState<ReadonlyArray<string> | null>(null);
	const [hoistOrderMode, setHoistOrderMode] = useState(false);
	const [pendingHoistOrder, setPendingHoistOrder] = useState<ReadonlyArray<string> | null>(null);
	const [saving, setSaving] = useState(false);
	const [nameFocusPending, setNameFocusPending] = useState(false);
	const [saveProblem, setSaveProblem] = useState<string | null>(null);
	const [menuRoleId, setMenuRoleId] = useState<string | null>(null);
	const [announcement, setAnnouncement] = useState('');
	const [focusRequest, setFocusRequest] = useState<string | null>(null);
	const pendingCreationRef = useRef<ReadonlySet<string> | null>(null);
	const localMembershipRef = useRef(new Map<string, Map<string, LocalMembership>>());
	const actions = useRoleActions();

	const savedRoles = useMemo(
		() => (guild ? sortRolesByPosition(Object.values(guild.roles)).filter((role) => !role.isEveryone) : []),
		[guild],
	);
	const savedOrder = useMemo(() => savedRoles.map((role) => role.id), [savedRoles]);
	const order = pendingOrder ?? savedOrder;
	const orderedRoles = useMemo(() => {
		if (!guild) return [];
		const ids = order.filter((id) => guild.roles[id] != null);
		for (const role of savedRoles) {
			if (ids.includes(role.id)) continue;
			const savedIndex = savedRoles.indexOf(role);
			const before = savedRoles
				.slice(0, savedIndex)
				.reverse()
				.find((candidate) => ids.includes(candidate.id));
			ids.splice(before ? ids.indexOf(before.id) + 1 : 0, 0, role.id);
		}
		return ids.map((id) => guild.roles[id]).filter((role): role is GuildRole => role != null);
	}, [guild, order, savedRoles]);
	const currentIds = useMemo(() => orderedRoles.map((role) => role.id), [orderedRoles]);
	const everyoneRole = guild?.roles[guild.id] ?? null;
	const hoistedRoles = useMemo(() => {
		if (!guild) return [];
		const sorted = sortByHoist(
			Object.values(guild.roles).filter((role) => !role.isEveryone && (roleUpdates.get(role.id)?.hoist ?? role.hoist)),
		);
		if (!pendingHoistOrder) return sorted;
		const ids = pendingHoistOrder.filter((id) => sorted.some((role) => role.id === id));
		sorted.forEach((role, sortedIndex) => {
			if (ids.includes(role.id)) return;
			const before = sorted
				.slice(0, sortedIndex)
				.reverse()
				.find((candidate) => ids.includes(candidate.id));
			ids.splice(before ? ids.indexOf(before.id) + 1 : 0, 0, role.id);
		});
		return ids.map((id) => guild.roles[id]).filter((role): role is GuildRole => role != null);
	}, [guild, pendingHoistOrder, roleUpdates]);
	const hasCustomHoistOrder = guild != null && Object.values(guild.roles).some((role) => role.hoistPosition !== null);

	const member = guild && currentUser ? GuildMembers.getMember(guild.id, currentUser.id) : null;
	const actor = useMemo<RoleEditorActor | null>(
		() => (guild && currentUser ? resolveRoleEditorActor(guild, currentUser.id) : null),
		[guild, currentUser, member],
	);

	const isRoleLocked = useCallback((role: GuildRole) => (actor ? isRoleLockedFor(actor, role) : true), [actor]);
	const pendingPermissions = useCallback(
		(roleId: string) => {
			const role = guild?.roles[roleId];
			if (!role) return 0n;
			return roleUpdates.get(roleId)?.permissions ?? role.permissions;
		},
		[guild, roleUpdates],
	);
	const savedPermissions = useCallback((roleId: string) => guild?.roles[roleId]?.permissions ?? 0n, [guild]);

	useEffect(() => {
		if (pendingOrder && sameOrder(pendingOrder, savedOrder)) setPendingOrder(null);
	}, [pendingOrder, savedOrder]);

	useEffect(() => {
		if (!guild) return;
		setPendingOrder((current) => {
			if (current == null || current.every((roleId) => guild.roles[roleId] != null)) return current;
			const pruned = current.filter((roleId) => guild.roles[roleId] != null);
			return sameOrder(pruned, savedOrder) ? null : pruned;
		});
		setRoleUpdates((previous) => {
			const stale = [...previous.keys()].filter((roleId) => guild.roles[roleId] == null);
			if (stale.length === 0) return previous;
			const next = new Map(previous);
			for (const roleId of stale) next.delete(roleId);
			return next;
		});
	}, [guild, savedOrder]);

	useEffect(() => {
		if (!guild || !actor?.canManageRoles) return;
		void RoleMemberCounts.fetch(guild.id);
		return RoleMemberCounts.watch(guild.id);
	}, [guild?.id, actor?.canManageRoles]);

	const selectionValid = selectedRoleId != null && guild?.roles[selectedRoleId] != null;
	let resolvedSelectedId: string | null = selectionValid ? selectedRoleId : null;
	if (!selectionValid && !isMobile) resolvedSelectedId = orderedRoles[0]?.id ?? everyoneRole?.id ?? null;
	const selectedRole = resolvedSelectedId != null ? (guild?.roles[resolvedSelectedId] ?? null) : null;

	const selectRole = useCallback(
		(roleId: string) => {
			setSelectedRoleId(roleId);
			if (guild && roleId === guild.id) setEditorTab('permissions');
			setMobileShowEditor(true);
		},
		[guild],
	);

	useEffect(() => {
		const request = SelfAssignableRoleEditor.focusRequest;
		if (request?.guildId !== guildId) return;
		SelfAssignableRoleEditor.takeFocusRequest();
		setHoistOrderMode(false);
		selectRole(request.roleId);
	}, [SelfAssignableRoleEditor.focusRequest, guildId, selectRole]);

	useEffect(() => {
		const before = pendingCreationRef.current;
		if (before == null) return;
		const created = savedOrder.find((id) => !before.has(id));
		if (created) {
			pendingCreationRef.current = null;
			setEditorTab('display');
			setNameFocusPending(true);
			selectRole(created);
		}
	}, [savedOrder, selectRole]);

	useEffect(() => {
		if (focusRequest == null || isMobile) return;
		const id = focusRequest;
		setFocusRequest(null);
		const frame = window.requestAnimationFrame(() => {
			document
				.querySelector<HTMLElement>(
					`[data-role-row-id="${CSS.escape(id)}"] button, button[data-role-row-id="${CSS.escape(id)}"]`,
				)
				?.focus();
		});
		return () => window.cancelAnimationFrame(frame);
	}, [focusRequest, isMobile]);

	const handleRoleUpdate = useCallback(
		(roleId: string, updates: Partial<RoleUpdate>) => {
			setSaveProblem(null);
			setRoleUpdates((previous) => {
				const next = new Map(previous);
				const merged = {...(next.get(roleId) ?? {id: roleId}), ...updates};
				const original = guild?.roles[roleId];
				if (!original || hasRoleChanges(original, merged)) next.set(roleId, merged);
				else next.delete(roleId);
				return next;
			});
		},
		[guild],
	);

	const hasUnsavedChanges = roleUpdates.size > 0 || pendingOrder !== null || pendingHoistOrder !== null;

	const handleReset = useCallback(() => {
		setRoleUpdates(new Map());
		setPendingOrder(null);
		setPendingHoistOrder(null);
		setHoistOrderMode(false);
		setNameFocusPending(false);
		setSaveProblem(null);
	}, []);

	const dropRoleUpdate = useCallback((roleId: string, sent?: RoleUpdate) => {
		setRoleUpdates((previous) => {
			const current = previous.get(roleId);
			if (current == null || (sent != null && current !== sent)) return previous;
			const next = new Map(previous);
			next.delete(roleId);
			return next;
		});
	}, []);

	const localMembershipFor = (roleId: string) => {
		let membership = localMembershipRef.current.get(roleId);
		if (!membership) {
			membership = new Map<string, LocalMembership>();
			localMembershipRef.current.set(roleId, membership);
		}
		return membership;
	};

	const handleSave = useCallback(async () => {
		if (!guild || !actor?.canManageRoles || saving) return;
		if (actorPermissionLoss(guild, actor, savedPermissions, pendingPermissions) !== 0n) {
			setSaveProblem(i18n._(M.SAVE_WOULD_REMOVE_OWN));
			return;
		}
		if (
			!actor.isOwner &&
			[...roleUpdates].some(
				([roleId, updates]) =>
					updates.permissions !== undefined &&
					updates.permissions !== guild.roles[roleId]?.permissions &&
					(updates.permissions & ~actor.permissions) !== 0n,
			)
		) {
			setSaveProblem(i18n._(M.SAVE_NEEDS_PERMISSIONS));
			return;
		}
		for (const [roleId, updates] of roleUpdates) {
			if (updates.name !== undefined && updates.name.trim() === '') {
				setSaveProblem(i18n._(M.ROLE_NAME_REQUIRED));
				setHoistOrderMode(false);
				setNameFocusPending(true);
				setEditorTab('display');
				selectRole(roleId);
				return;
			}
		}
		setSaveProblem(null);
		setSaving(true);
		const retired = ThreadGuilds.isActive(guild.id) ? 0n : THREAD_PERMISSIONS;
		const widened = new Map<string, bigint>();
		const serverPermissions = new Map<string, bigint>(
			Object.values(guild.roles).map((role) => [role.id, role.permissions]),
		);
		const lockedFor = (roleId: string) => {
			const role = guild.roles[roleId];
			return role ? isRoleLocked(role) : true;
		};
		try {
			if (pendingOrder) {
				const submittable = createSubmittableRoleOrderIds({
					guildId: guild.id,
					orderedRoleIds: [...currentIds],
					isRoleLocked: lockedFor,
				});
				if (submittable.length > 0) await GuildCommands.setRoleOrder(guild.id, submittable);
				const sentOrder = pendingOrder;
				setPendingOrder((current) => (current === sentOrder ? null : current));
			}
			const entries = [...roleUpdates];
			for (const [roleId, updates] of entries) {
				const saved = guild.roles[roleId]?.permissions;
				if (saved == null || updates.permissions === undefined) continue;
				const gained = updates.permissions & ~saved;
				const lost = saved & ~updates.permissions;
				const held = roleId === guild.id || actor.memberRoleIds.has(roleId);
				if (held && gained !== 0n && lost !== 0n) {
					await GuildCommands.updateRole(guild.id, roleId, {
						permissions: ((saved | updates.permissions) & ~retired).toString(),
					});
					widened.set(roleId, saved);
					serverPermissions.set(roleId, saved | updates.permissions);
				}
			}
			const ordered = entries.sort(([aId, a], [bId, b]) => {
				const loses = (roleId: string, updates: RoleUpdate) =>
					updates.permissions !== undefined && ((guild.roles[roleId]?.permissions ?? 0n) & ~updates.permissions) !== 0n;
				return Number(loses(aId, a)) - Number(loses(bId, b));
			});
			for (const [roleId, updates] of ordered) {
				const original = guild.roles[roleId];
				if (!original) {
					dropRoleUpdate(roleId);
					continue;
				}
				const patch: Record<string, unknown> = {};
				if (updates.name !== undefined) patch.name = updates.name.trim();
				if (updates.color !== undefined) patch.color = updates.color;
				if (updates.hoist !== undefined) patch.hoist = updates.hoist;
				if (updates.mentionable !== undefined) patch.mentionable = updates.mentionable;
				if (updates.permissions !== undefined && updates.permissions !== original.permissions) {
					patch.permissions = (updates.permissions & ~retired).toString();
				}
				if (updates.icon !== undefined && updates.icon !== original.icon) patch.icon = updates.icon;
				if (updates.unicodeEmoji !== undefined && updates.unicodeEmoji !== original.unicodeEmoji) {
					patch.unicode_emoji = updates.unicodeEmoji;
				}
				await GuildCommands.updateRole(guild.id, roleId, patch);
				if (patch.permissions !== undefined && updates.permissions !== undefined) {
					serverPermissions.set(roleId, updates.permissions);
				}
				widened.delete(roleId);
				dropRoleUpdate(roleId, updates);
			}
			if (pendingHoistOrder) {
				const submittable = createSubmittableRoleOrderIds({
					guildId: guild.id,
					orderedRoleIds: hoistedRoles.map((role) => role.id),
					isRoleLocked: lockedFor,
				});
				if (submittable.length > 0) await GuildCommands.setRoleHoistOrder(guild.id, submittable);
				const sentHoistOrder = pendingHoistOrder;
				setPendingHoistOrder((current) => (current === sentHoistOrder ? null : current));
			}
			setHoistOrderMode(false);
			ToastCommands.success(i18n._(M.ROLES_SAVED));
		} catch (error) {
			logger.error('Failed to save roles', error);
			for (const [roleId, saved] of widened) {
				const current = serverPermissions.get(roleId) ?? saved;
				const candidate = new Map(serverPermissions).set(roleId, saved);
				const needed = actorPermissionLoss(
					guild,
					actor,
					(id) => guild.roles[id]?.permissions ?? 0n,
					(id) => candidate.get(id) ?? 0n,
				);
				const restored = saved | (current & needed);
				if (restored === current) continue;
				await GuildCommands.updateRole(guild.id, roleId, {permissions: (restored & ~retired).toString()})
					.then(() => serverPermissions.set(roleId, restored))
					.catch((restoreError) =>
						logger.error('Failed to restore role permissions after a failed save', restoreError),
					);
			}
			ToastCommands.error(extractErrorMessage(i18n, error) || i18n._(M.ROLES_SAVE_FAILED));
		} finally {
			setSaving(false);
		}
	}, [
		guild,
		actor,
		saving,
		roleUpdates,
		pendingOrder,
		pendingHoistOrder,
		hoistedRoles,
		isRoleLocked,
		i18n,
		selectRole,
		dropRoleUpdate,
		savedPermissions,
		pendingPermissions,
		currentIds,
	]);

	const leaveEditor = useCallback(() => {
		setMobileShowEditor(false);
	}, []);

	const summary = useMemo(
		() =>
			guild
				? buildRoleChangeSummary(i18n, guild, roleUpdates, pendingOrder !== null, pendingHoistOrder !== null)
				: null,
		[guild, roleUpdates, pendingOrder, pendingHoistOrder, i18n],
	);

	useEffect(() => {
		UnsavedChangesCommands.setUnsavedChanges(GUILD_ROLES_TAB_ID, hasUnsavedChanges);
	}, [hasUnsavedChanges]);
	useEffect(() => {
		UnsavedChangesCommands.setTabData(GUILD_ROLES_TAB_ID, {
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
	useEffect(() => () => UnsavedChangesCommands.clearUnsavedChanges(GUILD_ROLES_TAB_ID), []);

	const canMoveRole = useCallback(
		(roleId: string, toIndex: number) => {
			if (!guild || !actor?.canManageRoles || !everyoneRole) return false;
			const remaining = orderedRoles.filter((role) => role.id !== roleId);
			const target = remaining[toIndex] ?? everyoneRole;
			return (
				createRoleMovePreview({
					roles: [...orderedRoles, everyoneRole],
					draggedRoleId: roleId,
					targetRoleId: target.id,
					position: 'before',
					isRoleLocked,
				}) != null
			);
		},
		[guild, actor, everyoneRole, orderedRoles, isRoleLocked],
	);

	const moveRole = useCallback(
		(roleId: string, toIndex: number) => {
			setSaveProblem(null);
			const next = moveRoleIds(currentIds, roleId, toIndex);
			setPendingOrder(sameOrder(next, savedOrder) ? null : next);
		},
		[currentIds, savedOrder],
	);

	const keyMoveRole = useCallback(
		(roleId: string, delta: -1 | 1) => {
			const fromIndex = currentIds.indexOf(roleId);
			const toIndex = fromIndex + delta;
			if (fromIndex === -1) return;
			const name = guild?.roles[roleId]?.name ?? '';
			const announce = (message: string) =>
				setAnnouncement((previous) => (previous === message ? `${message} ` : message));
			if (toIndex < 0 || toIndex >= currentIds.length || !canMoveRole(roleId, toIndex)) {
				announce(i18n._(M.ROLE_CANT_MOVE, {role: name}));
				return;
			}
			moveRole(roleId, toIndex);
			announce(i18n._(M.ROLE_MOVED, {role: name, position: toIndex + 1, total: currentIds.length}));
		},
		[currentIds, guild, canMoveRole, moveRole, i18n],
	);

	const evaluateRoleMove = useCallback(
		(draggedRoleId: string, targetRoleId: string | null, position: 'before' | 'after') => {
			if (!guild || !everyoneRole || !actor) return null;
			if (targetRoleId === null && !actor.isOwner) return null;
			return createRoleMovePreview({
				roles: [...orderedRoles, everyoneRole],
				draggedRoleId,
				targetRoleId,
				position,
				isRoleLocked,
			});
		},
		[guild, everyoneRole, actor, orderedRoles, isRoleLocked],
	);
	const handleRoleDrop = useCallback(
		(preview: RoleMovePreview) => {
			setSaveProblem(null);
			const next = preview.order.filter((role) => !role.isEveryone).map((role) => role.id);
			setPendingOrder(sameOrder(next, savedOrder) ? null : next);
		},
		[savedOrder],
	);
	const evaluateHoistMove = useCallback(
		(draggedRoleId: string, targetRoleId: string | null, position: 'before' | 'after') => {
			if (!guild || !actor) return null;
			if (targetRoleId === null && !actor.isOwner) return null;
			return createRoleMovePreview({roles: hoistedRoles, draggedRoleId, targetRoleId, position, isRoleLocked});
		},
		[guild, actor, hoistedRoles, isRoleLocked],
	);
	const handleHoistDrop = useCallback((preview: RoleMovePreview) => {
		setPendingHoistOrder(preview.order.map((role) => role.id));
	}, []);
	const keyMoveHoistedRole = useCallback(
		(roleId: string, delta: -1 | 1) => {
			const ids = hoistedRoles.map((role) => role.id);
			const fromIndex = ids.indexOf(roleId);
			const toIndex = fromIndex + delta;
			if (fromIndex === -1) return;
			const name = guild?.roles[roleId]?.name ?? '';
			const announce = (message: string) =>
				setAnnouncement((previous) => (previous === message ? `${message} ` : message));
			const target = ids[toIndex];
			const preview = target == null ? null : evaluateHoistMove(roleId, target, delta === -1 ? 'before' : 'after');
			if (preview == null) {
				announce(i18n._(M.ROLE_CANT_MOVE, {role: name}));
				return;
			}
			handleHoistDrop(preview);
			announce(i18n._(M.ROLE_MOVED, {role: name, position: toIndex + 1, total: ids.length}));
		},
		[hoistedRoles, guild, evaluateHoistMove, handleHoistDrop, i18n],
	);
	const handleResetHoistOrder = useCallback(async () => {
		if (!guild) return;
		try {
			await GuildCommands.resetRoleHoistOrder(guild.id);
			setPendingHoistOrder(null);
			ToastCommands.success(i18n._(M.MEMBER_LIST_ORDER_SAVED));
		} catch (error) {
			ToastCommands.error(extractErrorMessage(i18n, error) || i18n._(M.MEMBER_LIST_ORDER_SAVE_FAILED));
		}
	}, [guild, i18n]);

	const handleCreateRole = useCallback(async () => {
		if (!guild || saving) return;
		pendingCreationRef.current = new Set(savedOrder);
		setHoistOrderMode(false);
		try {
			await GuildCommands.createRole(guild.id, i18n._(M.NEW_ROLE_NAME));
			ToastCommands.success(i18n._(M.ROLE_CREATED));
		} catch (error) {
			pendingCreationRef.current = null;
			ToastCommands.error(extractErrorMessage(i18n, error) || i18n._(M.ROLE_CREATE_FAILED));
		}
	}, [saving, guild, savedOrder, i18n]);

	const handleDuplicateRole = useCallback(
		async (sourceRoleId: string) => {
			if (!guild || !actor?.canManageRoles || saving) return;
			const source = guild.roles[sourceRoleId];
			if (!source) return;
			pendingCreationRef.current = new Set(savedOrder);
			try {
				const created = await GuildCommands.createRole(
					guild.id,
					i18n._(M.ROLE_COPY_NAME, {name: source.name}).slice(0, 100),
					{
						color: source.color,
						permissions: actor.isOwner ? source.permissions : source.permissions & actor.permissions,
						iconSourceRoleId: source.icon || source.unicodeEmoji ? source.id : undefined,
					},
				);
				await GuildCommands.updateRole(guild.id, created.id, {
					hoist: source.hoist,
					mentionable: source.mentionable,
				}).catch((error) => logger.error('Failed to copy member list options to duplicated role', error));
				const ids = savedOrder.filter((id) => id !== created.id);
				const sourceIndex = ids.indexOf(sourceRoleId);
				ids.splice(sourceIndex === -1 ? ids.length : sourceIndex + 1, 0, created.id);
				const submittable = createSubmittableRoleOrderIds({
					guildId: guild.id,
					orderedRoleIds: ids,
					isRoleLocked: (roleId) => {
						if (roleId === created.id) return false;
						const role = guild.roles[roleId];
						return role ? isRoleLocked(role) : true;
					},
				});
				if (submittable.length > 0) {
					await GuildCommands.setRoleOrder(guild.id, submittable).catch((error) =>
						logger.error('Failed to place duplicated role', error),
					);
				}
				ToastCommands.success(i18n._(M.ROLE_CREATED));
			} catch (error) {
				pendingCreationRef.current = null;
				ToastCommands.error(extractErrorMessage(i18n, error) || i18n._(M.ROLE_CREATE_FAILED));
			}
		},
		[guild, actor, saving, savedOrder, isRoleLocked, i18n],
	);

	const removalLoss = useCallback(
		(roleId: string) =>
			guild && actor ? roleRemovalLoss(guild, actor, roleId, savedPermissions, pendingPermissions) : 0n,
		[guild, actor, savedPermissions, pendingPermissions],
	);

	const getDeleteBlockedReason = useCallback(
		(role: GuildRole): string | null => {
			if (!guild || !actor) return null;
			if (managedRoleDeleteBlocked(guild, role)) return i18n._(M.MANAGED_DELETE_REASON);
			if (removalLoss(role.id) !== 0n) return i18n._(M.REMOVAL_WOULD_REMOVE_OWN);
			return null;
		},
		[guild, actor, removalLoss, i18n],
	);
	const deleteBlockedRef = useRef(getDeleteBlockedReason);
	deleteBlockedRef.current = getDeleteBlockedReason;

	const handleDeleteRole = useCallback(
		(roleId: string) => {
			if (!guild) return;
			const role = guild.roles[roleId];
			if (!role || role.isEveryone || getDeleteBlockedReason(role) != null) return;
			const count = RoleMemberCounts.countFor(guild.id, roleId);
			const index = orderedRoles.findIndex((candidate) => candidate.id === roleId);
			const next = orderedRoles[index + 1] ?? orderedRoles[index - 1] ?? null;
			ModalCommands.push(
				modal(() => (
					<ConfirmModal
						title={i18n._(M.DELETE_ROLE_TITLE, {role: role.name})}
						description={count != null ? i18n._(M.DELETE_ROLE_BODY_COUNT, {count}) : i18n._(M.DELETE_ROLE_BODY)}
						primaryText={i18n._(M.DELETE_ROLE)}
						primaryVariant="danger"
						secondaryText={i18n._(CANCEL_DESCRIPTOR)}
						onPrimary={async () => {
							const current = Guilds.getGuild(guild.id)?.roles[roleId];
							const blocked = current ? deleteBlockedRef.current(current) : null;
							if (blocked != null) {
								ToastCommands.error(blocked);
								return;
							}
							try {
								await GuildCommands.deleteRole(guild.id, roleId);
								ToastCommands.success(i18n._(M.ROLE_DELETED));
								setRoleUpdates((previous) => {
									if (!previous.has(roleId)) return previous;
									const updated = new Map(previous);
									updated.delete(roleId);
									return updated;
								});
								setFocusRequest(next?.id ?? guild.id);
								setSelectedRoleId((selected) => {
									if (selected !== roleId) return selected;
									return isMobile ? null : (next?.id ?? null);
								});
								if (isMobile) setMobileShowEditor(false);
							} catch (error) {
								ToastCommands.error(
									extractErrorMessage(i18n, error) || i18n._(M.ROLE_DELETE_FAILED, {role: role.name}),
								);
							}
						}}
						data-flx="guild.guild-tabs.guild-roles-tab.handle-delete-role.confirm-modal"
					/>
				)),
			);
		},
		[guild, orderedRoles, isMobile, i18n, getDeleteBlockedReason],
	);

	const openActions = useCallback(
		(
			event: React.MouseEvent<HTMLElement> | React.KeyboardEvent<HTMLElement>,
			role: GuildRole,
			searching: boolean,
			hoist: boolean,
		) => {
			if (!actor) return;
			const locked = isRoleLocked(role);
			let canMoveUp: boolean;
			let canMoveDown: boolean;
			if (hoist) {
				const hoistIds = hoistedRoles.map((candidate) => candidate.id);
				const index = hoistIds.indexOf(role.id);
				const above = hoistIds[index - 1];
				const below = hoistIds[index + 1];
				canMoveUp = !saving && index > 0 && above != null && evaluateHoistMove(role.id, above, 'before') != null;
				canMoveDown = !saving && index >= 0 && below != null && evaluateHoistMove(role.id, below, 'after') != null;
			} else {
				const index = currentIds.indexOf(role.id);
				canMoveUp = !searching && !saving && index > 0 && canMoveRole(role.id, index - 1);
				canMoveDown =
					!searching && !saving && index >= 0 && index < currentIds.length - 1 && canMoveRole(role.id, index + 1);
			}
			const move = hoist ? keyMoveHoistedRole : keyMoveRole;
			setMenuRoleId(role.id);
			actions.open(event, {
				onClose: () => setMenuRoleId((current) => (current === role.id ? null : current)),
				role,
				canManage: actor.canManageRoles && !locked && !saving,
				canDuplicate: actor.canManageRoles && !saving,
				deleteBlockedReason: getDeleteBlockedReason(role),
				canMoveUp,
				canMoveDown,
				onDuplicate: () => void handleDuplicateRole(role.id),
				onDelete: () => handleDeleteRole(role.id),
				onMoveUp: () => move(role.id, -1),
				onMoveDown: () => move(role.id, 1),
			});
		},
		[
			actor,
			currentIds,
			hoistedRoles,
			isRoleLocked,
			saving,
			actions,
			getDeleteBlockedReason,
			canMoveRole,
			evaluateHoistMove,
			handleDuplicateRole,
			handleDeleteRole,
			keyMoveRole,
			keyMoveHoistedRole,
		],
	);

	const counts = guild ? RoleMemberCounts.get(guild.id) : null;
	const countsFailed = actor?.canManageRoles === true && guild != null && RoleMemberCounts.hasFailed(guild.id);
	const retryCounts = useCallback(() => {
		if (guild) void RoleMemberCounts.retry(guild.id);
	}, [guild]);

	const sidebarContent =
		guild && currentUser && actor ? (
			<RoleSidebarRedesign
				guildId={guildId}
				roles={orderedRoles}
				everyoneRole={everyoneRole}
				hoistedRoles={hoistedRoles}
				selectedRoleId={resolvedSelectedId}
				isGuildOwner={actor.isOwner}
				canManageRoles={actor.canManageRoles}
				saving={saving}
				hoistOrderMode={hoistOrderMode}
				hasCustomHoistOrder={hasCustomHoistOrder}
				roleUpdates={roleUpdates}
				counts={counts}
				countsFailed={countsFailed}
				menuRoleId={menuRoleId}
				announcement={announcement}
				isRoleLocked={isRoleLocked}
				onSelectRole={selectRole}
				onCreateRole={handleCreateRole}
				onOpenActions={openActions}
				onKeyMove={keyMoveRole}
				onHoistKeyMove={keyMoveHoistedRole}
				onRetryCounts={retryCounts}
				onEnterHoistOrderMode={() => setHoistOrderMode(true)}
				onExitHoistOrderMode={() => setHoistOrderMode(false)}
				onResetHoistOrder={handleResetHoistOrder}
				onEvaluateRoleMove={evaluateRoleMove}
				onRoleDrop={handleRoleDrop}
				onEvaluateHoistMove={evaluateHoistMove}
				onHoistDrop={handleHoistDrop}
				data-flx="guild.guild-tabs.guild-roles-tab.role-sidebar"
			/>
		) : null;

	useEffect(() => {
		if (isMobile || !guild || !currentUser) return;
		if (!SettingsSidebar.hasOverride) {
			SettingsSidebar.setOverride(overrideOwnerId, sidebarContent, {defaultOn: true});
		}
		return () => {
			if (SettingsSidebar.ownerId === overrideOwnerId) {
				SettingsSidebar.clearOverride(overrideOwnerId);
			}
		};
	}, [overrideOwnerId, isMobile]);
	useEffect(() => {
		if (isMobile || !guild || !currentUser) return;
		if (SettingsSidebar.ownerId === overrideOwnerId && sidebarContent) {
			SettingsSidebar.updateOverride(overrideOwnerId, sidebarContent);
		}
	});

	const scrollerKey = `guild-roles-right-scroller-${PermissionLayout.isComfy ? 'comfy' : 'dense'}-${PermissionLayout.isGrid ? 'grid' : 'single'}`;

	if (!guild || !currentUser || !actor) return null;

	if (isMobile && (!mobileShowEditor || selectedRole == null)) {
		return (
			<>
				<MobileRoleListRedesign
					guildId={guildId}
					roles={orderedRoles}
					everyoneRole={everyoneRole}
					hoistedRoles={hoistedRoles}
					hoistOrderMode={hoistOrderMode}
					hasCustomHoistOrder={hasCustomHoistOrder}
					roleUpdates={roleUpdates}
					canManageRoles={actor.canManageRoles}
					saving={saving}
					counts={counts}
					countsFailed={countsFailed}
					isRoleLocked={isRoleLocked}
					onCreateRole={handleCreateRole}
					onSelectRole={selectRole}
					announcement={announcement}
					onOpenActions={(event, role, searching) => openActions(event, role, searching, false)}
					onOpenHoistActions={(event, role) => openActions(event, role, false, true)}
					onEnterHoistOrderMode={() => setHoistOrderMode(true)}
					onExitHoistOrderMode={() => setHoistOrderMode(false)}
					onResetHoistOrder={handleResetHoistOrder}
					onRetryCounts={retryCounts}
					data-flx="guild.guild-tabs.guild-roles-tab.mobile-role-list"
				/>
				{actions.sheet}
			</>
		);
	}
	if (selectedRole == null) return actions.sheet;
	return (
		<>
			<RoleEditorRedesign
				key={selectedRole.id}
				scrollerKey={scrollerKey}
				guild={guild}
				role={selectedRole}
				roleWithUpdates={applyRoleUpdate(selectedRole, roleUpdates.get(selectedRole.id))}
				actor={actor}
				locked={isRoleLocked(selectedRole)}
				tab={editorTab}
				onTabChange={setEditorTab}
				isMobile={isMobile}
				onMobileBack={leaveEditor}
				pendingPermissions={pendingPermissions}
				nameFocusPending={nameFocusPending}
				onNameFocused={() => setNameFocusPending(false)}
				saving={saving}
				removalLoss={removalLoss}
				localMembership={localMembershipFor(selectedRole.id)}
				onRoleUpdate={handleRoleUpdate}
				announcement={announcement}
				onOpenActions={(event) => openActions(event, selectedRole, false, false)}
				data-flx="guild.guild-tabs.guild-roles-tab.role-editor"
			/>
			{actions.sheet}
		</>
	);
});

export default GuildRolesTabRedesign;
