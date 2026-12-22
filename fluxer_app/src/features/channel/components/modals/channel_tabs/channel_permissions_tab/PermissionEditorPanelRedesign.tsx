// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	ClearableSearchInput,
	matchesSearchQuery,
} from '@app/features/app/components/dialogs/shared/ClearableSearchInput';
import type {PermissionState} from '@app/features/app/components/dialogs/shared/PermissionComponents';
import {PermissionOverwriteCategory} from '@app/features/app/components/dialogs/shared/PermissionComponentsRedesign';
import {SettingNote} from '@app/features/app/components/dialogs/shared/SettingNote';
import styles from '@app/features/channel/components/modals/channel_tabs/ChannelPermissionsTabRedesign.module.css';
import * as M from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/ChannelPermissionMessages';
import {LayoutToggleButtonsRedesign} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/LayoutToggleButtonsRedesign';
import {
	applyState,
	stateOf,
} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverrideRules';
import {OverwriteLeading} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/OverwriteItemRedesign';
import type {PermissionOverwrite} from '@app/features/channel/components/modals/channel_tabs/channel_permissions_tab/shared';
import type {Channel} from '@app/features/channel/models/Channel';
import type {Guild} from '@app/features/guild/models/Guild';
import GuildMembers from '@app/features/member/state/GuildMembers';
import {type PermissionResult, resolveOverrideOutcome} from '@app/features/permissions/utils/OverrideResult';
import type * as PermissionUtils from '@app/features/permissions/utils/PermissionUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {DataMenuRenderer} from '@app/features/ui/action_menu/DataMenuRenderer';
import {Button} from '@app/features/ui/button/Button';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {ArrowLeftIcon} from '@app/features/ui/icons/DirectionalIcons';
import {MenuBottomSheet, type MenuGroupType} from '@app/features/ui/menu_bottom_sheet/MenuBottomSheet';
import {SegmentedTabs} from '@app/features/ui/segmented_tabs/SegmentedTabs';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import {WarningAlert} from '@app/features/ui/warning_alert/WarningAlert';
import Users from '@app/features/user/state/Users';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import type {I18n} from '@lingui/core';
import {useLingui} from '@lingui/react/macro';
import {CaretDownIcon, CheckIcon, MinusIcon, TrashIcon, XIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useId, useMemo, useRef, useState} from 'react';

export type OwnLoss = (target: PermissionOverwrite, next: {allow: bigint; deny: bigint} | null) => bigint;

type Filter = 'all' | 'set';

function roleLabel(guild: Guild, roleId: string): string {
	if (roleId === guild.id) return '@everyone';
	return guild.roles[roleId]?.name ?? roleId;
}

function describeResult(i18n: I18n, guild: Guild, result: PermissionResult, isEveryone: boolean): string {
	const {source, allowed} = result;
	switch (source.kind) {
		case 'OWNER':
			return i18n._(M.SOURCE_OWNER);
		case 'ADMINISTRATOR':
			return i18n._(M.SOURCE_ADMINISTRATOR, {role: roleLabel(guild, source.roleId)});
		case 'EVERYONE_OVERRIDE':
			return i18n._(allowed ? M.SOURCE_EVERYONE_OVERRIDE_ALLOWED : M.SOURCE_EVERYONE_OVERRIDE_DENIED);
		case 'ROLE_OVERRIDE': {
			const roles = new Intl.ListFormat(i18n.locale, {style: 'long', type: 'conjunction'}).format(
				source.roleIds.map((roleId) => roleLabel(guild, roleId)),
			);
			return i18n._(allowed ? M.SOURCE_ROLE_OVERRIDE_ALLOWED : M.SOURCE_ROLE_OVERRIDE_DENIED, {roles});
		}
		case 'MEMBER_OVERRIDE':
			return i18n._(allowed ? M.SOURCE_MEMBER_OVERRIDE_ALLOWED : M.SOURCE_MEMBER_OVERRIDE_DENIED);
		case 'ROLE':
			return i18n._(M.SOURCE_ROLE, {role: roleLabel(guild, source.roleId)});
		case 'EVERYONE':
			return i18n._(M.SOURCE_EVERYONE);
		case 'NOBODY':
			return i18n._(isEveryone ? M.SOURCE_NOBODY_EVERYONE : M.SOURCE_NOBODY);
	}
}

interface PermissionEditorPanelProps {
	readonly guild: Guild;
	readonly channel: Channel;
	readonly target: PermissionOverwrite;
	readonly overwrites: ReadonlyArray<PermissionOverwrite>;
	readonly name: string;
	readonly specs: ReadonlyArray<PermissionUtils.PermissionSpec>;
	readonly canEdit: boolean;
	readonly isOwner: boolean;
	readonly editorPermissions: bigint;
	readonly ownLoss: OwnLoss;
	readonly onChange: (bits: {allow: bigint; deny: bigint}) => void;
	readonly onRemove: () => void;
	readonly removeBlockedReason: string | null;
	readonly isMobile: boolean;
	readonly onMobileBack: () => void;
	readonly focusOnMount: boolean;
}

export const PermissionEditorPanelRedesign = observer(function PermissionEditorPanelRedesign({
	guild,
	channel,
	target,
	overwrites,
	name,
	specs,
	canEdit,
	isOwner,
	editorPermissions,
	ownLoss,
	onChange,
	onRemove,
	removeBlockedReason,
	isMobile,
	onMobileBack,
	focusOnMount,
}: PermissionEditorPanelProps) {
	const {i18n} = useLingui();
	const headingRef = useRef<HTMLHeadingElement>(null);
	const searchRef = useRef<HTMLInputElement>(null);
	const removeReasonId = useId();
	const [query, setQuery] = useState('');
	const [filter, setFilter] = useState<Filter>('all');
	const [skipped, setSkipped] = useState({loss: 0, missing: 0, none: false});
	const [announceNonce, setAnnounceNonce] = useState(0);
	const [sheetOpen, setSheetOpen] = useState(false);
	const [setHereSnapshot, setSetHereSnapshot] = useState<ReadonlySet<bigint>>(new Set());
	const canEditRef = useRef(canEdit);
	canEditRef.current = canEdit;
	const isEveryone = target.id === guild.id;
	const stateLabels = useMemo<Record<PermissionState, string>>(
		() => ({DENY: i18n._(M.STATE_DENY), NEUTRAL: i18n._(M.STATE_DEFAULT), ALLOW: i18n._(M.STATE_ALLOW)}),
		[i18n.locale],
	);
	useEffect(() => {
		if (focusOnMount) headingRef.current?.focus();
	}, [focusOnMount]);
	const describedSpecs = useMemo(
		() =>
			isEveryone
				? specs
				: specs.map((spec) => ({
						...spec,
						permissions: spec.permissions.map((permission) => {
							if (permission.flag === Permissions.VIEW_CHANNEL) {
								return {...permission, description: i18n._(M.VIEW_CHANNEL_HINT)};
							}
							if (permission.flag === Permissions.CONNECT) {
								return {...permission, description: i18n._(M.CONNECT_HINT)};
							}
							return permission;
						}),
					})),
		[specs, isEveryone, i18n.locale],
	);
	const snapshotSetHere = () => {
		const flags = specs.flatMap((spec) => spec.permissions.map((permission) => permission.flag));
		setSetHereSnapshot(new Set(flags.filter((flag) => stateOf(flag, target) !== 'NEUTRAL')));
	};
	const changeFilter = (next: Filter) => {
		if (next === 'set') snapshotSetHere();
		setFilter(next);
	};
	const changeQuery = (next: string) => {
		if (filter === 'set') snapshotSetHere();
		setQuery(next);
	};
	let subjectText = i18n._(M.SUBJECT_MEMBER, {name});
	if (isEveryone) subjectText = i18n._(M.SUBJECT_EVERYONE);
	else if (target.type === 0) subjectText = i18n._(M.SUBJECT_ROLE, {role: name});
	const overwritesById = useMemo(
		() => Object.fromEntries(overwrites.map((overwrite) => [overwrite.id, overwrite])),
		[overwrites],
	);
	const memberRoleIds = target.type === 1 ? [...(GuildMembers.getMember(guild.id, target.id)?.roles ?? [])] : null;
	const roles = useMemo(
		() => Object.fromEntries(Object.values(guild.roles).map((role) => [role.id, {permissions: role.permissions}])),
		[guild],
	);
	const searching = query.trim() !== '';
	const visibleSpecs = useMemo(
		() =>
			describedSpecs
				.map((spec) => ({
					...spec,
					permissions: spec.permissions.filter(
						(permission) =>
							matchesSearchQuery(query, permission.title, permission.description) &&
							(filter === 'all' || setHereSnapshot.has(permission.flag)),
					),
				}))
				.filter((spec) => spec.permissions.length > 0),
		[describedSpecs, query, filter, setHereSnapshot],
	);
	const visibleFlags = visibleSpecs.flatMap((spec) => spec.permissions.map((permission) => permission.flag));
	const missing = (flag: bigint) => !isOwner && (editorPermissions & flag) !== flag;
	const loses = (flag: bigint, state: PermissionState) =>
		stateOf(flag, target) !== state && (ownLoss(target, applyState([flag], state, target)) & flag) !== 0n;

	const applyBulk = (state: PermissionState) => {
		setSheetOpen(false);
		if (!canEditRef.current) return;
		const changing = visibleFlags.filter((flag) => stateOf(flag, target) !== state);
		const editable = changing.filter((flag) => !missing(flag));
		let safe = editable.filter((flag) => !loses(flag, state));
		for (let attempt = 0; attempt < editable.length; attempt++) {
			const lost = ownLoss(target, applyState(safe, state, target));
			if (lost === 0n) break;
			const next = safe.filter((flag) => (lost & flag) === 0n);
			if (next.length === safe.length) {
				safe = [];
				break;
			}
			safe = next;
		}
		setSkipped({
			loss: editable.length - safe.length,
			missing: changing.length - editable.length,
			none: safe.length === 0,
		});
		onChange(applyState(safe, state, target));
		setAnnounceNonce((value) => value + 1);
	};
	const bulkGroups: Array<MenuGroupType> = [
		{
			items: [
				{
					icon: (
						<XIcon
							weight="bold"
							data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.x-icon"
						/>
					),
					label: i18n._(M.DENY_SHOWN),
					onClick: () => applyBulk('DENY'),
				},
				{
					icon: (
						<MinusIcon
							weight="bold"
							data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.minus-icon"
						/>
					),
					label: i18n._(M.DEFAULT_SHOWN),
					onClick: () => applyBulk('NEUTRAL'),
				},
				{
					icon: (
						<CheckIcon
							weight="bold"
							data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.check-icon"
						/>
					),
					label: i18n._(M.ALLOW_SHOWN),
					onClick: () => applyBulk('ALLOW'),
				},
			],
		},
	];
	const openBulkMenu = (event: React.MouseEvent<HTMLButtonElement>) => {
		if (visibleFlags.length === 0) return;
		if (MobileLayout.enabled) {
			setSheetOpen(true);
			return;
		}
		ContextMenuCommands.openFromElementBottomRight(event, () => (
			<DataMenuRenderer
				groups={bulkGroups}
				data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.open-bulk-menu.data-menu-renderer"
			/>
		));
	};

	const skippedLines: Array<string> = [];
	if (skipped.none && (skipped.loss > 0 || skipped.missing > 0)) {
		if (skipped.loss > 0 && skipped.missing > 0) {
			skippedLines.push(i18n._(M.BULK_NOTHING_BOTH, {loss: skipped.loss, missing: skipped.missing}));
		} else {
			skippedLines.push(i18n._(skipped.loss > 0 ? M.BULK_NOTHING_LOSS : M.BULK_NOTHING_MISSING));
		}
	} else if (skipped.loss > 0 && skipped.missing > 0) {
		skippedLines.push(
			i18n._(M.BULK_SKIPPED_BOTH, {
				total: skipped.loss + skipped.missing,
				loss: skipped.loss,
				missing: skipped.missing,
			}),
		);
	} else if (skipped.loss > 0) skippedLines.push(i18n._(M.BULK_SKIPPED, {count: skipped.loss}));
	else if (skipped.missing > 0) skippedLines.push(i18n._(M.BULK_SKIPPED_MISSING, {count: skipped.missing}));
	const liveParts = [...skippedLines];
	if (searching) liveParts.push(i18n._(M.PERMISSION_RESULTS, {count: visibleFlags.length}));
	const liveMessage = liveParts.join(' ') + (announceNonce % 2 === 1 ? ' ' : '');
	const setHereEmpty = visibleSpecs.length === 0 && filter === 'set' && !searching;

	const privateDenyReason = channel.isGuildCategory()
		? M.WARNING_DENY_REMOVES_USE_PRIVATE_CATEGORY
		: M.WARNING_DENY_REMOVES_USE_PRIVATE;
	const rowStates = (flag: bigint) => {
		const blocked = new Set<PermissionState>();
		let disabled = false;
		let reason: string | null = null;
		if (canEdit && missing(flag)) {
			disabled = true;
			reason = i18n._(M.REASON_MISSING);
		} else if (canEdit) {
			const loseDefault = loses(flag, 'NEUTRAL');
			const loseDeny = loses(flag, 'DENY');
			if (loseDefault && loseDeny) {
				disabled = true;
				reason = i18n._(M.REASON_WOULD_REMOVE_OWN);
			} else if (loseDeny) {
				blocked.add('DENY');
				reason = i18n._(isEveryone && flag === Permissions.VIEW_CHANNEL ? privateDenyReason : M.WARNING_DENY_REMOVES);
			} else if (loseDefault) {
				blocked.add('NEUTRAL');
				reason = i18n._(M.WARNING_DEFAULT_REMOVES);
			}
		}
		return {blocked, disabled, reason};
	};
	const extraFor = (flag: bigint) => {
		const {reason} = rowStates(flag);
		const outcome = resolveOverrideOutcome(
			{everyoneId: guild.id, ownerId: guild.ownerId, roles, overwrites: overwritesById, target, memberRoleIds},
			flag,
		);
		const explanation =
			outcome.withoutThisOverride != null
				? i18n._(M.WITHOUT_PREFIX, {text: describeResult(i18n, guild, outcome.withoutThisOverride, isEveryone)})
				: i18n._(M.RESULT_PREFIX, {text: describeResult(i18n, guild, outcome.result, isEveryone)});
		return (
			<>
				{reason != null && (
					<SettingNote
						tone="reason"
						data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.extra-for.setting-note"
					>
						{reason}
					</SettingNote>
				)}
				<SettingNote
					tone="plain"
					data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.extra-for.setting-note--2"
				>
					{explanation}
				</SettingNote>
			</>
		);
	};

	const removeButton = (
		<Button
			variant="secondary"
			small={true}
			leftIcon={
				<TrashIcon
					size={remFromPx(18)}
					data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.trash-icon"
				/>
			}
			onClick={onRemove}
			disabled={removeBlockedReason != null}
			aria-describedby={removeBlockedReason != null ? removeReasonId : undefined}
			data-flx="channel.channel-tabs.channel-permissions-tab.button.delete-override"
		>
			{i18n._(M.REMOVE_OVERRIDE)}
		</Button>
	);
	return (
		<>
			{isMobile && (
				<div className={styles.mobileBackRow} data-flx="channel.channel-tabs.channel-permissions-tab.mobile-back-row">
					<Button
						variant="secondary"
						small={true}
						leftIcon={
							<ArrowLeftIcon
								size={remFromPx(16)}
								data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.back-icon"
							/>
						}
						onClick={onMobileBack}
						data-flx="channel.channel-tabs.channel-permissions-tab.button.mobile-back"
					>
						{i18n._(M.BACK_TO_OVERRIDES)}
					</Button>
				</div>
			)}
			<div className={styles.sectionRow} data-flx="channel.channel-tabs.channel-permissions-tab.section-row">
				<div className={styles.sectionHeader} data-flx="channel.channel-tabs.channel-permissions-tab.section-header">
					<div
						className={styles.editorTitleRow}
						data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.editor-title-row"
					>
						<OverwriteLeading
							overwrite={target}
							isEveryone={isEveryone}
							color={target.type === 0 ? guild.roles[target.id]?.color : undefined}
							user={target.type === 1 ? (Users.getUser(target.id) ?? null) : null}
							guildId={guild.id}
							data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.overwrite-leading"
						/>
						<h2
							ref={headingRef}
							tabIndex={-1}
							className={styles.sectionTitle}
							data-flx="channel.channel-tabs.channel-permissions-tab.section-title"
						>
							{name}
						</h2>
					</div>
					<p className={styles.subtleText} data-flx="channel.channel-tabs.channel-permissions-tab.subtle-text">
						{subjectText}
					</p>
					{!isEveryone && canEdit && removeBlockedReason != null && (
						<SettingNote
							id={removeReasonId}
							tone="reason"
							data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.remove-blocked-reason"
						>
							{removeBlockedReason}
						</SettingNote>
					)}
				</div>
				{!isEveryone && canEdit && removeButton}
			</div>
			<div className={styles.permSearchRow} data-flx="channel.channel-tabs.channel-permissions-tab.perm-search-row">
				<ClearableSearchInput
					ref={searchRef}
					value={query}
					onChange={changeQuery}
					placeholder={i18n._(M.SEARCH_PERMISSIONS)}
					className={styles.permSearchInput}
					data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.perm-search-input.change-query"
				/>
				<LayoutToggleButtonsRedesign data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.layout-toggle-buttons" />
			</div>
			<div
				className={styles.permFilterRow}
				data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.perm-filter-row"
			>
				<SegmentedTabs
					tabs={[
						{id: 'all', label: i18n._(M.FILTER_ALL)},
						{id: 'set', label: i18n._(M.FILTER_SET_HERE)},
					]}
					selectedTab={filter}
					onTabChange={changeFilter}
					ariaLabel={i18n._(M.PERMISSION_FILTER)}
					semantics="radio"
					className={styles.permFilter}
					data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.perm-filter"
				/>
				{canEdit && (
					<Button
						variant="secondary"
						aria-haspopup="menu"
						disabled={visibleFlags.length === 0}
						rightIcon={
							<CaretDownIcon
								size={remFromPx(14)}
								weight="bold"
								data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.caret-down-icon"
							/>
						}
						onClick={openBulkMenu}
						data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.button.open-bulk-menu"
					>
						{i18n._(M.SET_SHOWN)}
					</Button>
				)}
			</div>
			{skippedLines.length > 0 && (
				<WarningAlert data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.warning-alert">
					{skippedLines.join(' ')}
				</WarningAlert>
			)}
			<span
				className={styles.srOnly}
				role="status"
				aria-live="polite"
				data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.sr-only"
			>
				{liveMessage}
			</span>
			{setHereEmpty && (
				<div
					className={styles.emptyState}
					data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.empty-state"
				>
					<p data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.p">
						{i18n._(M.NOTHING_SET_HERE)}
					</p>
					<Button
						variant="secondary"
						small={true}
						onClick={() => {
							changeFilter('all');
							searchRef.current?.focus();
						}}
						data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.button.change-filter"
					>
						{i18n._(M.SHOW_ALL)}
					</Button>
				</div>
			)}
			{visibleSpecs.length === 0 && !setHereEmpty && (
				<p
					className={styles.emptyState}
					data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.empty-state--2"
				>
					{i18n._(M.NO_PERMISSIONS_MATCH)}
				</p>
			)}
			{visibleSpecs.length > 0 && (
				<div className={styles.permCategories} data-flx="channel.channel-tabs.channel-permissions-tab.perm-categories">
					{visibleSpecs.map((spec, index) => (
						<PermissionOverwriteCategory
							key={spec.title}
							spec={spec}
							allow={target.allow}
							deny={target.deny}
							onPermissionChange={(flag, state) => {
								setSkipped({loss: 0, missing: 0, none: false});
								onChange(applyState([flag], state, target));
							}}
							disabled={!canEdit}
							isPermissionDisabled={(flag) => rowStates(flag).disabled}
							getBlockedStates={(flag) => rowStates(flag).blocked}
							getPermissionExtra={extraFor}
							stateLabels={stateLabels}
							isFirst={index === 0}
							data-flx="channel.channel-tabs.channel-permissions-tab.permission-overwrite-category"
						/>
					))}
				</div>
			)}
			{sheetOpen && (
				<MenuBottomSheet
					isOpen={true}
					onClose={() => setSheetOpen(false)}
					title={name}
					groups={bulkGroups}
					data-flx="channel.channel-tabs.channel-permissions-tab.permission-editor-panel.menu-bottom-sheet"
				/>
			)}
		</>
	);
});
