// SPDX-License-Identifier: AGPL-3.0-or-later

import {DOWNLOADS_ACTIVE_DESCRIPTOR, DOWNLOADS_DESCRIPTOR} from '@app/features/app/components/layout/DownloadsMessages';
import colorStyles from '@app/features/desktop_tabs/components/TabGroupColors.module.css';
import {
	GROUP_LABEL_DESCRIPTOR,
	GROUP_WITH_MENTIONS_DESCRIPTOR,
	GROUP_WITH_UNREAD_DESCRIPTOR,
	UNNAMED_GROUP_DESCRIPTOR,
} from '@app/features/desktop_tabs/components/TabGroupMessages';
import {TabGlyph} from '@app/features/desktop_tabs/components/TabIcons';
import {
	formatElapsed,
	labelledTabIds,
	labelledWithPartner,
	layoutTabs,
	type OverflowFade,
	readOverflowFade,
	type TabLayout,
} from '@app/features/desktop_tabs/components/TabStripLayout';
import {
	BACK_DESCRIPTOR,
	CLOSE_TAB_DESCRIPTOR,
	FORWARD_DESCRIPTOR,
	NEW_TAB_DESCRIPTOR,
	TAB_CAP_TOOLTIP_DESCRIPTOR,
	TAB_IN_CALL_DESCRIPTOR,
	TAB_IN_SPLIT_VIEW_DESCRIPTOR,
	TAB_WITH_MENTIONS_DESCRIPTOR,
	TAB_WITH_UNREAD_DESCRIPTOR,
	TABS_LABEL_DESCRIPTOR,
} from '@app/features/desktop_tabs/components/TabStripMessages';
import {type TabStripDragRules, useTabStripMotion} from '@app/features/desktop_tabs/components/useTabStripMotion';
import {
	groupIdOfStripItem,
	groupStripItemId,
	type LocationSplit,
	type LocationTab,
	type TabGroup,
} from '@app/features/desktop_tabs/model/TabStripModel';
import {GuildAcronym} from '@app/features/guild/components/GuildAcronym';
import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import {FluxerIconMark} from '@app/features/ui/components/icons/FluxerIconMark';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import FocusRingManager from '@app/features/ui/focus_ring/FocusRingManager';
import FocusRingScope from '@app/features/ui/focus_ring/FocusRingScope';
import {installFocusRingKeyboardMode} from '@app/features/ui/focus_ring/KeyboardModeInput';
import {ArrowLeftIcon, ArrowRightIcon} from '@app/features/ui/icons/DirectionalIcons';
import styles from '@app/tabstrip/StripApp.module.css';
import {
	CANCEL_SIGN_IN_DESCRIPTOR,
	CANT_REACH_HOST_DESCRIPTOR,
	NEW_TAB_ACCOUNTS_DESCRIPTOR,
	NOT_LOADED_DESCRIPTOR,
	STOPPED_WORKING_DESCRIPTOR,
	TAB_ACCOUNT_CRASHED_DESCRIPTOR,
	TAB_ACCOUNT_NOT_LOADED_DESCRIPTOR,
	TAB_ACCOUNT_OFFLINE_DESCRIPTOR,
	TAB_OF_ACCOUNT_DESCRIPTOR,
} from '@app/tabstrip/StripMessages';
import {anchorBelow, anchorFromEvent, fillLabel, StripOverlayLayer, tooltipHandlers} from '@app/tabstrip/StripPopovers';
import type {StripStore, TabLook} from '@app/tabstrip/StripStore';
import {splitGraphemes} from '@fluxer/constants/src/GraphemeUtils';
import {
	DESKTOP_TABS_MAX_GLOBAL_TABS,
	type DesktopStripAccount,
	type DesktopStripAPI,
	type DesktopStripCommand,
	type DesktopStripState,
	type DesktopStripWindowControl,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {NATIVE_TITLEBAR_CONTROL_ICON_PATH} from '@fluxer/desktop_ipc/src/NativeTitlebarShell';
import {i18n} from '@lingui/core';
import {
	CaretDownIcon,
	DownloadSimpleIcon,
	PlusIcon,
	PushPinIcon,
	SignInIcon,
	SpeakerHighIcon,
	SquareSplitHorizontalIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef, useState} from 'react';

const VOICE_TICK_MS = 1000;
const MAX_MENTION_COUNT = 99;
const MAX_CORNER_MENTION_COUNT = 9;
const BADGED_LABEL_EXTRA_PX = 32;
const STRIP_FOCUS_SELECTOR = '[role="tab"], [data-group-chip]';
const STRIP_TAB_STOP_SELECTOR = 'button:not([tabindex="-1"]):not(:disabled), [role="tab"][tabindex="0"]';
const RING_OFFSET = 2;
const CUT_MIN_VISIBLE_PX = 32;
const CUT_HIDDEN_PX = 16;

function useFocusWithin() {
	const [focusWithin, setFocusWithin] = useState(false);
	return {
		'data-focus-within': focusWithin ? '' : undefined,
		onFocus: () => setFocusWithin(true),
		onBlur: (event: React.FocusEvent<HTMLElement>) => {
			if (!(event.relatedTarget instanceof Node && event.currentTarget.contains(event.relatedTarget))) {
				setFocusWithin(false);
			}
		},
	};
}

function initialOf(text: string): string {
	return (splitGraphemes(text.trim())[0] ?? '').toUpperCase();
}

function accountName(account: DesktopStripAccount, state: DesktopStripState): string {
	return fillLabel(state.labels.usernameOnHost, {
		username: isolateBidi(account.username),
		host: isolateBidi(account.host),
	});
}

function useNow(active: boolean): number {
	const [now, setNow] = useState(() => Date.now());
	useEffect(() => {
		if (!active) return;
		setNow(Date.now());
		const timer = window.setInterval(() => setNow(Date.now()), VOICE_TICK_MS);
		return () => window.clearInterval(timer);
	}, [active]);
	return now;
}

function TabIcon({look}: {readonly look: TabLook}) {
	if (look.iconUrl !== null) {
		return (
			<img
				className={clsx(styles.iconImage, look.iconKind === 'avatar' ? styles.round : styles.rounded)}
				src={look.iconUrl}
				alt=""
				draggable={false}
				data-flx="tabstrip.strip-app.tab-icon.image"
			/>
		);
	}
	if (look.iconKind === 'guild') {
		return (
			<span className={styles.iconInitial} data-flx="tabstrip.strip-app.tab-icon.initial">
				<GuildAcronym name={look.iconName ?? look.label} data-flx="tabstrip.strip-app.tab-icon.acronym" />
			</span>
		);
	}
	return (
		<TabGlyph
			kind={look.iconKind === 'avatar' ? 'profile' : look.iconKind}
			size="16px"
			data-flx="tabstrip.strip-app.tab-icon.glyph"
		/>
	);
}

function BadgedTabIcon({look, accountBadged}: {readonly look: TabLook; readonly accountBadged: boolean}) {
	if (look.badgeKind === undefined) return <TabIcon look={look} data-flx="tabstrip.strip-app.badged-tab-icon.icon" />;
	return (
		<>
			<span
				className={clsx(styles.badgedFace, accountBadged && styles.badgedFaceStart)}
				data-flx="tabstrip.strip-app.badged-tab-icon.face"
			>
				<TabIcon look={look} data-flx="tabstrip.strip-app.badged-tab-icon.face-icon" />
			</span>
			<span
				className={clsx(styles.channelBadge, accountBadged && styles.channelBadgeStart)}
				data-flx="tabstrip.strip-app.badged-tab-icon.channel-badge"
			>
				<TabGlyph kind={look.badgeKind} size="10px" data-flx="tabstrip.strip-app.badged-tab-icon.channel-glyph" />
			</span>
		</>
	);
}

type BadgeMark = 'offline' | 'mention' | 'unread' | null;

function badgeMark(store: StripStore, account: DesktopStripAccount): BadgeMark {
	if (store.isOffline(account.accountRef)) return 'offline';
	if (account.state === 'ready' || account.state === 'loading') return null;
	if (account.mentions > 0) return 'mention';
	return account.unread ? 'unread' : null;
}

function accountStateLine(store: StripStore, account: DesktopStripAccount): string | null {
	if (store.isOffline(account.accountRef)) return i18n._(CANT_REACH_HOST_DESCRIPTOR, {host: isolateBidi(account.host)});
	if (account.state === 'unloaded') return i18n._(NOT_LOADED_DESCRIPTOR);
	if (account.state === 'crashed') return i18n._(STOPPED_WORKING_DESCRIPTOR);
	return null;
}

function AccountBadge({
	account,
	instanceIcons,
	mark,
}: {
	readonly account: DesktopStripAccount;
	readonly instanceIcons: boolean;
	readonly mark: BadgeMark;
}) {
	const image = instanceIcons ? account.instanceIconDataUrl : account.avatarDataUrl;
	let content: React.ReactNode;
	if (image !== null) {
		content = (
			<img
				className={styles.badgeImage}
				src={image}
				alt=""
				draggable={false}
				data-flx="tabstrip.strip-app.badge.image"
			/>
		);
	} else if (instanceIcons && !account.selfHosted) {
		content = <FluxerIconMark className={styles.badgeImage} aria-hidden data-flx="tabstrip.strip-app.badge.mark" />;
	} else {
		content = initialOf(instanceIcons ? account.host : account.displayName || account.username);
	}
	return (
		<span
			className={clsx(
				styles.badge,
				(account.state === 'unloaded' || account.state === 'crashed') && styles.badgeDimmed,
				account.state === 'loading' && styles.badgeLoading,
				mark === 'offline' && styles.badgeOffline,
			)}
			aria-hidden
			data-flx="tabstrip.strip-app.badge"
		>
			<span className={styles.badgeFace} data-flx="tabstrip.strip-app.badge.face">
				{content}
			</span>
			{mark !== null && (
				<span
					className={clsx(
						styles.badgeMark,
						mark === 'offline' && styles.badgeMarkOffline,
						mark === 'mention' && styles.badgeMarkMention,
					)}
					data-flx="tabstrip.strip-app.badge.mark"
				/>
			)}
		</span>
	);
}

function splitHalfOf(id: string, split: LocationSplit | null): 'start' | 'end' | null {
	if (split?.leftId === id) return 'start';
	return split?.rightId === id ? 'end' : null;
}

interface StripTabProps {
	readonly store: StripStore;
	readonly tab: LocationTab;
	readonly position: number;
	readonly iconOnly: boolean;
}

const StripTab = observer(function StripTab({store, tab, position, iconOnly}: StripTabProps) {
	const state = store.state as DesktopStripState;
	const look = store.look(tab);
	const descriptor = store.descriptors.get(tab.id);
	const active = store.shownFocusedTab?.id === tab.id;
	const split = store.model.pairedSplit;
	const splitHalf = splitHalfOf(tab.id, split);
	const splitShown = store.inShownSplit(tab);
	const account = store.account(tab.accountRef);
	const voiceSince = descriptor?.voiceSince ?? null;
	const now = useNow(voiceSince !== null);
	const mentions = active || splitShown ? 0 : (descriptor?.mentions ?? 0);
	const unread = !active && !splitShown && mentions === 0 && descriptor?.unread === true;
	const closable = store.model.canClose(tab.id, {evenIfPinned: false});
	const withAccount =
		store.showsAccounts && account !== undefined
			? i18n._(TAB_OF_ACCOUNT_DESCRIPTOR, {label: isolateBidi(look.label), account: accountName(account, state)})
			: look.label;
	let stateName: string | null = null;
	if (mentions > 0)
		stateName = i18n._(TAB_WITH_MENTIONS_DESCRIPTOR, {label: isolateBidi(withAccount), count: mentions});
	else if (unread) stateName = i18n._(TAB_WITH_UNREAD_DESCRIPTOR, {label: isolateBidi(withAccount)});
	const callName =
		voiceSince !== null
			? i18n._(TAB_IN_CALL_DESCRIPTOR, {label: stateName ?? isolateBidi(withAccount)})
			: (stateName ?? withAccount);
	const baseName = splitHalf === null ? callName : i18n._(TAB_IN_SPLIT_VIEW_DESCRIPTOR, {name: isolateBidi(callName)});
	let accessibleName = baseName;
	if (account !== undefined && store.isOffline(account.accountRef)) {
		accessibleName = i18n._(TAB_ACCOUNT_OFFLINE_DESCRIPTOR, {
			label: isolateBidi(baseName),
			host: isolateBidi(account.host),
		});
	} else if (account?.state === 'unloaded') {
		accessibleName = i18n._(TAB_ACCOUNT_NOT_LOADED_DESCRIPTOR, {label: isolateBidi(baseName)});
	} else if (account?.state === 'crashed') {
		accessibleName = i18n._(TAB_ACCOUNT_CRASHED_DESCRIPTOR, {label: isolateBidi(baseName)});
	}
	const close = () => store.closeTab(tab.id);
	const focusWithin = useFocusWithin();
	const badged = store.showsAccounts && account !== undefined;
	const tooltip = tooltipHandlers(store, () => {
		const lines = [look.label];
		if (account === undefined) return lines;
		if (store.showsAccounts) lines.push(accountName(account, state));
		const stateLine = accountStateLine(store, account);
		if (stateLine !== null) lines.push(stateLine);
		return lines;
	});
	return (
		<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.tab.focus-ring">
			<div
				role="tab"
				tabIndex={active ? 0 : -1}
				aria-selected={active}
				aria-label={accessibleName}
				aria-posinset={position}
				className={clsx(
					styles.tab,
					colorStyles.color,
					active && styles.tabActive,
					splitHalf === 'start' && styles.tabSplitStart,
					splitHalf === 'end' && styles.tabSplitEnd,
					splitShown && !active && styles.tabSplitPartner,
					voiceSince !== null && styles.tabInCall,
					iconOnly && styles.tabIconOnly,
					badged && styles.tabBadged,
				)}
				onClick={() => store.selectTab(tab.id)}
				onAuxClick={(event) => {
					if (event.button !== 1) return;
					event.preventDefault();
					close();
				}}
				onContextMenu={(event) => {
					event.preventDefault();
					store.openPopover({kind: 'tab', tabId: tab.id, anchor: anchorFromEvent(event)});
				}}
				onKeyDown={(event) => {
					if (event.target !== event.currentTarget) return;
					if (event.key === 'Enter' || event.key === ' ') {
						event.preventDefault();
						store.selectTab(tab.id);
					} else if ((event.key === 'Delete' || event.key === 'Backspace') && closable) {
						event.preventDefault();
						const container = event.currentTarget.closest<HTMLElement>('[role="tablist"]');
						close();
						window.requestAnimationFrame(() => focusActiveTab(container));
					} else if ((event.key === 'F10' && event.shiftKey) || event.key === 'ContextMenu') {
						event.preventDefault();
						store.openPopover({kind: 'tab', tabId: tab.id, anchor: anchorBelow(event.currentTarget, true)});
					}
				}}
				onPointerEnter={tooltip.onPointerEnter}
				onPointerLeave={tooltip.onPointerLeave}
				onPointerDown={tooltip.onPointerDown}
				{...focusWithin}
				data-tab-id={tab.id}
				data-strip-item={tab.id}
				data-strip-draggable=""
				data-group-color={tab.groupId === null ? undefined : store.model.group(tab.groupId)?.color}
				data-flx="tabstrip.strip-app.tab"
			>
				<span className={clsx(styles.icon, badged && styles.iconBadged)} data-flx="tabstrip.strip-app.tab.icon">
					<BadgedTabIcon look={look} accountBadged={badged} data-flx="tabstrip.strip-app.tab.tab-icon" />
					{badged && (
						<AccountBadge
							account={account}
							instanceIcons={state.instanceIcons}
							mark={badgeMark(store, account)}
							data-flx="tabstrip.strip-app.tab.account-badge"
						/>
					)}
				</span>
				{iconOnly && mentions > 0 && !badged && (
					<span className={styles.cornerCount} aria-hidden dir="ltr" data-flx="tabstrip.strip-app.tab.corner-count">
						{mentions > MAX_CORNER_MENTION_COUNT ? `${MAX_CORNER_MENTION_COUNT}+` : mentions}
					</span>
				)}
				{iconOnly && (unread || (mentions > 0 && badged)) && (
					<span
						className={clsx(styles.cornerMark, mentions > 0 && styles.cornerMarkMention)}
						aria-hidden
						data-flx="tabstrip.strip-app.tab.corner-mark"
					/>
				)}
				<span className={styles.label} dir="auto" data-flx="tabstrip.strip-app.tab.label">
					{look.label}
				</span>
				{splitHalf === 'start' && (
					<span className={styles.splitMark} aria-hidden data-flx="tabstrip.strip-app.tab.split-mark">
						<SquareSplitHorizontalIcon size={12} weight="fill" data-flx="tabstrip.strip-app.tab.split-icon" />
					</span>
				)}
				<span className={styles.trailing} data-flx="tabstrip.strip-app.tab.trailing">
					{!active && voiceSince !== null && (
						<span className={styles.voice} aria-hidden data-flx="tabstrip.strip-app.tab.voice">
							<SpeakerHighIcon size={12} weight="fill" data-flx="tabstrip.strip-app.tab.voice-icon" />
							<span className={styles.voiceTimer} dir="ltr" data-flx="tabstrip.strip-app.tab.voice-timer">
								{formatElapsed(now - voiceSince)}
							</span>
						</span>
					)}
					{mentions > 0 && (
						<span className={styles.mentionCount} aria-hidden dir="ltr" data-flx="tabstrip.strip-app.tab.mentions">
							{mentions > MAX_MENTION_COUNT ? `${MAX_MENTION_COUNT}+` : mentions}
						</span>
					)}
					{unread && <span className={styles.unreadDot} data-flx="tabstrip.strip-app.tab.unread" />}
					{(tab.pinned || closable) && (
						<span
							className={clsx(styles.actionSlot, !tab.pinned && styles.actionSlotCollapsible)}
							data-flx="tabstrip.strip-app.tab.action-slot"
						>
							{tab.pinned ? (
								<span className={styles.pin} data-flx="tabstrip.strip-app.tab.pin">
									<PushPinIcon size={12} weight="fill" data-flx="tabstrip.strip-app.tab.pin-icon" />
								</span>
							) : (
								<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.tab.close.focus-ring">
									<button
										type="button"
										tabIndex={-1}
										className={styles.slotButton}
										aria-label={i18n._(CLOSE_TAB_DESCRIPTOR)}
										onClick={(event) => {
											event.stopPropagation();
											close();
										}}
										data-flx="tabstrip.strip-app.tab.close"
									>
										<XIcon size={12} weight="bold" data-flx="tabstrip.strip-app.tab.close-icon" />
									</button>
								</FocusRing>
							)}
						</span>
					)}
				</span>
			</div>
		</FocusRing>
	);
});

const StripGroupChip = observer(function StripGroupChip({
	store,
	group,
}: {
	readonly store: StripStore;
	readonly group: TabGroup;
}) {
	const name = group.name === '' ? i18n._(UNNAMED_GROUP_DESCRIPTOR) : group.name;
	const tabs = store.model.groupTabs(group.id);
	const hidden = group.collapsed ? tabs.filter((tab) => tab.id !== store.model.activeId) : [];
	const mentions = hidden.reduce((total, tab) => total + (store.descriptors.get(tab.id)?.mentions ?? 0), 0);
	const unread = mentions === 0 && hidden.some((tab) => store.descriptors.get(tab.id)?.unread === true);
	const label = i18n._(GROUP_LABEL_DESCRIPTOR, {name, count: tabs.length});
	let accessibleName = label;
	if (mentions > 0) accessibleName = i18n._(GROUP_WITH_MENTIONS_DESCRIPTOR, {label, count: mentions});
	else if (unread) accessibleName = i18n._(GROUP_WITH_UNREAD_DESCRIPTOR, {label});
	return (
		<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.group-chip.focus-ring">
			<button
				type="button"
				tabIndex={-1}
				className={clsx(styles.groupChip, colorStyles.color, group.name === '' && styles.groupChipUnnamed)}
				aria-expanded={!group.collapsed}
				aria-label={accessibleName}
				onClick={() => store.model.toggleGroupCollapsed(group.id)}
				onContextMenu={(event) => {
					event.preventDefault();
					store.openPopover({kind: 'group', groupId: group.id, anchor: anchorFromEvent(event)});
				}}
				onKeyDown={(event) => {
					if (!((event.key === 'F10' && event.shiftKey) || event.key === 'ContextMenu')) return;
					event.preventDefault();
					store.openPopover({kind: 'group', groupId: group.id, anchor: anchorBelow(event.currentTarget, true)});
				}}
				data-group-color={group.color}
				data-group-chip=""
				data-group-chip-id={group.id}
				data-strip-item={groupStripItemId(group.id)}
				data-strip-draggable=""
				data-collapsed-group={group.collapsed ? group.id : undefined}
				data-flx="tabstrip.strip-app.group-chip"
			>
				{group.name === '' ? (
					<span className={styles.groupDot} data-flx="tabstrip.strip-app.group-chip.dot" />
				) : (
					<span className={styles.groupName} dir="auto" data-flx="tabstrip.strip-app.group-chip.name">
						{group.name}
					</span>
				)}
				{mentions > 0 && (
					<span className={styles.mentionCount} aria-hidden dir="ltr" data-flx="tabstrip.strip-app.group-chip.mentions">
						{mentions > MAX_MENTION_COUNT ? `${MAX_MENTION_COUNT}+` : mentions}
					</span>
				)}
				{unread && <span className={styles.unreadDot} data-flx="tabstrip.strip-app.group-chip.unread" />}
				<CaretDownIcon
					size={10}
					weight="bold"
					className={clsx(styles.groupCaret, group.collapsed && styles.groupCaretCollapsed)}
					data-flx="tabstrip.strip-app.group-chip.caret"
				/>
			</button>
		</FocusRing>
	);
});

const PendingTab = observer(function PendingTab({
	store,
	api,
	account,
}: {
	readonly store: StripStore;
	readonly api: DesktopStripAPI;
	readonly account: DesktopStripAccount;
}) {
	const label = (store.state as DesktopStripState).labels.signIn;
	const focusWithin = useFocusWithin();
	return (
		<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.pending.focus-ring">
			<div
				role="tab"
				tabIndex={account.selected ? 0 : -1}
				aria-selected={account.selected}
				aria-label={label}
				className={clsx(styles.tab, account.selected && styles.tabActive)}
				onClick={() => api.focusAccount(account.railId)}
				onKeyDown={(event) => {
					if (event.target !== event.currentTarget || (event.key !== 'Enter' && event.key !== ' ')) return;
					event.preventDefault();
					api.focusAccount(account.railId);
				}}
				{...focusWithin}
				data-flx="tabstrip.strip-app.pending"
			>
				<span className={styles.icon} data-flx="tabstrip.strip-app.pending.icon">
					<SignInIcon size={16} weight="fill" data-flx="tabstrip.strip-app.pending.sign-in-icon" />
				</span>
				<span className={styles.label} dir="auto" data-flx="tabstrip.strip-app.pending.label">
					{label}
				</span>
				{store.signedInAccounts.length > 0 && (
					<span className={styles.trailing} data-flx="tabstrip.strip-app.pending.trailing">
						<span className={styles.actionSlot} data-flx="tabstrip.strip-app.pending.action-slot">
							<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.pending.cancel.focus-ring">
								<button
									type="button"
									tabIndex={-1}
									className={styles.slotButton}
									aria-label={i18n._(CANCEL_SIGN_IN_DESCRIPTOR)}
									onClick={(event) => {
										event.stopPropagation();
										api.cancelSignIn();
									}}
									data-flx="tabstrip.strip-app.pending.cancel"
								>
									<XIcon size={12} weight="bold" data-flx="tabstrip.strip-app.pending.cancel-icon" />
								</button>
							</FocusRing>
						</span>
					</span>
				)}
			</div>
		</FocusRing>
	);
});

function WindowControls({state, api}: {readonly state: DesktopStripState; readonly api: DesktopStripAPI}) {
	const controls: ReadonlyArray<{
		readonly control: DesktopStripWindowControl;
		readonly icon: keyof typeof NATIVE_TITLEBAR_CONTROL_ICON_PATH;
		readonly label: string;
	}> = [
		{control: 'minimize', icon: 'minimize', label: state.labels.windowMinimize},
		state.maximized
			? {control: 'maximize', icon: 'restore', label: state.labels.windowRestore}
			: {control: 'maximize', icon: 'maximize', label: state.labels.windowMaximize},
		{control: 'close', icon: 'close', label: state.labels.windowClose},
	];
	return (
		<div className={styles.windowControls} data-flx="tabstrip.strip-app.window-controls">
			{controls.map(({control, icon, label}) => (
				<FocusRing key={control} offset={RING_OFFSET} data-flx="tabstrip.strip-app.window-control.focus-ring">
					<button
						type="button"
						tabIndex={-1}
						className={clsx(styles.windowControl, control === 'close' && styles.windowClose)}
						aria-label={label}
						onClick={() => api.windowControl(control)}
						data-flx="tabstrip.strip-app.window-control"
					>
						<svg
							viewBox="0 0 256 256"
							fill="currentColor"
							aria-hidden
							data-flx="tabstrip.strip-app.window-control.icon"
						>
							<path d={NATIVE_TITLEBAR_CONTROL_ICON_PATH[icon]} data-flx="tabstrip.strip-app.window-control.path" />
						</svg>
					</button>
				</FocusRing>
			))}
		</div>
	);
}

function focusActiveTab(container: HTMLElement | null): void {
	const target =
		container?.querySelector<HTMLElement>('[role="tab"][aria-selected="true"]') ??
		container?.querySelector<HTMLElement>(STRIP_FOCUS_SELECTOR);
	target?.focus();
}

function moveFocus(container: HTMLElement | null, move: 1 | -1 | 'first' | 'last'): void {
	if (container === null) return;
	const tabs = Array.from(container.querySelectorAll<HTMLElement>(STRIP_FOCUS_SELECTOR));
	if (move === 'first' || move === 'last') {
		tabs[move === 'first' ? 0 : tabs.length - 1]?.focus();
		return;
	}
	const index = tabs.indexOf(document.activeElement as HTMLElement);
	if (index !== -1) tabs[(index + move + tabs.length) % tabs.length]?.focus();
}

function hasTabStop(root: HTMLElement, from: Element, backward: boolean): boolean {
	const side = backward ? Node.DOCUMENT_POSITION_PRECEDING : Node.DOCUMENT_POSITION_FOLLOWING;
	return Array.from(root.querySelectorAll(STRIP_TAB_STOP_SELECTOR)).some(
		(stop) => stop !== from && !stop.contains(from) && (from.compareDocumentPosition(stop) & side) !== 0,
	);
}

function keptLabelled(
	tabs: ReadonlyArray<LocationTab>,
	activeId: string | null,
	layout: TabLayout,
	previous: ReadonlySet<string>,
): ReadonlySet<string> {
	const activeIndex = tabs.findIndex((tab) => tab.id === activeId);
	if (layout.fit === 'full' || activeIndex === -1) return labelledTabIds(tabs, activeId, layout);
	const kept = tabs.flatMap((tab, index) => (tab.id !== activeId && previous.has(tab.id) ? [{id: tab.id, index}] : []));
	const dropOrder = [...kept].sort((left, right) => {
		const leftAfter = left.index > activeIndex;
		const rightAfter = right.index > activeIndex;
		if (leftAfter !== rightAfter) return leftAfter ? -1 : 1;
		return Math.abs(right.index - activeIndex) - Math.abs(left.index - activeIndex);
	});
	const labelled = new Set(
		dropOrder.slice(Math.max(0, kept.length - layout.labelledInactive)).map((entry) => entry.id),
	);
	for (const id of labelledTabIds(tabs, activeId, {fit: 'compact', labelledInactive: tabs.length})) {
		if (labelled.size >= layout.labelledInactive) break;
		labelled.add(id);
	}
	return labelled;
}

function trimOverflow(tablist: HTMLElement, rtl: boolean): void {
	tablist.style.maxWidth = '';
	const width = tablist.clientWidth;
	if (tablist.scrollWidth <= width + 1) return;
	const bounds = tablist.getBoundingClientRect();
	const scrolled = rtl ? -tablist.scrollLeft : tablist.scrollLeft;
	const edge = scrolled + width;
	const spans = Array.from(tablist.children).map((item) => {
		const rect = item.getBoundingClientRect();
		const start = (rtl ? bounds.right - rect.right : rect.left - bounds.left) + scrolled;
		return {start, end: start + rect.width};
	});
	const cut = spans.findIndex((span) => span.start < edge && span.end > edge);
	const before = spans[cut - 1];
	if (cut < 1 || before === undefined || edge - spans[cut].start >= CUT_MIN_VISIBLE_PX) return;
	const target = Math.min(
		before.end - CUT_HIDDEN_PX / 2,
		Math.max(before.start + CUT_MIN_VISIBLE_PX, before.end - CUT_HIDDEN_PX),
	);
	if (target <= scrolled) return;
	tablist.style.maxWidth = `${width - (edge - target)}px`;
}

function dragRules(store: StripStore): TabStripDragRules {
	const model = store.model;
	return {
		slotsFor: (id) => {
			const groupId = groupIdOfStripItem(id);
			return groupId === null ? model.slotsFor(id) : model.groupSlotsFor(groupId);
		},
		blockOf: (id) => {
			const groupId = groupIdOfStripItem(id);
			if (groupId === null) return [id];
			return [
				id,
				...model.stripItems.flatMap((item) =>
					item.kind === 'tab' && item.tab.groupId === groupId ? [item.tab.id] : [],
				),
			];
		},
		colorOf: (id, groupId) => {
			if (groupIdOfStripItem(id) !== null) return undefined;
			return groupId === null ? 'none' : (model.group(groupId)?.color ?? 'none');
		},
		place: (id, slot) => {
			const groupId = groupIdOfStripItem(id);
			if (groupId === null) model.placeTab(id, slot);
			else model.placeGroup(groupId, slot);
		},
		canSplit: store.canDropToSplit,
		split: model.dropToSplit,
		showSplitDrop: model.showSplitDrop,
		dragging: store.setDragging,
	};
}

function shortcutCommand(event: React.KeyboardEvent, mac: boolean): DesktopStripCommand | null {
	const mod = mac ? event.metaKey : event.ctrlKey;
	const key = event.key.toLowerCase();
	if (event.altKey) return null;
	if (mod && !event.shiftKey && key === 't') return {name: 'tabs_new', accountRef: null};
	if (mod && !event.shiftKey && key === 'w') return {name: 'tabs_close', accountRef: null};
	if (mod && event.shiftKey && key === 'p') return {name: 'tabs_toggle_pin', accountRef: null};
	if (mod && event.shiftKey && event.code === 'Backslash') return {name: 'tabs_toggle_split', accountRef: null};
	if (!event.ctrlKey || event.metaKey) return null;
	if (event.key === 'Tab') return {name: event.shiftKey ? 'tabs_prev' : 'tabs_next', accountRef: null};
	const digit = /^Digit([1-9])$/u.exec(event.code);
	if (event.shiftKey && digit !== null) return {name: 'tabs_slot', slot: Number(digit[1]), accountRef: null};
	return null;
}

function moveFocusedItem(store: StripStore, event: React.KeyboardEvent, rtl: boolean): boolean {
	if (!event.ctrlKey || !event.shiftKey || (event.key !== 'PageUp' && event.key !== 'PageDown')) return false;
	const step = (event.key === 'PageDown') !== rtl ? 1 : -1;
	const focused = document.activeElement as HTMLElement | null;
	const groupId = focused?.closest<HTMLElement>('[data-group-chip-id]')?.dataset.groupChipId;
	if (groupId !== undefined) {
		store.model.shiftGroup(groupId, step);
		return true;
	}
	const tabId = focused?.closest<HTMLElement>('[data-tab-id]')?.dataset.tabId ?? store.model.activeId;
	if (tabId !== null && tabId !== undefined) store.model.shiftTab(tabId, step);
	return true;
}

function revealItem(target: EventTarget): void {
	if (target instanceof HTMLElement && target.matches(STRIP_FOCUS_SELECTOR)) {
		target.scrollIntoView({block: 'nearest', inline: 'nearest'});
	}
}

export const StripApp = observer(function StripApp({
	store,
	api,
}: {
	readonly store: StripStore;
	readonly api: DesktopStripAPI;
}) {
	const rootRef = useRef<HTMLDivElement>(null);
	const dragRef = useRef<HTMLDivElement>(null);
	const tabsRef = useRef<HTMLDivElement>(null);
	const addRef = useRef<HTMLButtonElement>(null);
	const [layout, setLayout] = useState<TabLayout>({fit: 'full', labelledInactive: 0});
	const [fade, setFade] = useState<OverflowFade>('none');
	const labelledRef = useRef<ReadonlySet<string>>(new Set());
	const state = store.state;
	const model = store.model;
	const items = model.stripItems;
	const tabs = model.visibleTabs;
	const pending = store.pendingAccount;
	const activeId = pending?.selected === true ? null : model.focusedTabId;
	const anchorId = pending?.selected === true ? null : model.activeId;
	const shownSplit = model.shownSplit;
	const activeTab = model.activeTab;
	const partnerId =
		anchorId !== null && shownSplit !== null && activeTab !== null && store.isShown(activeTab)
			? shownSplit.rightId
			: null;
	const orderKey = items
		.map((item) =>
			item.kind === 'group'
				? `group:${item.group.id}:${item.group.collapsed}:${item.group.color}:${item.group.name}`
				: `${item.tab.id}:${item.tab.groupId ?? ''}`,
		)
		.join(' ');
	const tabCount = tabs.length + (pending === undefined ? 0 : 1);
	const badged = store.showsAccounts;
	const rtl = state?.direction === 'rtl';
	useEffect(() => {
		if (state === null) return;
		const root = document.documentElement;
		root.dataset.theme = state.theme;
		root.dir = state.direction;
		root.lang = i18n.locale;
		root.style.setProperty('--ui-scale', String(state.uiScale));
	}, [state]);
	useEffect(() => {
		const stopKeyboardMode = installFocusRingKeyboardMode(window);
		const stop = api.onKeyboardFocus(() => {
			FocusRingManager.setRingsEnabled(true);
			focusActiveTab(tabsRef.current);
		});
		return () => {
			stopKeyboardMode();
			stop();
		};
	}, [api]);
	useLayoutEffect(() => {
		const root = rootRef.current;
		const tablist = tabsRef.current;
		const add = addRef.current;
		const drag = dragRef.current;
		if (root === null || tablist === null || add === null || drag === null) return;
		const measure = () => {
			const rootStyle = getComputedStyle(root);
			const gap = Number.parseFloat(rootStyle.columnGap) || 0;
			const tabGap = Number.parseFloat(getComputedStyle(tablist).columnGap) || 0;
			let reserved = Number.parseFloat(getComputedStyle(drag).minWidth) || 0;
			for (const child of Array.from(root.children)) {
				if (child !== tablist && child !== add.parentElement && child !== drag) {
					reserved += child.getBoundingClientRect().width + gap;
				}
			}
			for (const chip of tablist.querySelectorAll('[data-group-chip]')) {
				reserved += chip.getBoundingClientRect().width + tabGap;
			}
			const available =
				root.clientWidth -
				(Number.parseFloat(rootStyle.paddingInlineStart) || 0) -
				(Number.parseFloat(rootStyle.paddingInlineEnd) || 0) -
				(add.parentElement ?? add).getBoundingClientRect().width -
				gap -
				reserved;
			const next = layoutTabs(tabCount, available, tabGap, 1, badged ? BADGED_LABEL_EXTRA_PX : 0, partnerId !== null);
			setLayout((current) =>
				current.fit === next.fit && current.labelledInactive === next.labelledInactive ? current : next,
			);
			trimOverflow(tablist, rtl);
			setFade(readOverflowFade(tablist));
		};
		const onScroll = () => setFade(readOverflowFade(tablist));
		measure();
		const observer = new ResizeObserver(measure);
		observer.observe(root);
		tablist.addEventListener('scroll', onScroll, {passive: true});
		return () => {
			observer.disconnect();
			tablist.removeEventListener('scroll', onScroll);
		};
	}, [
		tabCount,
		orderKey,
		badged,
		rtl,
		store.loaded,
		state?.navigationBar,
		state?.windowControls,
		store.signedInAccounts.length > 1,
		store.downloads.length > 0,
		partnerId,
	]);
	useLayoutEffect(() => {
		const tablist = tabsRef.current;
		if (activeId === null || tablist === null) return;
		const pair = anchorId === null || partnerId === null ? [] : [anchorId, partnerId];
		for (const id of [...pair.filter((tabId) => tabId !== activeId), activeId]) {
			tablist.querySelector(`[data-tab-id="${CSS.escape(id)}"]`)?.scrollIntoView({block: 'nearest', inline: 'nearest'});
		}
	}, [activeId, anchorId, partnerId, layout]);
	const labelled = labelledWithPartner(tabs, anchorId, partnerId, layout, (kept, id, fit) =>
		keptLabelled(kept, id, fit, labelledRef.current),
	);
	useLayoutEffect(() => {
		labelledRef.current = anchorId === null ? labelled : new Set([...labelled, anchorId]);
		const tablist = tabsRef.current;
		if (tablist === null) return;
		trimOverflow(tablist, rtl);
		setFade(readOverflowFade(tablist));
	});
	const motion = useTabStripMotion(tabsRef, orderKey, dragRules(store));
	if (state === null) {
		return <div className={styles.strip} data-flx="tabstrip.strip-app.loading" />;
	}
	const atCap = model.atCap;
	const mac = state.platform === 'darwin';
	const chooseAccount = store.signedInAccounts.length > 1;
	const downloads = store.downloads;
	const activeDownloads = downloads.filter(
		(entry) => entry.state === 'started' || entry.state === 'progressing',
	).length;
	const newTabLabel = atCap
		? i18n._(TAB_CAP_TOOLTIP_DESCRIPTOR, {count: DESKTOP_TABS_MAX_GLOBAL_TABS})
		: i18n._(NEW_TAB_DESCRIPTOR);
	const downloadsLabel =
		activeDownloads > 0 ? i18n._(DOWNLOADS_ACTIVE_DESCRIPTOR, {count: activeDownloads}) : i18n._(DOWNLOADS_DESCRIPTOR);
	const togglePopover = (kind: 'newTab' | 'downloads', element: HTMLElement, keyboard: boolean) => {
		if (store.popover?.kind === kind) store.closePopover();
		else store.openPopover({kind, anchor: anchorBelow(element, keyboard, kind === 'downloads')});
	};
	const backTooltip = tooltipHandlers(store, () => [i18n._(BACK_DESCRIPTOR)]);
	const forwardTooltip = tooltipHandlers(store, () => [i18n._(FORWARD_DESCRIPTOR)]);
	const newTabTooltip = tooltipHandlers(store, () => [newTabLabel]);
	const accountsTooltip = tooltipHandlers(store, () => [i18n._(NEW_TAB_ACCOUNTS_DESCRIPTOR)]);
	const downloadsTooltip = tooltipHandlers(store, () => [downloadsLabel]);
	return (
		<>
			<div
				ref={rootRef}
				role="group"
				className={clsx(styles.strip, mac && (state.railVisible ? styles.macBesideRail : styles.macInset))}
				onKeyDown={(event) => {
					const root = rootRef.current;
					if (root === null) return;
					if (event.key === 'F6') {
						event.preventDefault();
						api.returnFocus();
						return;
					}
					const command = store.loaded ? shortcutCommand(event, mac) : null;
					if (command !== null || (store.loaded && moveFocusedItem(store, event, state.direction === 'rtl'))) {
						event.preventDefault();
						if (command !== null) store.runCommand(command);
						return;
					}
					const leaves =
						event.key === 'Escape' ||
						(event.key === 'Tab' && !hasTabStop(root, event.target as Element, event.shiftKey));
					if (!leaves) return;
					event.preventDefault();
					api.returnFocus();
				}}
				onDoubleClick={(event) => {
					if (state.platform === 'darwin' || (event.target as Element).closest('button, [role="tab"]') !== null) return;
					api.windowControl('maximize');
				}}
				data-flx="tabstrip.strip-app.strip"
			>
				<FocusRingScope containerRef={rootRef} data-flx="tabstrip.strip-app.focus-ring-scope">
					{store.loaded && (
						<>
							{state.navigationBar && (
								<div className={styles.navGroup} data-flx="tabstrip.strip-app.nav">
									<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.back.focus-ring">
										<button
											type="button"
											className={styles.navButton}
											disabled={!model.canGoBack()}
											aria-label={i18n._(BACK_DESCRIPTOR)}
											onClick={model.goBack}
											onPointerEnter={backTooltip.onPointerEnter}
											onPointerLeave={backTooltip.onPointerLeave}
											onPointerDown={backTooltip.onPointerDown}
											data-flx="tabstrip.strip-app.back"
										>
											<ArrowLeftIcon size={16} weight="bold" data-flx="tabstrip.strip-app.back-icon" />
										</button>
									</FocusRing>
									<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.forward.focus-ring">
										<button
											type="button"
											className={styles.navButton}
											disabled={!model.canGoForward()}
											aria-label={i18n._(FORWARD_DESCRIPTOR)}
											onClick={model.goForward}
											onPointerEnter={forwardTooltip.onPointerEnter}
											onPointerLeave={forwardTooltip.onPointerLeave}
											onPointerDown={forwardTooltip.onPointerDown}
											data-flx="tabstrip.strip-app.forward"
										>
											<ArrowRightIcon size={16} weight="bold" data-flx="tabstrip.strip-app.forward-icon" />
										</button>
									</FocusRing>
								</div>
							)}
							<div
								ref={tabsRef}
								role="tablist"
								aria-label={i18n._(TABS_LABEL_DESCRIPTOR)}
								className={styles.tabs}
								data-overflow-fade={fade}
								onFocus={(event) => revealItem(event.target)}
								onWheel={(event) => {
									const tablist = event.currentTarget;
									if (event.deltaX !== 0 || tablist.scrollWidth <= tablist.clientWidth) return;
									tablist.scrollLeft += event.deltaY;
								}}
								onPointerDown={motion.onPointerDown}
								onPointerMove={motion.onPointerMove}
								onPointerUp={motion.onPointerUp}
								onPointerCancel={motion.onPointerCancel}
								onKeyDown={(event) => {
									const rtl = state.direction === 'rtl';
									if (event.key === (rtl ? 'ArrowLeft' : 'ArrowRight')) moveFocus(tabsRef.current, 1);
									else if (event.key === (rtl ? 'ArrowRight' : 'ArrowLeft')) moveFocus(tabsRef.current, -1);
									else if (event.key === 'Home') moveFocus(tabsRef.current, 'first');
									else if (event.key === 'End') moveFocus(tabsRef.current, 'last');
									else return;
									event.preventDefault();
								}}
								data-flx="tabstrip.strip-app.tabs"
							>
								{items.map((item) =>
									item.kind === 'group' ? (
										<StripGroupChip
											key={item.group.id}
											store={store}
											group={item.group}
											data-flx="tabstrip.strip-app.group"
										/>
									) : (
										<StripTab
											key={item.tab.id}
											store={store}
											tab={item.tab}
											position={tabs.indexOf(item.tab) + 1}
											iconOnly={layout.fit === 'compact' && item.tab.id !== anchorId && !labelled.has(item.tab.id)}
											data-flx="tabstrip.strip-app.tab-item"
										/>
									),
								)}
								{pending !== undefined && (
									<PendingTab store={store} api={api} account={pending} data-flx="tabstrip.strip-app.pending-tab" />
								)}
							</div>
							<span className={styles.addSlot} data-flx="tabstrip.strip-app.add-slot">
								<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.new-tab.focus-ring">
									<button
										ref={addRef}
										type="button"
										className={styles.navButton}
										aria-disabled={atCap}
										aria-label={newTabLabel}
										onClick={() => {
											if (atCap) return;
											store.newTab();
											api.returnFocus();
										}}
										onContextMenu={(event) => {
											event.preventDefault();
											store.openPopover({kind: 'newTab', anchor: anchorFromEvent(event)});
										}}
										onKeyDown={(event) => {
											if (!((event.key === 'F10' && event.shiftKey) || event.key === 'ContextMenu')) return;
											event.preventDefault();
											store.openPopover({kind: 'newTab', anchor: anchorBelow(event.currentTarget, true)});
										}}
										onPointerEnter={newTabTooltip.onPointerEnter}
										onPointerLeave={newTabTooltip.onPointerLeave}
										onPointerDown={newTabTooltip.onPointerDown}
										data-flx="tabstrip.strip-app.new-tab"
									>
										<PlusIcon size={16} weight="bold" data-flx="tabstrip.strip-app.new-tab-icon" />
									</button>
								</FocusRing>
								{chooseAccount && (
									<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.new-tab-accounts.focus-ring">
										<button
											type="button"
											className={clsx(styles.navButton, styles.chevronButton)}
											aria-label={i18n._(NEW_TAB_ACCOUNTS_DESCRIPTOR)}
											aria-haspopup="menu"
											aria-expanded={store.popover?.kind === 'newTab'}
											onClick={(event) => togglePopover('newTab', event.currentTarget, event.detail === 0)}
											onPointerEnter={accountsTooltip.onPointerEnter}
											onPointerLeave={accountsTooltip.onPointerLeave}
											onPointerDown={accountsTooltip.onPointerDown}
											data-popover-toggle=""
											data-flx="tabstrip.strip-app.new-tab-accounts"
										>
											<CaretDownIcon size={12} weight="bold" data-flx="tabstrip.strip-app.new-tab-accounts-icon" />
										</button>
									</FocusRing>
								)}
							</span>
						</>
					)}
					<div ref={dragRef} className={styles.drag} data-flx="tabstrip.strip-app.drag" />
					{downloads.length > 0 && (
						<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.downloads.focus-ring">
							<button
								type="button"
								className={clsx(styles.navButton, styles.downloadsButton)}
								aria-label={downloadsLabel}
								aria-haspopup="dialog"
								aria-expanded={store.popover?.kind === 'downloads'}
								onClick={(event) => togglePopover('downloads', event.currentTarget, event.detail === 0)}
								onPointerEnter={downloadsTooltip.onPointerEnter}
								onPointerLeave={downloadsTooltip.onPointerLeave}
								onPointerDown={downloadsTooltip.onPointerDown}
								data-popover-toggle=""
								data-flx="tabstrip.strip-app.downloads"
							>
								<DownloadSimpleIcon size={16} weight="bold" data-flx="tabstrip.strip-app.downloads-icon" />
								{activeDownloads > 0 && (
									<span
										className={styles.downloadsCount}
										aria-hidden
										dir="ltr"
										data-flx="tabstrip.strip-app.downloads-count"
									>
										{activeDownloads}
									</span>
								)}
							</button>
						</FocusRing>
					)}
					{state.windowControls && <WindowControls state={state} api={api} data-flx="tabstrip.strip-app.controls" />}
				</FocusRingScope>
			</div>
			{store.loaded && <StripOverlayLayer store={store} api={api} data-flx="tabstrip.strip-app.overlay" />}
		</>
	);
});
