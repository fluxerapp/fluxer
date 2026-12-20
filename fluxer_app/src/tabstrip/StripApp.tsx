// SPDX-License-Identifier: AGPL-3.0-or-later

import colorStyles from '@app/features/desktop_tabs/components/TabGroupColors.module.css';
import {UNNAMED_GROUP_DESCRIPTOR} from '@app/features/desktop_tabs/components/TabGroupMessages';
import {TabGlyph} from '@app/features/desktop_tabs/components/TabIcons';
import {
	formatElapsed,
	labelledTabIds,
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
	TAB_IN_CALL_DESCRIPTOR,
	TAB_WITH_MENTIONS_DESCRIPTOR,
	TAB_WITH_UNREAD_DESCRIPTOR,
	TABS_LABEL_DESCRIPTOR,
} from '@app/features/desktop_tabs/components/TabStripMessages';
import type {LocationTab, TabGroup} from '@app/features/desktop_tabs/model/TabStripModel';
import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import {FluxerIconMark} from '@app/features/ui/components/icons/FluxerIconMark';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import FocusRingManager from '@app/features/ui/focus_ring/FocusRingManager';
import FocusRingScope from '@app/features/ui/focus_ring/FocusRingScope';
import {ArrowLeftIcon, ArrowRightIcon} from '@app/features/ui/icons/DirectionalIcons';
import styles from '@app/tabstrip/StripApp.module.css';
import {
	CANCEL_SIGN_IN_DESCRIPTOR,
	GROUP_LABEL_DESCRIPTOR,
	TAB_ACCOUNT_CRASHED_DESCRIPTOR,
	TAB_ACCOUNT_NOT_LOADED_DESCRIPTOR,
	TAB_CAP_TOOLTIP_DESCRIPTOR,
	TAB_OF_ACCOUNT_DESCRIPTOR,
} from '@app/tabstrip/StripMessages';
import type {StripStore, TabLook} from '@app/tabstrip/StripStore';
import {splitGraphemes} from '@fluxer/constants/src/GraphemeUtils';
import {
	DESKTOP_TABS_MAX_GLOBAL_TABS,
	type DesktopStripAccount,
	type DesktopStripAPI,
	type DesktopStripState,
	type DesktopStripWindowControl,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {NATIVE_TITLEBAR_CONTROL_ICON_PATH} from '@fluxer/desktop_ipc/src/NativeTitlebarShell';
import {i18n} from '@lingui/core';
import {CaretDownIcon, PlusIcon, PushPinIcon, SignInIcon, SpeakerHighIcon, XIcon} from '@phosphor-icons/react';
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

function fill(template: string, values: Readonly<Record<string, string>>): string {
	return template.replace(/\{(\w+)\}/gu, (match, name: string) => values[name] ?? match);
}

function initialOf(text: string): string {
	return (splitGraphemes(text.trim())[0] ?? '').toUpperCase();
}

function accountName(account: DesktopStripAccount, state: DesktopStripState): string {
	return fill(state.labels.usernameOnHost, {username: isolateBidi(account.username), host: isolateBidi(account.host)});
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
				{initialOf(look.label)}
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

function AccountBadge({
	account,
	instanceIcons,
}: {
	readonly account: DesktopStripAccount;
	readonly instanceIcons: boolean;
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
			)}
			aria-hidden
			data-flx="tabstrip.strip-app.badge"
		>
			<span className={styles.badgeFace} data-flx="tabstrip.strip-app.badge.face">
				{content}
			</span>
		</span>
	);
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
	const active = store.isShown(tab);
	const account = store.account(tab.accountRef);
	const voiceSince = descriptor?.voiceSince ?? null;
	const now = useNow(voiceSince !== null);
	const mentions = active ? 0 : (descriptor?.mentions ?? 0);
	const unread = !active && mentions === 0 && descriptor?.unread === true;
	const closable = store.model.canClose(tab.id, {evenIfPinned: false});
	const withAccount =
		store.showsAccounts && account !== undefined
			? i18n._(TAB_OF_ACCOUNT_DESCRIPTOR, {label: isolateBidi(look.label), account: accountName(account, state)})
			: look.label;
	let stateName: string | null = null;
	if (mentions > 0)
		stateName = i18n._(TAB_WITH_MENTIONS_DESCRIPTOR, {label: isolateBidi(withAccount), count: mentions});
	else if (unread) stateName = i18n._(TAB_WITH_UNREAD_DESCRIPTOR, {label: isolateBidi(withAccount)});
	const baseName =
		voiceSince !== null
			? i18n._(TAB_IN_CALL_DESCRIPTOR, {label: stateName ?? isolateBidi(withAccount)})
			: (stateName ?? withAccount);
	let accessibleName = baseName;
	if (account?.state === 'unloaded') {
		accessibleName = i18n._(TAB_ACCOUNT_NOT_LOADED_DESCRIPTOR, {label: isolateBidi(baseName)});
	} else if (account?.state === 'crashed') {
		accessibleName = i18n._(TAB_ACCOUNT_CRASHED_DESCRIPTOR, {label: isolateBidi(baseName)});
	}
	const close = () => store.closeTab(tab.id);
	const badged = store.showsAccounts && account !== undefined;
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
				onKeyDown={(event) => {
					if (event.target !== event.currentTarget) return;
					if (event.key === 'Enter' || event.key === ' ') {
						event.preventDefault();
						store.selectTab(tab.id);
					} else if ((event.key === 'Delete' || event.key === 'Backspace') && closable) {
						event.preventDefault();
						close();
					}
				}}
				data-tab-id={tab.id}
				data-group-color={tab.groupId === null ? undefined : store.model.group(tab.groupId)?.color}
				data-flx="tabstrip.strip-app.tab"
			>
				<span className={clsx(styles.icon, badged && styles.iconBadged)} data-flx="tabstrip.strip-app.tab.icon">
					<TabIcon look={look} data-flx="tabstrip.strip-app.tab.tab-icon" />
					{badged && (
						<AccountBadge
							account={account}
							instanceIcons={state.instanceIcons}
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
	const count = store.model.groupTabs(group.id).length;
	return (
		<FocusRing offset={RING_OFFSET} data-flx="tabstrip.strip-app.group-chip.focus-ring">
			<button
				type="button"
				tabIndex={-1}
				className={clsx(styles.groupChip, colorStyles.color, group.name === '' && styles.groupChipUnnamed)}
				aria-expanded={!group.collapsed}
				aria-label={i18n._(GROUP_LABEL_DESCRIPTOR, {name, count})}
				onClick={() => store.model.toggleGroupCollapsed(group.id)}
				data-group-color={group.color}
				data-group-chip=""
				data-flx="tabstrip.strip-app.group-chip"
			>
				{group.name === '' ? (
					<span className={styles.groupDot} data-flx="tabstrip.strip-app.group-chip.dot" />
				) : (
					<span className={styles.groupName} dir="auto" data-flx="tabstrip.strip-app.group-chip.name">
						{group.name}
					</span>
				)}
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
				data-flx="tabstrip.strip-app.pending"
			>
				<span className={styles.icon} data-flx="tabstrip.strip-app.pending.icon">
					<SignInIcon size={16} weight="fill" data-flx="tabstrip.strip-app.pending.sign-in-icon" />
				</span>
				<span className={styles.label} dir="auto" data-flx="tabstrip.strip-app.pending.label">
					{label}
				</span>
				<span className={styles.trailing} data-flx="tabstrip.strip-app.pending.trailing">
					<span className={styles.actionSlot} data-flx="tabstrip.strip-app.pending.action-slot">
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
					</span>
				</span>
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
				<button
					key={control}
					type="button"
					tabIndex={-1}
					className={clsx(styles.windowControl, control === 'close' && styles.windowClose)}
					aria-label={label}
					onClick={() => api.windowControl(control)}
					data-flx="tabstrip.strip-app.window-control"
				>
					<svg viewBox="0 0 256 256" fill="currentColor" aria-hidden data-flx="tabstrip.strip-app.window-control.icon">
						<path d={NATIVE_TITLEBAR_CONTROL_ICON_PATH[icon]} data-flx="tabstrip.strip-app.window-control.path" />
					</svg>
				</button>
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
	const activeId = pending?.selected === true ? null : model.activeId;
	const orderKey = items
		.map((item) => (item.kind === 'group' ? `group:${item.group.id}:${item.group.collapsed}` : item.tab.id))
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
		FocusRingManager.setRingsEnabled(false);
		const onKeyDown = () => FocusRingManager.setRingsEnabled(true);
		const onPointerDown = () => FocusRingManager.setRingsEnabled(false);
		document.addEventListener('keydown', onKeyDown, true);
		document.addEventListener('pointerdown', onPointerDown, true);
		const stop = api.onKeyboardFocus(() => {
			FocusRingManager.setRingsEnabled(true);
			focusActiveTab(tabsRef.current);
		});
		return () => {
			document.removeEventListener('keydown', onKeyDown, true);
			document.removeEventListener('pointerdown', onPointerDown, true);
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
				add.getBoundingClientRect().width -
				gap -
				reserved;
			const next = layoutTabs(tabCount, available, tabGap, 1, badged ? BADGED_LABEL_EXTRA_PX : 0);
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
	}, [tabCount, orderKey, badged, rtl, store.loaded, state?.navigationBar, state?.windowControls]);
	useLayoutEffect(() => {
		if (activeId === null) return;
		tabsRef.current
			?.querySelector(`[data-tab-id="${CSS.escape(activeId)}"]`)
			?.scrollIntoView({block: 'nearest', inline: 'nearest'});
	}, [activeId, layout]);
	const labelled = keptLabelled(tabs, activeId, layout, labelledRef.current);
	useLayoutEffect(() => {
		labelledRef.current = activeId === null ? labelled : new Set([...labelled, activeId]);
		const tablist = tabsRef.current;
		if (tablist === null) return;
		trimOverflow(tablist, rtl);
		setFade(readOverflowFade(tablist));
	});
	if (state === null) {
		return <div className={styles.strip} data-flx="tabstrip.strip-app.loading" />;
	}
	const atCap = model.atCap;
	const mac = state.platform === 'darwin';
	return (
		<div
			ref={rootRef}
			role="group"
			className={clsx(styles.strip, mac && (state.railVisible ? styles.macBesideRail : styles.macInset))}
			onKeyDown={(event) => {
				const root = rootRef.current;
				if (root === null) return;
				const leaves =
					event.key === 'Escape' || (event.key === 'Tab' && !hasTabStop(root, event.target as Element, event.shiftKey));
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
										iconOnly={layout.fit === 'compact' && item.tab.id !== activeId && !labelled.has(item.tab.id)}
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
									disabled={atCap}
									aria-label={
										atCap
											? i18n._(TAB_CAP_TOOLTIP_DESCRIPTOR, {count: DESKTOP_TABS_MAX_GLOBAL_TABS})
											: i18n._(NEW_TAB_DESCRIPTOR)
									}
									onClick={store.newTab}
									data-flx="tabstrip.strip-app.new-tab"
								>
									<PlusIcon size={16} weight="bold" data-flx="tabstrip.strip-app.new-tab-icon" />
								</button>
							</FocusRing>
						</span>
					</>
				)}
				<div ref={dragRef} className={styles.drag} data-flx="tabstrip.strip-app.drag" />
				{state.windowControls && <WindowControls state={state} api={api} data-flx="tabstrip.strip-app.controls" />}
			</FocusRingScope>
		</div>
	);
});
