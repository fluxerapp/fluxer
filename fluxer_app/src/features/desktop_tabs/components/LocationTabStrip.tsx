// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import RuntimeConfig from '@app/features/app/state/RuntimeConfig';
import {ChannelIcon} from '@app/features/channel/components/ChannelIcon';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import {getDMDisplayName} from '@app/features/channel/utils/ChannelUtils';
import {LocationTabContextMenu} from '@app/features/desktop_tabs/components/LocationTabContextMenu';
import styles from '@app/features/desktop_tabs/components/LocationTabStrip.module.css';
import {TabGroupChip} from '@app/features/desktop_tabs/components/TabGroupChip';
import colorStyles from '@app/features/desktop_tabs/components/TabGroupColors.module.css';
import {type TabStripDragRules, useTabStripMotion} from '@app/features/desktop_tabs/components/useTabStripMotion';
import {
	groupIdOfStripItem,
	type LocationSplit,
	type LocationTab,
	locationTabChannelId,
	type StripItem,
} from '@app/features/desktop_tabs/model/TabStripModel';
import {openNewLocationTab} from '@app/features/desktop_tabs/state/DesktopTabsCommands';
import {isLocationTabsActive, isNavigationBarActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {desktopVoiceCallSince} from '@app/features/desktop_tabs/state/VoiceLeaseClient';
import {GuildIcon} from '@app/features/guild/components/popouts/GuildIcon';
import Guilds from '@app/features/guild/state/Guilds';
import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import {getPremiumProductName, shouldShowFluxerPremiumIcon} from '@app/features/premium/utils/PremiumUtils';
import ReadStates from '@app/features/read_state/state/ReadStates';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import * as ContextMenuCommands from '@app/features/ui/commands/ContextMenuCommands';
import {Avatar} from '@app/features/ui/components/Avatar';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {appZoomPx, getAppRemScale} from '@app/features/ui/utils/AppZoomUtils';
import Users from '@app/features/user/state/Users';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {
	ArrowLeftIcon,
	ArrowRightIcon,
	AtIcon,
	AtomIcon,
	BellIcon,
	BookmarkSimpleIcon,
	ChatCircleIcon,
	CompassIcon,
	CrownIcon,
	DotsThreeIcon,
	PlusIcon,
	PushPinIcon,
	SpeakerHighIcon,
	SquareSplitHorizontalIcon,
	StarIcon,
	TicketIcon,
	UserCircleIcon,
	UserIcon,
	UsersIcon,
	XIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef, useState} from 'react';

const TAB_MIN_WIDTH_PX = 96;
const TAB_ACTIVE_MIN_WIDTH_PX = 128;
const TAB_ICON_ONLY_WIDTH_PX = 40;
const VOICE_TICK_MS = 1000;
const MAX_MENTION_COUNT = 99;
const MAX_CORNER_MENTION_COUNT = 9;
const CHANNEL_ROUTE_PREFIX = '/channels/';
const ME_SEGMENT = '@me';

const TABS_LABEL_DESCRIPTOR = msg({
	message: 'Tabs',
	comment: 'Desktop tabs. Accessible name of the tab strip in the window title bar.',
});
const NEW_TAB_DESCRIPTOR = msg({
	message: 'New tab',
	comment: 'Desktop tabs. Button after the last tab that opens a new tab.',
});
const BACK_DESCRIPTOR = msg({
	message: 'Back',
	comment: 'Desktop tabs. Button that goes back in the history of the current tab.',
});
const FORWARD_DESCRIPTOR = msg({
	message: 'Forward',
	comment: 'Desktop tabs. Button that goes forward in the history of the current tab.',
});
const CLOSE_TAB_DESCRIPTOR = msg({
	message: 'Close tab',
	comment: 'Desktop tabs. Button on a tab that closes it.',
});
const TAB_OPTIONS_DESCRIPTOR = msg({
	message: 'Tab options',
	comment: 'Desktop tabs. Button on a pinned tab that opens its menu with pin and close actions.',
});
const TAB_CAP_TOOLTIP_DESCRIPTOR = msg({
	message: 'You can have up to 9 tabs open',
	comment: 'Desktop tabs. Tooltip on the disabled new tab button when 9 tabs are open.',
});
const FRIENDS_DESCRIPTOR = msg({
	message: 'Friends',
	comment: 'Desktop tabs. Label of a tab showing the friends list.',
});
const TAB_IN_CALL_DESCRIPTOR = msg({
	message: '{label}, in a call',
	comment:
		'Desktop tabs. Accessible name of a tab whose channel has your ongoing call. {label} is the tab name, possibly followed by its unread state.',
});
const TAB_WITH_MENTIONS_DESCRIPTOR = msg({
	message: '{label}, {count, plural, one {# mention} other {# mentions}}',
	comment:
		'Desktop tabs. Accessible name of a tab with unread mentions. {label} is the tab name such as a channel name.',
});
const TAB_IN_SPLIT_VIEW_DESCRIPTOR = msg({
	message: '{name}, in split view',
	comment:
		'Desktop tabs. Accessible name of a tab that is one half of split view. {name} is the tab name, possibly followed by its unread or call state.',
});
const TAB_WITH_UNREAD_DESCRIPTOR = msg({
	message: '{label}, unread messages',
	comment: 'Desktop tabs. Accessible name of a tab with unread messages. {label} is the tab name.',
});

const FAVORITES_DESCRIPTOR = msg({
	message: 'Favorite channels',
	comment: 'Desktop tabs. Label of a tab showing the Favorite channels list.',
});
const EXPLORE_DESCRIPTOR = msg({
	message: 'Explore',
	comment: 'Desktop tabs. Label of a tab showing the Explore page where people find communities.',
});
const BOOKMARKS_DESCRIPTOR = msg({
	message: 'Bookmarks',
	comment: 'Desktop tabs. Label of a tab showing saved messages.',
});
const MENTIONS_DESCRIPTOR = msg({
	message: 'Mentions',
	comment: 'Desktop tabs. Label of a tab showing recent mentions.',
});
const NOTIFICATIONS_DESCRIPTOR = msg({
	message: 'Notifications',
	comment: 'Desktop tabs. Label of a tab showing notifications.',
});
const YOU_DESCRIPTOR = msg({
	message: 'You',
	comment: 'Desktop tabs. Label of a tab showing the You page with your own profile and status.',
});
const OPERATOR_PASS_DESCRIPTOR = msg({
	message: 'Operator Pass',
	comment: 'Desktop tabs. Label of a tab showing the Operator Pass page. Operator Pass is a product name.',
});
const PROFILE_DESCRIPTOR = msg({
	message: 'Profile',
	comment: 'Desktop tabs. Label of a tab opening the profile of someone whose name is not loaded yet.',
});

const USER_PROFILE_PREFIX = '/users/';
const STRIP_FOCUS_SELECTOR = '[role="tab"], [data-tab-group-chip]';

const DRAG_RULES: TabStripDragRules = {
	slotsFor: (id) => {
		const groupId = groupIdOfStripItem(id);
		return groupId === null ? LocationTabs.slotsFor(id) : LocationTabs.groupSlotsFor(groupId);
	},
	blockOf: (id) => {
		const groupId = groupIdOfStripItem(id);
		if (groupId === null) return [id];
		return [
			id,
			...LocationTabs.stripItems.flatMap((item) =>
				item.kind === 'tab' && item.tab.groupId === groupId ? [item.tab.id] : [],
			),
		];
	},
	colorOf: (id, groupId) => {
		if (groupIdOfStripItem(id) !== null) return undefined;
		return groupId === null ? 'none' : (LocationTabs.group(groupId)?.color ?? 'none');
	},
	place: (id, slot) => {
		const groupId = groupIdOfStripItem(id);
		if (groupId === null) LocationTabs.placeTab(id, slot);
		else LocationTabs.placeGroup(groupId, slot);
	},
	canSplit: (id, side) => groupIdOfStripItem(id) === null && LocationTabs.canDropToSplit(id, side),
	split: (id, side) => LocationTabs.dropToSplit(id, side),
	showSplitDrop: (side) => LocationTabs.showSplitDrop(side),
};

function stripKey(items: ReadonlyArray<StripItem>): string {
	return items
		.map((item) =>
			item.kind === 'group'
				? `group:${item.group.id}:${item.group.collapsed}:${item.group.color}:${item.group.name}`
				: `${item.tab.id}:${item.tab.groupId ?? ''}`,
		)
		.join(' ');
}

type NamedRouteLabel =
	| 'friends'
	| 'favorites'
	| 'explore'
	| 'bookmarks'
	| 'mentions'
	| 'notifications'
	| 'you'
	| 'plutonium'
	| 'operatorPass';
type NamedRouteLabels = Readonly<Record<NamedRouteLabel | 'profile' | 'product', string>>;

const NAMED_ROUTES: ReadonlyArray<{
	readonly paths: ReadonlyArray<string>;
	readonly label: NamedRouteLabel;
	readonly icon: () => React.ReactNode;
}> = [
	{
		paths: [Routes.ME],
		label: 'friends',
		icon: () => <UsersIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.users-icon" />,
	},
	{
		paths: [Routes.FAVORITES],
		label: 'favorites',
		icon: () => <StarIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.star-icon" />,
	},
	{
		paths: [Routes.DISCOVER, Routes.LEGACY_DISCOVER],
		label: 'explore',
		icon: () => (
			<CompassIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.compass-icon" />
		),
	},
	{
		paths: [Routes.BOOKMARKS],
		label: 'bookmarks',
		icon: () => (
			<BookmarkSimpleIcon
				size={remFromPx(16)}
				weight="fill"
				data-flx="desktop-tabs.location-tab-strip.bookmark-simple-icon"
			/>
		),
	},
	{
		paths: [Routes.MENTIONS],
		label: 'mentions',
		icon: () => <AtIcon size={remFromPx(16)} weight="bold" data-flx="desktop-tabs.location-tab-strip.at-icon" />,
	},
	{
		paths: [Routes.NOTIFICATIONS],
		label: 'notifications',
		icon: () => <BellIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.bell-icon" />,
	},
	{
		paths: [Routes.YOU],
		label: 'you',
		icon: () => (
			<UserCircleIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.user-circle-icon" />
		),
	},
	{
		paths: [Routes.PLUTONIUM, Routes.LEGACY_PLUTONIUM],
		label: 'plutonium',
		icon: () =>
			shouldShowFluxerPremiumIcon() ? (
				<AtomIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.atom-icon" />
			) : (
				<CrownIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.crown-icon" />
			),
	},
	{
		paths: [Routes.OPERATOR_PASS],
		label: 'operatorPass',
		icon: () => (
			<TicketIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.ticket-icon" />
		),
	},
];

interface TabDescription {
	readonly label: string;
	readonly channelId: string | null;
	readonly icon: React.ReactNode;
}

function routeSegments(route: string): Array<string> {
	const path = route.split(/[?#]/u)[0] ?? route;
	if (!path.startsWith(CHANNEL_ROUTE_PREFIX)) return [];
	return path.slice(CHANNEL_ROUTE_PREFIX.length).split('/');
}

function formatElapsed(ms: number): string {
	const totalSeconds = Math.max(0, Math.floor(ms / 1000));
	const hours = Math.floor(totalSeconds / 3600);
	const minutes = Math.floor((totalSeconds % 3600) / 60);
	const seconds = totalSeconds % 60;
	const pad = (value: number) => value.toString().padStart(2, '0');
	return hours > 0 ? `${hours}:${pad(minutes)}:${pad(seconds)}` : `${minutes}:${pad(seconds)}`;
}

function channelIconFor(channel: Channel): React.ReactNode {
	if (channel.isPrivate()) {
		const recipient = channel.recipientIds.length === 1 ? Users.getUser(channel.recipientIds[0]) : undefined;
		if (recipient !== undefined) {
			return (
				<span className={clsx(styles.icon, styles.avatarIcon)} data-flx="desktop-tabs.location-tab.avatar">
					<Avatar
						user={recipient}
						size={16}
						className={styles.fillIcon}
						disableStatusTooltip
						data-flx="desktop-tabs.location-tab.avatar-image"
					/>
				</span>
			);
		}
	}
	return (
		<span className={styles.icon} data-flx="desktop-tabs.location-tab.channel-icon">
			<ChannelIcon channel={channel} size={remFromPx(16)} data-flx="desktop-tabs.location-tab.channel-glyph" />
		</span>
	);
}

function iconSpan(glyph: React.ReactNode, flx: string): React.ReactNode {
	return (
		<span className={styles.icon} data-flx={flx}>
			{glyph}
		</span>
	);
}

function describeNamedRoute(route: string, labels: NamedRouteLabels): TabDescription | null {
	const path = route.split(/[?#]/u)[0] ?? route;
	const named = NAMED_ROUTES.find((candidate) => candidate.paths.includes(path));
	if (named !== undefined) {
		return {
			label: labels[named.label],
			channelId: null,
			icon: iconSpan(named.icon(), 'desktop-tabs.location-tab.route-icon'),
		};
	}
	if (!path.startsWith(USER_PROFILE_PREFIX)) return null;
	const user = Users.getUser(path.slice(USER_PROFILE_PREFIX.length).split('/')[0] ?? '');
	if (user === undefined) {
		return {
			label: labels.profile,
			channelId: null,
			icon: iconSpan(
				<UserIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.user-icon" />,
				'desktop-tabs.location-tab.route-icon',
			),
		};
	}
	return {
		label: user.displayName,
		channelId: null,
		icon: (
			<span className={clsx(styles.icon, styles.avatarIcon)} data-flx="desktop-tabs.location-tab.profile-avatar">
				<Avatar
					user={user}
					size={16}
					className={styles.fillIcon}
					disableStatusTooltip
					data-flx="desktop-tabs.location-tab.profile-avatar-image"
				/>
			</span>
		),
	};
}

function describeTab(tab: LocationTab, labels: NamedRouteLabels): TabDescription {
	const named = describeNamedRoute(tab.route, labels);
	if (named !== null) return named;
	const [scope] = routeSegments(tab.route);
	const targetId = locationTabChannelId(tab.route);
	const channel = targetId === null ? undefined : Channels.getChannel(targetId);
	if (channel !== undefined) {
		const label = channel.isPrivate() ? getDMDisplayName(channel) : (channel.name ?? '');
		return {label, channelId: channel.id, icon: channelIconFor(channel)};
	}
	const guild = scope !== undefined && scope !== ME_SEGMENT ? Guilds.getGuild(scope) : undefined;
	if (guild !== undefined) {
		return {
			label: guild.name,
			channelId: null,
			icon: (
				<span className={clsx(styles.icon, styles.guildIcon)} data-flx="desktop-tabs.location-tab.guild-icon">
					<GuildIcon
						id={guild.id}
						name={guild.name}
						icon={guild.icon}
						sizePx={16}
						className={styles.fillIcon}
						data-flx="desktop-tabs.location-tab-strip.describe-tab.guild-icon"
					/>
				</span>
			),
		};
	}
	return {
		label: labels.product,
		channelId: null,
		icon: iconSpan(
			<ChatCircleIcon size={remFromPx(16)} weight="fill" data-flx="desktop-tabs.location-tab-strip.chat-circle-icon" />,
			'desktop-tabs.location-tab.fallback-icon',
		),
	};
}

function useCallElapsed(since: number | null): number | null {
	const [now, setNow] = useState(() => Date.now());
	useEffect(() => {
		if (since === null) return;
		setNow(Date.now());
		const timer = window.setInterval(() => setNow(Date.now()), VOICE_TICK_MS);
		return () => window.clearInterval(timer);
	}, [since]);
	return since === null ? null : now - since;
}

function focusActiveTab(container: HTMLElement | null): void {
	window.requestAnimationFrame(() => {
		container?.querySelector<HTMLElement>('[role="tab"][aria-selected="true"]')?.focus();
	});
}

type SplitHalf = 'start' | 'end';

interface LocationTabItemProps {
	readonly tab: LocationTab;
	readonly active: boolean;
	readonly splitHalf: SplitHalf | null;
	readonly splitShown: boolean;
	readonly position: number;
	readonly iconOnly: boolean;
}

function splitHalfOf(id: string, split: LocationSplit | null): SplitHalf | null {
	if (split?.leftId === id) return 'start';
	return split?.rightId === id ? 'end' : null;
}

function tabGroupColor(tab: LocationTab): string | undefined {
	return tab.groupId === null ? undefined : LocationTabs.group(tab.groupId)?.color;
}

type TabFit = 'full' | 'compact';

interface TabLayout {
	readonly fit: TabFit;
	readonly labelledInactive: number;
}

function layoutTabs(count: number, available: number, tabGap: number, scale: number): TabLayout {
	const inactive = Math.max(0, count - 1);
	const minWidth = TAB_MIN_WIDTH_PX * scale;
	const iconOnlyWidth = TAB_ICON_ONLY_WIDTH_PX * scale;
	const spare = available - inactive * tabGap - TAB_ACTIVE_MIN_WIDTH_PX * scale;
	if (inactive * minWidth <= spare) return {fit: 'full', labelledInactive: inactive};
	const labelCost = minWidth - iconOnlyWidth;
	const labelled = Math.floor((spare - inactive * iconOnlyWidth) / labelCost);
	return {fit: 'compact', labelledInactive: Math.min(inactive, Math.max(0, labelled))};
}

function labelledTabIds(
	tabs: ReadonlyArray<LocationTab>,
	activeId: string | null,
	layout: TabLayout,
): ReadonlySet<string> {
	const activeIndex = Math.max(
		0,
		tabs.findIndex((tab) => tab.id === activeId),
	);
	const byDistance = tabs
		.map((tab, index) => ({id: tab.id, distance: Math.abs(index - activeIndex), index}))
		.filter((entry) => entry.id !== activeId)
		.sort((left, right) => left.distance - right.distance || left.index - right.index);
	return new Set(byDistance.slice(0, layout.labelledInactive).map((entry) => entry.id));
}

const LocationTabItem = observer(function LocationTabItem({
	tab,
	active,
	splitHalf,
	splitShown,
	position,
	iconOnly,
}: LocationTabItemProps) {
	const {i18n} = useLingui();
	const description = describeTab(tab, {
		friends: i18n._(FRIENDS_DESCRIPTOR),
		favorites: i18n._(FAVORITES_DESCRIPTOR),
		explore: i18n._(EXPLORE_DESCRIPTOR),
		bookmarks: i18n._(BOOKMARKS_DESCRIPTOR),
		mentions: i18n._(MENTIONS_DESCRIPTOR),
		notifications: i18n._(NOTIFICATIONS_DESCRIPTOR),
		you: i18n._(YOU_DESCRIPTOR),
		plutonium: getPremiumProductName(),
		operatorPass: i18n._(OPERATOR_PASS_DESCRIPTOR),
		profile: i18n._(PROFILE_DESCRIPTOR),
		product: RuntimeConfig.productName,
	});
	const channelId = description.channelId;
	const inCall = channelId !== null && VoiceRuntime.channelId === channelId;
	const elapsed = useCallElapsed(inCall ? desktopVoiceCallSince() : null);
	const onScreen = active || splitShown;
	const mentions = channelId === null || onScreen ? 0 : ReadStates.getMentionCount(channelId);
	const unread = channelId !== null && !onScreen && mentions === 0 && ReadStates.hasUnread(channelId);
	const isolatedLabel = isolateBidi(description.label);
	let stateName: string | null = null;
	if (mentions > 0) stateName = i18n._(TAB_WITH_MENTIONS_DESCRIPTOR, {label: isolatedLabel, count: mentions});
	else if (unread) stateName = i18n._(TAB_WITH_UNREAD_DESCRIPTOR, {label: isolatedLabel});
	const baseName =
		elapsed !== null
			? i18n._(TAB_IN_CALL_DESCRIPTOR, {label: stateName ?? isolatedLabel})
			: (stateName ?? description.label);
	const accessibleName =
		splitHalf === null ? baseName : i18n._(TAB_IN_SPLIT_VIEW_DESCRIPTOR, {name: isolateBidi(baseName)});
	const closable = LocationTabs.canClose(tab.id, {evenIfPinned: false});
	const mentionLabel = mentions > MAX_MENTION_COUNT ? `${MAX_MENTION_COUNT}+` : mentions;
	const cornerMentionLabel = mentions > MAX_CORNER_MENTION_COUNT ? `${MAX_CORNER_MENTION_COUNT}+` : mentions;
	const renderMenu = ({onClose}: {onClose: () => void}) => (
		<LocationTabContextMenu tab={tab} onClose={onClose} data-flx="desktop-tabs.location-tab.context-menu" />
	);
	const openMenu = (event: React.MouseEvent) => {
		ContextMenuCommands.openFromEvent(event, renderMenu);
	};
	const openMenuFromKeyboard = (element: HTMLElement) => {
		const rect = element.getBoundingClientRect();
		ContextMenuCommands.openForElement(element, renderMenu, {
			point: {x: rect.left, y: rect.bottom + appZoomPx(4, element.ownerDocument)},
		});
	};
	const handleKeyDown = (event: React.KeyboardEvent<HTMLDivElement>) => {
		if (event.target !== event.currentTarget) return;
		if (event.key === 'Enter' || event.key === ' ') {
			event.preventDefault();
			LocationTabs.selectTab(tab.id);
			return;
		}
		if ((event.key === 'Delete' || event.key === 'Backspace') && closable) {
			event.preventDefault();
			const container = event.currentTarget.parentElement;
			LocationTabs.close(tab.id, {evenIfPinned: false});
			focusActiveTab(container);
			return;
		}
		if ((event.key === 'F10' && event.shiftKey) || event.key === 'ContextMenu') {
			event.preventDefault();
			openMenuFromKeyboard(event.currentTarget);
		}
	};
	return (
		<Tooltip text={description.label} position="bottom" data-flx="desktop-tabs.location-tab.tooltip">
			<FocusRing offset={-2} data-flx="desktop-tabs.location-tab.focus-ring">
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
						elapsed !== null && styles.tabInCall,
						iconOnly && styles.tabIconOnly,
					)}
					onClick={() => LocationTabs.selectTab(tab.id)}
					onAuxClick={(event) => {
						if (event.button === 1) {
							event.preventDefault();
							LocationTabs.close(tab.id, {evenIfPinned: false});
						}
					}}
					onContextMenu={openMenu}
					onKeyDown={handleKeyDown}
					data-location-tab-id={tab.id}
					data-group-color={tabGroupColor(tab)}
					data-strip-item={tab.id}
					data-strip-draggable=""
					data-flx="desktop-tabs.location-tab"
				>
					{description.icon}
					{iconOnly && mentions > 0 && (
						<span
							className={styles.cornerCount}
							aria-hidden
							dir="ltr"
							data-flx="desktop-tabs.location-tab.corner-count"
						>
							{cornerMentionLabel}
						</span>
					)}
					{iconOnly && unread && (
						<span className={styles.cornerMark} aria-hidden data-flx="desktop-tabs.location-tab.corner-mark" />
					)}
					<span className={styles.label} dir="auto" data-flx="desktop-tabs.location-tab.label">
						{description.label}
					</span>
					{splitHalf === 'start' && (
						<span className={styles.splitMark} aria-hidden data-flx="desktop-tabs.location-tab.split-mark">
							<SquareSplitHorizontalIcon
								size={remFromPx(12)}
								weight="fill"
								data-flx="desktop-tabs.location-tab.split-icon"
							/>
						</span>
					)}
					<span className={styles.trailing} data-flx="desktop-tabs.location-tab.trailing">
						{!active && elapsed !== null && (
							<span className={styles.voice} aria-hidden data-flx="desktop-tabs.location-tab.voice">
								<SpeakerHighIcon size={remFromPx(12)} weight="fill" data-flx="desktop-tabs.location-tab.voice-icon" />
								<span className={styles.voiceTimer} dir="ltr" data-flx="desktop-tabs.location-tab.voice-timer">
									{formatElapsed(elapsed)}
								</span>
							</span>
						)}
						{mentions > 0 && (
							<span className={styles.mentionCount} aria-hidden dir="ltr" data-flx="desktop-tabs.location-tab.mentions">
								{mentionLabel}
							</span>
						)}
						{unread && <span className={styles.unreadDot} data-flx="desktop-tabs.location-tab.unread" />}
						{(tab.pinned || closable) && (
							<span
								className={clsx(styles.actionSlot, !tab.pinned && styles.actionSlotCollapsible)}
								data-flx="desktop-tabs.location-tab.action-slot"
							>
								{tab.pinned && (
									<span className={styles.pin} data-flx="desktop-tabs.location-tab.pin">
										<PushPinIcon size={remFromPx(12)} weight="fill" data-flx="desktop-tabs.location-tab.pin-icon" />
									</span>
								)}
								{tab.pinned ? (
									<FocusRing offset={-2} data-flx="desktop-tabs.location-tab.menu.focus-ring">
										<button
											type="button"
											tabIndex={-1}
											className={styles.slotButton}
											aria-label={i18n._(TAB_OPTIONS_DESCRIPTOR)}
											onClick={(event) => {
												event.stopPropagation();
												openMenu(event);
											}}
											data-flx="desktop-tabs.location-tab.menu.button"
										>
											<DotsThreeIcon
												size={remFromPx(12)}
												weight="bold"
												data-flx="desktop-tabs.location-tab.menu.icon"
											/>
										</button>
									</FocusRing>
								) : (
									<FocusRing offset={-2} data-flx="desktop-tabs.location-tab.close.focus-ring">
										<button
											type="button"
											tabIndex={-1}
											className={styles.slotButton}
											aria-label={i18n._(CLOSE_TAB_DESCRIPTOR)}
											onClick={(event) => {
												event.stopPropagation();
												LocationTabs.close(tab.id, {evenIfPinned: false});
											}}
											data-flx="desktop-tabs.location-tab.close.button"
										>
											<XIcon size={remFromPx(12)} weight="bold" data-flx="desktop-tabs.location-tab.close.icon" />
										</button>
									</FocusRing>
								)}
							</span>
						)}
					</span>
				</div>
			</FocusRing>
		</Tooltip>
	);
});

type OverflowFade = 'none' | 'left' | 'right' | 'both';

function readOverflowFade(tablist: HTMLElement): OverflowFade {
	if (tablist.scrollWidth <= tablist.clientWidth) return 'none';
	const bounds = tablist.getBoundingClientRect();
	let left = false;
	let right = false;
	for (const tab of tablist.querySelectorAll<HTMLElement>('[role="tab"]')) {
		const rect = tab.getBoundingClientRect();
		if (rect.left < bounds.left - 1) left = true;
		if (rect.right > bounds.right + 1) right = true;
	}
	if (left && right) return 'both';
	if (left) return 'left';
	return right ? 'right' : 'none';
}

function revealTab(tab: Element | null): void {
	tab?.scrollIntoView({block: 'nearest', inline: 'nearest'});
}

function focusSiblingTab(container: HTMLElement | null, step: 1 | -1): void {
	if (container === null) return;
	const tabs = Array.from(container.querySelectorAll<HTMLElement>(STRIP_FOCUS_SELECTOR));
	const index = tabs.indexOf(document.activeElement as HTMLElement);
	if (index === -1) return;
	tabs[(index + step + tabs.length) % tabs.length]?.focus();
}

function focusEdgeTab(container: HTMLElement | null, edge: 'first' | 'last'): void {
	if (container === null) return;
	const tabs = Array.from(container.querySelectorAll<HTMLElement>(STRIP_FOCUS_SELECTOR));
	tabs[edge === 'first' ? 0 : tabs.length - 1]?.focus();
}

export const LocationTabStrip = observer(function LocationTabStrip() {
	const {i18n} = useLingui();
	const stripRef = useRef<HTMLDivElement>(null);
	const controlsRef = useRef<HTMLDivElement>(null);
	const navRef = useRef<HTMLDivElement>(null);
	const tabsRef = useRef<HTMLDivElement>(null);
	const addRef = useRef<HTMLSpanElement>(null);
	const [layout, setLayout] = useState<TabLayout>({fit: 'full', labelledInactive: 0});
	const [fade, setFade] = useState<OverflowFade>('none');
	const items = LocationTabs.stripItems;
	const tabs = LocationTabs.visibleTabs;
	const activeId = LocationTabs.focusedTabId;
	const split = LocationTabs.pairedSplit;
	const splitShown = LocationTabs.shownSplit !== null;
	const orderKey = stripKey(items);
	const showTabs = isLocationTabsActive();
	const showNav = isNavigationBarActive();
	useLayoutEffect(() => {
		const strip = stripRef.current;
		const controls = controlsRef.current;
		const nav = navRef.current;
		const tablist = tabsRef.current;
		const add = addRef.current;
		if (strip === null || controls === null || nav === null || tablist === null || add === null) return;
		const measure = () => {
			const stripStyle = getComputedStyle(strip);
			const gap = Number.parseFloat(stripStyle.columnGap) || 0;
			const controlsGap = Number.parseFloat(getComputedStyle(controls).columnGap) || 0;
			const dragGap = Number.parseFloat(stripStyle.paddingInlineEnd) || 0;
			const tabGap = Number.parseFloat(getComputedStyle(tablist).columnGap) || 0;
			const navMargin = nav.hidden ? 0 : Number.parseFloat(getComputedStyle(nav).marginInlineEnd) || 0;
			let chipsWidth = 0;
			for (const chip of tablist.querySelectorAll('[data-tab-group-chip]')) {
				chipsWidth += chip.getBoundingClientRect().width + tabGap;
			}
			const available =
				strip.clientWidth -
				dragGap -
				nav.getBoundingClientRect().width -
				navMargin -
				add.getBoundingClientRect().width -
				gap -
				controlsGap -
				chipsWidth;
			const next = layoutTabs(tabs.length, available, tabGap, getAppRemScale(strip.ownerDocument));
			setLayout((current) =>
				current.fit === next.fit && current.labelledInactive === next.labelledInactive ? current : next,
			);
		};
		const measureFade = () => setFade(readOverflowFade(tablist));
		measure();
		measureFade();
		const stripObserver = new ResizeObserver(measure);
		stripObserver.observe(strip);
		stripObserver.observe(add);
		const tablistObserver = new ResizeObserver(measureFade);
		tablistObserver.observe(tablist);
		for (const item of tablist.querySelectorAll(STRIP_FOCUS_SELECTOR)) tablistObserver.observe(item);
		tablist.addEventListener('scroll', measureFade, {passive: true});
		tablist.addEventListener('transitionend', measureFade);
		return () => {
			stripObserver.disconnect();
			tablistObserver.disconnect();
			tablist.removeEventListener('scroll', measureFade);
			tablist.removeEventListener('transitionend', measureFade);
		};
	}, [tabs.length, orderKey, showNav]);
	useLayoutEffect(() => {
		const tablist = tabsRef.current;
		if (tablist === null) return;
		if (activeId !== null) revealTab(tablist.querySelector(`[data-location-tab-id="${CSS.escape(activeId)}"]`));
		setFade(readOverflowFade(tablist));
	}, [activeId, layout]);
	const motion = useTabStripMotion(tabsRef, orderKey, DRAG_RULES);
	const atCap = LocationTabs.atCap;
	const labelled = labelledTabIds(tabs, activeId, layout);
	const newTabButton = (
		<FocusRing offset={-2} data-flx="desktop-tabs.location-tab-strip.new-tab.focus-ring">
			<button
				type="button"
				className={styles.addButton}
				disabled={atCap}
				aria-label={i18n._(NEW_TAB_DESCRIPTOR)}
				onClick={openNewLocationTab}
				data-flx="desktop-tabs.location-tab-strip.new-tab.button"
			>
				<PlusIcon size={remFromPx(16)} weight="bold" data-flx="desktop-tabs.location-tab-strip.new-tab.icon" />
			</button>
		</FocusRing>
	);
	return (
		<div ref={stripRef} className={styles.strip} data-flx="desktop-tabs.location-tab-strip">
			<div ref={controlsRef} className={styles.controls} data-flx="desktop-tabs.location-tab-strip.controls">
				<div ref={navRef} className={styles.navGroup} hidden={!showNav} data-flx="desktop-tabs.location-tab-strip.nav">
					<Tooltip
						text={i18n._(BACK_DESCRIPTOR)}
						position="bottom"
						data-flx="desktop-tabs.location-tab-strip.back.tooltip"
					>
						<FocusRing offset={-2} data-flx="desktop-tabs.location-tab-strip.back.focus-ring">
							<button
								type="button"
								className={styles.navButton}
								disabled={!LocationTabs.canGoBack()}
								aria-label={i18n._(BACK_DESCRIPTOR)}
								onClick={LocationTabs.goBack}
								data-flx="desktop-tabs.location-tab-strip.back.button"
							>
								<ArrowLeftIcon
									size={remFromPx(16)}
									weight="bold"
									data-flx="desktop-tabs.location-tab-strip.back.icon"
								/>
							</button>
						</FocusRing>
					</Tooltip>
					<Tooltip
						text={i18n._(FORWARD_DESCRIPTOR)}
						position="bottom"
						data-flx="desktop-tabs.location-tab-strip.forward.tooltip"
					>
						<FocusRing offset={-2} data-flx="desktop-tabs.location-tab-strip.forward.focus-ring">
							<button
								type="button"
								className={styles.navButton}
								disabled={!LocationTabs.canGoForward()}
								aria-label={i18n._(FORWARD_DESCRIPTOR)}
								onClick={LocationTabs.goForward}
								data-flx="desktop-tabs.location-tab-strip.forward.button"
							>
								<ArrowRightIcon
									size={remFromPx(16)}
									weight="bold"
									data-flx="desktop-tabs.location-tab-strip.forward.icon"
								/>
							</button>
						</FocusRing>
					</Tooltip>
				</div>
				<div
					ref={tabsRef}
					role="tablist"
					hidden={!showTabs}
					aria-label={i18n._(TABS_LABEL_DESCRIPTOR)}
					className={styles.tabs}
					data-overflow-fade={fade}
					onFocus={(event) => revealTab(event.target.closest('[role="tab"]'))}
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
						const forward = document.documentElement.dir === 'rtl' ? 'ArrowLeft' : 'ArrowRight';
						const backward = document.documentElement.dir === 'rtl' ? 'ArrowRight' : 'ArrowLeft';
						if (event.key === forward) focusSiblingTab(tabsRef.current, 1);
						else if (event.key === backward) focusSiblingTab(tabsRef.current, -1);
						else if (event.key === 'Home') focusEdgeTab(tabsRef.current, 'first');
						else if (event.key === 'End') focusEdgeTab(tabsRef.current, 'last');
						else return;
						event.preventDefault();
					}}
					data-flx="desktop-tabs.location-tab-strip.tabs"
				>
					{items.map((item) =>
						item.kind === 'group' ? (
							<TabGroupChip key={item.group.id} group={item.group} data-flx="desktop-tabs.location-tab-strip.group" />
						) : (
							<LocationTabItem
								key={item.tab.id}
								tab={item.tab}
								active={item.tab.id === activeId}
								splitHalf={splitHalfOf(item.tab.id, split)}
								splitShown={splitShown && splitHalfOf(item.tab.id, split) !== null}
								position={tabs.indexOf(item.tab) + 1}
								iconOnly={layout.fit === 'compact' && item.tab.id !== activeId && !labelled.has(item.tab.id)}
								data-flx="desktop-tabs.location-tab-strip.tab"
							/>
						),
					)}
				</div>
			</div>
			<span
				ref={addRef}
				className={styles.addSlot}
				hidden={!showTabs}
				data-flx="desktop-tabs.location-tab-strip.new-tab.slot"
			>
				{atCap ? (
					<Tooltip text={i18n._(TAB_CAP_TOOLTIP_DESCRIPTOR)} data-flx="desktop-tabs.location-tab-strip.new-tab.tooltip">
						<span className={styles.addSlot} data-flx="desktop-tabs.location-tab-strip.new-tab.cap">
							{newTabButton}
						</span>
					</Tooltip>
				) : (
					<Tooltip
						text={i18n._(NEW_TAB_DESCRIPTOR)}
						position="bottom"
						data-flx="desktop-tabs.location-tab-strip.new-tab.label-tooltip"
					>
						{newTabButton}
					</Tooltip>
				)}
			</span>
		</div>
	);
});
