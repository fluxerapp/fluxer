// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import Accounts from '@app/features/auth/state/Accounts';
import Channels from '@app/features/channel/state/Channels';
import {TAB_CAP_TOAST_DESCRIPTOR} from '@app/features/desktop_tabs/components/TabStripMessages';
import type {SplitSide} from '@app/features/desktop_tabs/model/TabStripModel';
import {
	getDesktopTabsBridge,
	isDesktopTabsActive,
	isGlobalStripActive,
	isLocationTabsActive,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import {
	globalTabList,
	sendGlobalTabCommand,
	startGlobalTabsClient,
} from '@app/features/desktop_tabs/state/GlobalTabsClient';
import LocationTabs, {startLocationTabs} from '@app/features/desktop_tabs/state/LocationTabs';
import TabsOtherAccounts from '@app/features/desktop_tabs/state/TabsOtherAccounts';
import {answerTabsSearch} from '@app/features/desktop_tabs/state/TabsSearchAnswer';
import Guilds from '@app/features/guild/state/Guilds';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ReadStateCommands from '@app/features/read_state/commands/ReadStateCommands';
import ReadStates from '@app/features/read_state/state/ReadStates';
import QuickSwitcher from '@app/features/search/state/QuickSwitcher';
import {getUnreadThreadIds} from '@app/features/threads/utils/ThreadViewUtils';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import Users from '@app/features/user/state/Users';
import {
	DESKTOP_TABS_MAX_GLOBAL_TABS,
	DESKTOP_TABS_MAX_LOCATION_TABS,
	type DesktopTabsChannelAck,
	DesktopTabsNotice,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {compare as compareSnowflakes} from '@fluxer/snowflake/src/SnowflakeUtils';
import {i18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {reaction} from 'mobx';

const logger = new Logger('DesktopTabsCommands');

const ALREADY_SIGNED_IN_DESCRIPTOR = msg({
	message: "You're already signed in to this account.",
	comment: 'Desktop tabs. Toast shown in the existing account when someone signs in to it again with Add an account.',
});
const WRONG_ACCOUNT_DESCRIPTOR = msg({
	message:
		'This account belongs to {displayName}. Sign in with that account, or use Add an account for a different one.',
	comment:
		'Desktop tabs. Shown when signing in again inside an account with credentials for a different account. {displayName} is the name of the account this tab belongs to.',
});
const NO_MENTIONS_ON_OTHER_ACCOUNTS_DESCRIPTOR = msg({
	message: 'No new mentions on your other accounts.',
	comment: 'Desktop tabs. Toast shown when the jump to mention shortcut finds no unread mention on another account.',
});

let noticesInstalled = false;
let newTabIntent = false;

function toastCapReached(): void {
	const count = isGlobalStripActive() ? DESKTOP_TABS_MAX_GLOBAL_TABS : DESKTOP_TABS_MAX_LOCATION_TABS;
	ToastCommands.createToast({type: 'info', children: i18n._(TAB_CAP_TOAST_DESCRIPTOR, {count})});
}

function showQuickSwitcherForNewTab(): void {
	newTabIntent = true;
	QuickSwitcher.show();
}

export function openNewLocationTab(): void {
	if (QuickSwitcher.getIsOpen()) {
		QuickSwitcher.hide();
		return;
	}
	if (isGlobalStripActive()) {
		if (globalTabList.atCap) toastCapReached();
		else sendGlobalTabCommand({name: 'tabs_new'});
		return;
	}
	if (LocationTabs.atCap) {
		toastCapReached();
		return;
	}
	switch (LocationTabs.newTabTarget) {
		case 'quick_switcher':
			showQuickSwitcherForNewTab();
			return;
		case 'home':
			LocationTabs.openNewTab(Routes.ME, {background: false});
			return;
		case 'duplicate':
			LocationTabs.duplicateActiveTab();
			return;
	}
}

export function takeNewLocationTabIntent(): boolean {
	const intent = newTabIntent;
	newTabIntent = false;
	return intent;
}

export function openRouteInLocationTab(route: string, {background}: {readonly background: boolean}): void {
	if (isGlobalStripActive()) {
		if (globalTabList.atCap && !globalTabList.tabs.some((tab) => tab.route === route)) toastCapReached();
		else sendGlobalTabCommand({name: 'tabs_open', route, background});
		return;
	}
	if (LocationTabs.openTab(route, {background}) === 'cap_reached') toastCapReached();
}

export function openAccountRouteInNewTab(railId: string, route: string): void {
	if (globalTabList.atCap) toastCapReached();
	else TabsOtherAccounts.open(railId, route, {newTab: true});
}

export function closeActiveLocationTab(): void {
	if (isGlobalStripActive()) {
		sendGlobalTabCommand({name: 'tabs_close'});
		return;
	}
	const focused = LocationTabs.focusedTabId;
	if (focused !== null) LocationTabs.close(focused, {evenIfPinned: false});
}

export function focusLocationSplitSide(side: SplitSide): void {
	if (LocationTabs.shownSplit === null || LocationTabs.splitFocus === side) return;
	LocationTabs.focusSplitSide(side);
	if (isGlobalStripActive()) sendGlobalTabCommand({name: 'tabs_split_focus', side});
}

export function resizeLocationSplit(ratio: number): void {
	LocationTabs.setSplitRatio(ratio);
	const split = LocationTabs.split;
	if (isGlobalStripActive() && split !== null) sendGlobalTabCommand({name: 'tabs_split_ratio', ratio: split.ratio});
}

export function exitLocationSplit(): void {
	if (isGlobalStripActive()) sendGlobalTabCommand({name: 'tabs_split_exit'});
	else LocationTabs.exitSplit();
}

export function reverseLocationSplit(): void {
	if (isGlobalStripActive()) sendGlobalTabCommand({name: 'tabs_split_reverse'});
	else LocationTabs.reverseSplit();
}

export function openLocationSplitRightAsMain(): void {
	if (isGlobalStripActive()) sendGlobalTabCommand({name: 'tabs_split_main'});
	else LocationTabs.openSplitRightAsMain();
}

export function closeSplitPaneTab(tabId: string): void {
	if (isGlobalStripActive()) sendGlobalTabCommand({name: 'tabs_split_close'});
	else LocationTabs.close(tabId, {evenIfPinned: true});
}

function handleNotice(notice: DesktopTabsNotice): void {
	switch (notice) {
		case DesktopTabsNotice.ALREADY_SIGNED_IN:
			ToastCommands.createToast({type: 'info', children: i18n._(ALREADY_SIGNED_IN_DESCRIPTOR)});
			return;
		case DesktopTabsNotice.WRONG_ACCOUNT:
			ToastCommands.createToast({
				type: 'info',
				children: i18n._(WRONG_ACCOUNT_DESCRIPTOR, {displayName: Users.getCurrentUser()?.displayName ?? ''}),
			});
			return;
		case DesktopTabsNotice.SIGN_OUT:
			void Accounts.logout().catch((error: unknown) => logger.error('Failed to sign out from the account rail', error));
			return;
		case DesktopTabsNotice.CLOSE_TAB:
			closeActiveLocationTab();
			return;
		case DesktopTabsNotice.MENTION_UNAVAILABLE:
			ToastCommands.createToast({type: 'info', children: i18n._(NO_MENTIONS_ON_OTHER_ACCOUNTS_DESCRIPTOR)});
			return;
		case DesktopTabsNotice.CAP_REACHED:
			toastCapReached();
			return;
	}
}

function ackSeenChannel({channelId, messageId}: DesktopTabsChannelAck): boolean {
	const latest = ReadStates.lastMessageId(channelId);
	if (latest === null || compareSnowflakes(latest, messageId) !== 0) return false;
	ReadStateCommands.ack(channelId, true);
	return true;
}

function markAccountRead(): void {
	const channelIds = Channels.dmChannels
		.filter((channel) => ReadStates.isUnreadOrMentioned(channel.id))
		.map((channel) => channel.id);
	for (const guild of Guilds.getGuilds()) {
		for (const channel of Channels.getGuildChannels(guild.id)) {
			if (ReadStates.isUnreadOrMentioned(channel.id)) channelIds.push(channel.id);
		}
		channelIds.push(...getUnreadThreadIds(guild.id));
	}
	void ReadStateCommands.bulkAckChannels(channelIds);
}

function activeTabClosable(): boolean {
	const focused = LocationTabs.focusedTabId;
	return isLocationTabsActive() && focused !== null && LocationTabs.canClose(focused, {evenIfPinned: false});
}

export function startDesktopTabs(): void {
	void startLocationTabs().catch((error: unknown) => logger.error('Failed to start location tabs', error));
	if (noticesInstalled || (!isDesktopTabsActive() && !isLocationTabsActive())) return;
	noticesInstalled = true;
	const bridge = getDesktopTabsBridge();
	if (bridge === null) return;
	bridge.onNotice(handleNotice);
	bridge.onSearch(answerTabsSearch);
	bridge.onRoute(({path}) => RouterUtils.transitionTo(path));
	bridge.onAckChannel(ackSeenChannel);
	bridge.onAccountsChanged(TabsOtherAccounts.noteAccountsChanged);
	bridge.onMarkAccountRead?.(markAccountRead);
	reaction(
		() => QuickSwitcher.isOpen,
		(open) => {
			if (!open) newTabIntent = false;
		},
	);
	if (isGlobalStripActive()) {
		startGlobalTabsClient(showQuickSwitcherForNewTab);
		return;
	}
	reaction(activeTabClosable, (closable) => bridge.reportTabClosable(closable), {fireImmediately: true});
	reaction(() => LocationTabs.capRefusals, toastCapReached);
}
