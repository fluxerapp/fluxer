// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import {locationTabChannelId, TabStripModel} from '@app/features/desktop_tabs/model/TabStripModel';
import {isLocationTabsActive, isTitlebarStripActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import Navigation from '@app/features/navigation/state/Navigation';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {reaction} from 'mobx';

const logger = new Logger('LocationTabs');

const CONVERSATION_CHANNEL_TYPES = new Set<number>([
	ChannelTypes.GUILD_TEXT,
	ChannelTypes.GUILD_ANNOUNCEMENT,
	ChannelTypes.DM,
	ChannelTypes.GROUP_DM,
	ChannelTypes.DM_PERSONAL_NOTES,
]);

export function splitConversationChannel(route: string): Channel | null {
	const channelId = locationTabChannelId(route);
	const channel = channelId === null ? undefined : Channels.getChannel(channelId);
	if (channel === undefined) return null;
	return channel.isThread() || CONVERSATION_CHANNEL_TYPES.has(channel.type) ? channel : null;
}

let expectedRoute: string | null = null;
let poppedRoute: string | null = null;
let started = false;

function navigateActiveTo(route: string): void {
	if (RouterUtils.getCurrentPath() === route) {
		expectedRoute = null;
		return;
	}
	expectedRoute = route;
	RouterUtils.replaceWith(route);
}

const LocationTabs = new TabStripModel({
	navigate: navigateActiveTo,
	isConversation: (tab) => splitConversationChannel(tab.route) !== null,
	locationTabsActive: isLocationTabsActive,
});

function adoptHydratedState(): void {
	const outcome = LocationTabs.restore(RouterUtils.getCurrentPath() || Routes.ME);
	if (outcome === 'active_reset') logger.info('The stored active tab is gone, activating the first tab');
}

function notePop(): void {
	poppedRoute = `${window.location.pathname}${window.location.search}${window.location.hash}`;
}

function onRouteChanged(path: string): void {
	const popped = poppedRoute === path;
	poppedRoute = null;
	const tab = LocationTabs.activeTab;
	if (tab === null || path.length === 0) return;
	if (expectedRoute === path) {
		expectedRoute = null;
		LocationTabs.applyRoute(path, 'expected');
		return;
	}
	if (path !== tab.route) expectedRoute = null;
	LocationTabs.applyRoute(path, popped ? 'pop' : 'push');
}

export async function startLocationTabs(): Promise<void> {
	if (started || !isTitlebarStripActive()) return;
	started = true;
	const bootPath = RouterUtils.getCurrentPath();
	await makePersistent(LocationTabs, 'DesktopLocationTabs', ['tabs', 'groups', 'activeId', 'newTabTarget', 'split'], {
		onRehydrated: adoptHydratedState,
	});
	adoptHydratedState();
	window.addEventListener('popstate', notePop, {capture: true});
	reaction(() => {
		const location = Navigation.currentLocation;
		return location === null ? '' : `${location.pathname}${location.search}${location.hash}`;
	}, onRouteChanged);
	const currentPath = RouterUtils.getCurrentPath();
	const tab = LocationTabs.activeTab;
	if (currentPath !== bootPath) {
		logger.info('Kept a route opened while tabs were loading');
		onRouteChanged(currentPath);
	} else if (tab !== null && tab.route !== currentPath) {
		navigateActiveTo(tab.route);
	}
}

export default LocationTabs;
