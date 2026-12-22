// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type LocationTab,
	type NewTabTarget,
	type SplitSide,
	showsTabRoute,
} from '@app/features/desktop_tabs/model/TabStripModel';
import {getDesktopTabsBridge} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import LocationTabs from '@app/features/desktop_tabs/state/LocationTabs';
import {describeTabs, namedRouteLabels} from '@app/features/desktop_tabs/state/TabDescriptors';
import LocationSplit from '@app/features/navigation/state/LocationSplit';
import Navigation from '@app/features/navigation/state/Navigation';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import type {
	DesktopTabCommand,
	DesktopTabDescriptorBatch,
	DesktopTabsAPI,
	DesktopTabsRouteCause,
	DesktopTabsShowTab,
	DesktopTabsTabList,
	DesktopTabsTabListEntry,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {i18n} from '@lingui/core';
import {compareStructural, makeAutoObservable, reaction, runInAction, toJS} from 'mobx';

const DESCRIPTOR_DELAY_MS = 250;

class GlobalTabList {
	tabs: ReadonlyArray<DesktopTabsTabListEntry> = [];
	newTabTarget: NewTabTarget = 'quick_switcher';
	atCap = false;
	revision = 0;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	apply(list: DesktopTabsTabList): void {
		this.tabs = list.tabs;
		this.newTabTarget = list.newTabTarget;
		this.atCap = list.atCap === true;
		this.revision += 1;
	}
}

export const globalTabList = new GlobalTabList();

let shownTabId: string | null = null;
let pendingShown: string | null = null;
let expectedRoute: string | null = null;
let poppedRoute: string | null = null;
let started = false;
let descriptorTimer: number | null = null;
let heldDescriptors: DesktopTabDescriptorBatch | null = null;

export function sendGlobalTabCommand(command: DesktopTabCommand): void {
	getDesktopTabsBridge()?.sendTabCommand?.(command);
}

function reportShown(bridge: DesktopTabsAPI, tabId: string): void {
	window.requestAnimationFrame(() => {
		window.requestAnimationFrame(() => {
			if (shownTabId === tabId) bridge.reportTabShown?.(tabId, RouterUtils.getCurrentPath());
		});
	});
}

function splitTab(id: string, route: string): LocationTab {
	return {id, accountRef: null, route, back: [], forward: [], pinned: false, groupId: null};
}

function applySplit(show: DesktopTabsShowTab): void {
	const split = show.split;
	if (split === null) {
		if (LocationTabs.tabs.length > 0) LocationTabs.load({tabs: [], groups: [], split: null, activeId: null});
		return;
	}
	runInAction(() => {
		LocationTabs.load({
			tabs: [splitTab(show.tabId, show.route), splitTab(split.rightTabId, split.rightRoute)],
			groups: [],
			split: {leftId: show.tabId, rightId: split.rightTabId, ratio: split.ratio},
			activeId: show.tabId,
		});
		LocationTabs.splitFocus = split.focus;
	});
}

function clearSplitDrop(): void {
	LocationTabs.showSplitDrop(null);
}

function showSplitDrop(side: SplitSide | null): void {
	LocationTabs.showSplitDrop(side);
	if (side === null) window.removeEventListener('pointermove', clearSplitDrop);
	else window.addEventListener('pointermove', clearSplitDrop, {once: true});
}

function showTab(bridge: DesktopTabsAPI, show: DesktopTabsShowTab): void {
	shownTabId = show.tabId;
	applySplit(show);
	if (show.adopt === true) {
		expectedRoute = null;
		pendingShown = null;
		const path = RouterUtils.getCurrentPath();
		if (!showsTabRoute(path, show.route)) bridge.reportTabRoute?.({tabId: show.tabId, path, cause: 'push'});
		reportShown(bridge, show.tabId);
		return;
	}
	if (showsTabRoute(RouterUtils.getCurrentPath(), show.route)) {
		expectedRoute = null;
		pendingShown = null;
		reportShown(bridge, show.tabId);
		return;
	}
	expectedRoute = show.route;
	pendingShown = show.tabId;
	RouterUtils.replaceWith(show.route);
}

function notePop(): void {
	poppedRoute = `${window.location.pathname}${window.location.search}${window.location.hash}`;
}

function routeChanged(bridge: DesktopTabsAPI, path: string): void {
	const popped = poppedRoute === path;
	poppedRoute = null;
	const tabId = shownTabId;
	if (tabId === null || path.length === 0) return;
	LocationTabs.setTabRoute(tabId, path);
	let cause: DesktopTabsRouteCause = popped ? 'pop' : 'push';
	if (expectedRoute === path) cause = 'expected';
	expectedRoute = null;
	if (pendingShown !== null) {
		pendingShown = null;
		reportShown(bridge, tabId);
		if (cause === 'expected') return;
	}
	bridge.reportTabRoute?.({tabId, path, cause});
}

function sendDescriptors(bridge: DesktopTabsAPI, batch: DesktopTabDescriptorBatch): void {
	if (descriptorTimer !== null) {
		heldDescriptors = batch;
		return;
	}
	bridge.reportTabDescriptors?.(batch);
	descriptorTimer = window.setTimeout(() => {
		descriptorTimer = null;
		const held = heldDescriptors;
		heldDescriptors = null;
		if (held !== null) sendDescriptors(bridge, held);
	}, DESCRIPTOR_DELAY_MS);
}

export function startGlobalTabsClient(openQuickSwitcher: () => void): void {
	const bridge = getDesktopTabsBridge();
	if (started || bridge === null) return;
	started = true;
	window.addEventListener('popstate', notePop, {capture: true});
	reaction(
		() => {
			const location = Navigation.currentLocation;
			return location === null ? '' : `${location.pathname}${location.search}${location.hash}`;
		},
		(path) => routeChanged(bridge, path),
	);
	bridge.onTabList?.(globalTabList.apply);
	bridge.onShowTab?.((show) => showTab(bridge, show));
	bridge.onQuickSwitcher?.(openQuickSwitcher);
	bridge.onSplitDrop?.(showSplitDrop);
	reaction(
		() => ({
			revision: globalTabList.revision,
			batch: {...describeTabs(globalTabList.tabs, namedRouteLabels(i18n)), splitArea: toJS(LocationSplit.area)},
		}),
		({batch}) => sendDescriptors(bridge, batch),
		{equals: compareStructural, fireImmediately: true},
	);
}
