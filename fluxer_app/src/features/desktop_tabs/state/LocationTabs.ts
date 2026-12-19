// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {isDesktopTabsActive} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import Navigation from '@app/features/navigation/state/Navigation';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {DESKTOP_TABS_MAX_LOCATION_TABS} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {makeAutoObservable, reaction} from 'mobx';

const logger = new Logger('LocationTabs');

const HISTORY_LIMIT = 20;
const CHANNEL_ROUTE_PREFIX = '/channels/';
const THREAD_SEGMENT = 'threads';

export interface LocationTab {
	readonly id: string;
	route: string;
	back: Array<string>;
	forward: Array<string>;
	pinned: boolean;
}

type OpenTabOutcome = 'opened' | 'cap_reached';

function newTabId(): string {
	return crypto.randomUUID();
}

function pushBounded(stack: Array<string>, route: string): void {
	stack.push(route);
	if (stack.length > HISTORY_LIMIT) stack.splice(0, stack.length - HISTORY_LIMIT);
}

function locationTabPlace(route: string): string {
	const path = route.split(/[?#]/u)[0] ?? route;
	if (!path.startsWith(CHANNEL_ROUTE_PREFIX)) return path;
	const segments = path.slice(CHANNEL_ROUTE_PREFIX.length).split('/');
	const place = segments.slice(0, 2);
	if (segments[2] === THREAD_SEGMENT && segments[3] !== undefined) {
		place.push(THREAD_SEGMENT, segments[3]);
	}
	return `${CHANNEL_ROUTE_PREFIX}${place.join('/')}`;
}

function isRestorableRoute(route: unknown): route is string {
	return typeof route === 'string' && route.startsWith('/') && !route.startsWith('//');
}

function readStoredTabs(value: unknown): Array<LocationTab> {
	if (!Array.isArray(value)) return [];
	const tabs: Array<LocationTab> = [];
	for (const entry of value.slice(0, DESKTOP_TABS_MAX_LOCATION_TABS)) {
		if (typeof entry !== 'object' || entry === null) continue;
		const record = entry as Record<string, unknown>;
		if (typeof record.id !== 'string' || !isRestorableRoute(record.route)) continue;
		tabs.push({
			id: record.id,
			route: record.route,
			back: Array.isArray(record.back) ? record.back.filter(isRestorableRoute).slice(-HISTORY_LIMIT) : [],
			forward: Array.isArray(record.forward) ? record.forward.filter(isRestorableRoute).slice(-HISTORY_LIMIT) : [],
			pinned: record.pinned === true,
		});
	}
	return tabs;
}

class LocationTabs {
	tabs: Array<LocationTab> = [];
	activeId: string | null = null;
	capRefusals = 0;
	private expectedRoute: string | null = null;
	private poppedRoute: string | null = null;
	private started = false;

	constructor() {
		makeAutoObservable<LocationTabs, 'expectedRoute' | 'poppedRoute' | 'started'>(
			this,
			{expectedRoute: false, poppedRoute: false, started: false},
			{autoBind: true},
		);
	}

	get activeTab(): LocationTab | null {
		return this.tabs.find((tab) => tab.id === this.activeId) ?? null;
	}

	get atCap(): boolean {
		return this.tabs.length >= DESKTOP_TABS_MAX_LOCATION_TABS;
	}

	async start(): Promise<void> {
		if (this.started || !isDesktopTabsActive()) return;
		this.started = true;
		const bootPath = RouterUtils.getCurrentPath();
		await makePersistent(this, 'DesktopLocationTabs', ['tabs', 'activeId'], {
			onRehydrated: () => this.adoptHydratedState(),
		});
		this.adoptHydratedState();
		window.addEventListener('popstate', this.notePop, {capture: true});
		reaction(
			() => {
				const location = Navigation.currentLocation;
				return location === null ? '' : `${location.pathname}${location.search}${location.hash}`;
			},
			(path) => this.onRouteChanged(path),
		);
		const currentPath = RouterUtils.getCurrentPath();
		const tab = this.activeTab;
		if (currentPath !== bootPath) {
			logger.info('Kept a route opened while tabs were loading');
			this.onRouteChanged(currentPath);
		} else if (tab !== null && tab.route !== currentPath) {
			this.navigateActiveTo(tab.route);
		}
	}

	private adoptHydratedState(): void {
		const tabs = readStoredTabs(this.tabs);
		if (tabs.length === 0) {
			const route = RouterUtils.getCurrentPath() || Routes.ME;
			const tab: LocationTab = {id: newTabId(), route, back: [], forward: [], pinned: false};
			this.tabs = [tab];
			this.activeId = tab.id;
			return;
		}
		this.tabs = tabs;
		if (!tabs.some((tab) => tab.id === this.activeId)) {
			logger.info('The stored active tab is gone, activating the first tab');
			this.activeId = tabs[0].id;
		}
	}

	private notePop(): void {
		this.poppedRoute = `${window.location.pathname}${window.location.search}${window.location.hash}`;
	}

	private onRouteChanged(path: string): void {
		const popped = this.poppedRoute === path;
		this.poppedRoute = null;
		const tab = this.activeTab;
		if (tab === null || path.length === 0) return;
		if (path === tab.route) {
			if (this.expectedRoute === path) this.expectedRoute = null;
			return;
		}
		if (this.expectedRoute === path) {
			this.expectedRoute = null;
			tab.route = path;
			return;
		}
		this.expectedRoute = null;
		if (popped && tab.back.at(-1) === path) {
			tab.back.pop();
			pushBounded(tab.forward, tab.route);
			tab.route = path;
			return;
		}
		if (popped && tab.forward.at(-1) === path) {
			tab.forward.pop();
			pushBounded(tab.back, tab.route);
			tab.route = path;
			return;
		}
		if (tab.pinned && locationTabPlace(path) !== locationTabPlace(tab.route)) {
			this.redirectFromPinned(tab, path);
			return;
		}
		pushBounded(tab.back, tab.route);
		tab.forward = [];
		tab.route = path;
	}

	private redirectFromPinned(pinned: LocationTab, path: string): void {
		const existing = this.tabs.find((tab) => tab.route === path);
		if (existing !== undefined) {
			this.activate(existing.id);
			return;
		}
		if (this.atCap) {
			this.capRefusals += 1;
			this.navigateActiveTo(pinned.route);
			return;
		}
		const tab: LocationTab = {
			id: newTabId(),
			route: path,
			back: [...pinned.back, pinned.route],
			forward: [],
			pinned: false,
		};
		this.tabs.splice(this.tabs.indexOf(pinned) + 1, 0, tab);
		this.activeId = tab.id;
	}

	private navigateActiveTo(route: string): void {
		if (RouterUtils.getCurrentPath() === route) {
			this.expectedRoute = null;
			return;
		}
		this.expectedRoute = route;
		RouterUtils.replaceWith(route);
	}

	activate(id: string): void {
		const tab = this.tabs.find((candidate) => candidate.id === id);
		if (tab === undefined || tab.id === this.activeId) return;
		this.activeId = tab.id;
		this.navigateActiveTo(tab.route);
	}

	openTab(route: string, {background}: {readonly background: boolean}): OpenTabOutcome {
		const existing = this.tabs.find((tab) => tab.route === route);
		if (existing !== undefined) {
			if (!background) this.activate(existing.id);
			return 'opened';
		}
		if (this.atCap) return 'cap_reached';
		const source = this.activeTab;
		const tab: LocationTab = {
			id: newTabId(),
			route,
			back: source === null ? [] : [...source.back, source.route].slice(-HISTORY_LIMIT),
			forward: [],
			pinned: false,
		};
		const index = source === null ? this.tabs.length : this.tabs.indexOf(source) + 1;
		this.tabs.splice(index, 0, tab);
		if (!background) {
			this.activeId = tab.id;
			this.navigateActiveTo(route);
		}
		return 'opened';
	}

	canClose(id: string, {evenIfPinned}: {readonly evenIfPinned: boolean}): boolean {
		const tab = this.tabs.find((candidate) => candidate.id === id);
		return tab !== undefined && this.tabs.length > 1 && (evenIfPinned || !tab.pinned);
	}

	close(id: string, {evenIfPinned}: {readonly evenIfPinned: boolean}): void {
		if (!this.canClose(id, {evenIfPinned})) return;
		const index = this.tabs.findIndex((tab) => tab.id === id);
		const wasActive = this.tabs[index].id === this.activeId;
		this.tabs.splice(index, 1);
		if (wasActive) {
			const next = this.tabs[index] ?? this.tabs[index - 1];
			this.activeId = next.id;
			this.navigateActiveTo(next.route);
		}
	}

	closeOthers(id: string): void {
		const keep = this.tabs.filter((tab) => tab.id === id || tab.pinned);
		if (keep.length === this.tabs.length) return;
		this.tabs = keep;
		if (!keep.some((tab) => tab.id === this.activeId)) this.activate(id);
	}

	closeToRight(id: string): void {
		const index = this.tabs.findIndex((tab) => tab.id === id);
		if (index === -1) return;
		const keep = this.tabs.filter((tab, tabIndex) => tabIndex <= index || tab.pinned);
		if (keep.length === this.tabs.length) return;
		this.tabs = keep;
		if (!keep.some((tab) => tab.id === this.activeId)) this.activate(id);
	}

	togglePin(id: string): void {
		const tab = this.tabs.find((candidate) => candidate.id === id);
		if (tab !== undefined) tab.pinned = !tab.pinned;
	}

	moveTab(id: string, toIndex: number): void {
		const from = this.tabs.findIndex((tab) => tab.id === id);
		if (from === -1) return;
		const target = Math.max(0, Math.min(this.tabs.length - 1, toIndex));
		if (target === from) return;
		const [tab] = this.tabs.splice(from, 1);
		this.tabs.splice(target, 0, tab);
	}

	shiftTab(id: string, step: 1 | -1): void {
		const from = this.tabs.findIndex((tab) => tab.id === id);
		if (from !== -1) this.moveTab(id, from + step);
	}

	cycle(step: 1 | -1): void {
		if (this.tabs.length < 2) return;
		const index = this.tabs.findIndex((tab) => tab.id === this.activeId);
		const next = this.tabs[(index + step + this.tabs.length) % this.tabs.length];
		this.activate(next.id);
	}

	goTo(position: number): void {
		const tab = this.tabs[position - 1];
		if (tab !== undefined) this.activate(tab.id);
	}

	canGoBack(): boolean {
		return (this.activeTab?.back.length ?? 0) > 0;
	}

	canGoForward(): boolean {
		return (this.activeTab?.forward.length ?? 0) > 0;
	}

	goBack(): void {
		const tab = this.activeTab;
		const target = tab?.back.at(-1);
		if (tab === null || target === undefined) return;
		tab.back.pop();
		pushBounded(tab.forward, tab.route);
		tab.route = target;
		this.navigateActiveTo(target);
	}

	goForward(): void {
		const tab = this.activeTab;
		const target = tab?.forward.at(-1);
		if (tab === null || target === undefined) return;
		tab.forward.pop();
		pushBounded(tab.back, tab.route);
		tab.route = target;
		this.navigateActiveTo(target);
	}
}

export default new LocationTabs();
