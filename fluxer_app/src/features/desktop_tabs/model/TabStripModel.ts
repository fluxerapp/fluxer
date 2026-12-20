// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	DESKTOP_TABS_MAX_LOCATION_TABS,
	type DesktopTabsNewTabTarget,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {makeAutoObservable} from 'mobx';

const HISTORY_LIMIT = 20;
const CHANNEL_ROUTE_PREFIX = '/channels/';
const THREAD_SEGMENT = 'threads';
const GROUP_STRIP_ITEM_PREFIX = 'group:';
const SPLIT_DEFAULT_RATIO = 0.5;
const SPLIT_MIN_RATIO = 0.2;
const SPLIT_MAX_RATIO = 0.8;

export const TAB_GROUP_COLORS = ['grey', 'blue', 'teal', 'green', 'yellow', 'orange', 'red', 'pink', 'purple'] as const;
export type TabGroupColor = (typeof TAB_GROUP_COLORS)[number];

export type NewTabTarget = DesktopTabsNewTabTarget;

export interface LocationTab {
	readonly id: string;
	readonly accountRef: string | null;
	route: string;
	back: Array<string>;
	forward: Array<string>;
	pinned: boolean;
	groupId: string | null;
}

export interface TabGroup {
	readonly id: string;
	name: string;
	color: TabGroupColor;
	collapsed: boolean;
}

export interface LocationSplit {
	leftId: string;
	rightId: string;
	ratio: number;
}

export type SplitSide = 'left' | 'right';

export type StripItem =
	| {readonly kind: 'group'; readonly group: TabGroup}
	| {readonly kind: 'tab'; readonly tab: LocationTab};

export interface StripSlot {
	readonly index: number;
	readonly groupId: string | null;
}

export type RouteCause = 'expected' | 'pop' | 'push';

export interface TabStripHost {
	readonly maxTabs: number;
	navigate(route: string): void;
	isConversation(tab: LocationTab): boolean;
	locationTabsActive(): boolean;
}

export interface StoredTabSet {
	readonly tabs: Array<LocationTab>;
	readonly groups: Array<TabGroup>;
	readonly split: LocationSplit | null;
	readonly activeId: string | null;
}

type AccountRefReader = (record: Record<string, unknown>) => string | null;

const NO_ACCOUNT_REF: AccountRefReader = () => null;

type OpenTabOutcome = 'opened' | 'cap_reached';

interface OpenTabOptions {
	readonly background: boolean;
	readonly accountRef?: string | null;
	readonly overCap?: boolean;
	readonly atEnd?: boolean;
}

function isTabGroupColor(value: unknown): value is TabGroupColor {
	return TAB_GROUP_COLORS.includes(value as TabGroupColor);
}

function stripItemGroupId(item: StripItem): string | null {
	return item.kind === 'group' ? item.group.id : item.tab.groupId;
}

export function groupStripItemId(groupId: string): string {
	return `${GROUP_STRIP_ITEM_PREFIX}${groupId}`;
}

export function groupIdOfStripItem(id: string): string | null {
	return id.startsWith(GROUP_STRIP_ITEM_PREFIX) ? id.slice(GROUP_STRIP_ITEM_PREFIX.length) : null;
}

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

function settledTabRoute(route: string): string {
	return route.startsWith(CHANNEL_ROUTE_PREFIX) ? locationTabPlace(route) : route;
}

export function showsTabRoute(path: string, route: string): boolean {
	return path === route || settledTabRoute(path) === route;
}

export function locationTabChannelId(route: string): string | null {
	const path = route.split(/[?#]/u)[0] ?? route;
	if (!path.startsWith(CHANNEL_ROUTE_PREFIX)) return null;
	const [, channelId, third, threadId] = path.slice(CHANNEL_ROUTE_PREFIX.length).split('/');
	if (third === THREAD_SEGMENT && threadId !== undefined) return threadId;
	return channelId ?? null;
}

function clampSplitRatio(ratio: number): number {
	return Math.min(SPLIT_MAX_RATIO, Math.max(SPLIT_MIN_RATIO, ratio));
}

function isRestorableRoute(route: unknown): route is string {
	return typeof route === 'string' && route.startsWith('/') && !route.startsWith('//');
}

function readStoredTabs(value: unknown, limit: number, refOf: AccountRefReader): Array<LocationTab> {
	if (!Array.isArray(value)) return [];
	const tabs: Array<LocationTab> = [];
	for (const entry of value.slice(0, limit)) {
		if (typeof entry !== 'object' || entry === null) continue;
		const record = entry as Record<string, unknown>;
		if (typeof record.id !== 'string' || !isRestorableRoute(record.route)) continue;
		tabs.push({
			id: record.id,
			accountRef: refOf(record),
			route: record.route,
			back: Array.isArray(record.back) ? record.back.filter(isRestorableRoute).slice(-HISTORY_LIMIT) : [],
			forward: Array.isArray(record.forward) ? record.forward.filter(isRestorableRoute).slice(-HISTORY_LIMIT) : [],
			pinned: record.pinned === true,
			groupId: typeof record.groupId === 'string' ? record.groupId : null,
		});
	}
	return tabs;
}

function readStoredGroups(value: unknown): Array<TabGroup> {
	if (!Array.isArray(value)) return [];
	const groups: Array<TabGroup> = [];
	for (const entry of value) {
		if (typeof entry !== 'object' || entry === null) continue;
		const record = entry as Record<string, unknown>;
		if (typeof record.id !== 'string') continue;
		groups.push({
			id: record.id,
			name: typeof record.name === 'string' ? record.name : '',
			color: isTabGroupColor(record.color) ? record.color : TAB_GROUP_COLORS[0],
			collapsed: record.collapsed === true,
		});
	}
	return groups;
}

function readStoredSplit(value: unknown, tabs: ReadonlyArray<LocationTab>): LocationSplit | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	const right = tabs.find((tab) => tab.id === record.rightId);
	if (typeof record.leftId !== 'string' || record.leftId === record.rightId || right === undefined) return null;
	if (!tabs.some((tab) => tab.id === record.leftId) || locationTabChannelId(right.route) === null) return null;
	const ratio = typeof record.ratio === 'number' && Number.isFinite(record.ratio) ? record.ratio : SPLIT_DEFAULT_RATIO;
	return {leftId: record.leftId, rightId: right.id, ratio: clampSplitRatio(ratio)};
}

export function readStoredTabSet(value: unknown, limit: number, refOf: AccountRefReader): StoredTabSet {
	const record = typeof value === 'object' && value !== null ? (value as Record<string, unknown>) : {};
	const tabs = readStoredTabs(record.tabs, limit, refOf);
	const groups = readStoredGroups(record.groups);
	for (const tab of tabs) {
		if (tab.groupId !== null && !groups.some((group) => group.id === tab.groupId)) tab.groupId = null;
	}
	const activeId = tabs.find((tab) => tab.id === record.activeId)?.id ?? null;
	return {tabs, groups, split: readStoredSplit(record.split, tabs), activeId};
}

export class TabStripModel {
	tabs: Array<LocationTab> = [];
	groups: Array<TabGroup> = [];
	split: LocationSplit | null = null;
	splitFocus: SplitSide = 'left';
	splitDropSide: SplitSide | null = null;
	newTabTarget: NewTabTarget = 'quick_switcher';
	activeId: string | null = null;
	capRefusals = 0;
	private readonly host: TabStripHost;

	constructor(host: TabStripHost) {
		this.host = host;
		makeAutoObservable<TabStripModel, 'host'>(this, {host: false}, {autoBind: true});
	}

	get activeTab(): LocationTab | null {
		return this.tabs.find((tab) => tab.id === this.activeId) ?? null;
	}

	get pairedSplit(): LocationSplit | null {
		const split = this.split;
		return split !== null && this.canPair(split.leftId, split.rightId) ? split : null;
	}

	get shownSplit(): LocationSplit | null {
		const split = this.pairedSplit;
		return split !== null && split.leftId === this.activeId && this.host.locationTabsActive() ? split : null;
	}

	get focusedTabId(): string | null {
		const split = this.shownSplit;
		return split !== null && this.splitFocus === 'right' ? split.rightId : this.activeId;
	}

	canPair(leftId: string, rightId: string): boolean {
		const left = this.tabs.find((tab) => tab.id === leftId);
		const right = this.tabs.find((tab) => tab.id === rightId);
		return (
			left !== undefined &&
			right !== undefined &&
			left !== right &&
			left.accountRef === right.accountRef &&
			this.host.isConversation(right) &&
			locationTabPlace(left.route) !== locationTabPlace(right.route)
		);
	}

	get stripItems(): Array<StripItem> {
		const items: Array<StripItem> = [];
		const shown = this.shownSplit;
		let previousGroupId: string | null = null;
		for (const tab of this.tabs) {
			const group = tab.groupId === null ? undefined : this.group(tab.groupId);
			if (group !== undefined && group.id !== previousGroupId) items.push({kind: 'group', group});
			previousGroupId = tab.groupId;
			const kept = tab.id === this.activeId || tab.id === shown?.rightId;
			if (group === undefined || !group.collapsed || kept) items.push({kind: 'tab', tab});
		}
		return items;
	}

	get visibleTabs(): Array<LocationTab> {
		return this.stripItems.flatMap((item) => (item.kind === 'tab' ? [item.tab] : []));
	}

	group(id: string): TabGroup | undefined {
		return this.groups.find((group) => group.id === id);
	}

	groupTabs(id: string): Array<LocationTab> {
		return this.tabs.filter((tab) => tab.groupId === id);
	}

	get atCap(): boolean {
		return this.tabs.length >= this.host.maxTabs;
	}

	restore(fallbackRoute: string): boolean {
		const stored = readStoredTabSet(this, DESKTOP_TABS_MAX_LOCATION_TABS, NO_ACCOUNT_REF);
		const tabs = stored.tabs;
		if (tabs.length === 0) {
			const tab: LocationTab = {
				id: newTabId(),
				accountRef: null,
				route: settledTabRoute(fallbackRoute),
				back: [],
				forward: [],
				pinned: false,
				groupId: null,
			};
			this.tabs = [tab];
			this.groups = [];
			this.split = null;
			this.activeId = tab.id;
			return false;
		}
		this.tabs = tabs;
		this.groups = stored.groups;
		this.split = stored.split;
		this.splitFocus = 'left';
		this.normalizeLayout();
		if (tabs.some((tab) => tab.id === this.activeId)) return false;
		this.activeId = tabs[0].id;
		return true;
	}

	load(stored: StoredTabSet): void {
		this.tabs = stored.tabs;
		this.groups = stored.groups;
		this.split = stored.split;
		this.splitFocus = 'left';
		this.normalizeLayout();
		this.activeId = this.tabs.some((tab) => tab.id === stored.activeId) ? stored.activeId : (this.tabs[0]?.id ?? null);
	}

	accountTabs(accountRef: string): Array<LocationTab> {
		return this.tabs.filter((tab) => tab.accountRef === accountRef);
	}

	adopt(id: string): void {
		if (!this.tabs.some((tab) => tab.id === id)) return;
		this.activeId = id;
	}

	setTabRoute(id: string, route: string): void {
		const tab = this.tabs.find((candidate) => candidate.id === id);
		const settled = settledTabRoute(route);
		if (tab !== undefined && tab.route !== settled) tab.route = settled;
	}

	removeAccount(accountRef: string): void {
		const index = this.tabs.findIndex((tab) => tab.id === this.activeId);
		const kept = this.tabs.filter((tab) => tab.accountRef !== accountRef);
		if (kept.length === this.tabs.length) return;
		const before = this.tabs.slice(0, Math.max(0, index)).filter((tab) => tab.accountRef !== accountRef).length;
		this.tabs = kept;
		this.normalizeLayout();
		if (kept.some((tab) => tab.id === this.activeId)) return;
		this.activeId = (kept[before] ?? kept[before - 1])?.id ?? null;
		this.splitFocus = 'left';
	}

	applyRoute(path: string, cause: RouteCause): void {
		const tab = this.activeTab;
		const route = settledTabRoute(path);
		if (tab === null || route === tab.route) return;
		if (cause === 'expected') {
			tab.route = route;
			return;
		}
		const shown = this.shownSplit;
		const right = shown === null ? undefined : this.tabs.find((candidate) => candidate.id === shown.rightId);
		if (right !== undefined && locationTabPlace(path) === locationTabPlace(right.route)) {
			this.focusHolder(right, route);
			return;
		}
		this.splitFocus = 'left';
		if (cause === 'pop' && tab.back.at(-1) === route) {
			tab.back.pop();
			pushBounded(tab.forward, tab.route);
			tab.route = route;
			return;
		}
		if (cause === 'pop' && tab.forward.at(-1) === route) {
			tab.forward.pop();
			pushBounded(tab.back, tab.route);
			tab.route = route;
			return;
		}
		if (this.host.locationTabsActive()) {
			const pinnedHolder = this.pinnedTabAt(path, tab);
			if (pinnedHolder !== undefined) {
				this.focusHolder(pinnedHolder, route);
				return;
			}
		}
		if (tab.pinned && this.host.locationTabsActive() && locationTabPlace(path) !== locationTabPlace(tab.route)) {
			this.redirectFromPinned(tab, route);
			return;
		}
		pushBounded(tab.back, tab.route);
		tab.forward = [];
		tab.route = route;
	}

	private pinnedTabAt(path: string, from: LocationTab): LocationTab | undefined {
		const place = locationTabPlace(path);
		return this.tabs.find(
			(tab) =>
				tab.pinned && tab.id !== from.id && tab.accountRef === from.accountRef && locationTabPlace(tab.route) === place,
		);
	}

	private focusHolder(holder: LocationTab, route: string): void {
		if (holder.route !== route) {
			pushBounded(holder.back, holder.route);
			holder.forward = [];
			holder.route = route;
		}
		this.activate(holder.id);
	}

	private redirectFromPinned(pinned: LocationTab, route: string): void {
		const existing = this.tabs.find((tab) => tab.route === route && tab.accountRef === pinned.accountRef);
		if (existing !== undefined) {
			this.activate(existing.id);
			return;
		}
		if (this.atCap) {
			this.capRefusals += 1;
			this.host.navigate(pinned.route);
			return;
		}
		const tab: LocationTab = {
			id: newTabId(),
			accountRef: pinned.accountRef,
			route,
			back: [...pinned.back, pinned.route],
			forward: [],
			pinned: false,
			groupId: pinned.groupId,
		};
		this.tabs.splice(this.tabs.indexOf(pinned) + 1, 0, tab);
		this.activeId = tab.id;
		this.normalizeLayout();
	}

	activate(id: string): void {
		const split = this.pairedSplit;
		const toSplit = split !== null && split.rightId === id;
		const tab = this.tabs.find((candidate) => candidate.id === (toSplit ? split.leftId : id));
		if (tab === undefined) return;
		if (toSplit) this.splitFocus = 'right';
		else if (tab.id === this.activeId) return;
		this.activeId = tab.id;
		this.host.navigate(tab.route);
	}

	focusSplitSide(side: SplitSide): void {
		if (this.shownSplit !== null) this.splitFocus = side;
	}

	selectTab(id: string): void {
		this.activate(id);
		if (id === this.split?.leftId) this.focusSplitSide('left');
	}

	openSplit(leftId: string, rightId: string): void {
		if (!this.canPair(leftId, rightId)) return;
		this.split = {leftId, rightId, ratio: SPLIT_DEFAULT_RATIO};
		this.normalizeLayout(leftId);
		this.activate(leftId);
		this.splitFocus = 'right';
	}

	exitSplit(): void {
		this.split = null;
		this.splitFocus = 'left';
	}

	openSplitRightAsMain(): void {
		const split = this.split;
		if (split === null) return;
		this.exitSplit();
		this.activate(split.rightId);
	}

	canReverseSplit(): boolean {
		return this.split !== null && this.canPair(this.split.rightId, this.split.leftId);
	}

	reverseSplit(): void {
		const split = this.split;
		if (split === null || !this.canReverseSplit()) return;
		const showing = this.shownSplit !== null;
		this.split = {leftId: split.rightId, rightId: split.leftId, ratio: clampSplitRatio(1 - split.ratio)};
		this.normalizeLayout(split.rightId);
		if (!showing) return;
		this.splitFocus = this.splitFocus === 'left' ? 'right' : 'left';
		this.activate(split.rightId);
	}

	canDropToSplit(id: string, side: SplitSide): boolean {
		const activeId = this.activeId;
		if (activeId === null) return false;
		return side === 'right' ? this.canPair(activeId, id) : this.canPair(id, activeId);
	}

	dropToSplit(id: string, side: SplitSide): void {
		const activeId = this.activeId;
		if (activeId === null || !this.canDropToSplit(id, side)) return;
		if (side === 'right') {
			this.openSplit(activeId, id);
		} else {
			this.openSplit(id, activeId);
			this.splitFocus = 'left';
		}
	}

	showSplitDrop(side: SplitSide | null): void {
		this.splitDropSide = side;
	}

	setSplitRatio(ratio: number): void {
		if (this.split !== null) this.split.ratio = clampSplitRatio(ratio);
	}

	toggleSplit(): void {
		if (this.shownSplit !== null) {
			this.exitSplit();
			return;
		}
		const active = this.activeTab;
		if (active === null) return;
		const index = this.tabs.indexOf(active);
		const after = this.tabs.slice(index + 1);
		const before = this.tabs.slice(0, index).reverse();
		const partner = [...after, ...before].find((tab) => this.canPair(active.id, tab.id));
		if (partner !== undefined) this.openSplit(active.id, partner.id);
	}

	openTab(route: string, options: OpenTabOptions): OpenTabOutcome {
		const accountRef = options.accountRef ?? this.activeTab?.accountRef ?? null;
		const existing = this.tabs.find((tab) => tab.route === route && tab.accountRef === accountRef);
		if (existing !== undefined) {
			if (!options.background) this.activate(existing.id);
			return 'opened';
		}
		return this.openNewTab(route, options);
	}

	openNewTab(route: string, {background, accountRef, overCap, atEnd}: OpenTabOptions): OpenTabOutcome {
		if (this.atCap && overCap !== true) return 'cap_reached';
		const source = atEnd === true ? null : this.activeTab;
		const tab: LocationTab = {
			id: newTabId(),
			accountRef: accountRef ?? this.activeTab?.accountRef ?? null,
			route,
			back: [],
			forward: [],
			pinned: false,
			groupId: source?.groupId ?? null,
		};
		const index = source === null ? this.tabs.length : this.tabs.indexOf(source) + 1;
		this.tabs.splice(index, 0, tab);
		this.normalizeLayout();
		if (!background) {
			this.activeId = tab.id;
			this.host.navigate(route);
		}
		return 'opened';
	}

	duplicateActiveTab(): OpenTabOutcome {
		const source = this.activeTab;
		if (source === null) return 'opened';
		if (this.atCap) return 'cap_reached';
		const tab: LocationTab = {
			id: newTabId(),
			accountRef: source.accountRef,
			route: source.route,
			back: [...source.back],
			forward: [...source.forward],
			pinned: false,
			groupId: source.groupId,
		};
		this.tabs.splice(this.tabs.indexOf(source) + 1, 0, tab);
		this.activeId = tab.id;
		this.normalizeLayout();
		return 'opened';
	}

	setNewTabTarget(target: NewTabTarget): void {
		this.newTabTarget = target;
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
		this.normalizeLayout();
		if (wasActive) this.activate((this.tabs[index] ?? this.tabs[index - 1]).id);
	}

	closeOthers(id: string): void {
		const keep = this.tabs.filter((tab) => tab.id === id || tab.pinned);
		if (keep.length === this.tabs.length) return;
		this.tabs = keep;
		this.normalizeLayout();
		if (!keep.some((tab) => tab.id === this.activeId)) this.activate(id);
	}

	closeToRight(id: string): void {
		const index = this.tabs.findIndex((tab) => tab.id === id);
		if (index === -1) return;
		const keep = this.tabs.filter((tab, tabIndex) => tabIndex <= index || tab.pinned);
		if (keep.length === this.tabs.length) return;
		this.tabs = keep;
		this.normalizeLayout();
		if (!keep.some((tab) => tab.id === this.activeId)) this.activate(id);
	}

	togglePin(id: string): void {
		const tab = this.tabs.find((candidate) => candidate.id === id);
		if (tab !== undefined) tab.pinned = !tab.pinned;
	}

	slotsFor(id: string): {readonly slots: Array<StripSlot>; readonly current: number} {
		const tab = this.tabs.find((candidate) => candidate.id === id);
		const items = this.stripItems;
		const position = items.findIndex((item) => item.kind === 'tab' && item.tab.id === id);
		const others = items.filter((_, index) => index !== position);
		const split = this.pairedSplit;
		const slots: Array<StripSlot> = [];
		for (let index = 0; index <= others.length; index++) {
			const previous = others[index - 1];
			const next = others[index];
			const insidePair =
				split !== null &&
				previous?.kind === 'tab' &&
				previous.tab.id === split.leftId &&
				next?.kind === 'tab' &&
				next.tab.id === split.rightId;
			if (insidePair) continue;
			if (previous?.kind === 'group' && !previous.group.collapsed) {
				slots.push({index, groupId: previous.group.id});
				continue;
			}
			const previousGroupId = previous === undefined ? null : stripItemGroupId(previous);
			const nextGroupId = next?.kind === 'tab' ? next.tab.groupId : null;
			if (previousGroupId !== null) slots.push({index, groupId: previousGroupId});
			if (previousGroupId === null || previousGroupId !== nextGroupId) slots.push({index, groupId: null});
		}
		const current = slots.findIndex((slot) => slot.index === position && slot.groupId === (tab?.groupId ?? null));
		return {slots, current};
	}

	placeTab(id: string, slot: StripSlot): void {
		const tab = this.tabs.find((candidate) => candidate.id === id);
		if (tab === undefined) return;
		const items = this.stripItems.filter((item) => item.kind !== 'tab' || item.tab.id !== id);
		const previous = items[slot.index - 1];
		const next = items[slot.index];
		const split = this.pairedSplit;
		if (split?.leftId === id && previous?.kind === 'tab' && previous.tab.id === split.rightId) {
			this.shiftTab(split.rightId, 1);
			return;
		}
		if (split?.rightId === id && next?.kind === 'tab' && next.tab.id === split.leftId) {
			this.shiftTab(split.leftId, -1);
			return;
		}
		this.tabs.splice(this.tabs.indexOf(tab), 1);
		tab.groupId = slot.groupId;
		let before: LocationTab | undefined;
		if (previous?.kind === 'group' && previous.group.collapsed && slot.groupId === previous.group.id) {
			before = this.tabAfterGroup(previous.group.id);
		} else if (next?.kind === 'tab') {
			before = next.tab;
		} else if (next?.kind === 'group') {
			before = this.groupTabs(next.group.id)[0];
		}
		this.tabs.splice(before === undefined ? this.tabs.length : this.tabs.indexOf(before), 0, tab);
		this.normalizeLayout(id);
	}

	shiftTab(id: string, step: 1 | -1): void {
		const {slots, current} = this.slotsFor(id);
		const slot = slots[current + step];
		if (current !== -1 && slot !== undefined) this.placeTab(id, slot);
	}

	groupSlotsFor(groupId: string): {readonly slots: Array<StripSlot>; readonly current: number} {
		const items = this.stripItems;
		const position = items.findIndex((item) => item.kind === 'group' && item.group.id === groupId);
		const others = items.filter((item) => stripItemGroupId(item) !== groupId);
		const split = this.pairedSplit;
		const slots: Array<StripSlot> = [];
		for (let index = 0; index <= others.length; index++) {
			const previous = others[index - 1];
			const next = others[index];
			const previousGroupId = previous === undefined ? null : stripItemGroupId(previous);
			const nextGroupId = next === undefined ? null : stripItemGroupId(next);
			if (previousGroupId !== null && previousGroupId === nextGroupId) continue;
			const insidePair =
				split !== null &&
				previous?.kind === 'tab' &&
				previous.tab.id === split.leftId &&
				next?.kind === 'tab' &&
				next.tab.id === split.rightId;
			if (!insidePair) slots.push({index, groupId: null});
		}
		return {slots, current: slots.findIndex((slot) => slot.index === position)};
	}

	placeGroup(groupId: string, slot: StripSlot): void {
		const members = this.groupTabs(groupId);
		if (members.length === 0) return;
		const next = this.stripItems.filter((item) => stripItemGroupId(item) !== groupId)[slot.index];
		const remaining = this.tabs.filter((tab) => tab.groupId !== groupId);
		let before: LocationTab | undefined;
		if (next?.kind === 'tab') before = next.tab;
		else if (next?.kind === 'group') before = this.groupTabs(next.group.id)[0];
		remaining.splice(before === undefined ? remaining.length : remaining.indexOf(before), 0, ...members);
		this.tabs = remaining;
		this.normalizeLayout();
	}

	shiftGroup(groupId: string, step: 1 | -1): void {
		const {slots, current} = this.groupSlotsFor(groupId);
		const slot = slots[current + step];
		if (current !== -1 && slot !== undefined) this.placeGroup(groupId, slot);
	}

	createGroup(tabId: string): string | null {
		const tab = this.tabs.find((candidate) => candidate.id === tabId);
		if (tab === undefined) return null;
		const used = new Set(this.groups.map((group) => group.color));
		const color = TAB_GROUP_COLORS.find((candidate) => !used.has(candidate)) ?? TAB_GROUP_COLORS[0];
		const group: TabGroup = {id: newTabId(), name: '', color, collapsed: false};
		this.groups.push(group);
		tab.groupId = group.id;
		this.normalizeLayout(tabId);
		return group.id;
	}

	addToGroup(tabId: string, groupId: string): void {
		const tab = this.tabs.find((candidate) => candidate.id === tabId);
		if (tab === undefined || this.group(groupId) === undefined || tab.groupId === groupId) return;
		this.tabs.splice(this.tabs.indexOf(tab), 1);
		const before = this.tabAfterGroup(groupId);
		tab.groupId = groupId;
		this.tabs.splice(before === undefined ? this.tabs.length : this.tabs.indexOf(before), 0, tab);
		this.normalizeLayout(tabId);
	}

	removeFromGroup(tabId: string): void {
		const tab = this.tabs.find((candidate) => candidate.id === tabId);
		if (tab === undefined || tab.groupId === null) return;
		const groupId = tab.groupId;
		this.tabs.splice(this.tabs.indexOf(tab), 1);
		const before = this.tabAfterGroup(groupId);
		tab.groupId = null;
		this.tabs.splice(before === undefined ? this.tabs.length : this.tabs.indexOf(before), 0, tab);
		this.normalizeLayout(tabId);
	}

	editGroup(id: string, {name, color}: {readonly name: string; readonly color: TabGroupColor}): void {
		const group = this.group(id);
		if (group === undefined) return;
		group.name = name.trim();
		group.color = color;
	}

	toggleGroupCollapsed(id: string): void {
		const group = this.group(id);
		if (group !== undefined) group.collapsed = !group.collapsed;
	}

	ungroup(id: string): void {
		for (const tab of this.groupTabs(id)) tab.groupId = null;
		this.normalizeLayout();
	}

	canCloseGroup(id: string): boolean {
		return this.tabs.some((tab) => tab.groupId !== id);
	}

	closeGroup(id: string): void {
		if (!this.canCloseGroup(id)) return;
		const index = this.tabs.findIndex((tab) => tab.groupId === id);
		const wasActive = this.activeTab?.groupId === id;
		this.tabs = this.tabs.filter((tab) => tab.groupId !== id);
		this.normalizeLayout();
		if (wasActive) this.activate((this.tabs[index] ?? this.tabs[index - 1]).id);
	}

	private tabAfterGroup(groupId: string): LocationTab | undefined {
		const last = this.groupTabs(groupId).at(-1);
		return last === undefined ? undefined : this.tabs[this.tabs.indexOf(last) + 1];
	}

	normalizeLayout(anchorId?: string): void {
		this.normalizeSplit(anchorId);
		this.normalizeGroups();
	}

	private normalizeSplit(anchorId: string | undefined): void {
		const split = this.split;
		if (split === null) return;
		const left = this.tabs.find((tab) => tab.id === split.leftId);
		const right = this.tabs.find((tab) => tab.id === split.rightId);
		if (left === undefined || right === undefined) {
			this.exitSplit();
			return;
		}
		if (this.pairedSplit === null) return;
		const anchor = anchorId === right.id ? right : left;
		const partner = anchor === left ? right : left;
		partner.groupId = anchor.groupId;
		this.tabs.splice(this.tabs.indexOf(partner), 1);
		this.tabs.splice(this.tabs.indexOf(anchor) + (partner === right ? 1 : 0), 0, partner);
	}

	private normalizeGroups(): void {
		const order: Array<LocationTab> = [];
		const placed = new Set<string>();
		for (const tab of this.tabs) {
			if (tab.groupId === null) {
				order.push(tab);
			} else if (!placed.has(tab.groupId)) {
				placed.add(tab.groupId);
				order.push(...this.groupTabs(tab.groupId));
			}
		}
		if (order.some((tab, index) => tab !== this.tabs[index])) this.tabs = order;
		if (this.groups.some((group) => !placed.has(group.id))) {
			this.groups = this.groups.filter((group) => placed.has(group.id));
		}
	}

	private get stops(): Array<LocationTab> {
		const rightId = this.pairedSplit?.rightId;
		return this.visibleTabs.filter((tab) => tab.id !== rightId);
	}

	cycle(step: 1 | -1): void {
		const tabs = this.stops;
		if (tabs.length < 2) return;
		const split = this.pairedSplit;
		const current = this.activeId === split?.rightId ? split.leftId : this.activeId;
		const index = tabs.findIndex((tab) => tab.id === current);
		const next = tabs[(index + step + tabs.length) % tabs.length];
		this.activate(next.id);
	}

	goTo(position: number): void {
		const tab = this.stops[position - 1];
		if (tab !== undefined) this.activate(tab.id);
	}

	goToLast(): void {
		const tab = this.stops.at(-1);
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
		this.splitFocus = 'left';
		this.host.navigate(target);
	}

	goForward(): void {
		const tab = this.activeTab;
		const target = tab?.forward.at(-1);
		if (tab === null || target === undefined) return;
		tab.forward.pop();
		pushBounded(tab.back, tab.route);
		tab.route = target;
		this.splitFocus = 'left';
		this.host.navigate(target);
	}
}
