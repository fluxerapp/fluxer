// SPDX-License-Identifier: AGPL-3.0-or-later

import {fixedNamedRoute, fixedRouteLabels, routePath} from '@app/features/desktop_tabs/model/NamedTabRoutes';
import {
	groupIdOfStripItem,
	type LocationTab,
	readStoredTabSet,
	type SplitSide,
	type StoredTabSet,
	type TabGroup,
	TabStripModel,
} from '@app/features/desktop_tabs/model/TabStripModel';
import {activateStripLocale} from '@app/tabstrip/StripCatalogs';
import {UNNAMED_CHANNEL_DESCRIPTOR, UNNAMED_DM_DESCRIPTOR} from '@app/tabstrip/StripMessages';
import {
	DESKTOP_STRIP_BLOB_MAX_BYTES,
	DESKTOP_TABS_MAX_GLOBAL_TABS,
	DESKTOP_TABS_MAX_LOCATION_TABS,
	type DesktopStripAccount,
	type DesktopStripAccountFocus,
	type DesktopStripAPI,
	type DesktopStripCommand,
	type DesktopStripDescriptors,
	type DesktopStripDownload,
	type DesktopStripFront,
	type DesktopStripLegacy,
	type DesktopStripLegacySet,
	type DesktopStripLoadResult,
	type DesktopStripState,
	type DesktopStripTabRoute,
	type DesktopStripTabShown,
	type DesktopTabDescriptor,
	type DesktopTabsNewTabTarget,
	type DesktopTabsSplitArea,
	type DesktopTabsSplitPair,
	isDesktopTabsNewTabTarget,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {i18n} from '@lingui/core';
import {compareStructural, makeAutoObservable, observable, observableRef, reaction, runInAction} from 'mobx';

const SAVE_DELAY_MS = 500;
const LOAD_RETRY_MS = 2000;
const LOAD_ATTEMPTS = 3;
const HOME_ROUTE = '/channels/@me';
const BLOB_VERSION = 1;
const MIRROR_VERSION = 1;
const LAST_SLOT = 9;

export interface TabLook {
	readonly label: string;
	readonly iconKind: string;
	readonly iconUrl: string | null;
	readonly iconName?: string;
	readonly badgeKind?: string;
}

export interface PopoverAnchor {
	readonly x: number;
	readonly y: number;
	readonly keyboard: boolean;
	readonly opener: HTMLElement | null;
}

export type StripPopover =
	| {readonly kind: 'tab'; readonly tabId: string; readonly anchor: PopoverAnchor}
	| {readonly kind: 'group'; readonly groupId: string; readonly anchor: PopoverAnchor}
	| {readonly kind: 'groupEdit'; readonly groupId: string; readonly anchor: PopoverAnchor | null}
	| {readonly kind: 'newTab'; readonly anchor: PopoverAnchor}
	| {readonly kind: 'downloads'; readonly anchor: PopoverAnchor};

export interface StripTooltip {
	readonly lines: ReadonlyArray<string>;
	readonly x: number;
	readonly width: number;
}

interface CachedLook extends TabLook {
	readonly conversation: boolean;
}

interface PendingFocus {
	readonly accountRef: string;
	readonly tabId: string | null;
	readonly adopt: boolean;
}

interface LegacyTabs {
	readonly tabs: Array<LocationTab>;
	readonly groups: ReadonlyArray<TabGroup>;
	readonly split: StoredTabSet['split'];
	readonly activeId: string;
	readonly newTabTarget: DesktopTabsNewTabTarget | null;
}

function readCachedLook(value: unknown): CachedLook | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (typeof record.label !== 'string' || typeof record.iconKind !== 'string') return null;
	return {
		label: record.label,
		iconKind: record.iconKind,
		iconUrl: typeof record.iconUrl === 'string' && record.iconUrl.startsWith('data:image/') ? record.iconUrl : null,
		...(typeof record.iconName === 'string' ? {iconName: record.iconName} : {}),
		...(typeof record.badgeKind === 'string' ? {badgeKind: record.badgeKind} : {}),
		conversation: record.conversation === true,
	};
}

function readAccountRef(record: Record<string, unknown>): string | null {
	return typeof record.accountRef === 'string' ? record.accountRef : null;
}

function parseJson(value: string): unknown {
	try {
		return JSON.parse(value);
	} catch {
		return null;
	}
}

function unnamedLook(route: string): TabLook {
	const [, root, scope, id] = routePath(route).split('/');
	if (root === 'channels' && scope === '@me' && id !== undefined && id !== '') {
		return {label: i18n._(UNNAMED_DM_DESCRIPTOR), iconKind: 'dm', iconUrl: null};
	}
	return {label: i18n._(UNNAMED_CHANNEL_DESCRIPTOR), iconKind: 'fallback', iconUrl: null};
}

function byteLength(value: string): number {
	return new TextEncoder().encode(value).byteLength;
}

function hashText(value: string | null): string {
	if (value === null) return '';
	let first = 0xdeadbeef;
	let second = 0x41c6ce57;
	for (let index = 0; index < value.length; index++) {
		const code = value.charCodeAt(index);
		first = Math.imul(first ^ code, 2654435761);
		second = Math.imul(second ^ code, 1597334677);
	}
	first = Math.imul(first ^ (first >>> 16), 2246822507) ^ Math.imul(second ^ (second >>> 13), 3266489909);
	second = Math.imul(second ^ (second >>> 16), 2246822507) ^ Math.imul(first ^ (first >>> 13), 3266489909);
	return `${(second >>> 0).toString(36)}.${(first >>> 0).toString(36)}`;
}

function readMirrorHashes(value: unknown): ReadonlyMap<string, ReadonlySet<string>> {
	if (typeof value !== 'object' || value === null) return new Map();
	return new Map(
		Object.entries(value).flatMap(([accountRef, hashes]) =>
			Array.isArray(hashes)
				? [[accountRef, new Set(hashes.filter((hash): hash is string => typeof hash === 'string'))]]
				: [],
		),
	);
}

export class StripStore {
	state: DesktopStripState | null = null;
	loaded = false;
	popover: StripPopover | null = null;
	tooltip: StripTooltip | null = null;
	downloads: ReadonlyArray<DesktopStripDownload> = [];
	splitDrag = false;
	readonly offline = observable.map<string, boolean>();
	readonly descriptors = observable.map<string, DesktopTabDescriptor>({}, {deep: false});
	readonly splitAreas = observable.map<string, DesktopTabsSplitArea>({}, {deep: false});
	readonly cached = observable.map<string, CachedLook>({}, {deep: false});
	readonly lastActiveByAccount = observable.map<string, string>();
	readonly model: TabStripModel;
	private readonly api: DesktopStripAPI;
	private focus = 0;
	private lastShowFocus = -1;
	private lastShownTabId: string | null = null;
	private lastShownSplit: string | null = null;
	private splitDropAccount: string | null = null;
	private pendingFocus: PendingFocus | null = null;
	private quickSwitcherTabId: string | null = null;
	private saveTimer: number | null = null;
	private loadFailures = 0;
	private readonly mirrored = new Map<string, string | null>();
	private readonly mirroring = new Map<string, Set<string>>();
	private readonly tabLists = new Map<string, string>();
	private readonly emptyTabIds = new Map<string, string>();

	constructor(api: DesktopStripAPI) {
		this.api = api;
		this.model = new TabStripModel({
			maxTabs: DESKTOP_TABS_MAX_GLOBAL_TABS,
			navigate: () => this.showActive(),
			isConversation: (tab) =>
				api.showSplitDrop !== undefined &&
				(this.descriptors.get(tab.id) ?? this.cached.get(tab.id))?.conversation === true,
			locationTabsActive: () => true,
		});
		makeAutoObservable<
			StripStore,
			| 'api'
			| 'focus'
			| 'lastShowFocus'
			| 'lastShownTabId'
			| 'lastShownSplit'
			| 'splitDropAccount'
			| 'pendingFocus'
			| 'quickSwitcherTabId'
			| 'saveTimer'
			| 'loadFailures'
			| 'mirrored'
			| 'mirroring'
			| 'tabLists'
			| 'emptyTabIds'
		>(
			this,
			{
				model: false,
				api: false,
				focus: false,
				lastShowFocus: false,
				lastShownTabId: false,
				lastShownSplit: false,
				splitDropAccount: false,
				pendingFocus: false,
				quickSwitcherTabId: false,
				popover: observableRef,
				tooltip: observableRef,
				downloads: observableRef,
				saveTimer: false,
				loadFailures: false,
				mirrored: false,
				mirroring: false,
				tabLists: false,
				emptyTabIds: false,
			},
			{autoBind: true},
		);
	}

	start(): () => void {
		const stops = [
			this.api.onState(this.applyState),
			this.api.onAccountFocused(this.accountFocused),
			this.api.onFront(this.front),
			this.api.onAccountAdded(this.accountAdded),
			this.api.onAccountRemoved(this.accountRemoved),
			this.api.onDownloads(this.applyDownloads),
			this.api.onOverlayDismissed(this.dismissOverlay),
			this.api.onDescriptors(this.applyDescriptors),
			this.api.onTabRoute(this.tabRoute),
			this.api.onTabShown(this.tabShown),
			this.api.onCommand(this.runCommand),
			this.api.onFlush(this.saveNow),
			reaction(
				() => this.model.activeId,
				(id) => {
					if (id !== null && id !== this.lastShownTabId) this.showActive();
				},
			),
			reaction(
				() => this.splitKey(),
				(key) => {
					const tab = this.model.activeTab;
					if (key !== this.lastShownSplit && tab !== null && this.isShown(tab)) this.showActive();
				},
			),
			reaction(() => this.model.splitDropSide, this.sendSplitDrop),
			reaction(
				() => this.model.capRefusals,
				() => this.api.reportCapReached(),
			),
			reaction(
				() => {
					const tab = this.shownFocusedTab;
					return this.loaded && tab !== null && this.model.canClose(tab.id, {evenIfPinned: false});
				},
				(closable) => this.api.reportClosable(closable),
				{fireImmediately: true},
			),
			reaction(() => this.notLiveAccounts(), this.dropLiveState, {equals: compareStructural}),
			reaction(() => (this.loaded ? this.serialize(true) : null), this.scheduleSave),
			reaction(() => (this.loaded ? this.tabListsByAccount() : null), this.publishTabLists),
		];
		return () => {
			for (const stop of stops) stop();
			if (this.saveTimer !== null) window.clearTimeout(this.saveTimer);
		};
	}

	get accounts(): ReadonlyArray<DesktopStripAccount> {
		return this.state?.accounts ?? [];
	}

	account(accountRef: string | null): DesktopStripAccount | undefined {
		return accountRef === null ? undefined : this.accounts.find((account) => account.accountRef === accountRef);
	}

	get frontAccount(): DesktopStripAccount | undefined {
		return this.accounts.find((account) => account.selected);
	}

	get pendingAccount(): DesktopStripAccount | undefined {
		return this.accounts.find((account) => account.state === 'pending');
	}

	get showsAccounts(): boolean {
		return new Set(this.model.tabs.map((tab) => tab.accountRef)).size > 1;
	}

	isShown(tab: LocationTab): boolean {
		return tab.id === this.model.activeId && this.frontAccount?.accountRef === tab.accountRef;
	}

	get shownFocusedTab(): LocationTab | null {
		const active = this.model.activeTab;
		if (active === null || !this.isShown(active)) return null;
		return this.model.tabs.find((tab) => tab.id === this.model.focusedTabId) ?? null;
	}

	inShownSplit(tab: LocationTab): boolean {
		const split = this.model.shownSplit;
		const active = this.model.activeTab;
		return split !== null && active !== null && this.isShown(active) && [split.leftId, split.rightId].includes(tab.id);
	}

	canDropToSplit(id: string, side: SplitSide): boolean {
		const active = this.model.activeTab;
		return (
			groupIdOfStripItem(id) === null && active !== null && this.isShown(active) && this.model.canDropToSplit(id, side)
		);
	}

	get shownSplitArea(): DesktopTabsSplitArea | null {
		const active = this.model.activeTab;
		if (active === null || active.accountRef === null || !this.isShown(active)) return null;
		return this.splitAreas.get(active.accountRef) ?? null;
	}

	setDragging(id: string | null): void {
		this.splitDrag =
			id !== null &&
			this.shownSplitArea !== null &&
			(this.canDropToSplit(id, 'left') || this.canDropToSplit(id, 'right'));
	}

	private sendSplitDrop(side: SplitSide | null): void {
		const accountRef = side === null ? this.splitDropAccount : (this.model.activeTab?.accountRef ?? null);
		if (accountRef !== null) this.api.showSplitDrop?.(accountRef, side);
		this.splitDropAccount = side === null ? null : accountRef;
	}

	look(tab: LocationTab): TabLook {
		const look = this.descriptors.get(tab.id) ?? this.cached.get(tab.id);
		if (look !== undefined) return look;
		const named = fixedNamedRoute(tab.route, fixedRouteLabels(i18n));
		if (named !== null) return {label: named.label, iconKind: named.kind, iconUrl: null};
		return unnamedLook(tab.route);
	}

	get signedInAccounts(): ReadonlyArray<DesktopStripAccount> {
		return this.accounts.filter((account) => account.accountRef !== null);
	}

	isOffline(accountRef: string | null): boolean {
		return accountRef !== null && this.offline.get(accountRef) === true;
	}

	openPopover(popover: StripPopover): void {
		this.tooltip = null;
		this.popover = popover;
	}

	closePopover(): void {
		this.popover = null;
	}

	showTooltip(tooltip: StripTooltip | null): void {
		this.tooltip = this.popover === null ? tooltip : null;
	}

	private dismissOverlay(): void {
		this.popover = null;
		this.tooltip = null;
		this.splitDrag = false;
		this.model.showSplitDrop(null);
	}

	private applyDownloads(downloads: ReadonlyArray<DesktopStripDownload>): void {
		this.downloads = downloads;
		if (downloads.length === 0 && this.popover?.kind === 'downloads') this.popover = null;
	}

	selectTab(id: string): void {
		const tab = this.model.tabs.find((candidate) => candidate.id === id);
		if (tab === undefined) return;
		if (id === this.model.activeId && !this.isShown(tab)) this.showActive();
		else this.model.selectTab(id);
		this.api.returnFocus();
	}

	closeTab(id: string): void {
		this.model.close(id, {evenIfPinned: false});
	}

	newTabFor(accountRef: string): void {
		if (this.model.atCap) return;
		const active = this.model.activeTab;
		if (active !== null && active.accountRef === accountRef && this.isShown(active)) {
			this.newTab();
			return;
		}
		if (this.model.newTabTarget === 'quick_switcher') {
			this.showAccount(accountRef);
			this.quickSwitcherTabId = this.model.activeTab?.accountRef === accountRef ? this.model.activeId : null;
			return;
		}
		const tabs = this.model.accountTabs(accountRef);
		const remembered = this.lastActiveByAccount.get(accountRef);
		const anchor = tabs.find((tab) => tab.id === remembered) ?? tabs.at(-1);
		if (anchor !== undefined) this.model.adopt(anchor.id);
		if (this.model.newTabTarget === 'duplicate' && anchor !== undefined) {
			this.model.duplicateActiveTab();
			return;
		}
		const route = this.model.newTabTarget === 'home' ? HOME_ROUTE : (this.account(accountRef)?.lastRoute ?? HOME_ROUTE);
		this.model.openNewTab(route, {background: false, accountRef});
	}

	newTab(): void {
		if (this.model.atCap) return;
		const accountRef = this.model.activeTab?.accountRef ?? this.frontAccount?.accountRef ?? null;
		if (accountRef === null) return;
		switch (this.model.newTabTarget) {
			case 'quick_switcher':
				this.api.openQuickSwitcher(accountRef);
				return;
			case 'home':
				this.model.openNewTab(HOME_ROUTE, {background: false, accountRef});
				return;
			case 'duplicate':
				this.model.duplicateActiveTab();
				return;
		}
	}

	private applyState(state: DesktopStripState): void {
		const first = this.state === null;
		activateStripLocale(state.locale);
		this.state = state;
		if (first) void this.load();
	}

	private signedIn(): ReadonlySet<string> {
		return new Set(this.accounts.flatMap((account) => (account.accountRef === null ? [] : [account.accountRef])));
	}

	private async load(): Promise<void> {
		const result: DesktopStripLoadResult = await this.api.load();
		if (result.status === 'failed') {
			this.retryLoad();
			return;
		}
		const legacy = await this.api.readLegacy();
		if (legacy.sets.some((set) => set.readFailed)) {
			this.retryLoad();
			return;
		}
		for (const set of legacy.sets) this.mirrored.set(set.accountRef, set.value);
		if (result.status === 'found' && runInAction(() => this.restore(result.blob, legacy))) {
			this.finishLoad();
			return;
		}
		runInAction(() => this.migrate(legacy));
		this.finishLoad();
	}

	private retryLoad(): void {
		this.loadFailures += 1;
		if (this.loadFailures >= LOAD_ATTEMPTS) {
			this.api.reportLoadFailed();
			return;
		}
		window.setTimeout(() => void this.load(), LOAD_RETRY_MS);
	}

	private readLegacySet(set: DesktopStripLegacySet, taken: Set<string>): LegacyTabs {
		const parsed = set.value === null ? null : parseJson(set.value);
		const stored = readStoredTabSet(parsed, DESKTOP_TABS_MAX_LOCATION_TABS, () => set.accountRef);
		const tabs = stored.tabs.filter((tab) => !taken.has(tab.id));
		if (tabs.length === 0) {
			tabs.push({
				id: crypto.randomUUID(),
				accountRef: set.accountRef,
				route: set.lastRoute ?? HOME_ROUTE,
				back: [],
				forward: [],
				pinned: false,
				groupId: null,
			});
		}
		for (const tab of tabs) taken.add(tab.id);
		const target =
			parsed !== null && typeof parsed === 'object' ? (parsed as Record<string, unknown>).newTabTarget : null;
		return {
			tabs,
			groups: stored.groups,
			split: stored.split,
			activeId: tabs.find((tab) => tab.id === stored.activeId)?.id ?? tabs[0].id,
			newTabTarget: isDesktopTabsNewTabTarget(target) ? target : null,
		};
	}

	private restore(blob: string, legacy: DesktopStripLegacy): boolean {
		const record = parseJson(blob);
		if (typeof record !== 'object' || record === null) return false;
		const data = record as Record<string, unknown>;
		const signedIn = this.signedIn();
		const mirrors = readMirrorHashes(data.mirrors);
		const changed = legacy.sets.filter(
			(set) => signedIn.has(set.accountRef) && mirrors.get(set.accountRef)?.has(hashText(set.value)) !== true,
		);
		const changedRefs = new Set(changed.map((set) => set.accountRef));
		const stored = readStoredTabSet(data, Number.POSITIVE_INFINITY, readAccountRef);
		const blobTabs = stored.tabs.filter((tab) => tab.accountRef !== null && signedIn.has(tab.accountRef));
		const unchanged = new Set(
			blobTabs.flatMap((tab) => (tab.accountRef !== null && changedRefs.has(tab.accountRef) ? [] : [tab.id])),
		);
		const taken = new Set(unchanged);
		const migrated = new Map(changed.map((set) => [set.accountRef, this.readLegacySet(set, taken)]));
		const placed = new Set<string>();
		const tabs: Array<LocationTab> = [];
		for (const tab of blobTabs) {
			const accountRef = tab.accountRef as string;
			const replacement = migrated.get(accountRef);
			if (replacement === undefined) tabs.push(tab);
			else if (!placed.has(accountRef)) {
				placed.add(accountRef);
				tabs.push(...replacement.tabs);
			}
		}
		const groups = [...stored.groups];
		for (const [accountRef, replacement] of migrated) {
			if (!placed.has(accountRef)) tabs.push(...replacement.tabs);
			for (const group of replacement.groups)
				if (!groups.some((existing) => existing.id === group.id)) groups.push(group);
			this.lastActiveByAccount.set(accountRef, replacement.activeId);
		}
		const lastActive = data.lastActiveByAccount;
		if (typeof lastActive === 'object' && lastActive !== null) {
			for (const [accountRef, tabId] of Object.entries(lastActive)) {
				const tab = tabs.find((candidate) => candidate.id === tabId);
				if (!changedRefs.has(accountRef) && tab?.accountRef === accountRef) {
					this.lastActiveByAccount.set(accountRef, tab.id);
				}
			}
		}
		const kept = new Set(tabs.map((tab) => tab.id));
		const focusedSplit = legacy.lastFocused === null ? null : (migrated.get(legacy.lastFocused)?.split ?? null);
		const pairIn = (split: StoredTabSet['split'], ids: ReadonlySet<string>) =>
			split !== null && ids.has(split.leftId) && ids.has(split.rightId) ? split : null;
		const focused = legacy.lastFocused === null ? undefined : this.lastActiveByAccount.get(legacy.lastFocused);
		this.model.load({
			tabs,
			groups,
			split:
				this.api.showSplitDrop === undefined ? null : (pairIn(focusedSplit, kept) ?? pairIn(stored.split, unchanged)),
			activeId: stored.activeId !== null && kept.has(stored.activeId) ? stored.activeId : (focused ?? null),
		});
		if (isDesktopTabsNewTabTarget(data.newTabTarget)) this.model.setNewTabTarget(data.newTabTarget);
		for (const entry of Array.isArray(data.tabs) ? data.tabs : []) {
			const tabRecord = typeof entry === 'object' && entry !== null ? (entry as Record<string, unknown>) : {};
			const look = readCachedLook(tabRecord.cached);
			if (typeof tabRecord.id === 'string' && unchanged.has(tabRecord.id) && look !== null) {
				this.cached.set(tabRecord.id, look);
			}
		}
		return true;
	}

	private migrate(legacy: DesktopStripLegacy): void {
		const signedIn = this.signedIn();
		const taken = new Set<string>();
		const tabs: Array<LocationTab> = [];
		const groups: Array<TabGroup> = [];
		let split: StoredTabSet['split'] = null;
		let activeId: string | null = null;
		for (const set of legacy.sets) {
			if (!signedIn.has(set.accountRef)) continue;
			const migrated = this.readLegacySet(set, taken);
			tabs.push(...migrated.tabs);
			for (const group of migrated.groups) if (!groups.some((existing) => existing.id === group.id)) groups.push(group);
			this.lastActiveByAccount.set(set.accountRef, migrated.activeId);
			if (set.accountRef !== legacy.lastFocused) continue;
			activeId = migrated.activeId;
			if (this.api.showSplitDrop !== undefined) split = migrated.split;
			if (migrated.newTabTarget !== null) this.model.setNewTabTarget(migrated.newTabTarget);
		}
		this.model.load({tabs, groups, split, activeId});
	}

	private finishLoad(): void {
		runInAction(() => {
			this.loaded = true;
		});
		const pending = this.pendingFocus;
		this.pendingFocus = null;
		if (pending !== null) this.bringForward(pending);
		this.saveNow();
	}

	private bringForward({accountRef, tabId, adopt}: PendingFocus): void {
		const tab = tabId === null ? undefined : this.model.tabs.find((candidate) => candidate.id === tabId);
		if (tab !== undefined && tab.accountRef === accountRef) {
			this.lastShownTabId = tab.id;
			this.lastActiveByAccount.set(accountRef, tab.id);
			this.model.adopt(tab.id);
			if (this.splitKey() !== this.lastShownSplit) this.showActive(true);
			return;
		}
		this.showAccount(accountRef, adopt);
	}

	private showAccount(accountRef: string, adopt = false): void {
		if (this.account(accountRef) === undefined) return;
		const tabs = this.model.accountTabs(accountRef);
		const remembered = this.lastActiveByAccount.get(accountRef);
		let id: string | undefined = tabs.find((tab) => tab.id === remembered)?.id ?? tabs.at(0)?.id;
		if (id === undefined) {
			const before = new Set(this.model.tabs.map((tab) => tab.id));
			const route = this.account(accountRef)?.lastRoute ?? HOME_ROUTE;
			this.model.openNewTab(route, {background: true, accountRef, overCap: true});
			id = this.model.tabs.find((tab) => !before.has(tab.id))?.id;
		}
		if (id === undefined) return;
		this.lastShownTabId = id;
		this.model.adopt(id);
		this.showActive(adopt);
	}

	private shownSplitPair(): DesktopTabsSplitPair | null {
		const split = this.model.shownSplit;
		const right = split === null ? undefined : this.model.tabs.find((tab) => tab.id === split.rightId);
		if (split === null || right === undefined) return null;
		return {rightTabId: right.id, rightRoute: right.route, ratio: split.ratio, focus: this.model.splitFocus};
	}

	private splitKey(): string | null {
		const pair = this.shownSplitPair();
		return pair === null ? null : `${pair.rightTabId} ${pair.focus} ${pair.rightRoute}`;
	}

	private showActive(adopt = false): void {
		const tab = this.model.activeTab;
		if (!this.loaded || tab === null || tab.accountRef === null) return;
		if (tab.id !== this.quickSwitcherTabId) this.quickSwitcherTabId = null;
		this.lastShownTabId = tab.id;
		this.lastShownSplit = this.splitKey();
		this.lastActiveByAccount.set(tab.accountRef, tab.id);
		this.lastShowFocus = this.focus;
		this.api.show({
			accountRef: tab.accountRef,
			tabId: tab.id,
			route: tab.route,
			split: this.shownSplitPair(),
			focus: this.focus,
			adopt,
		});
	}

	private ownsShownTab(accountRef: string | null): boolean {
		const tab = this.model.activeTab;
		return tab !== null && this.isShown(tab) && (accountRef === null || accountRef === tab.accountRef);
	}

	private accountFocused({accountRef, focus}: DesktopStripAccountFocus): void {
		this.focus = Math.max(this.focus, focus);
		if (!this.loaded) {
			this.pendingFocus = {accountRef, tabId: null, adopt: false};
			return;
		}
		this.showAccount(accountRef);
	}

	private front({accountRef, tabId, focus, adopt}: DesktopStripFront): void {
		this.focus = Math.max(this.focus, focus);
		if (accountRef === null) return;
		const pending = {accountRef, tabId, adopt: adopt === true};
		if (!this.loaded) {
			this.pendingFocus = pending;
			return;
		}
		if (this.lastShowFocus >= focus) return;
		this.bringForward(pending);
	}

	private accountAdded(accountRef: string): void {
		if (!this.loaded || this.model.accountTabs(accountRef).length > 0) return;
		const before = new Set(this.model.tabs.map((tab) => tab.id));
		const route = this.account(accountRef)?.lastRoute ?? HOME_ROUTE;
		this.model.openNewTab(route, {background: true, accountRef, overCap: true, atEnd: true});
		const added = this.model.tabs.find((tab) => !before.has(tab.id));
		if (added !== undefined) this.lastActiveByAccount.set(accountRef, added.id);
	}

	private notLiveAccounts(): ReadonlyArray<string> {
		return this.accounts.flatMap((account) =>
			account.accountRef !== null && (account.state === 'unloaded' || account.state === 'crashed')
				? [account.accountRef]
				: [],
		);
	}

	private dropLiveState(accountRefs: ReadonlyArray<string>): void {
		for (const accountRef of accountRefs) {
			this.offline.delete(accountRef);
			this.splitAreas.delete(accountRef);
			for (const tab of this.model.accountTabs(accountRef)) this.descriptors.delete(tab.id);
		}
	}

	private accountRemoved(accountRef: string): void {
		const removed = this.model.accountTabs(accountRef).map((tab) => tab.id);
		this.model.removeAccount(accountRef);
		this.lastShownTabId = this.model.activeId;
		for (const id of removed) {
			this.descriptors.delete(id);
			this.cached.delete(id);
		}
		this.lastActiveByAccount.delete(accountRef);
		this.offline.delete(accountRef);
		this.splitAreas.delete(accountRef);
		this.mirrored.delete(accountRef);
		this.mirroring.delete(accountRef);
		this.tabLists.delete(accountRef);
		this.emptyTabIds.delete(accountRef);
		this.saveNow();
	}

	private applyDescriptors({accountRef, tabs, offline, splitArea}: DesktopStripDescriptors): void {
		if (this.account(accountRef) === undefined) return;
		this.offline.set(accountRef, offline);
		if (splitArea === undefined || splitArea === null) this.splitAreas.delete(accountRef);
		else this.splitAreas.set(accountRef, splitArea);
		for (const descriptor of tabs) {
			const tab = this.model.tabs.find((candidate) => candidate.id === descriptor.tabId);
			if (tab === undefined || tab.accountRef !== accountRef) continue;
			this.descriptors.set(tab.id, descriptor);
			this.cached.set(tab.id, {
				label: descriptor.label,
				iconKind: descriptor.iconKind,
				iconUrl: descriptor.iconUrl,
				...(descriptor.iconName === undefined ? {} : {iconName: descriptor.iconName}),
				...(descriptor.badgeKind === undefined ? {} : {badgeKind: descriptor.badgeKind}),
				conversation: descriptor.conversation,
			});
		}
		this.model.normalizeLayout();
	}

	private ownedTab(accountRef: string, tabId: string): LocationTab | undefined {
		const tab = this.model.tabs.find((candidate) => candidate.id === tabId);
		return tab?.accountRef === accountRef ? tab : undefined;
	}

	private tabRoute({accountRef, tabId, path, cause}: DesktopStripTabRoute): void {
		const tab = this.ownedTab(accountRef, tabId);
		if (tab === undefined) return;
		if (tab.id === this.model.activeId) this.model.applyRoute(path, cause);
		else this.model.setTabRoute(tab.id, path);
	}

	private tabShown({accountRef, tabId, path}: DesktopStripTabShown): void {
		if (this.ownedTab(accountRef, tabId) === undefined) return;
		this.model.setTabRoute(tabId, path);
		if (tabId !== this.quickSwitcherTabId) return;
		this.quickSwitcherTabId = null;
		this.api.openQuickSwitcher(accountRef);
	}

	runCommand(command: DesktopStripCommand): void {
		if (!this.loaded) return;
		const activeId = this.model.activeId;
		switch (command.name) {
			case 'tabs_new':
				if (this.model.atCap) this.api.reportCapReached();
				else this.newTab();
				return;
			case 'tabs_close': {
				const tab = this.shownFocusedTab;
				if (tab !== null) this.closeTab(tab.id);
				return;
			}
			case 'tabs_next':
				this.model.cycle(1);
				return;
			case 'tabs_prev':
				this.model.cycle(-1);
				return;
			case 'tabs_toggle_pin':
				if (activeId !== null) this.model.togglePin(activeId);
				return;
			case 'tabs_move_left':
			case 'tabs_move_right':
				if (activeId === null) return;
				this.model.shiftTab(
					activeId,
					(command.name === 'tabs_move_right') === (this.state?.direction !== 'rtl') ? 1 : -1,
				);
				return;
			case 'tabs_slot':
				if (command.slot === LAST_SLOT) this.model.goToLast();
				else if (command.slot !== undefined) this.model.goTo(command.slot);
				return;
			case 'tabs_open': {
				if (command.accountRef === null || command.route === undefined) return;
				const background = command.background === true;
				const outcome = this.model.openTab(command.route, {background, accountRef: command.accountRef});
				if (outcome === 'cap_reached') this.api.reportCapReached();
				return;
			}
			case 'tabs_back':
				this.model.goBack();
				return;
			case 'tabs_forward':
				this.model.goForward();
				return;
			case 'tabs_new_tab_target':
				if (command.target !== undefined) this.model.setNewTabTarget(command.target);
				return;
			case 'tabs_toggle_split':
				if (this.ownsShownTab(command.accountRef)) this.model.toggleSplit();
				return;
			case 'tabs_focus_strip':
				return;
			default:
				this.runSplitCommand(command);
		}
	}

	private runSplitCommand(command: DesktopStripCommand): void {
		const split = this.model.shownSplit;
		if (split === null || !this.ownsShownTab(command.accountRef)) return;
		switch (command.name) {
			case 'tabs_split_focus':
				if (command.side === undefined) return;
				this.model.focusSplitSide(command.side);
				this.lastShownSplit = this.splitKey();
				return;
			case 'tabs_split_ratio':
				if (command.ratio !== undefined) this.model.setSplitRatio(command.ratio);
				return;
			case 'tabs_split_exit':
				this.model.exitSplit();
				return;
			case 'tabs_split_reverse':
				this.model.reverseSplit();
				return;
			case 'tabs_split_main':
				this.model.openSplitRightAsMain();
				return;
			case 'tabs_split_close':
				this.model.close(split.rightId, {evenIfPinned: true});
				return;
		}
	}

	private serialize(withIcons: boolean): string {
		return JSON.stringify({
			version: BLOB_VERSION,
			tabs: this.model.tabs.map((tab) => {
				const cached = this.cached.get(tab.id);
				return {
					...tab,
					cached: cached === undefined ? null : {...cached, iconUrl: withIcons ? cached.iconUrl : null},
				};
			}),
			groups: this.model.groups,
			split: this.model.split,
			activeId: this.model.activeId,
			newTabTarget: this.model.newTabTarget,
			lastActiveByAccount: Object.fromEntries(this.lastActiveByAccount),
			mirrors: Object.fromEntries(
				[...this.signedIn()].map((accountRef) => [accountRef, this.mirrorHashes(accountRef)]),
			),
		});
	}

	private scheduleSave(): void {
		if (this.saveTimer !== null) window.clearTimeout(this.saveTimer);
		this.saveTimer = window.setTimeout(this.saveNow, SAVE_DELAY_MS);
	}

	saveNow(): void {
		if (this.saveTimer !== null) window.clearTimeout(this.saveTimer);
		this.saveTimer = null;
		if (!this.loaded) return;
		const writes: Array<readonly [string, string]> = [];
		for (const accountRef of this.signedIn()) {
			const value = this.mirrorValue(accountRef);
			const pending = this.mirroring.get(accountRef) ?? new Set<string>();
			if (this.mirrored.get(accountRef) === value || pending.has(value)) continue;
			pending.add(value);
			this.mirroring.set(accountRef, pending);
			writes.push([accountRef, value]);
		}
		const blob = this.serialize(true);
		this.api.save(byteLength(blob) <= DESKTOP_STRIP_BLOB_MAX_BYTES ? blob : this.serialize(false));
		for (const [accountRef, value] of writes) {
			void this.api.mirror(accountRef, value).then((written) => this.mirrorDone(accountRef, value, written));
		}
	}

	private mirrorDone(accountRef: string, value: string, written: boolean): void {
		const pending = this.mirroring.get(accountRef);
		if (pending === undefined || !pending.delete(value)) return;
		if (written) this.mirrored.set(accountRef, value);
	}

	private mirrorHashes(accountRef: string): ReadonlyArray<string> {
		const confirmed = this.mirrored.get(accountRef);
		const hashes = [...(this.mirroring.get(accountRef) ?? [])].map(hashText);
		return confirmed === undefined ? hashes : [hashText(confirmed), ...hashes];
	}

	private emptyMirrorValue(accountRef: string): string {
		const id = this.emptyTabIds.get(accountRef) ?? crypto.randomUUID();
		this.emptyTabIds.set(accountRef, id);
		const route = this.account(accountRef)?.lastRoute ?? HOME_ROUTE;
		return JSON.stringify({
			tabs: [{id, accountRef: null, route, back: [], forward: [], pinned: false, groupId: null}],
			groups: [],
			activeId: id,
			newTabTarget: this.model.newTabTarget,
			split: null,
			__mps__: {version: MIRROR_VERSION},
		});
	}

	private mirrorValue(accountRef: string): string {
		const tabs = this.model.accountTabs(accountRef);
		if (tabs.length === 0) return this.emptyMirrorValue(accountRef);
		const active = this.lastActiveByAccount.get(accountRef) ?? null;
		const chosen = new Set<string>();
		const choose = (id: string) => {
			if (chosen.size < DESKTOP_TABS_MAX_LOCATION_TABS) chosen.add(id);
		};
		for (const tab of tabs) if (tab.pinned) choose(tab.id);
		if (active !== null && tabs.some((tab) => tab.id === active)) choose(active);
		for (const tab of tabs) choose(tab.id);
		const kept = tabs.filter((tab) => chosen.has(tab.id));
		const groupIds = new Set(kept.flatMap((tab) => (tab.groupId === null ? [] : [tab.groupId])));
		const split = this.model.split;
		return JSON.stringify({
			tabs: kept.map((tab) => ({...tab, accountRef: null})),
			groups: this.model.groups.filter((group) => groupIds.has(group.id)),
			activeId: active !== null && chosen.has(active) ? active : kept[0].id,
			newTabTarget: this.model.newTabTarget,
			split: split !== null && chosen.has(split.leftId) && chosen.has(split.rightId) ? split : null,
			__mps__: {version: MIRROR_VERSION},
		});
	}

	private tabListsByAccount(): ReadonlyMap<string, string> {
		const newTabTarget = this.model.newTabTarget;
		const atCap = this.model.atCap;
		return new Map(
			[...this.signedIn()].map((accountRef) => [
				accountRef,
				JSON.stringify({
					tabs: this.model.accountTabs(accountRef).map((tab) => ({tabId: tab.id, route: tab.route})),
					newTabTarget,
					atCap,
				}),
			]),
		);
	}

	private publishTabLists(lists: ReadonlyMap<string, string> | null): void {
		if (lists === null) return;
		for (const [accountRef, list] of lists) {
			if (this.tabLists.get(accountRef) === list) continue;
			this.tabLists.set(accountRef, list);
			this.api.setTabList(accountRef, JSON.parse(list));
		}
	}
}
