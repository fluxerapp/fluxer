// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	AccountEngineChannelActivity,
	AccountEngineMention,
	AccountEngineNotification,
} from '@fluxer/desktop_ipc/src/AccountEngineContract';

export const DESKTOP_TABS_CHANNELS = Object.freeze({
	getMode: 'desktop-tabs:get-mode',
	getEnabledSetting: 'desktop-tabs:get-enabled-setting',
	setEnabled: 'desktop-tabs:set-enabled',
	getFeatures: 'desktop-tabs:get-features',
	setFeature: 'desktop-tabs:set-feature',
	features: 'desktop-tabs:features',
	focusAccount: 'desktop-tabs:focus-account',
	addAccount: 'desktop-tabs:add-account',
	showAccountsMenu: 'desktop-tabs:show-accounts-menu',
	toggleRail: 'desktop-tabs:toggle-rail',
	cancelSignIn: 'desktop-tabs:cancel-sign-in',
	layout: 'desktop-tabs:layout',
	notice: 'desktop-tabs:notice',
	route: 'desktop-tabs:route',
	voiceAcquire: 'desktop-tabs:voice-acquire',
	voiceRelease: 'desktop-tabs:voice-release',
	voiceRevoked: 'desktop-tabs:voice-revoked',
	voiceAck: 'desktop-tabs:voice-ack',
	flush: 'desktop-tabs:flush',
	flushDone: 'desktop-tabs:flush-done',
	tabClosable: 'desktop-tabs:tab-closable',
	uiScale: 'desktop-tabs:ui-scale',
	search: 'desktop-tabs:search',
	searchRequest: 'desktop-tabs:search-request',
	searchAnswer: 'desktop-tabs:search-answer',
	openAccountRoute: 'desktop-tabs:open-account-route',
	ackAccountChannel: 'desktop-tabs:ack-account-channel',
	ackChannel: 'desktop-tabs:ack-channel',
	ackChannelAnswer: 'desktop-tabs:ack-channel-answer',
	accountsChanged: 'desktop-tabs:accounts-changed',
	markAccountRead: 'desktop-tabs:mark-account-read',
	sharedStorageChanged: 'desktop-tabs:shared-storage-changed',
	storageImportCommitted: 'desktop-tabs:storage-import-committed',
	showTab: 'desktop-tabs:show-tab',
	tabShown: 'desktop-tabs:tab-shown',
	tabRoute: 'desktop-tabs:tab-route',
	tabDescriptors: 'desktop-tabs:tab-descriptors',
	tabCommand: 'desktop-tabs:tab-command',
	tabList: 'desktop-tabs:tab-list',
	quickSwitcher: 'desktop-tabs:quick-switcher',
	splitDrop: 'desktop-tabs:split-drop',
	otherAccountNotification: 'desktop-tabs:other-account-notification',
} as const);

export interface DesktopTabsOtherAccountNotification {
	readonly notification: AccountEngineNotification;
	readonly account: {
		readonly isValid: boolean;
		readonly presenceIntent: unknown;
		readonly displayName: string;
		readonly host: string | null;
		readonly mediaEndpoint: string | null;
	};
	readonly storedNotification: string | null;
	readonly storedSyncedPreferences: string | null;
}

export const DESKTOP_TABS_SEARCH_LIMITS = Object.freeze({
	queryMaxLength: 100,
	channelLimitMax: 20,
	directoryChannelMax: 2000,
	guildLimitMax: 10,
	directoryGuildMax: 500,
	mentionLimitMax: 10,
	textMaxLength: 200,
	snippetMaxLength: 400,
	mentionedNamesMax: 20,
	recipientsMax: 10,
	answerTimeoutMs: 500,
	scoreMax: 1000,
});

export const DESKTOP_RAIL_CHANNELS = Object.freeze({
	state: 'desktop-rail:state',
	ready: 'desktop-rail:ready',
	focus: 'desktop-rail:focus',
	add: 'desktop-rail:add',
	menu: 'desktop-rail:menu',
	reorder: 'desktop-rail:reorder',
	overlay: 'desktop-rail:overlay',
	keyboardFocus: 'desktop-rail:keyboard-focus',
} as const);

export const DESKTOP_RAIL_OVERLAY_MAX_WIDTH = 320;

export const DESKTOP_STRIP_CHANNELS = Object.freeze({
	state: 'desktop-strip:state',
	ready: 'desktop-strip:ready',
	show: 'desktop-strip:show',
	accountFocused: 'desktop-strip:account-focused',
	front: 'desktop-strip:front',
	accountAdded: 'desktop-strip:account-added',
	accountRemoved: 'desktop-strip:account-removed',
	descriptors: 'desktop-strip:descriptors',
	tabRoute: 'desktop-strip:tab-route',
	tabShown: 'desktop-strip:tab-shown',
	command: 'desktop-strip:command',
	keyboardFocus: 'desktop-strip:keyboard-focus',
	returnFocus: 'desktop-strip:return-focus',
	overlay: 'desktop-strip:overlay',
	overlayDismissed: 'desktop-strip:overlay-dismissed',
	overlayShown: 'desktop-strip:overlay-shown',
	load: 'desktop-strip:load',
	save: 'desktop-strip:save',
	readLegacy: 'desktop-strip:read-legacy',
	mirror: 'desktop-strip:mirror',
	closable: 'desktop-strip:closable',
	windowControl: 'desktop-strip:window-control',
	focusAccount: 'desktop-strip:focus-account',
	addAccount: 'desktop-strip:add-account',
	cancelSignIn: 'desktop-strip:cancel-sign-in',
	downloads: 'desktop-strip:downloads',
	downloadAction: 'desktop-strip:download-action',
	flush: 'desktop-strip:flush',
	flushDone: 'desktop-strip:flush-done',
	tabList: 'desktop-strip:tab-list',
	quickSwitcher: 'desktop-strip:quick-switcher',
	loadFailed: 'desktop-strip:load-failed',
	capReached: 'desktop-strip:cap-reached',
	splitDrop: 'desktop-strip:split-drop',
} as const);

export const DESKTOP_OVERLAY_CHANNELS = Object.freeze({
	menu: 'desktop-overlay:menu',
	ready: 'desktop-overlay:ready',
	shown: 'desktop-overlay:shown',
	select: 'desktop-overlay:select',
	dismiss: 'desktop-overlay:dismiss',
	cleared: 'desktop-overlay:cleared',
} as const);

export const DESKTOP_TABS_RAIL_DOCUMENT = 'rail.html';
export const DESKTOP_TABS_STRIP_DOCUMENT = 'strip.html';
export const DESKTOP_SHELL_OVERLAY_DOCUMENT = 'overlay.html';
export const DESKTOP_TABS_PAYLOAD_META_NAME = 'fluxer-desktop-tabs';
export const DESKTOP_TABS_PAYLOAD_META_VALUE = '1';
export const DESKTOP_GLOBAL_TABS_PAYLOAD_META_NAME = 'fluxer-desktop-global-tabs';
export const DESKTOP_GLOBAL_TABS_PAYLOAD_META_VALUE = '1';
export const DESKTOP_TABS_MAX_LOCATION_TABS = 9;
export const DESKTOP_TABS_MAX_GLOBAL_TABS = 30;
export const DESKTOP_TABS_LOCATION_TABS_STORAGE_KEY = 'DesktopLocationTabs';
export const DESKTOP_TABS_SIGN_IN_ROUTE = '/login';

export const DesktopTabsNotice = Object.freeze({
	ALREADY_SIGNED_IN: 'already_signed_in',
	WRONG_ACCOUNT: 'wrong_account',
	SIGN_OUT: 'sign_out',
	CLOSE_TAB: 'close_tab',
	MENTION_UNAVAILABLE: 'mention_unavailable',
	CAP_REACHED: 'cap_reached',
} as const);

export type DesktopTabsNotice = (typeof DesktopTabsNotice)[keyof typeof DesktopTabsNotice];

const DESKTOP_TABS_NOTICES: ReadonlySet<string> = new Set(Object.values(DesktopTabsNotice));

export function isDesktopTabsNotice(value: unknown): value is DesktopTabsNotice {
	return typeof value === 'string' && DESKTOP_TABS_NOTICES.has(value);
}

export type DesktopTabsBindingState = 'bound' | 'pending';

export const DesktopTabsRefusal = Object.freeze({
	STORE_UNAVAILABLE: 'store_unavailable',
	IMPORT_PENDING: 'import_pending',
	HARVEST_PENDING: 'harvest_pending',
	RENDERER_UNSUPPORTED: 'renderer_unsupported',
	START_FAILED: 'start_failed',
} as const);

export type DesktopTabsRefusal = (typeof DesktopTabsRefusal)[keyof typeof DesktopTabsRefusal];

const DESKTOP_TABS_REFUSALS: ReadonlySet<string> = new Set(Object.values(DesktopTabsRefusal));

export function isDesktopTabsRefusal(value: unknown): value is DesktopTabsRefusal {
	return typeof value === 'string' && DESKTOP_TABS_REFUSALS.has(value);
}

export type DesktopTabsMode =
	| {readonly enabled: false; readonly refusal: DesktopTabsRefusal | null}
	| {
			readonly enabled: true;
			readonly binding: {readonly state: DesktopTabsBindingState; readonly instanceKey: string | null};
			readonly railVisible: boolean;
			readonly railHidden: boolean;
			readonly globalStrip?: boolean;
	  };

export type DesktopTabsFocusTarget =
	| {readonly slot: number}
	| {readonly direction: 'next' | 'prev' | 'recent'}
	| {readonly mention: 'next'}
	| {readonly rail: true};

export interface DesktopTabsFeatures {
	readonly locationTabs: boolean;
	readonly navigationBar: boolean;
	readonly railInstanceIcons?: boolean;
	readonly globalTabs?: boolean;
	readonly tabGuildIcons?: boolean;
}

export type DesktopTabsFeature = keyof DesktopTabsFeatures;

export function isDesktopTabsFeature(value: unknown): value is DesktopTabsFeature {
	return (
		value === 'locationTabs' ||
		value === 'navigationBar' ||
		value === 'railInstanceIcons' ||
		value === 'globalTabs' ||
		value === 'tabGuildIcons'
	);
}

export function readDesktopTabsFeatures(value: unknown): DesktopTabsFeatures | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	return {
		locationTabs: record.locationTabs === true,
		navigationBar: record.navigationBar === true,
		railInstanceIcons: record.railInstanceIcons === true,
		...(typeof record.globalTabs === 'boolean' ? {globalTabs: record.globalTabs} : {}),
		...(typeof record.tabGuildIcons === 'boolean' ? {tabGuildIcons: record.tabGuildIcons} : {}),
	};
}

export interface DesktopTabsLayout {
	readonly railVisible: boolean;
	readonly railHidden: boolean;
	readonly globalStrip?: boolean;
}

export interface DesktopTabsRoute {
	readonly path: string;
}

export type DesktopTabsVoiceAcquireResult =
	| {readonly granted: true; readonly gen: number; readonly since: number}
	| {readonly granted: false};

export interface DesktopTabsVoiceAcquireRequest {
	readonly channel: string;
}

export interface DesktopTabsMentionTypes {
	readonly includeEveryone: boolean;
	readonly includeRoles: boolean;
}

export interface DesktopTabsSearchRequest {
	readonly query: string;
	readonly channelLimit: number;
	readonly mentionLimit: number;
	readonly mentionTypes: DesktopTabsMentionTypes;
}

export interface DesktopTabsAnswerRequest extends DesktopTabsSearchRequest {
	readonly directory: boolean;
}

export interface DesktopTabsChannelMatch extends AccountEngineChannelActivity {
	readonly score: number;
}

export interface DesktopTabsGuildMatch {
	readonly guildId: string;
	readonly name: string;
	readonly score: number;
}

export interface DesktopTabsSearchAnswer {
	readonly ready: boolean;
	readonly channels: ReadonlyArray<DesktopTabsChannelMatch>;
	readonly totalChannelCount: number;
	readonly guilds: ReadonlyArray<DesktopTabsGuildMatch>;
	readonly mentions: ReadonlyArray<AccountEngineMention>;
	readonly mentionsPending: boolean;
	readonly mentionsFailed: boolean;
	readonly mentionsPartial: boolean;
}

export interface DesktopTabsChannelAck {
	readonly channelId: string;
	readonly messageId: string;
}

export interface DesktopTabsSearchAccount {
	readonly railId: string;
	readonly displayName: string;
	readonly username: string;
	readonly host: string;
	readonly selfHosted: boolean;
	readonly sameInstance: boolean;
	readonly avatarDataUrl: string | null;
	readonly mentions: number;
	readonly unread: boolean;
	readonly lastFocusedAt: number;
	readonly answer: DesktopTabsSearchAnswer | null;
}

export interface DesktopTabsSplitPair {
	readonly rightTabId: string;
	readonly rightRoute: string;
	readonly ratio: number;
	readonly focus: 'left' | 'right';
}

export interface DesktopTabsShowTab {
	readonly tabId: string;
	readonly route: string;
	readonly split: DesktopTabsSplitPair | null;
	readonly adopt?: boolean;
}

export type DesktopTabsRouteCause = 'expected' | 'pop' | 'push';

export interface DesktopTabsTabRoute {
	readonly tabId: string;
	readonly path: string;
	readonly cause: DesktopTabsRouteCause;
}

export interface DesktopTabDescriptor {
	readonly tabId: string;
	readonly label: string;
	readonly iconKind: string;
	readonly iconUrl: string | null;
	readonly iconName?: string;
	readonly badgeKind?: string;
	readonly mentions: number;
	readonly unread: boolean;
	readonly voiceSince: number | null;
	readonly conversation: boolean;
}

export interface DesktopTabsSplitArea {
	readonly left: number;
	readonly top: number;
	readonly right: number;
	readonly bottom: number;
}

export interface DesktopTabDescriptorBatch {
	readonly tabs: ReadonlyArray<DesktopTabDescriptor>;
	readonly offline: boolean;
	readonly splitArea?: DesktopTabsSplitArea | null;
}

export const DESKTOP_TAB_COMMANDS = Object.freeze([
	'tabs_new',
	'tabs_close',
	'tabs_next',
	'tabs_prev',
	'tabs_toggle_pin',
	'tabs_move_left',
	'tabs_move_right',
	'tabs_toggle_split',
	'tabs_focus_strip',
	'tabs_slot',
	'tabs_open',
	'tabs_back',
	'tabs_forward',
	'tabs_new_tab_target',
	'tabs_split_focus',
	'tabs_split_ratio',
	'tabs_split_exit',
	'tabs_split_reverse',
	'tabs_split_main',
	'tabs_split_close',
] as const);

export type DesktopTabCommandName = (typeof DESKTOP_TAB_COMMANDS)[number];

export const DESKTOP_TABS_NEW_TAB_TARGETS = Object.freeze(['quick_switcher', 'home', 'duplicate'] as const);

export type DesktopTabsNewTabTarget = (typeof DESKTOP_TABS_NEW_TAB_TARGETS)[number];

export function isDesktopTabsNewTabTarget(value: unknown): value is DesktopTabsNewTabTarget {
	return DESKTOP_TABS_NEW_TAB_TARGETS.includes(value as DesktopTabsNewTabTarget);
}

export interface DesktopTabCommand {
	readonly name: DesktopTabCommandName;
	readonly slot?: number;
	readonly route?: string;
	readonly background?: boolean;
	readonly target?: DesktopTabsNewTabTarget;
	readonly side?: DesktopTabsSplitPair['focus'];
	readonly ratio?: number;
}

export interface DesktopStripCommand extends DesktopTabCommand {
	readonly accountRef: string | null;
}

export interface DesktopTabsTabListEntry {
	readonly tabId: string;
	readonly route: string;
}

export interface DesktopTabsTabList {
	readonly tabs: ReadonlyArray<DesktopTabsTabListEntry>;
	readonly newTabTarget: DesktopTabsNewTabTarget;
	readonly atCap?: boolean;
}

export const DESKTOP_TAB_DESCRIPTOR_LIMITS = Object.freeze({
	tabsMax: 64,
	idMaxLength: 64,
	routeMaxLength: 2048,
	labelMaxLength: 200,
	iconKindMaxLength: 32,
	iconUrlMaxLength: 24 * 1024,
});

export const DESKTOP_STRIP_BLOB_MAX_BYTES = 256 * 1024;
export const DESKTOP_STRIP_MIRROR_MAX_BYTES = 64 * 1024;

export interface DesktopTabsAPI {
	getMode: () => DesktopTabsMode;
	getEnabledSetting: () => boolean;
	setEnabled: (enabled: boolean) => Promise<boolean>;
	getFeatures?: () => DesktopTabsFeatures;
	setFeature?: (feature: DesktopTabsFeature, enabled: boolean) => Promise<void>;
	onFeatures?: (callback: (features: DesktopTabsFeatures) => void) => () => void;
	focusAccount: (target: DesktopTabsFocusTarget) => void;
	addAccount: () => void;
	showAccountsMenu: () => void;
	toggleRail: () => void;
	cancelSignIn: () => void;
	onLayout: (callback: (layout: DesktopTabsLayout) => void) => () => void;
	onNotice: (callback: (notice: DesktopTabsNotice) => void) => () => void;
	onRoute: (callback: (route: DesktopTabsRoute) => void) => () => void;
	onFlush: (callback: () => Promise<void> | void) => () => void;
	reportTabClosable: (closable: boolean) => void;
	reportUiScale?: (scale: number) => void;
	search: (request: DesktopTabsSearchRequest) => Promise<ReadonlyArray<DesktopTabsSearchAccount>>;
	onSearch: (
		answer: (request: DesktopTabsAnswerRequest) => DesktopTabsSearchAnswer | Promise<DesktopTabsSearchAnswer>,
	) => () => void;
	openAccountRoute: (railId: string, path: string | null, newTab?: boolean) => void;
	ackAccountChannel: (railId: string, channelId: string, messageId: string) => Promise<boolean>;
	onAckChannel: (answer: (ack: DesktopTabsChannelAck) => boolean | Promise<boolean>) => () => void;
	onAccountsChanged: (callback: () => void) => () => void;
	onMarkAccountRead?: (callback: () => void) => () => void;
	onSharedStorageChanged: (callback: (key: string) => void) => () => void;
	storageImportCommitted: () => void;
	onShowTab?: (callback: (show: DesktopTabsShowTab) => void) => () => void;
	reportTabShown?: (tabId: string, path: string) => void;
	reportTabRoute?: (route: DesktopTabsTabRoute) => void;
	reportTabDescriptors?: (batch: DesktopTabDescriptorBatch) => void;
	sendTabCommand?: (command: DesktopTabCommand) => void;
	onTabList?: (callback: (list: DesktopTabsTabList) => void) => () => void;
	onQuickSwitcher?: (callback: () => void) => () => void;
	onSplitDrop?: (callback: (side: DesktopTabsSplitPair['focus'] | null) => void) => () => void;
	onOtherAccountNotification?: (callback: (notification: DesktopTabsOtherAccountNotification) => void) => () => void;
	voice: {
		acquire: (request: DesktopTabsVoiceAcquireRequest) => Promise<DesktopTabsVoiceAcquireResult>;
		release: (gen: number) => void;
		onRevoked: (callback: (gen: number) => void) => () => void;
		ack: (gen: number) => void;
	};
}

export const DesktopRailEntryState = Object.freeze({
	PENDING: 'pending',
	LOADING: 'loading',
	READY: 'ready',
	UNLOADED: 'unloaded',
	CRASHED: 'crashed',
} as const);

export type DesktopRailEntryState = (typeof DesktopRailEntryState)[keyof typeof DesktopRailEntryState];

export interface DesktopRailEntry {
	readonly railId: string;
	readonly displayName: string;
	readonly username: string;
	readonly host: string;
	readonly selfHosted: boolean;
	readonly groupKey: string;
	readonly avatarDataUrl: string | null;
	readonly instanceIconDataUrl: string | null;
	readonly unread: boolean;
	readonly mentions: number;
	readonly voiceSince: number | null;
	readonly state: DesktopRailEntryState;
	readonly selected: boolean;
}

export interface DesktopRailLabels {
	readonly addAccount: string;
	readonly signIn: string;
	readonly notLoaded: string;
	readonly inCallFor: string;
	readonly accessibleName: string;
	readonly usernameOnHost: string;
	readonly accounts: string;
	readonly mentions: string;
	readonly unread: string;
	readonly inCall: string;
	readonly crashed: string;
}

export interface DesktopRailState {
	readonly entries: ReadonlyArray<DesktopRailEntry>;
	readonly theme: string;
	readonly direction: 'ltr' | 'rtl';
	readonly instanceIcons: boolean;
	readonly labels: DesktopRailLabels;
}

export interface DesktopRailAPI {
	onState: (callback: (state: DesktopRailState) => void) => () => void;
	onKeyboardFocus: (callback: () => void) => () => void;
	focus: (railId: string) => void;
	add: () => void;
	menu: (railId: string, anchorY: number | null) => void;
	reorder: (railId: string, toIndex: number) => void;
	setOverlayWidth: (width: number) => void;
}

export interface DesktopStripAccount {
	readonly accountRef: string | null;
	readonly railId: string;
	readonly displayName: string;
	readonly username: string;
	readonly host: string;
	readonly selfHosted: boolean;
	readonly avatarDataUrl: string | null;
	readonly instanceIconDataUrl: string | null;
	readonly unread: boolean;
	readonly mentions: number;
	readonly voiceSince: number | null;
	readonly state: DesktopRailEntryState;
	readonly selected: boolean;
	readonly lastRoute: string | null;
}

export interface DesktopStripLabels {
	readonly usernameOnHost: string;
	readonly signIn: string;
	readonly addAccount: string;
	readonly windowMinimize: string;
	readonly windowMaximize: string;
	readonly windowRestore: string;
	readonly windowClose: string;
}

export interface DesktopStripState {
	readonly accounts: ReadonlyArray<DesktopStripAccount>;
	readonly theme: string;
	readonly direction: 'ltr' | 'rtl';
	readonly locale: string;
	readonly platform: 'darwin' | 'win32' | 'linux';
	readonly windowControls: boolean;
	readonly maximized: boolean;
	readonly railVisible: boolean;
	readonly uiScale: number;
	readonly instanceIcons: boolean;
	readonly navigationBar: boolean;
	readonly labels: DesktopStripLabels;
}

export interface DesktopStripAccountFocus {
	readonly accountRef: string;
	readonly focus: number;
}

export interface DesktopStripShowRequest extends DesktopTabsShowTab {
	readonly accountRef: string;
	readonly focus: number;
}

export interface DesktopStripFront {
	readonly accountRef: string | null;
	readonly tabId: string | null;
	readonly focus: number;
	readonly adopt?: boolean;
}

export interface DesktopStripDescriptors extends DesktopTabDescriptorBatch {
	readonly accountRef: string;
}

export interface DesktopStripTabRoute extends DesktopTabsTabRoute {
	readonly accountRef: string;
}

export interface DesktopStripTabShown {
	readonly accountRef: string;
	readonly tabId: string;
	readonly path: string;
}

export interface DesktopStripLegacySet {
	readonly accountRef: string;
	readonly value: string | null;
	readonly readFailed: boolean;
	readonly lastRoute: string | null;
}

export type DesktopStripLoadResult =
	| {readonly status: 'found'; readonly blob: string}
	| {readonly status: 'missing'}
	| {readonly status: 'failed'};

export interface DesktopStripLegacy {
	readonly sets: ReadonlyArray<DesktopStripLegacySet>;
	readonly lastFocused: string | null;
}

export type DesktopStripWindowControl = 'minimize' | 'maximize' | 'close';

export interface DesktopStripDownload {
	readonly id: string;
	readonly fileName: string;
	readonly state: 'started' | 'progressing' | 'completed' | 'failed' | 'canceled';
	readonly receivedBytes: number;
	readonly totalBytes: number | null;
	readonly fileExists: boolean;
}

export type DesktopStripDownloadAction = 'cancel' | 'open' | 'reveal' | 'dismiss' | 'clear';

export interface DesktopStripAPI {
	onState: (callback: (state: DesktopStripState) => void) => () => void;
	onAccountFocused: (callback: (focus: DesktopStripAccountFocus) => void) => () => void;
	onFront: (callback: (front: DesktopStripFront) => void) => () => void;
	onAccountAdded: (callback: (accountRef: string) => void) => () => void;
	onAccountRemoved: (callback: (accountRef: string) => void) => () => void;
	onDescriptors: (callback: (descriptors: DesktopStripDescriptors) => void) => () => void;
	onTabRoute: (callback: (route: DesktopStripTabRoute) => void) => () => void;
	onTabShown: (callback: (shown: DesktopStripTabShown) => void) => () => void;
	onCommand: (callback: (command: DesktopStripCommand) => void) => () => void;
	onKeyboardFocus: (callback: () => void) => () => void;
	onOverlayDismissed: (callback: () => void) => () => void;
	onDownloads: (callback: (downloads: ReadonlyArray<DesktopStripDownload>) => void) => () => void;
	onFlush: (callback: () => Promise<void> | void) => () => void;
	show: (request: DesktopStripShowRequest) => void;
	returnFocus: () => void;
	setOverlayHeight: (height: number) => void;
	confirmOverlayHeight: (height: number) => void;
	load: () => Promise<DesktopStripLoadResult>;
	save: (blob: string) => void;
	readLegacy: () => Promise<DesktopStripLegacy>;
	mirror: (accountRef: string, value: string) => Promise<boolean>;
	reportClosable: (closable: boolean) => void;
	windowControl: (control: DesktopStripWindowControl) => void;
	focusAccount: (railId: string) => void;
	addAccount: () => void;
	cancelSignIn: () => void;
	downloadAction: (action: DesktopStripDownloadAction, id: string | null) => void;
	setTabList: (accountRef: string, list: DesktopTabsTabList) => void;
	openQuickSwitcher: (accountRef: string) => void;
	showSplitDrop?: (accountRef: string, side: DesktopTabsSplitPair['focus'] | null) => void;
	reportLoadFailed: () => void;
	reportCapReached: () => void;
}

export interface DesktopOverlayMenuItem {
	readonly id: string;
	readonly label: string;
	readonly enabled: boolean;
	readonly danger: boolean;
}

export type DesktopOverlayMenuEntry = DesktopOverlayMenuItem | {readonly separator: true};

export interface DesktopOverlayMenu {
	readonly menuId: number;
	readonly x: number;
	readonly y: number;
	readonly align: 'pointer' | 'side';
	readonly theme: string;
	readonly direction: 'ltr' | 'rtl';
	readonly label: string;
	readonly entries: ReadonlyArray<DesktopOverlayMenuEntry>;
}

export interface DesktopOverlayAPI {
	onMenu: (callback: (menu: DesktopOverlayMenu | null) => void) => () => void;
	shown: (menuId: number) => void;
	select: (menuId: number, itemId: string) => void;
	dismiss: (menuId: number) => void;
	cleared: () => void;
}
