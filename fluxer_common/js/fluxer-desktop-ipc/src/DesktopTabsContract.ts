// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AccountEngineChannelActivity, AccountEngineMention} from '@fluxer/desktop_ipc/src/AccountEngineContract';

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
	sharedStorageChanged: 'desktop-tabs:shared-storage-changed',
	storageImportCommitted: 'desktop-tabs:storage-import-committed',
} as const);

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

export const DESKTOP_TABS_RAIL_DOCUMENT = 'rail.html';
export const DESKTOP_TABS_PAYLOAD_META_NAME = 'fluxer-desktop-tabs';
export const DESKTOP_TABS_PAYLOAD_META_VALUE = '1';
export const DESKTOP_TABS_MAX_LOCATION_TABS = 9;
export const DESKTOP_TABS_SIGN_IN_ROUTE = '/login';

export const DesktopTabsNotice = Object.freeze({
	ALREADY_SIGNED_IN: 'already_signed_in',
	WRONG_ACCOUNT: 'wrong_account',
	SIGN_OUT: 'sign_out',
	CLOSE_TAB: 'close_tab',
	MENTION_UNAVAILABLE: 'mention_unavailable',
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
}

export type DesktopTabsFeature = keyof DesktopTabsFeatures;

export function isDesktopTabsFeature(value: unknown): value is DesktopTabsFeature {
	return value === 'locationTabs' || value === 'navigationBar' || value === 'railInstanceIcons';
}

export function readDesktopTabsFeatures(value: unknown): DesktopTabsFeatures | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	return {
		locationTabs: record.locationTabs === true,
		navigationBar: record.navigationBar === true,
		railInstanceIcons: record.railInstanceIcons === true,
	};
}

export interface DesktopTabsLayout {
	readonly railVisible: boolean;
	readonly railHidden: boolean;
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
	openAccountRoute: (railId: string, path: string | null) => void;
	ackAccountChannel: (railId: string, channelId: string, messageId: string) => Promise<boolean>;
	onAckChannel: (answer: (ack: DesktopTabsChannelAck) => boolean | Promise<boolean>) => () => void;
	onAccountsChanged: (callback: () => void) => () => void;
	onSharedStorageChanged: (callback: (key: string) => void) => () => void;
	storageImportCommitted: () => void;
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
