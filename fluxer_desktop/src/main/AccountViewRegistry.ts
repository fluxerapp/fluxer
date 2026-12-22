// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomBytes} from 'node:crypto';
import {isolateBidiText} from '@electron/common/BidiIsolation';
import {
	DESKTOP_APP_LANDING_URL,
	DESKTOP_APP_URL,
	DESKTOP_FIRST_CONTENT_PAINTED_CHANNEL,
} from '@electron/common/Constants';
import {
	getPrebootTheme,
	getTabsFeaturesSetting,
	getTabsRailHiddenSetting,
	setPrebootTheme,
	setTabsRailHiddenSetting,
} from '@electron/common/DesktopConfig';
import {createChildLogger} from '@electron/common/Logger';
import type {TrayRuntimeStatePayload} from '@electron/common/Types';
import {
	type AccountLabel,
	accountKeyInstance,
	accountRecordMatchesPlan,
	deletePartitionDirectories,
	fetchAvatarDataUrl,
	fetchInstanceIconDataUrl,
	findOrphanPartitions,
	isAccountPartition,
	newAccountPartition,
	newPendingPartition,
	readAccountLabel,
	readAccountToken,
	revokeAccountToken,
	verifyAccountToken,
	wipeAccountSession,
} from '@electron/main/AccountBinding';
import {
	getAccountEngineSummaries,
	holdAccountEngineShellAccounts,
	notifyAccountEngineAccountsChanged,
	onAccountEngineSummaries,
} from '@electron/main/AccountEngineHost';
import {attachAccountEngineShell} from '@electron/main/AccountEngineIpc';
import {AccountRail} from '@electron/main/AccountRail';
import {AccountViewFrame} from '@electron/main/AccountViewFrame';
import {forgetAccountSession, installAccountSession} from '@electron/main/AccountViewSession';
import {clearBootStateForAccount, requestBootStateFlush} from '@electron/main/BootState';
import type {DesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {
	configureDesktopBadge,
	desktopBadgeCountsFor,
	forgetDesktopBadgeViewReport,
	recomputeDesktopBadge,
} from '@electron/main/DesktopBadge';
import {recordDesktopLastRoute} from '@electron/main/DesktopLastRoute';
import {releaseRuntimeConfigScope} from '@electron/main/DesktopRuntimeConfigIpc';
import {
	askViewToAck,
	clearStoredSearchDirectories,
	type DesktopTabsSearchTarget,
	SearchDirectories,
	searchOtherAccounts,
	wasShownTo,
} from '@electron/main/DesktopTabsSearch';
import {handBackPrivateSettings} from '@electron/main/DesktopTabsStorageBroker';
import {isVoiceTrayStateKey, updateTrayRuntimeState} from '@electron/main/DesktopTray';
import {drainPendingDisplayMediaRequestsFor, registerDisplayMediaRequestHandler} from '@electron/main/DisplayMedia';
import {stopGlobalShortcutCaptureFor} from '@electron/main/GlobalShortcutsIpc';
import {setDirectMessagesAvailable} from '@electron/main/JumpList';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import {t} from '@electron/main/MainI18n';
import {stopNativeAudioCaptureFor} from '@electron/main/NativeAudio';
import {allowOtherAccountNotification, closeNotificationsForScope} from '@electron/main/NotificationsIpc';
import {releaseAllStreamingPriorityHeldBy, setCallHolderBackgroundThrottling} from '@electron/main/StreamingPriority';
import {readTabCommand, readTabDescriptorBatch, readTabRoute, readTabShown, TabStrip} from '@electron/main/TabStrip';
import {resolveGlobalStrip, resolveShellOverlay} from '@electron/main/TabsMode';
import {installTabsViewLookup, type TabsViewBinding, type TabsViewLookup} from '@electron/main/TabsViewLookup';
import {
	listTrackedDownloads,
	onTrackedDownloadsChanged,
	runTrackedDownloadAction,
} from '@electron/main/TrackedDownloads';
import {relaunchAndExit} from '@electron/main/Troubleshooting';
import {VoiceLease} from '@electron/main/VoiceLease';
import {
	attachAppContentsHandlers,
	closePopoutsOwnedBy,
	getAppViewBackgroundColor,
	getAppViewWebPreferences,
	hasPopoutsOwnedBy,
	setTabsFrame,
} from '@electron/main/Window';
import type {DesktopAccountRecord} from '@fluxer/desktop_ipc/src/AccountContract';
import type {AccountEngineNotification} from '@fluxer/desktop_ipc/src/AccountEngineContract';
import {
	DESKTOP_STRIP_CHANNELS,
	DESKTOP_TABS_CHANNELS,
	DESKTOP_TABS_LOCATION_TABS_STORAGE_KEY,
	type DesktopRailEntry,
	type DesktopRailEntryState,
	type DesktopStripAccount,
	type DesktopStripCommand,
	type DesktopStripFront,
	type DesktopStripLegacy,
	type DesktopStripLoadResult,
	type DesktopStripShowRequest,
	type DesktopTabsChannelAck,
	type DesktopTabsFeatures,
	type DesktopTabsFocusTarget,
	type DesktopTabsLayout,
	DesktopTabsNotice,
	type DesktopTabsOtherAccountNotification,
	type DesktopTabsSearchAccount,
	type DesktopTabsShowTab,
	type DesktopTabsSplitPair,
	type DesktopTabsTabList,
	type DesktopTabsVoiceAcquireResult,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {
	ACTIVE_ACCOUNT_STORAGE_KEY,
	GATEWAY_PREBOOT_SESSION_PRESENT,
	GATEWAY_PREBOOT_SESSION_STORAGE_KEY,
	GLOBAL_STORAGE_SCOPE,
	SHELL_TABS_STORAGE_SCOPE,
	shellTabsPrivateGlobalScope,
} from '@fluxer/desktop_ipc/src/StorageContract';
import {isOfficialInstanceHost} from '@fluxer/instance_bootstrap/src/OfficialInstance';
import {app, type BrowserWindow, dialog, ipcMain, session, WebContentsView} from 'electron';

const log = createChildLogger('AccountViewRegistry');

const NOTIFICATION_STORAGE_KEY = 'Notification';
const SYNCED_PREFERENCES_STORAGE_KEY = 'UserSettings:syncedPreferencesLocal';
const SHELL_TABS_STATE_KEY = 'state';
const SHELL_TABS_STRIP_KEY = 'strip';
const STRIP_SHOW_WAIT_MS = 1000;
const ACCOUNT_REF_LENGTH = 32;
const SHELL_TABS_HANDED_BACK_KEY = 'handedBack';
const SHELL_TABS_HANDED_BACK_VALUE = '1';
const SHELL_TABS_STATE_VERSION = 1;
const DIRECTORY_CAPTURE_INTERVAL_MS = 10 * 60_000;
const CRASH_WINDOW_MS = 60_000;
const CRASH_AUTO_RELOAD_LIMIT = 3;
const FLUSH_TIMEOUT_MS = 2000;
const ABORTED_LOAD_ERROR_CODE = -3;
const BOOT_STATE_FLUSH_TIMEOUT_MS = 1500;
const SIGN_IN_TIMEOUT_MS = 20_000;
const SIGN_OUT_TIMEOUT_MS = 15_000;
const LOGIN_URL = `${DESKTOP_APP_URL}login`;
const OFFICIAL_GROUP_KEY = 'official';
const PENDING_GROUP_KEY = 'pending';
const SESSION_TOKEN_STORAGE_KEY = 'token';
const SESSION_USER_ID_STORAGE_KEY = 'userId';
const PREBOOT_THEME_PATTERN = /^[a-z0-9][a-z0-9_-]{0,63}$/u;
const UNREPORTED_TRAY_STATE: Partial<TrayRuntimeStatePayload> = Object.freeze({
	presenceStatus: null,
	hidePersonalInformation: true,
	customCssOff: null,
});

type EntryPhase = 'unloaded' | 'loading' | 'ready' | 'crashed';

interface AccountEntry {
	readonly viewId: string;
	readonly kind: 'pending' | 'bound';
	readonly accountKey: string | null;
	readonly partition: string;
	phase: EntryPhase;
	unloading: boolean;
	generation: number;
	view: WebContentsView | null;
	lastFocusedAt: number;
	crashTimes: Array<number>;
	readonly pendingScopes: Set<string>;
	readonly globalOverlay: Map<string, string>;
	label: AccountLabel | null;
	labelReads: number;
	avatarDataUrl: string | null;
	avatarFetch: AbortController | null;
	signIn: AbortController | null;
	signInInstanceKey: string | null;
	signOutTimer: NodeJS.Timeout | null;
	switchPrompt: boolean;
	deferredDeliveries: Array<DeferredDelivery>;
	stripShowWait: NodeJS.Timeout | null;
	shownTabId: string | null;
	stripTabList: DesktopTabsTabList | null;
	theme: string | null;
	uiScale: number;
	lastRoute: string | null;
	tabClosable: boolean;
	trayState: Partial<TrayRuntimeStatePayload>;
	directMessagesAvailable: boolean | null;
	signingOut: boolean;
	removed: boolean;
	directoryCapturedAt: number;
}

interface ShellTabsState {
	readonly version: number;
	readonly railOrder: ReadonlyArray<string>;
	readonly partitionMap: Readonly<Record<string, string>>;
	readonly lastFocused: string | null;
	readonly tombstones: ReadonlyArray<string>;
}

export type SignInOutcome = 'bound' | 'duplicate' | 'failed';

function sameAccountLabel(a: AccountLabel, b: AccountLabel): boolean {
	return a.displayName === b.displayName && a.username === b.username && a.avatar === b.avatar;
}

function newViewId(): string {
	return randomBytes(12).toString('hex');
}

function accountRefFor(accountKey: string): string {
	return createHash('sha256').update(accountKey).digest('hex').slice(0, ACCOUNT_REF_LENGTH);
}

interface DeferredDelivery {
	readonly route: string | null;
	readonly show: boolean;
	readonly deliver: (contents: Electron.WebContents) => void;
}

interface FocusOptions {
	readonly fromStrip?: boolean;
	readonly painted?: Promise<void> | null;
}

function readEngineNotification(event: unknown): AccountEngineNotification | null {
	if (typeof event !== 'object' || event === null) return null;
	const {type, notification} = event as {readonly type?: unknown; readonly notification?: unknown};
	if (type !== 'notification' || typeof notification !== 'object' || notification === null) return null;
	const accountKey = (notification as {readonly accountKey?: unknown}).accountKey;
	const message = (notification as {readonly message?: unknown}).message;
	if (typeof accountKey !== 'string' || typeof message !== 'object' || message === null) return null;
	return notification as AccountEngineNotification;
}

function readShellTabsState(raw: string | null): ShellTabsState {
	const empty: ShellTabsState = {
		version: SHELL_TABS_STATE_VERSION,
		railOrder: [],
		partitionMap: {},
		lastFocused: null,
		tombstones: [],
	};
	if (raw === null) return empty;
	let parsed: unknown;
	try {
		parsed = JSON.parse(raw);
	} catch {
		log.warn('The stored tabs state is unreadable, starting from an empty state');
		return empty;
	}
	if (typeof parsed !== 'object' || parsed === null) return empty;
	const value = parsed as Record<string, unknown>;
	if (value.version !== SHELL_TABS_STATE_VERSION) return empty;
	const railOrder = Array.isArray(value.railOrder)
		? value.railOrder.filter((key): key is string => typeof key === 'string')
		: [];
	const partitionMap: Record<string, string> = {};
	if (typeof value.partitionMap === 'object' && value.partitionMap !== null) {
		for (const [key, partition] of Object.entries(value.partitionMap)) {
			if (isAccountPartition(partition)) partitionMap[key] = partition;
		}
	}
	const tombstones = Array.isArray(value.tombstones) ? value.tombstones.filter(isAccountPartition) : [];
	const lastFocused = typeof value.lastFocused === 'string' ? value.lastFocused : null;
	return {version: SHELL_TABS_STATE_VERSION, railOrder, partitionMap, lastFocused, tombstones};
}

function switcherPositionOf(account: DesktopAccountRecord): number | null {
	const position = (account.record as {switcherPosition?: unknown}).switcherPosition;
	return typeof position === 'number' && Number.isSafeInteger(position) ? position : null;
}

function switcherOrder(accounts: ReadonlyArray<DesktopAccountRecord>): Array<string> {
	return accounts
		.map((account, index) => ({accountKey: account.storageKey, position: switcherPositionOf(account), index}))
		.sort((left, right) => {
			if (left.position !== null && right.position !== null && left.position !== right.position) {
				return left.position - right.position;
			}
			if (left.position !== null && right.position === null) return -1;
			if (left.position === null && right.position !== null) return 1;
			return left.index - right.index;
		})
		.map((account) => account.accountKey);
}

const HANDBACK_STORAGE_KEYS = Object.freeze([
	ACTIVE_ACCOUNT_STORAGE_KEY,
	SESSION_TOKEN_STORAGE_KEY,
	SESSION_USER_ID_STORAGE_KEY,
	GATEWAY_PREBOOT_SESSION_STORAGE_KEY,
]);

async function firstSignedInAccountKey(
	storage: DesktopAppStorage,
	candidates: ReadonlyArray<string>,
): Promise<string | null> {
	for (const accountKey of new Set(candidates)) {
		const account = await storage.getAccount(accountKey);
		if (account === null || account.record.isValid === false) continue;
		if (readAccountToken(account) !== null && readAccountLabel(account)?.userId != null) return accountKey;
	}
	return null;
}

async function writeHandbackKeys(storage: DesktopAppStorage, accountKey: string | null): Promise<boolean> {
	const account = accountKey === null ? null : await storage.getAccount(accountKey);
	const token = readAccountToken(account);
	const userId = account === null ? null : (readAccountLabel(account)?.userId ?? null);
	if (accountKey === null || token === null || userId === null) {
		for (const key of HANDBACK_STORAGE_KEYS) {
			await storage.deleteEntry(GLOBAL_STORAGE_SCOPE, key);
		}
		return false;
	}
	await storage.setManyEntries([
		{scope: GLOBAL_STORAGE_SCOPE, key: ACTIVE_ACCOUNT_STORAGE_KEY, value: accountKey},
		{scope: GLOBAL_STORAGE_SCOPE, key: SESSION_TOKEN_STORAGE_KEY, value: token},
		{scope: GLOBAL_STORAGE_SCOPE, key: SESSION_USER_ID_STORAGE_KEY, value: userId},
		{scope: GLOBAL_STORAGE_SCOPE, key: GATEWAY_PREBOOT_SESSION_STORAGE_KEY, value: GATEWAY_PREBOOT_SESSION_PRESENT},
	]);
	return true;
}

export async function forgetStoredTabStrip(storage: DesktopAppStorage): Promise<void> {
	try {
		await storage.deleteEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_STRIP_KEY);
	} catch (error) {
		log.warn('Failed to clear the saved tab strip', {error});
	}
}

export async function handBackStoredTabsWorkspace(storage: DesktopAppStorage): Promise<void> {
	try {
		const raw = (await storage.getEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_STATE_KEY))?.value ?? null;
		if (raw === null || (await storage.getEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_HANDED_BACK_KEY)) !== null) return;
		const state = readShellTabsState(raw);
		const stored = new Set((await storage.getAllAccounts()).map((account) => account.storageKey));
		const candidates = [state.lastFocused, ...state.railOrder].filter(
			(key): key is string => key !== null && stored.has(key),
		);
		const accountKey = await firstSignedInAccountKey(storage, candidates);
		const handedBack = await writeHandbackKeys(storage, accountKey);
		await handBackPrivateSettings(storage, handedBack ? accountKey : null, [...stored]);
		await storage.setEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_HANDED_BACK_KEY, SHELL_TABS_HANDED_BACK_VALUE);
		await clearStoredSearchDirectories(storage);
		log.info('Handed the tabs workspace back to a single window it could not start tabs in');
	} catch (error) {
		log.warn('Failed to hand the tabs workspace back to the single window', {error});
	}
}

export class AccountViewRegistry implements TabsViewLookup {
	private readonly entries: Array<AccountEntry> = [];
	private readonly byContentsId = new Map<number, AccountEntry>();
	private readonly childOwners = new Map<number, AccountEntry>();
	private readonly flushes = new Map<
		number,
		{readonly id: number; readonly done: Promise<void>; readonly finish: () => void}
	>();
	private nextFlushId = 0;
	private readonly seededPrivateScopes = new Map<string, Promise<void>>();
	private readonly instanceIcons = new Map<string, string | null>();
	private readonly instanceIconFetches = new Set<string>();
	private window: BrowserWindow | null = null;
	private frame: AccountViewFrame | null = null;
	private rail: AccountRail | null = null;
	private strip: TabStrip | null = null;
	private globalStrip = false;
	private overlaySupported = false;
	private stripClosable = false;
	private pendingSwap: {readonly viewId: string; readonly tabId: string; readonly resolve: () => void} | null = null;
	private stripSaveTail: Promise<void> = Promise.resolve();
	private stripLoadFailed = false;
	private readonly legacyReadFailed = new Set<string>();
	private stopDownloads: (() => void) | null = null;
	private active: AccountEntry | null = null;
	private recent: AccountEntry | null = null;
	private markContentPainted: (() => void) | null = null;
	private tombstones: Array<string> = [];
	private persistTail: Promise<void> = Promise.resolve();
	private handbackTail: Promise<void> = Promise.resolve();
	private mirroredAccountKey: string | null = null;
	private handingBack = false;
	private leftGlobalStrip = false;
	private stripFocus = 0;
	private readonly lease: VoiceLease;
	private stopEngineSummaries: (() => void) | null = null;
	private stopEngineNotifications: (() => void) | null = null;
	private engineHeldKeys = '';
	private readonly signingOutKeys = new Set<string>();
	private readonly directories: SearchDirectories;
	private warmed = false;

	public constructor(
		private readonly storage: DesktopAppStorage,
		private readonly userDataPath: string,
		private readonly applyBadge: (badge: number) => void,
	) {
		this.directories = new SearchDirectories(storage);
		this.lease = new VoiceLease({
			revoke: (viewId, gen) =>
				this.contentsOf(this.entryByViewId(viewId))?.send(DESKTOP_TABS_CHANNELS.voiceRevoked, gen),
			expire: (viewId) => this.expireCallHolder(this.entryByViewId(viewId)),
			destroy: (viewId) => this.destroyCallHolder(this.entryByViewId(viewId)),
			setHolderActive: (viewId, active) => {
				const entry = this.entryByViewId(viewId);
				if (!active) {
					updateTrayRuntimeState({voiceConnected: false, voiceChannelLabel: null, selfMute: false, selfDeaf: false});
				} else if (entry !== null) {
					this.applyTrayState(entry, true);
				}
				const contents = this.contentsOf(entry);
				if (contents === null) return;
				setCallHolderBackgroundThrottling(contents, active);
				if (active) return;
				stopNativeAudioCaptureFor(contents.id);
			},
			changed: () => this.publishRail(),
			now: () => Date.now(),
			setTimeout: (callback, delayMs) => setTimeout(callback, delayMs),
			clearTimeout: (timer) => clearTimeout(timer as NodeJS.Timeout),
			log: (message, detail) => log.info(message, detail),
		});
	}

	public async load(): Promise<void> {
		const state = readShellTabsState(
			(await this.storage.getEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_STATE_KEY))?.value ?? null,
		);
		const handedBack = (await this.storage.getEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_HANDED_BACK_KEY)) !== null;
		const lastFocusedKey = handedBack
			? ((await this.singleWindowAccountKey()) ?? state.lastFocused)
			: (state.lastFocused ?? (await this.singleWindowAccountKey()));
		const mapped = new Set(Object.values(state.partitionMap));
		const tombstones = state.tombstones.filter((partition) => !mapped.has(partition));
		if (tombstones.length !== state.tombstones.length) {
			log.warn('Kept account partitions that the stored tabs state named as both live and deleted');
		}
		const deleted = deletePartitionDirectories(this.userDataPath, tombstones);
		this.tombstones = tombstones.filter((partition) => !deleted.includes(partition));
		const accounts = await this.storage.getAllAccounts();
		const order = state.railOrder.length === 0 ? switcherOrder(accounts) : [...state.railOrder];
		for (const account of accounts) {
			if (!order.includes(account.storageKey)) order.push(account.storageKey);
		}
		const claimed = new Set<string>(this.tombstones);
		for (const accountKey of order) {
			const account = accounts.find((candidate) => candidate.storageKey === accountKey);
			if (account === undefined) {
				log.info('Dropped a rail entry whose account record is gone');
				continue;
			}
			const label = readAccountLabel(account);
			if (label === null) {
				log.warn('Skipped an account record the rail cannot read');
				continue;
			}
			const stored = Object.hasOwn(state.partitionMap, accountKey) ? state.partitionMap[accountKey] : undefined;
			let partition = stored ?? newAccountPartition();
			if (claimed.has(partition)) {
				log.warn('Gave an account its own partition after the stored tabs state shared one');
				partition = newAccountPartition();
			}
			claimed.add(partition);
			this.entries.push(this.newEntry('bound', accountKey, partition, label));
		}
		const orphans = findOrphanPartitions(this.userDataPath, claimed);
		if (orphans.length > 0) {
			deletePartitionDirectories(this.userDataPath, orphans);
			log.info('Deleted account partitions without an account', {count: orphans.length});
		}
		this.normalizeOrder();
		await this.directories.load(new Set(this.boundEntries().map((entry) => entry.accountKey as string)));
		const lastFocused = this.entries.find((entry) => entry.accountKey === lastFocusedKey);
		this.recent = lastFocused ?? this.entries[0] ?? null;
		await this.resolvePayloadViews();
		this.persist();
		await this.persistTail;
		if (handedBack) await this.storage.deleteEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_HANDED_BACK_KEY);
	}

	private async singleWindowAccountKey(): Promise<string | null> {
		const entry = await this.storage.getEntry(GLOBAL_STORAGE_SCOPE, ACTIVE_ACCOUNT_STORAGE_KEY).catch(() => null);
		return entry?.value ?? null;
	}

	public install(): void {
		installTabsViewLookup(this);
		setTabsFrame(
			(window, attachment) => this.attach(window, attachment.markContentPainted),
			(closeAppWindows) => this.reloadForUpdate(closeAppWindows),
		);
		configureDesktopBadge({
			apply: (badge) => this.applyBadge(badge),
			accountKeys: () => this.boundEntries().map((entry) => entry.accountKey as string),
			engineSummaries: () => getAccountEngineSummaries(),
			changed: (accountKey) => {
				this.publishRail();
				this.notifyAccountsChanged(accountKey);
			},
		});
		ipcMain.on(DESKTOP_FIRST_CONTENT_PAINTED_CHANNEL, this.onFirstContentPainted);
		ipcMain.on(DESKTOP_TABS_CHANNELS.flushDone, this.onFlushDone);
		ipcMain.on(DESKTOP_STRIP_CHANNELS.flushDone, this.onFlushDone);
	}

	private attach(window: BrowserWindow, markContentPainted: () => void): void {
		const previous = this.window;
		if (previous !== null && previous !== window) {
			log.warn('Replaced a tabs window that was still open');
			this.detachWindow();
			if (!previous.isDestroyed()) previous.destroy();
		}
		this.window = window;
		this.markContentPainted = markContentPainted;
		this.stopEngineSummaries?.();
		this.stopEngineSummaries = onAccountEngineSummaries(() => {
			recomputeDesktopBadge();
			this.publishRail();
			this.notifyAccountsChanged(null);
		});
		this.stopEngineNotifications?.();
		this.stopEngineNotifications = attachAccountEngineShell((event) => {
			void this.forwardEngineNotification(event).catch((error: unknown) =>
				log.warn('Could not show a notification for an account without a view', {error}),
			);
		});
		this.frame = new AccountViewFrame(window, {
			theme: () => this.theme(),
			onReloadCrashed: () => this.reloadCrashedActive(),
			onRailReady: (contents) => this.rail?.attach(contents),
			onStripReady: () => {
				this.strip?.publish();
				this.strip?.publishDownloads();
			},
			onStripGone: () => {
				this.stripClosable = false;
			},
			onStripGaveUp: () => void this.dropGlobalStrip(),
			onWindowState: () => this.strip?.publish(),
			onLayout: () => this.broadcastLayout(),
			backgroundViews: () =>
				this.entries.flatMap((entry) => (entry.view === null || entry === this.active ? [] : [entry.view])),
		});
		this.rail = new AccountRail({
			entries: () => this.railEntries(),
			focus: (railId) => this.focusEntry(this.entryByViewId(railId)),
			add: () => this.addAccount(),
			unload: (railId) => void this.requestUnload(this.entryByViewId(railId)),
			signOut: (railId) => void this.requestSignOut(this.entryByViewId(railId)),
			move: (railId, toIndex) => this.move(railId, toIndex),
			canUnload: (railId) => this.canUnload(this.entryByViewId(railId)),
			canMarkRead: (railId) => this.markReadContents(this.entryByViewId(railId)) !== null,
			markRead: (railId) =>
				this.markReadContents(this.entryByViewId(railId))?.send(DESKTOP_TABS_CHANNELS.markAccountRead),
			railHidden: () => this.railHidden(),
			toggleRail: () => this.toggleRail(),
			setOverlayWidth: (width) => this.frame?.setRailOverlayWidth(width),
			uiScale: () => this.frame?.uiScale ?? 1,
			theme: () => this.theme(),
			hostWindow: () => this.window,
			overlayMenu: (request) => this.frame?.overlay.showMenu(request) ?? false,
			menuClosed: (restoreFocus) => {
				if (restoreFocus && this.window?.isFocused() === true) this.frame?.focusRail();
			},
		});
		this.frame.overlay.setSupported(this.overlaySupported);
		this.syncStrip();
		this.stopDownloads?.();
		this.stopDownloads = onTrackedDownloadsChanged((owner) => {
			if (owner === this.activeContents()) this.strip?.publishDownloads();
		});
		window.once('closed', () => {
			if (this.window === window) this.detachWindow();
		});
		const initial = [this.recent, ...this.entries].find((entry) => entry != null && !entry.removed) ?? null;
		if (initial === null) {
			this.addAccount();
		} else {
			this.focusEntry(initial);
		}
	}

	private async forwardEngineNotification(event: unknown): Promise<void> {
		const notification = readEngineNotification(event);
		if (notification === null) return;
		const entry = this.entryByAccountKey(notification.accountKey);
		if (entry === null || entry.view !== null || entry.removed || entry.signingOut || entry.label === null) return;
		const [account, storedNotification, storedSyncedPreferences] = await Promise.all([
			this.storage.getAccount(notification.accountKey),
			this.storage.getEntry(notification.accountKey, NOTIFICATION_STORAGE_KEY),
			this.storage.getEntry(notification.accountKey, SYNCED_PREFERENCES_STORAGE_KEY),
		]);
		const active = this.active;
		const contents = active?.kind === 'bound' && active.phase === 'ready' ? this.contentsOf(active) : null;
		if (account === null || entry.view !== null || entry.removed || contents === null) return;
		const message = notification.message as {readonly id?: unknown};
		if (typeof message.id !== 'string') return;
		const record = account.record as Record<string, unknown>;
		const instance = record.instance as {readonly mediaEndpoint?: unknown} | undefined;
		const instances = new Set(this.boundEntries().map((bound) => accountKeyInstance(bound.accountKey as string)));
		const payload: DesktopTabsOtherAccountNotification = {
			notification,
			account: {
				isValid: record.isValid === true,
				presenceIntent: record.presenceIntent ?? null,
				displayName: entry.label.displayName,
				host: instances.size > 1 ? entry.label.host : null,
				mediaEndpoint: typeof instance?.mediaEndpoint === 'string' ? instance.mediaEndpoint : null,
			},
			storedNotification: storedNotification?.value ?? null,
			storedSyncedPreferences: storedSyncedPreferences?.value ?? null,
		};
		allowOtherAccountNotification(contents, `${notification.accountKey}:${message.id}`, notification.accountKey);
		contents.send(DESKTOP_TABS_CHANNELS.otherAccountNotification, payload);
	}

	private reloadCrashedActive(): void {
		const entry = this.active;
		if (entry === null || entry.phase !== 'crashed') return;
		this.loadEntry(entry);
		this.frame?.show(entry.view, false);
		this.publishRail();
	}

	private detachWindow(): void {
		for (const entry of this.entries) {
			if (entry.view !== null) this.releaseView(entry, 'window-closed');
			entry.phase = 'unloaded';
		}
		for (const entry of this.entries.filter((candidate) => candidate.kind === 'pending')) {
			this.teardownPending(entry);
		}
		if (this.recent?.removed === true) this.recent = null;
		this.rail?.dispose();
		this.rail = null;
		this.strip?.dispose();
		this.strip = null;
		this.stripClosable = false;
		this.pendingSwap?.resolve();
		this.pendingSwap = null;
		this.stopDownloads?.();
		this.stopDownloads = null;
		this.stopEngineSummaries?.();
		this.stopEngineSummaries = null;
		this.stopEngineNotifications?.();
		this.stopEngineNotifications = null;
		this.frame?.dispose();
		this.frame = null;
		this.window = null;
		this.active = null;
		this.warmed = false;
	}

	public bindingFor(contents: Electron.WebContents): TabsViewBinding | null {
		const entry = this.byContentsId.get(contents.id) ?? this.childOwners.get(contents.id) ?? null;
		if (entry === null || entry.removed || entry.signingOut || entry.view === null) return null;
		return this.bindingOf(entry);
	}

	private bindingOf(entry: AccountEntry): TabsViewBinding {
		return {
			viewId: entry.viewId,
			state: entry.kind,
			accountKey: entry.accountKey,
			instanceKey:
				entry.kind === 'bound'
					? accountKeyInstance(entry.accountKey as string)
					: (getDesktopLocalAppProtocol().getActivePlan(entry.viewId)?.instanceKey ?? entry.signInInstanceKey),
			generation: entry.generation,
			partition: entry.partition,
		};
	}

	public isActiveSender(contents: Electron.WebContents): boolean {
		const entry = this.byContentsId.get(contents.id) ?? this.childOwners.get(contents.id) ?? null;
		return entry !== null && entry === this.active && !entry.removed && !entry.signingOut && entry.view !== null;
	}

	public activeContents(): Electron.WebContents | null {
		return this.contentsOf(this.active);
	}

	public loadedContents(): ReadonlyArray<Electron.WebContents> {
		return this.entries.flatMap((entry) => {
			const contents = this.contentsOf(entry);
			return contents === null ? [] : [contents];
		});
	}

	public notifySharedStorageChanged(sender: Electron.WebContents, key: string): void {
		const writer = this.byContentsId.get(sender.id) ?? this.childOwners.get(sender.id) ?? null;
		for (const entry of this.entries) {
			if (entry === writer) continue;
			this.contentsOf(entry)?.send(DESKTOP_TABS_CHANNELS.sharedStorageChanged, key);
		}
	}

	public noteTabClosable(contents: Electron.WebContents, closable: boolean): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry === undefined || entry.removed || entry.kind !== 'bound') return;
		entry.tabClosable = closable;
	}

	public activeTabClosable(): boolean {
		if (this.strip !== null) return this.stripClosable && this.strip.contents() !== null;
		const entry = this.active;
		return (
			entry !== null && entry.kind === 'bound' && entry.phase === 'ready' && entry.view !== null && entry.tabClosable
		);
	}

	public sendStripCommand(command: DesktopStripCommand): boolean {
		return this.strip?.command(command) ?? false;
	}

	public noteTabShown(contents: Electron.WebContents, tabId: unknown, path: unknown): void {
		const entry = this.stripSenderEntry(contents);
		const shown = readTabShown(tabId, path);
		if (entry === null || shown === null) return;
		entry.shownTabId = shown.tabId;
		this.strip?.tabShown({accountRef: accountRefFor(entry.accountKey as string), tabId: shown.tabId, path: shown.path});
		const swap = this.pendingSwap;
		if (swap === null || swap.viewId !== entry.viewId || swap.tabId !== shown.tabId) return;
		this.pendingSwap = null;
		swap.resolve();
	}

	public relayTabRoute(contents: Electron.WebContents, value: unknown): void {
		const entry = this.stripSenderEntry(contents);
		const route = readTabRoute(value);
		if (entry === null || route === null) return;
		this.strip?.tabRoute({...route, accountRef: accountRefFor(entry.accountKey as string)});
	}

	public relayTabDescriptors(contents: Electron.WebContents, value: unknown): void {
		const entry = this.stripSenderEntry(contents);
		const batch = readTabDescriptorBatch(value);
		if (entry === null || batch === null) return;
		this.strip?.descriptors({...batch, accountRef: accountRefFor(entry.accountKey as string)});
	}

	public relayTabCommand(contents: Electron.WebContents, value: unknown): void {
		const command = readTabCommand(value);
		const entry = this.stripSenderEntry(contents);
		if (entry === null || command === null) return;
		if (command.name === 'tabs_focus_strip') {
			this.frame?.focusStrip();
			this.strip?.keyboardFocus();
			return;
		}
		this.sendStripCommand({...command, accountRef: accountRefFor(entry.accountKey as string)});
	}

	public globalStripOn(): boolean {
		return this.globalStrip;
	}

	private setStripTabList(accountRef: string, list: DesktopTabsTabList): void {
		const entry = this.entryByAccountRef(accountRef);
		if (entry === null || entry.signingOut) return;
		entry.stripTabList = list;
		const contents = this.contentsOf(entry);
		if (contents !== null && entry.phase === 'ready') contents.send(DESKTOP_TABS_CHANNELS.tabList, list);
	}

	private openStripQuickSwitcher(accountRef: string): void {
		const entry = this.entryByAccountRef(accountRef);
		if (entry === null || entry !== this.active || entry.phase !== 'ready') return;
		this.contentsOf(entry)?.send(DESKTOP_TABS_CHANNELS.quickSwitcher);
	}

	private showStripSplitDrop(accountRef: string, side: DesktopTabsSplitPair['focus'] | null): void {
		const entry = this.entryByAccountRef(accountRef);
		if (entry === null || entry !== this.active || entry.phase !== 'ready') return;
		this.contentsOf(entry)?.send(DESKTOP_TABS_CHANNELS.splitDrop, side);
	}

	private stripSenderEntry(contents: Electron.WebContents): AccountEntry | null {
		if (this.strip === null) return null;
		const entry = this.byContentsId.get(contents.id) ?? null;
		if (entry === null || entry.kind !== 'bound' || entry.removed || entry.signingOut || entry.view === null) {
			return null;
		}
		return entry;
	}

	private showFromStrip(request: DesktopStripShowRequest): void {
		const entry = this.entryByAccountRef(request.accountRef);
		if (entry === null || entry.signingOut || request.focus < this.stripFocus) {
			log.info('Refused a tab strip show for an older focus or a signed out account');
			this.strip?.sendFront();
			return;
		}
		const painted =
			entry !== this.active && entry.phase === 'ready' && this.contentsOf(entry) !== null
				? this.awaitTabShown(entry, request.tabId)
				: null;
		const heldRoute = entry.deferredDeliveries.reduce<string | null>(
			(route, delivery) => delivery.route ?? route,
			null,
		);
		const show: DesktopTabsShowTab = {
			tabId: request.tabId,
			route: heldRoute ?? request.route,
			split: request.split,
			adopt: heldRoute === null && request.adopt === true,
		};
		if (heldRoute !== null) {
			this.strip?.tabRoute({accountRef: request.accountRef, tabId: request.tabId, path: heldRoute, cause: 'push'});
		}
		entry.deferredDeliveries = [
			{route: null, show: true, deliver: (contents) => contents.send(DESKTOP_TABS_CHANNELS.showTab, show)},
			...entry.deferredDeliveries.filter((delivery) => delivery.route === null && !delivery.show),
		];
		this.endStripShowWait(entry);
		if (entry !== this.active) this.focusEntry(entry, {fromStrip: true, painted});
	}

	private stripFront(): DesktopStripFront {
		const active = this.active;
		const front = active !== null && active.kind === 'bound' && !active.signingOut ? active : null;
		return {
			accountRef: front === null ? null : accountRefFor(front.accountKey as string),
			tabId: front?.shownTabId ?? null,
			focus: this.stripFocus,
		};
	}

	private awaitTabShown(entry: AccountEntry, tabId: string): Promise<void> {
		this.pendingSwap?.resolve();
		return new Promise<void>((resolve) => {
			this.pendingSwap = {viewId: entry.viewId, tabId, resolve};
		});
	}

	private syncStrip(): void {
		const frame = this.frame;
		if (frame === null) return;
		if (!this.globalStrip) {
			this.strip?.dispose();
			this.strip = null;
			this.stripClosable = false;
			frame.setStripEnabled(false);
			return;
		}
		if (this.strip === null) this.leftGlobalStrip = false;
		this.strip ??= new TabStrip({
			contents: () => this.frame?.stripContents ?? null,
			accounts: () => this.stripAccounts(),
			theme: () => this.theme(),
			railVisible: () => this.railVisible(),
			uiScale: () => this.frame?.uiScale ?? 1,
			hostWindow: () => this.window,
			show: (request) => this.showFromStrip(request),
			front: () => this.stripFront(),
			returnFocus: () => this.activeContents()?.focus(),
			setOverlayHeight: (height) => this.frame?.setStripOverlayHeight(height),
			confirmOverlayHeight: (height) => this.frame?.confirmStripOverlay(height),
			loadBlob: () => this.loadStripBlob(),
			saveBlob: (blob) => this.saveStripBlob(blob),
			readLegacy: () => this.readLegacyTabs(),
			mirror: (accountRef, value) => this.mirrorLocationTabs(accountRef, value),
			noteClosable: (closable) => {
				this.stripClosable = closable;
			},
			focusAccount: (railId) => this.focusEntry(this.entryByViewId(railId)),
			addAccount: () => this.addAccount(),
			cancelSignIn: () => {
				const pending = this.entries.find((entry) => entry.kind === 'pending') ?? null;
				void this.requestSignOut(pending);
			},
			downloads: () => {
				const contents = this.activeContents();
				return contents === null ? [] : listTrackedDownloads(contents);
			},
			downloadAction: (action, id) => {
				const contents = this.activeContents();
				if (contents !== null) runTrackedDownloadAction(contents, action, id);
			},
			setTabList: (accountRef, list) => this.setStripTabList(accountRef, list),
			openQuickSwitcher: (accountRef) => this.openStripQuickSwitcher(accountRef),
			showSplitDrop: (accountRef, side) => this.showStripSplitDrop(accountRef, side),
			loadFailed: () => {
				log.warn('The tab strip could not read the saved tabs, going back to tabs per account');
				void this.dropGlobalStrip();
			},
			capReached: () => this.notice(this.active, DesktopTabsNotice.CAP_REACHED),
		});
		frame.setStripEnabled(true);
	}

	private stripAccounts(): Array<DesktopStripAccount> {
		return this.entries.map((entry) => {
			const {groupKey: _groupKey, ...shown} = this.railEntryOf(entry);
			return {
				...shown,
				accountRef: entry.kind === 'bound' ? accountRefFor(entry.accountKey as string) : null,
				lastRoute: entry.lastRoute,
			};
		});
	}

	private loadStripBlob(): Promise<DesktopStripLoadResult> {
		return this.stripSaveTail
			.then(() => this.storage.getEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_STRIP_KEY))
			.then((entry): DesktopStripLoadResult => {
				this.stripLoadFailed = false;
				return entry === null ? {status: 'missing'} : {status: 'found', blob: entry.value};
			})
			.catch((error: unknown): DesktopStripLoadResult => {
				log.warn('Failed to read the saved tab strip', {error});
				this.stripLoadFailed = true;
				return {status: 'failed'};
			});
	}

	private saveStripBlob(blob: string): void {
		if (this.handingBack || this.leftGlobalStrip) return;
		if (this.stripLoadFailed || this.legacyReadFailed.size > 0) {
			log.warn('Refused to save the tab strip before it read the saved one');
			return;
		}
		this.stripSaveTail = this.stripSaveTail
			.then(() => this.storage.setEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_STRIP_KEY, blob))
			.catch((error: unknown) => {
				log.warn('Failed to save the tab strip', {error});
			});
	}

	public async leaveGlobalStrip(): Promise<void> {
		this.leftGlobalStrip = true;
		this.stripSaveTail = this.stripSaveTail.then(() => forgetStoredTabStrip(this.storage));
		await this.stripSaveTail;
	}

	private async resolvePayloadViews(): Promise<void> {
		const [globalStrip, overlaySupported] = await Promise.all([resolveGlobalStrip(), resolveShellOverlay()]);
		this.globalStrip = globalStrip === 'on';
		this.overlaySupported = overlaySupported;
	}

	private async readLegacyTabs(): Promise<DesktopStripLegacy> {
		const bound = this.boundEntries().filter((entry) => !entry.signingOut);
		const sets = await Promise.all(
			bound.map(async (entry) => {
				const accountKey = entry.accountKey as string;
				const set = {accountRef: accountRefFor(accountKey), lastRoute: entry.lastRoute};
				try {
					const stored = await this.storage.getEntry(accountKey, DESKTOP_TABS_LOCATION_TABS_STORAGE_KEY);
					this.legacyReadFailed.delete(accountKey);
					return {...set, value: stored?.value ?? null, readFailed: false};
				} catch (error) {
					log.warn('Failed to read the saved tabs of an account', {error});
					this.legacyReadFailed.add(accountKey);
					return {...set, value: null, readFailed: true};
				}
			}),
		);
		const focused = [this.active, this.recent].find((entry) => entry?.kind === 'bound') ?? null;
		return {sets, lastFocused: focused === null ? null : accountRefFor(focused.accountKey as string)};
	}

	private mirrorLocationTabs(accountRef: string, value: string): Promise<boolean> {
		const entry = this.entryByAccountRef(accountRef);
		if (entry === null || entry.signingOut || this.stripLoadFailed) return Promise.resolve(false);
		const accountKey = entry.accountKey as string;
		if (this.legacyReadFailed.has(accountKey)) {
			log.warn('Refused to copy tabs over an account set that could not be read');
			return Promise.resolve(false);
		}
		const written = this.stripSaveTail
			.then(async () => {
				if (entry.removed || entry.signingOut) return false;
				await this.storage.setEntry(accountKey, DESKTOP_TABS_LOCATION_TABS_STORAGE_KEY, value);
				return true;
			})
			.catch((error: unknown) => {
				log.warn('Failed to copy the tabs of an account back to its own store', {error});
				return false;
			});
		this.stripSaveTail = written.then(() => undefined);
		return written;
	}

	public async globalStripChangesWith(features: DesktopTabsFeatures): Promise<boolean> {
		const next = await resolveGlobalStrip(features);
		return next !== 'unknown' && (next === 'on') !== this.globalStrip;
	}

	public boundInstanceKeys(): ReadonlyArray<string> {
		return this.boundEntries().flatMap((entry) => {
			const instanceKey = accountKeyInstance(entry.accountKey as string);
			return instanceKey === null ? [] : [instanceKey];
		});
	}

	public reportTrayState(contents: Electron.WebContents, update: Partial<TrayRuntimeStatePayload>): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry === undefined || entry.removed) return;
		Object.assign(entry.trayState, update);
		const holdsCall = this.lease.holderViewId() === entry.viewId;
		const isActive = entry === this.active;
		if (!holdsCall && !isActive) return;
		updateTrayRuntimeState(
			Object.fromEntries(Object.entries(update).filter(([key]) => (isVoiceTrayStateKey(key) ? holdsCall : isActive))),
			contents.id,
		);
	}

	public noteSignInInstance(contents: Electron.WebContents, instanceKey: string): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry === undefined || entry.removed || entry.kind !== 'pending') return;
		entry.signInInstanceKey = instanceKey;
	}

	public reportDirectMessagesAvailable(contents: Electron.WebContents, available: boolean): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry === undefined || entry.removed) return;
		entry.directMessagesAvailable = available;
		if (entry === this.active) setDirectMessagesAvailable(available);
	}

	private applyTrayState(entry: AccountEntry, voice: boolean): void {
		const reported = Object.entries(entry.trayState).filter(([key]) => isVoiceTrayStateKey(key) === voice);
		const contents = this.contentsOf(entry);
		updateTrayRuntimeState(
			{...(voice ? {} : UNREPORTED_TRAY_STATE), ...Object.fromEntries(reported)},
			reported.length > 0 && contents !== null ? contents.id : undefined,
		);
	}

	public isLeaseHolder(contents: Electron.WebContents): boolean {
		const entry = this.byContentsId.get(contents.id);
		return entry !== undefined && this.lease.holderViewId() === entry.viewId;
	}

	public leaseHolderContents(): Electron.WebContents | null {
		const holder = this.lease.holderViewId();
		return holder === null ? null : this.contentsOf(this.entryByViewId(holder));
	}

	public hostWindow(): BrowserWindow | null {
		return this.window;
	}

	public focusAccountByKey(accountKey: string): void {
		this.focusEntry(this.entryByAccountKey(accountKey));
	}

	public focusRail(): void {
		if (!this.railVisible()) {
			this.rail?.showAccountsMenu();
			return;
		}
		this.frame?.focusRail();
		this.rail?.focusFromKeyboard();
	}

	public focusDeepLinkReceiver(): Electron.WebContents | null {
		const entry = this.deepLinkReceiverEntry();
		if (entry === null) {
			log.info('Kept a link until an account is signed in');
			return null;
		}
		this.focusEntry(entry);
		return entry.phase === 'ready' ? this.contentsOf(entry) : null;
	}

	public isDeepLinkReceiver(contents: Electron.WebContents): boolean {
		const entry = this.byContentsId.get(contents.id);
		return entry !== undefined && entry === this.deepLinkReceiverEntry();
	}

	private deepLinkReceiverEntry(): AccountEntry | null {
		const bound = this.boundEntries().filter((entry) => !entry.signingOut);
		const official = bound.filter((entry) =>
			isOfficialInstanceHost(accountKeyInstance(entry.accountKey as string) ?? ''),
		);
		const candidates = official.length > 0 ? official : bound;
		let receiver: AccountEntry | null = null;
		for (const entry of candidates) {
			if (receiver === null || entry.lastFocusedAt > receiver.lastFocusedAt) receiver = entry;
		}
		return receiver;
	}

	public showAccountsMenu(sender: Electron.WebContents): void {
		if (this.bindingFor(sender)?.state !== 'bound') return;
		this.rail?.showAccountsMenu();
	}

	public cancelSignIn(sender: Electron.WebContents): void {
		const entry = this.byContentsId.get(sender.id);
		if (entry === undefined || entry.kind !== 'pending') return;
		void this.requestSignOut(entry);
	}

	public deliverToAccount(accountKey: string, channel: string, ...args: Array<unknown>): void {
		const entry = this.entryByAccountKey(accountKey);
		if (entry === null) {
			log.warn('Dropped a delivery for an account that is not signed in');
			return;
		}
		this.focusEntry(entry);
		this.whenReady(entry, (contents) => contents.send(channel, ...args));
	}

	public searchOtherAccounts(
		sender: Electron.WebContents,
		request: unknown,
	): Promise<ReadonlyArray<DesktopTabsSearchAccount>> {
		return searchOtherAccounts(this.searchTargets(sender), this.directories, sender, request);
	}

	private searchTargets(sender: Electron.WebContents): Array<DesktopTabsSearchTarget> {
		const self = this.byContentsId.get(sender.id);
		const selfInstance = self?.accountKey == null ? null : accountKeyInstance(self.accountKey);
		return this.boundEntries()
			.filter((entry) => entry !== self && !entry.signingOut && entry.label !== null)
			.map((entry) => {
				const label = entry.label as AccountLabel;
				const counts = desktopBadgeCountsFor(entry.accountKey as string);
				return {
					accountKey: entry.accountKey as string,
					account: {
						railId: entry.viewId,
						displayName: label.displayName,
						username: label.username,
						host: label.host,
						selfHosted: label.selfHosted,
						sameInstance: selfInstance !== null && accountKeyInstance(entry.accountKey as string) === selfInstance,
						avatarDataUrl: entry.avatarDataUrl,
						mentions: counts.mentions,
						unread: counts.unread,
						lastFocusedAt: entry.lastFocusedAt,
						answer: null,
					},
					contents: entry.phase === 'ready' ? this.contentsOf(entry) : null,
				};
			});
	}

	public openAccountRoute(railId: string, path: string | null, newTab: boolean): void {
		const entry = this.entryByViewId(railId);
		if (entry === null || entry.kind !== 'bound' || entry.signingOut) return;
		if (newTab && path !== null && this.globalStrip) {
			const accountRef = accountRefFor(entry.accountKey as string);
			if (this.sendStripCommand({name: 'tabs_open', route: path, background: false, accountRef})) return;
		}
		this.focusEntry(entry);
		if (path !== null) this.whenReady(entry, (contents) => contents.send(DESKTOP_TABS_CHANNELS.route, {path}), path);
	}

	public async ackAccountChannel(
		sender: Electron.WebContents,
		railId: string,
		ack: DesktopTabsChannelAck,
	): Promise<boolean> {
		if (!wasShownTo(sender, railId, ack.channelId)) {
			log.warn('Refused to mark a channel read that this view was never shown');
			return false;
		}
		const entry = this.entryByViewId(railId);
		const contents =
			entry === null || entry.kind !== 'bound' || entry.signingOut || entry.phase !== 'ready'
				? null
				: this.contentsOf(entry);
		if (contents === null) return false;
		return askViewToAck(contents, ack);
	}

	private markReadContents(entry: AccountEntry | null): Electron.WebContents | null {
		if (entry === null || entry.kind !== 'bound' || entry.removed || entry.signingOut || entry.phase !== 'ready') {
			return null;
		}
		return this.contentsOf(entry);
	}

	private notifyAccountsChanged(accountKey: string | null): void {
		const active = this.active;
		if (active === null || active.kind !== 'bound' || active.phase !== 'ready') return;
		if (accountKey !== null && active.accountKey === accountKey) return;
		this.contentsOf(active)?.send(DESKTOP_TABS_CHANNELS.accountsChanged);
	}

	private captureDirectory(entry: AccountEntry): Promise<void> {
		const contents = this.contentsOf(entry);
		if (entry.kind !== 'bound' || entry.phase !== 'ready' || entry.signingOut || contents === null) {
			return Promise.resolve();
		}
		entry.directoryCapturedAt = Date.now();
		return this.directories.capture(entry.accountKey as string, contents, () => !entry.removed && !entry.signingOut);
	}

	private warmBackgroundViews(): void {
		if (this.warmed || this.handingBack || this.window === null) return;
		this.warmed = true;
		const candidates = this.boundEntries()
			.filter((entry) => entry.phase === 'unloaded' && !entry.signingOut && !entry.removed)
			.sort((left, right) => right.lastFocusedAt - left.lastFocusedAt);
		for (const entry of candidates) this.loadEntry(entry);
	}

	public focusTarget(sender: Electron.WebContents, target: DesktopTabsFocusTarget): void {
		const bound = [...this.entries];
		const current = this.byContentsId.get(sender.id) ?? this.active;
		if ('slot' in target) {
			this.focusEntry(bound[target.slot - 1] ?? null);
			return;
		}
		if ('rail' in target) {
			this.focusRail();
			return;
		}
		if ('mention' in target) {
			const start = current === null ? -1 : bound.indexOf(current);
			const ordered = [...bound.slice(start + 1), ...bound.slice(0, Math.max(0, start))];
			const next = ordered.find(
				(entry) => entry.kind === 'bound' && desktopBadgeCountsFor(entry.accountKey as string).mentions > 0,
			);
			if (next === undefined) {
				this.notice(current, DesktopTabsNotice.MENTION_UNAVAILABLE);
				return;
			}
			this.focusEntry(next);
			return;
		}
		if (target.direction === 'recent') {
			this.focusEntry(this.recent !== this.active ? this.recent : null);
			return;
		}
		if (bound.length < 2 || current === null) return;
		const index = bound.indexOf(current);
		const step = target.direction === 'next' ? 1 : -1;
		this.focusEntry(bound[(index + step + bound.length) % bound.length] ?? null);
	}

	public addAccount(): void {
		const existing = this.entries.find((entry) => entry.kind === 'pending');
		if (existing !== undefined) {
			this.focusEntry(existing);
			return;
		}
		const entry = this.newEntry('pending', null, newPendingPartition(), null);
		this.entries.push(entry);
		this.normalizeOrder();
		this.focusEntry(entry);
	}

	public railVisible(): boolean {
		return this.frame?.isRailVisible() ?? false;
	}

	public railHidden(): boolean {
		return this.entries.length >= 2 && getTabsRailHiddenSetting();
	}

	public toggleRail(): void {
		if (this.entries.length < 2 && !getTabsRailHiddenSetting()) return;
		setTabsRailHiddenSetting(!getTabsRailHiddenSetting());
		this.syncRail();
	}

	private syncRail(): void {
		this.frame?.setRailVisible(this.entries.length >= 2 && !getTabsRailHiddenSetting());
		this.broadcastLayout();
	}

	public async voiceAcquire(
		contents: Electron.WebContents,
		channel: unknown,
	): Promise<DesktopTabsVoiceAcquireResult | null> {
		const entry = this.byContentsId.get(contents.id);
		if (entry === undefined || entry.kind !== 'bound') return null;
		const granted = this.lease.acquire(entry.viewId, channel, entry === this.active);
		if (granted !== null) return {granted: true, gen: granted.gen, since: granted.since};
		if (entry !== this.active || entry.switchPrompt) {
			log.info('Refused a call join from an account view that is not on screen');
			return {granted: false};
		}
		const generation = entry.generation;
		entry.switchPrompt = true;
		try {
			const confirmed = await this.confirmSwitchCalls(entry);
			if (!confirmed || entry.removed || entry.generation !== generation || this.contentsOf(entry) !== contents) {
				return {granted: false};
			}
			const takenOver = await this.lease.takeOver(entry.viewId, channel);
			return takenOver === null ? {granted: false} : {granted: true, gen: takenOver.gen, since: takenOver.since};
		} finally {
			entry.switchPrompt = false;
		}
	}

	public voiceRelease(contents: Electron.WebContents, gen: unknown): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry !== undefined) this.lease.release(entry.viewId, gen);
	}

	public voiceAck(contents: Electron.WebContents, gen: unknown): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry !== undefined) this.lease.ack(entry.viewId, gen);
	}

	public pendingScopesFor(contents: Electron.WebContents): Set<string> | null {
		const entry = this.byContentsId.get(contents.id);
		return entry === undefined || entry.kind !== 'pending' ? null : entry.pendingScopes;
	}

	public globalOverlayFor(contents: Electron.WebContents): Map<string, string> | null {
		const entry = this.byContentsId.get(contents.id) ?? this.childOwners.get(contents.id);
		return entry === undefined ? null : entry.globalOverlay;
	}

	public seedPrivateScopeOnce(accountKey: string, seed: () => Promise<void>): Promise<void> {
		const existing = this.seededPrivateScopes.get(accountKey);
		if (existing !== undefined) return existing;
		const seeding = seed().catch((error: unknown) => {
			if (this.seededPrivateScopes.get(accountKey) === seeding) this.seededPrivateScopes.delete(accountKey);
			throw error;
		});
		this.seededPrivateScopes.set(accountKey, seeding);
		return seeding;
	}

	public isStoredAccountKey(accountKey: string): boolean {
		return this.entryByAccountKey(accountKey) !== null;
	}

	public notice(entry: AccountEntry | null, kind: DesktopTabsNotice): void {
		this.contentsOf(entry)?.send(DESKTOP_TABS_CHANNELS.notice, kind);
	}

	public noticeSender(contents: Electron.WebContents, kind: DesktopTabsNotice): void {
		this.notice(this.byContentsId.get(contents.id) ?? null, kind);
	}

	public async completeSignIn(contents: Electron.WebContents, account: DesktopAccountRecord): Promise<SignInOutcome> {
		const entry = this.byContentsId.get(contents.id);
		if (entry === undefined || entry.kind !== 'pending' || entry.signIn !== null) return 'failed';
		const instanceKey = accountKeyInstance(account.storageKey);
		const label = readAccountLabel(account);
		const token = readAccountToken(account);
		const chosenInstanceKey = this.bindingOf(entry).instanceKey;
		const plan = chosenInstanceKey === null ? null : getDesktopLocalAppProtocol().findPlanForRoute(chosenInstanceKey);
		if (
			instanceKey === null ||
			label === null ||
			token === null ||
			plan === null ||
			instanceKey !== plan.instanceKey ||
			!accountRecordMatchesPlan(account, plan)
		) {
			log.warn('Refused a sign-in that does not match the instance the sign-in view chose');
			return 'failed';
		}
		const controller = new AbortController();
		const timer = setTimeout(() => controller.abort(), SIGN_IN_TIMEOUT_MS);
		entry.signIn = controller;
		const generation = entry.generation;
		try {
			const identity = await verifyAccountToken(instanceKey, token, controller.signal);
			if (this.signInMovedOn(entry, generation) || this.signingOutDuringSignIn(account.storageKey)) {
				this.revokeDroppedToken(account.storageKey, instanceKey, token);
				return 'failed';
			}
			if (identity === null || identity.userId !== label.userId) {
				log.warn('Refused a sign-in whose token does not belong to the account it names');
				return 'failed';
			}
			if (this.entryByAccountKey(account.storageKey) !== null) {
				return this.finishDuplicateSignIn(entry, account, instanceKey, token);
			}
			await this.storage.upsertAccount(account);
			notifyAccountEngineAccountsChanged();
			if (this.signInMovedOn(entry, generation) || this.signingOutDuringSignIn(account.storageKey)) {
				await this.rollBackSignIn(account.storageKey);
				this.revokeDroppedToken(account.storageKey, instanceKey, token);
				return 'failed';
			}
			if (this.entryByAccountKey(account.storageKey) !== null) {
				return this.finishDuplicateSignIn(entry, account, instanceKey, token);
			}
			const bound = this.newEntry('bound', account.storageKey, newAccountPartition(), label);
			const index = this.entries.indexOf(entry);
			this.entries.splice(index === -1 ? this.entries.length : index, 0, bound);
			this.normalizeOrder();
			this.persist();
			setImmediate(() => {
				this.strip?.accountAdded(accountRefFor(account.storageKey));
				this.focusEntry(bound);
				this.discardPending(entry);
			});
			return 'bound';
		} finally {
			clearTimeout(timer);
			entry.signIn = null;
		}
	}

	private signingOutDuringSignIn(accountKey: string): boolean {
		if (!this.signingOutKeys.has(accountKey)) return false;
		log.info('Refused a sign-in to an account that is still signing out');
		return true;
	}

	private signInMovedOn(entry: AccountEntry, generation: number): boolean {
		if (!entry.removed && entry.generation === generation) return false;
		log.info('Dropped a sign-in result for a sign-in view that moved on');
		return true;
	}

	private finishDuplicateSignIn(
		entry: AccountEntry,
		account: DesktopAccountRecord,
		instanceKey: string,
		token: string,
	): SignInOutcome {
		this.revokeDroppedToken(account.storageKey, instanceKey, token);
		const existing = this.entryByAccountKey(account.storageKey) as AccountEntry;
		this.focusEntry(existing);
		this.whenReady(existing, (target) =>
			target.send(DESKTOP_TABS_CHANNELS.notice, DesktopTabsNotice.ALREADY_SIGNED_IN),
		);
		setImmediate(() => this.discardPending(entry));
		return 'duplicate';
	}

	private revokeDroppedToken(accountKey: string, instanceKey: string, token: string): void {
		void this.storage
			.getAccount(accountKey)
			.catch(() => null)
			.then(async (stored) => {
				if (readAccountToken(stored) === token) return;
				if (!(await revokeAccountToken(instanceKey, token, new AbortController().signal))) {
					log.warn('Could not sign out a sign-in session the tabs did not keep');
				}
			});
	}

	private async rollBackSignIn(accountKey: string): Promise<void> {
		if (this.entryByAccountKey(accountKey) !== null) return;
		try {
			await this.storage.deleteAccount(accountKey);
			await this.storage.clearAllForScope(accountKey);
		} catch (error) {
			log.warn('Failed to undo a sign-in that was cancelled while it was saved', {error});
		}
		notifyAccountEngineAccountsChanged();
	}

	public signOutFromView(contents: Electron.WebContents): void {
		const entry = this.byContentsId.get(contents.id) ?? this.childOwners.get(contents.id);
		if (entry === undefined || entry.kind !== 'bound' || entry.signingOut) return;
		entry.signingOut = true;
		this.disarmSignOutTimer(entry);
		setImmediate(() => void this.signOut(entry));
	}

	public reportTheme(contents: Electron.WebContents, theme: string): boolean {
		const entry = this.byContentsId.get(contents.id) ?? this.childOwners.get(contents.id);
		if (entry === undefined || !PREBOOT_THEME_PATTERN.test(theme)) return false;
		if (entry.theme !== theme) {
			entry.theme = theme;
			entry.view?.setBackgroundColor(getAppViewBackgroundColor(theme));
		}
		if (entry === this.active) this.applyActiveTheme();
		return true;
	}

	public reportUiScale(contents: Electron.WebContents, scale: number): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry === undefined || entry.removed) return;
		entry.uiScale = scale;
		if (entry === this.active) this.applyUiScale(entry.uiScale);
	}

	private applyUiScale(scale: number): void {
		if (this.frame === null || this.frame.uiScale === scale) return;
		this.frame.setUiScale(scale);
		this.strip?.publish();
	}

	public reportLastRoute(contents: Electron.WebContents, routePath: string): void {
		const entry = this.byContentsId.get(contents.id);
		if (entry !== undefined && entry.kind === 'bound') entry.lastRoute = routePath;
	}

	public reloadActive(ignoreCache: boolean): void {
		const entry = this.active;
		const contents = this.contentsOf(entry);
		if (entry === null || contents === null) return;
		void this.flush(entry).then(() => {
			if (this.contentsOf(entry) !== contents) return;
			if (ignoreCache) contents.reloadIgnoringCache();
			else contents.reload();
		});
	}

	public async restartWithoutTabs(beforeRelaunch: () => void): Promise<void> {
		this.handingBack = true;
		try {
			await this.prepareRestart();
			await this.writeHandback();
		} catch (error) {
			this.handingBack = false;
			throw error;
		}
		beforeRelaunch();
		relaunchAndExit();
	}

	private handbackCandidates(): Array<string> {
		return this.boundEntries()
			.filter((entry) => !entry.signingOut)
			.sort((left, right) => right.lastFocusedAt - left.lastFocusedAt)
			.map((entry) => entry.accountKey as string);
	}

	private async writeHandback(): Promise<void> {
		await Promise.all([this.handbackTail, this.stripSaveTail]);
		const accountKey = await firstSignedInAccountKey(this.storage, this.handbackCandidates());
		const entry = accountKey === null ? null : this.entryByAccountKey(accountKey);
		const handedBack = await writeHandbackKeys(this.storage, accountKey);
		this.mirroredAccountKey = accountKey;
		await handBackPrivateSettings(
			this.storage,
			handedBack ? accountKey : null,
			this.boundEntries().map((bound) => bound.accountKey as string),
		).catch((error: unknown) => {
			log.warn('Failed to hand the tab settings back to the single window', {error});
		});
		await this.storage.setEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_HANDED_BACK_KEY, SHELL_TABS_HANDED_BACK_VALUE);
		await this.directories.clearAll();
		if (!handedBack) {
			log.info('Turned tabs off with no signed-in account');
			return;
		}
		if (entry?.lastRoute != null) recordDesktopLastRoute(app.getPath('userData'), entry.lastRoute);
		log.info('Handed the last focused account back to the single window');
	}

	public accountRecordChanged(accountKey: string): void {
		const entry = this.entryByAccountKey(accountKey);
		if (entry === null) return;
		this.syncHandback(accountKey === this.mirroredAccountKey);
		void this.refreshLabel(entry, accountKey);
	}

	private async refreshLabel(entry: AccountEntry, accountKey: string): Promise<void> {
		entry.labelReads += 1;
		const read = entry.labelReads;
		const account = await this.storage.getAccount(accountKey).catch((error: unknown) => {
			log.warn('Could not read an account record to refresh its rail label', {error});
			return null;
		});
		if (account === null || entry.removed || entry.labelReads !== read || entry.accountKey !== accountKey) return;
		const label = readAccountLabel(account);
		const previous = entry.label;
		if (label === null || (previous !== null && sameAccountLabel(previous, label))) return;
		entry.label = label;
		if (previous?.avatar !== label.avatar) {
			entry.avatarFetch?.abort();
			entry.avatarFetch = null;
			entry.avatarDataUrl = null;
			this.refreshAvatar(entry);
		}
		this.publishRail();
	}

	private syncHandback(force: boolean): void {
		if (this.handingBack) return;
		const candidates = this.handbackCandidates();
		this.handbackTail = this.handbackTail
			.then(async () => {
				const accountKey = await firstSignedInAccountKey(this.storage, candidates);
				if (!force && accountKey === this.mirroredAccountKey) return;
				await writeHandbackKeys(this.storage, accountKey);
				this.mirroredAccountKey = accountKey;
			})
			.then(
				() => undefined,
				(error: unknown) => {
					log.warn('Failed to keep the single window session in step with the tabs', {error});
				},
			);
	}

	public flushAll(): Promise<void> {
		const strip = this.strip?.contents() ?? null;
		return Promise.all([
			...this.entries.map((entry) => this.flush(entry)),
			strip === null ? undefined : this.flushContents(strip, DESKTOP_STRIP_CHANNELS.flush),
		])
			.then(() => this.stripSaveTail)
			.then(() => undefined);
	}

	public flushBootStateAll(timeoutMs: number): Promise<void> {
		return Promise.all(this.entries.map((entry) => this.flushBootState(entry, timeoutMs))).then(() => undefined);
	}

	private async flushBootState(entry: AccountEntry, timeoutMs: number): Promise<void> {
		const contents = this.contentsOf(entry);
		if (entry.kind !== 'bound' || contents === null) return;
		const result = await requestBootStateFlush(contents, timeoutMs, {frame: entry === this.active});
		log.info('Flushed the boot state of an account view', {result});
	}

	public accountSessions(): Array<Electron.Session> {
		return this.entries.map((entry) => session.fromPartition(entry.partition));
	}

	public hasActiveCall(): boolean {
		return this.lease.stateKind() !== 'idle';
	}

	private readonly onFirstContentPainted = (event: Electron.IpcMainEvent): void => {
		const entry = this.byContentsId.get(event.sender.id);
		if (entry === undefined || event.senderFrame?.parent != null) return;
		if (entry === this.active) this.markContentPainted?.();
	};

	private readonly onFlushDone = (event: Electron.IpcMainEvent, id: unknown): void => {
		const inFlight = this.flushes.get(event.sender.id);
		if (inFlight === undefined) return;
		if (inFlight.id !== id) {
			log.info('Dropped a flush reply for an older flush');
			return;
		}
		inFlight.finish();
	};

	private newEntry(
		kind: 'pending' | 'bound',
		accountKey: string | null,
		partition: string,
		label: AccountLabel | null,
	): AccountEntry {
		return {
			viewId: newViewId(),
			kind,
			accountKey,
			partition,
			phase: 'unloaded',
			unloading: false,
			generation: 0,
			view: null,
			lastFocusedAt: 0,
			crashTimes: [],
			pendingScopes: new Set(),
			globalOverlay: new Map(),
			label,
			labelReads: 0,
			avatarDataUrl: null,
			avatarFetch: null,
			signIn: null,
			signInInstanceKey: null,
			signOutTimer: null,
			switchPrompt: false,
			deferredDeliveries: [],
			stripShowWait: null,
			shownTabId: null,
			stripTabList: null,
			theme: null,
			uiScale: 1,
			lastRoute: null,
			tabClosable: false,
			trayState: {},
			directMessagesAvailable: null,
			signingOut: false,
			removed: false,
			directoryCapturedAt: 0,
		};
	}

	private focusEntry(entry: AccountEntry | null, options: FocusOptions = {}): void {
		if (entry === null || entry.removed || this.frame === null) return;
		if (this.handingBack) {
			log.info('Kept the focused account while the tabs hand the workspace back');
			return;
		}
		const previous = this.active;
		if (previous !== null && previous !== entry) {
			this.recent = previous;
			const previousContents = this.contentsOf(previous);
			if (previousContents !== null) stopGlobalShortcutCaptureFor(previousContents.id);
			if (Date.now() - previous.directoryCapturedAt > DIRECTORY_CAPTURE_INTERVAL_MS) {
				void this.captureDirectory(previous);
			}
		}
		this.active = entry;
		entry.lastFocusedAt = Date.now();
		this.applyTrayState(entry, false);
		setDirectMessagesAvailable(entry.directMessagesAvailable ?? true);
		if (entry.phase === 'unloaded' || (entry.phase === 'crashed' && !this.isCrashLooping(entry))) {
			this.loadEntry(entry);
		}
		this.syncRail();
		this.applyUiScale(entry.uiScale);
		this.frame.show(entry.view, entry.phase === 'crashed', options.painted ?? null);
		if (entry.kind === 'bound') {
			this.persist();
			this.syncHandback(false);
			if (options.fromStrip !== true && previous !== entry) this.requestStripShow(entry);
		}
		this.strip?.publishDownloads();
		this.applyActiveTheme();
	}

	private loadEntry(entry: AccountEntry): void {
		if (entry.phase !== 'unloaded' && entry.phase !== 'crashed') {
			log.warn('Refused to load a view that is not unloaded or crashed', {phase: entry.phase});
			return;
		}
		entry.generation += 1;
		entry.phase = 'loading';
		entry.shownTabId = null;
		const ses = session.fromPartition(entry.partition);
		installAccountSession(ses, {
			runtimeScope: entry.viewId,
			allowedInstanceKey: () => this.bindingOf(entry).instanceKey,
			signedIn: () => entry.kind === 'bound',
		});
		const view = new WebContentsView({webPreferences: getAppViewWebPreferences(ses)});
		view.setBackgroundColor(getAppViewBackgroundColor(entry.theme ?? this.theme()));
		const contents = view.webContents;
		entry.view = view;
		this.frame?.fitBackgroundView(view);
		this.byContentsId.set(contents.id, entry);
		this.syncEngineHolds();
		registerDisplayMediaRequestHandler(
			ses,
			contents,
			() => entry === this.active && this.lease.holderViewId() === entry.viewId,
		);
		attachAppContentsHandlers(contents);
		let firstDocument = true;
		contents.on('did-navigate', () => {
			if (entry.view !== view) return;
			if (firstDocument) {
				firstDocument = false;
				return;
			}
			this.resetDocument(entry, contents, 'navigation');
		});
		contents.on('enter-html-full-screen', () => this.frame?.enterHtmlFullscreen(view));
		contents.on('leave-html-full-screen', () => this.frame?.leaveHtmlFullscreen(view));
		contents.on('did-create-window', (child) => {
			const childId = child.webContents.id;
			this.childOwners.set(childId, entry);
			child.once('closed', () => {
				if (this.childOwners.get(childId) === entry) this.childOwners.delete(childId);
			});
		});
		contents.on('did-finish-load', () => {
			if (entry.view !== view) return;
			if (entry.phase === 'loading') {
				entry.phase = 'ready';
				recomputeDesktopBadge();
				this.publishRail();
			}
			if (entry === this.active) {
				this.markContentPainted?.();
				this.warmBackgroundViews();
			}
			contents.send(DESKTOP_TABS_CHANNELS.layout, this.layoutState());
			if (entry.stripTabList !== null) contents.send(DESKTOP_TABS_CHANNELS.tabList, entry.stripTabList);
			if (
				entry === this.active &&
				entry.kind === 'bound' &&
				entry.stripShowWait === null &&
				!entry.deferredDeliveries.some((delivery) => delivery.show)
			) {
				this.requestStripShow(entry);
			}
			this.flushDeliveries(entry, contents);
		});
		contents.on('did-fail-load', (_event, errorCode, _errorDescription, _validatedURL, isMainFrame) => {
			if (entry.view !== view || !isMainFrame || errorCode === ABORTED_LOAD_ERROR_CODE) return;
			log.error('An account view failed to load a document', {errorCode});
			this.crash(entry, `did-fail-load:${errorCode}`);
		});
		contents.on('render-process-gone', (_event, details) => {
			if (entry.view !== view) {
				log.info('Ignored a renderer exit from an older load of this view');
				return;
			}
			log.error('An account view renderer stopped', {reason: details.reason});
			this.crash(entry, `render-process-gone:${details.reason}`);
		});
		void contents.loadURL(entry.kind === 'bound' ? DESKTOP_APP_LANDING_URL : LOGIN_URL).catch((error: unknown) => {
			log.warn('An account view failed to load its first document', {error});
		});
		this.refreshAvatar(entry);
		this.publishRail();
	}

	private isCrashLooping(entry: AccountEntry): boolean {
		const now = Date.now();
		return entry.crashTimes.filter((at) => now - at < CRASH_WINDOW_MS).length >= CRASH_AUTO_RELOAD_LIMIT;
	}

	private crash(entry: AccountEntry, reason: string): void {
		if (entry.phase !== 'loading' && entry.phase !== 'ready') {
			log.info('Ignored a crash for a view that is not loaded', {phase: entry.phase});
			return;
		}
		this.releaseView(entry, reason);
		const now = Date.now();
		entry.crashTimes = [...entry.crashTimes.filter((at) => now - at < CRASH_WINDOW_MS), now];
		entry.phase = 'crashed';
		if (entry === this.active && !this.isCrashLooping(entry)) {
			this.loadEntry(entry);
			this.frame?.show(entry.view, false);
		} else if (entry === this.active) {
			this.frame?.show(null, true);
		}
		recomputeDesktopBadge();
		this.publishRail();
	}

	private releaseDocument(entry: AccountEntry, contentsId: number | null, reason: string): void {
		this.lease.releaseView(entry.viewId);
		entry.tabClosable = false;
		entry.trayState = {};
		entry.directMessagesAvailable = null;
		entry.signInInstanceKey = null;
		entry.globalOverlay.clear();
		if (contentsId === null) return;
		this.flushes.get(contentsId)?.finish();
		releaseAllStreamingPriorityHeldBy(contentsId);
		stopNativeAudioCaptureFor(contentsId);
		stopGlobalShortcutCaptureFor(contentsId);
		drainPendingDisplayMediaRequestsFor(contentsId, reason);
	}

	private resetDocument(entry: AccountEntry, contents: Electron.WebContents, reason: string): void {
		entry.generation += 1;
		this.releaseDocument(entry, contents.id, reason);
		if (entry.accountKey !== null) forgetDesktopBadgeViewReport(entry.accountKey);
		contents.setAudioMuted(false);
		if (entry.phase === 'ready') entry.phase = 'loading';
		log.info('An account view started a new document', {reason});
		recomputeDesktopBadge();
		this.publishRail();
	}

	private expireCallHolder(entry: AccountEntry | null): boolean {
		const contents = this.contentsOf(entry);
		if (entry === null || contents === null) return false;
		contents.setAudioMuted(true);
		releaseAllStreamingPriorityHeldBy(contents.id);
		stopNativeAudioCaptureFor(contents.id);
		drainPendingDisplayMediaRequestsFor(contents.id, 'voice-handover-timeout');
		void Promise.all([this.flush(entry), this.flushBootState(entry, BOOT_STATE_FLUSH_TIMEOUT_MS)]).then(() => {
			if (this.contentsOf(entry) === contents) contents.reload();
		});
		return true;
	}

	private destroyCallHolder(entry: AccountEntry | null): void {
		if (entry === null || entry.view === null) return;
		this.crash(entry, 'voice-handover-timeout');
	}

	private releaseView(entry: AccountEntry, reason: string): void {
		const view = entry.view;
		this.releaseDocument(entry, view === null || view.webContents.isDestroyed() ? null : view.webContents.id, reason);
		releaseRuntimeConfigScope(entry.viewId);
		if (entry.accountKey !== null) forgetDesktopBadgeViewReport(entry.accountKey);
		entry.view = null;
		this.syncEngineHolds();
		if (view === null) return;
		const contents = view.webContents;
		const contentsId = contents.id;
		closePopoutsOwnedBy(contentsId);
		for (const [childId, owner] of [...this.childOwners]) {
			if (owner === entry) this.childOwners.delete(childId);
		}
		this.byContentsId.delete(contentsId);
		this.frame?.detach(view);
		if (!contents.isDestroyed()) contents.close();
		log.info('Released an account view', {reason});
	}

	private canUnload(entry: AccountEntry | null): boolean {
		if (entry === null || entry.kind !== 'bound' || entry === this.active || entry.unloading) return false;
		if (entry.phase !== 'ready' && entry.phase !== 'loading') return false;
		const contents = this.contentsOf(entry);
		if (contents !== null && hasPopoutsOwnedBy(contents.id)) return false;
		return true;
	}

	private async requestUnload(entry: AccountEntry | null): Promise<void> {
		if (entry === null || !this.canUnload(entry)) return;
		const holdsCall = this.lease.holderViewId() === entry.viewId;
		if (holdsCall && !(await this.confirmLeaveCall(entry))) return;
		await this.unload(entry, 'user', holdsCall);
	}

	private async unload(entry: AccountEntry, reason: string, leaveCallConfirmed = false): Promise<void> {
		if (!this.canUnload(entry)) return;
		const view = entry.view;
		entry.unloading = true;
		try {
			await Promise.all([
				this.flush(entry),
				this.flushBootState(entry, BOOT_STATE_FLUSH_TIMEOUT_MS),
				this.captureDirectory(entry),
			]);
		} finally {
			entry.unloading = false;
		}
		if (entry.removed || entry.view !== view || (entry.phase !== 'ready' && entry.phase !== 'loading')) {
			log.info('Dropped an unload for a view that crashed or was replaced while it flushed');
			return;
		}
		if (entry === this.active || (!leaveCallConfirmed && this.lease.holderViewId() === entry.viewId)) {
			log.info('Kept a view that was focused or joined a call while it was unloading');
			return;
		}
		this.releaseView(entry, `unload:${reason}`);
		entry.phase = 'unloaded';
		recomputeDesktopBadge();
		this.publishRail();
	}

	private flush(entry: AccountEntry): Promise<void> {
		const contents = this.contentsOf(entry);
		return contents === null ? Promise.resolve() : this.flushContents(contents, DESKTOP_TABS_CHANNELS.flush);
	}

	private flushContents(contents: Electron.WebContents, channel: string): Promise<void> {
		const contentsId = contents.id;
		const inFlight = this.flushes.get(contentsId);
		if (inFlight !== undefined) return inFlight.done;
		let finish: () => void = () => undefined;
		const done = new Promise<void>((resolve) => {
			finish = (): void => {
				clearTimeout(timer);
				if (this.flushes.get(contentsId)?.done === done) this.flushes.delete(contentsId);
				resolve();
			};
		});
		const timer = setTimeout(finish, FLUSH_TIMEOUT_MS);
		this.nextFlushId += 1;
		const id = this.nextFlushId;
		this.flushes.set(contentsId, {id, done, finish});
		contents.send(channel, id);
		return done;
	}

	private async requestSignOut(entry: AccountEntry | null): Promise<void> {
		if (entry === null) return;
		if (entry.kind === 'pending') {
			if (this.boundEntries().length === 0) return;
			this.discardPending(entry);
			return;
		}
		if (this.lease.holderViewId() === entry.viewId && !(await this.confirmLeaveCall(entry))) return;
		const label = entry.label;
		const window = this.window;
		if (label === null || window === null) return;
		const {response} = await dialog.showMessageBox(window, {
			type: 'question',
			buttons: [t('desktop.tabs.menu.signOut'), t('desktop.tabs.cancel')],
			defaultId: 0,
			cancelId: 1,
			message: t('desktop.tabs.signOutTitle', {
				username: isolateBidiText(label.username),
				host: isolateBidiText(label.host),
			}),
			noLink: true,
		});
		if (response !== 0 || entry.removed || entry.signOutTimer !== null) return;
		const contents = this.contentsOf(entry);
		if (contents !== null && entry.phase === 'ready') {
			entry.signOutTimer = setTimeout(() => {
				entry.signOutTimer = null;
				log.warn('An account view did not finish signing out in time, signing out from the shell');
				void this.signOutFromShell(entry);
			}, SIGN_OUT_TIMEOUT_MS);
			contents.send(DESKTOP_TABS_CHANNELS.notice, DesktopTabsNotice.SIGN_OUT);
			return;
		}
		await this.signOutFromShell(entry);
	}

	private async signOutFromShell(entry: AccountEntry): Promise<void> {
		if (entry.removed || entry.kind !== 'bound') return;
		const accountKey = entry.accountKey as string;
		const instanceKey = accountKeyInstance(accountKey);
		const token = readAccountToken(await this.storage.getAccount(accountKey).catch(() => null));
		if (instanceKey !== null && token !== null) {
			const revoked = await revokeAccountToken(instanceKey, token, new AbortController().signal);
			if (!revoked) log.warn('Signed out locally after the instance did not confirm the sign-out');
		}
		await this.signOut(entry);
	}

	private disarmSignOutTimer(entry: AccountEntry): void {
		if (entry.signOutTimer !== null) clearTimeout(entry.signOutTimer);
		entry.signOutTimer = null;
	}

	private async signOut(entry: AccountEntry): Promise<void> {
		if (entry.removed || entry.kind !== 'bound') return;
		const accountKey = entry.accountKey as string;
		this.disarmSignOutTimer(entry);
		entry.avatarFetch?.abort();
		this.signingOutKeys.add(accountKey);
		this.releaseView(entry, 'sign-out');
		closeNotificationsForScope(entry.viewId);
		this.strip?.accountRemoved(accountRefFor(accountKey));
		const needsFocus = this.active === entry || this.active === null;
		this.removeEntry(entry);
		if (this.active === entry) this.active = null;
		if (this.recent === entry) this.recent = null;
		const next = needsFocus ? ([this.recent, ...this.entries].find((candidate) => candidate != null) ?? null) : null;
		if (this.entries.length === 0) {
			this.addAccount();
		} else if (next !== null) {
			this.focusEntry(next);
		} else {
			this.syncRail();
		}
		recomputeDesktopBadge();
		this.persist();
		this.syncHandback(false);
		this.publishRail();
		try {
			await this.seededPrivateScopes.get(accountKey)?.catch(() => undefined);
			this.seededPrivateScopes.delete(accountKey);
			await this.storage.deleteAccount(accountKey).catch((error: unknown) => {
				log.warn('Failed to delete a signed-out account record', {error});
			});
			for (const scope of [accountKey, shellTabsPrivateGlobalScope(accountKey)]) {
				await this.storage.clearAllForScope(scope).catch((error: unknown) => {
					log.warn('Failed to clear the stored data of a signed-out account', {error});
				});
			}
			await clearBootStateForAccount(accountKey);
			notifyAccountEngineAccountsChanged();
			const ses = session.fromPartition(entry.partition);
			await wipeAccountSession(ses);
			forgetAccountSession(ses);
		} finally {
			this.signingOutKeys.delete(accountKey);
			this.syncEngineHolds();
		}
		this.tombstones.push(entry.partition);
		this.persist();
	}

	private teardownPending(entry: AccountEntry): void {
		entry.signIn?.abort();
		this.releaseView(entry, 'sign-in-discarded');
		closeNotificationsForScope(entry.viewId);
		const ses = session.fromPartition(entry.partition);
		void wipeAccountSession(ses).finally(() => forgetAccountSession(ses));
		for (const scope of entry.pendingScopes) {
			if (!this.isStoredAccountKey(scope)) {
				void this.storage.clearAllForScope(scope).catch((error: unknown) => {
					log.warn('Failed to clear the stored data of a discarded sign-in', {error});
				});
			}
		}
		entry.pendingScopes.clear();
		this.removeEntry(entry);
	}

	private discardPending(entry: AccountEntry): void {
		if (entry.removed || entry.kind !== 'pending') return;
		const wasActive = this.active === entry;
		this.teardownPending(entry);
		if (this.active === entry) this.active = null;
		if (this.recent === entry) this.recent = null;
		if (wasActive) {
			const next = this.recent ?? this.entries[0] ?? null;
			if (next !== null) this.focusEntry(next);
			else this.addAccount();
		} else {
			this.syncRail();
			this.publishRail();
		}
	}

	private removeEntry(entry: AccountEntry): void {
		entry.removed = true;
		if (entry.kind === 'bound') {
			this.directories.forget(entry.accountKey as string);
			this.legacyReadFailed.delete(entry.accountKey as string);
		}
		entry.deferredDeliveries = [];
		if (entry.stripShowWait !== null) clearTimeout(entry.stripShowWait);
		entry.stripShowWait = null;
		const index = this.entries.indexOf(entry);
		if (index !== -1) this.entries.splice(index, 1);
	}

	private async confirmLeaveCall(entry: AccountEntry): Promise<boolean> {
		const window = this.window;
		const label = entry.label;
		if (window === null || label === null) return false;
		const channel = this.lease.holderChannel(entry.viewId) ?? '';
		const username = isolateBidiText(label.username);
		const {response} = await dialog.showMessageBox(window, {
			type: 'question',
			buttons: [t('desktop.tabs.leaveCall'), t('desktop.tabs.cancel')],
			defaultId: 1,
			cancelId: 1,
			message: t('desktop.tabs.leaveCallTitle'),
			detail:
				channel.length > 0
					? t('desktop.tabs.leaveCallBody', {username, channel: isolateBidiText(channel)})
					: t('desktop.tabs.leaveCallBodyNoChannel', {username}),
			noLink: true,
		});
		return response === 0;
	}

	private async confirmSwitchCalls(entry: AccountEntry): Promise<boolean> {
		const window = this.window;
		const holder = this.lease.otherHolder(entry.viewId);
		if (holder === null) return true;
		const label = this.entryByViewId(holder.viewId)?.label ?? null;
		if (window === null || label === null) return false;
		const values = {
			username: isolateBidiText(label.username),
			host: isolateBidiText(label.host),
			channel: isolateBidiText(holder.channel),
		};
		const {response} = await dialog.showMessageBox(window, {
			type: 'question',
			buttons: [t('desktop.tabs.switchCall'), t('desktop.tabs.cancel')],
			defaultId: 1,
			cancelId: 1,
			message: t('desktop.tabs.switchCallsTitle'),
			detail:
				holder.channel.length > 0
					? t('desktop.tabs.switchCallsBody', values)
					: t('desktop.tabs.switchCallsBodyNoChannel', values),
			noLink: true,
		});
		return response === 0;
	}

	private groupKeyOf(entry: AccountEntry): string {
		if (entry.kind === 'pending') return PENDING_GROUP_KEY;
		const instanceKey = accountKeyInstance(entry.accountKey as string) ?? '';
		return isOfficialInstanceHost(instanceKey) ? OFFICIAL_GROUP_KEY : instanceKey;
	}

	private normalizeOrder(): void {
		const groups = new Map<string, Array<AccountEntry>>();
		for (const entry of this.entries) {
			const key = this.groupKeyOf(entry);
			const group = groups.get(key) ?? [];
			group.push(entry);
			groups.set(key, group);
		}
		const rank = (key: string): number => {
			if (key === OFFICIAL_GROUP_KEY) return 0;
			if (key === PENDING_GROUP_KEY) return 2;
			return 1;
		};
		const ordered = [...groups.entries()]
			.sort(([left], [right]) => rank(left) - rank(right))
			.flatMap(([, group]) => group);
		this.entries.splice(0, this.entries.length, ...ordered);
	}

	private move(railId: string, toIndex: number): void {
		const entry = this.entryByViewId(railId);
		if (entry === null || entry.kind !== 'bound') return;
		const groupKey = this.groupKeyOf(entry);
		const groupIndexes = this.entries.flatMap((candidate, index) =>
			this.groupKeyOf(candidate) === groupKey ? [index] : [],
		);
		const from = this.entries.indexOf(entry);
		const target = Math.max(groupIndexes[0] ?? from, Math.min(groupIndexes.at(-1) ?? from, toIndex));
		if (from === target) return;
		this.entries.splice(from, 1);
		this.entries.splice(target, 0, entry);
		this.persist();
		this.publishRail();
	}

	public async confirmRestartEndingCall(reason: 'update' | 'restart'): Promise<boolean> {
		const window = this.window;
		if (!this.hasActiveCall() || window === null) return true;
		const {response} = await dialog.showMessageBox(window, {
			type: 'question',
			buttons: [
				t('desktop.tabs.updateRestart'),
				t(reason === 'update' ? 'desktop.tabs.updateLater' : 'desktop.tabs.cancel'),
			],
			defaultId: 1,
			cancelId: 1,
			message: t(reason === 'update' ? 'desktop.tabs.updateWithCallTitle' : 'desktop.tabs.restartTitle'),
			detail: t('desktop.tabs.updateWithCallBody'),
			noLink: true,
		});
		return response === 0;
	}

	public async confirmTurnTabsOff(): Promise<boolean> {
		const window = this.window;
		if (window === null) return false;
		const {response} = await dialog.showMessageBox(window, {
			type: 'question',
			buttons: [t('desktop.tabs.updateRestart'), t('desktop.tabs.notNow')],
			defaultId: 1,
			cancelId: 1,
			message: t('desktop.tabs.restartTitle'),
			detail: t(this.hasActiveCall() ? 'desktop.tabs.turnOffBodyWithCall' : 'desktop.tabs.turnOffBody'),
			noLink: true,
		});
		return response === 0;
	}

	public async prepareRestart(): Promise<void> {
		await Promise.all([
			this.flushAll(),
			this.flushBootStateAll(BOOT_STATE_FLUSH_TIMEOUT_MS),
			this.handingBack ? undefined : this.captureAllDirectories(),
		]);
		this.persist();
		await Promise.all([this.persistTail, this.directories.settled()]);
	}

	private captureAllDirectories(): Promise<unknown> {
		return Promise.all(this.entries.map((entry) => this.captureDirectory(entry)));
	}

	private async reloadForUpdate(closeAppWindows: () => Promise<void>): Promise<boolean> {
		let supported = false;
		try {
			supported = await getDesktopLocalAppProtocol().readServedPayloadSupportsTabs();
		} catch (error) {
			log.warn('Could not read the updated renderer payload', {error});
		}
		if (!supported) {
			log.warn('The updated renderer has no tabs support, restarting into a single window');
			await this.restartWithoutTabs(() => undefined);
			return true;
		}
		await closeAppWindows();
		await Promise.all([
			this.flushAll(),
			this.flushBootStateAll(BOOT_STATE_FLUSH_TIMEOUT_MS),
			this.captureAllDirectories(),
		]);
		const wasGlobal = this.globalStrip;
		const overlayWasSupported = this.overlaySupported;
		await this.resolvePayloadViews();
		this.frame?.reloadRail();
		if (overlayWasSupported && this.overlaySupported) this.frame?.overlay.reload();
		else this.frame?.overlay.setSupported(this.overlaySupported);
		if (wasGlobal && this.globalStrip) this.frame?.reloadStrip();
		this.syncStrip();
		this.reloadViews('module-update');
		return true;
	}

	private reloadViews(reason: string): void {
		this.warmed = false;
		for (const entry of this.entries) {
			if (entry.view === null) continue;
			this.releaseView(entry, reason);
			entry.phase = 'unloaded';
			if (entry === this.active) this.loadEntry(entry);
		}
		const active = this.active;
		if (active === null) return;
		if (active.phase === 'crashed') this.loadEntry(active);
		this.frame?.show(active.view, active.phase === 'crashed');
	}

	private async dropGlobalStrip(): Promise<void> {
		if (!this.globalStrip) return;
		this.globalStrip = false;
		this.syncStrip();
		this.pendingSwap?.resolve();
		this.pendingSwap = null;
		for (const entry of this.entries) {
			if (entry.stripShowWait !== null) clearTimeout(entry.stripShowWait);
			entry.stripShowWait = null;
		}
		await Promise.all([this.flushAll(), this.stripSaveTail, this.captureAllDirectories()]);
		if (this.frame === null) return;
		this.reloadViews('strip-gave-up');
		this.broadcastLayout();
	}

	private whenReady(
		entry: AccountEntry,
		deliver: (contents: Electron.WebContents) => void,
		route: string | null = null,
	): void {
		const contents = this.contentsOf(entry);
		if (contents !== null && entry.phase === 'ready' && entry.stripShowWait === null) {
			deliver(contents);
			return;
		}
		log.info('Kept a delivery until the account view is ready');
		entry.deferredDeliveries.push({route, show: false, deliver});
	}

	private flushDeliveries(entry: AccountEntry, contents: Electron.WebContents): void {
		if (entry.stripShowWait !== null) return;
		const deliveries = entry.deferredDeliveries;
		entry.deferredDeliveries = [];
		for (const delivery of deliveries) delivery.deliver(contents);
	}

	private requestStripShow(entry: AccountEntry): void {
		if (this.strip === null) return;
		this.stripFocus += 1;
		this.awaitStripShow(entry);
		this.strip.accountFocused({accountRef: accountRefFor(entry.accountKey as string), focus: this.stripFocus});
	}

	private awaitStripShow(entry: AccountEntry): void {
		if (entry.stripShowWait !== null) clearTimeout(entry.stripShowWait);
		entry.stripShowWait = setTimeout(() => {
			log.warn('The tab strip did not show a tab in time, delivering to the account view');
			const delivered = entry.deferredDeliveries.length > 0;
			this.endStripShowWait(entry);
			if (!delivered || entry !== this.active) return;
			this.stripFocus += 1;
			this.strip?.sendFront(true);
		}, STRIP_SHOW_WAIT_MS);
	}

	private endStripShowWait(entry: AccountEntry): void {
		if (entry.stripShowWait !== null) clearTimeout(entry.stripShowWait);
		entry.stripShowWait = null;
		const contents = this.contentsOf(entry);
		if (contents !== null && entry.phase === 'ready') this.flushDeliveries(entry, contents);
	}

	private layoutState(): DesktopTabsLayout {
		return {railVisible: this.railVisible(), railHidden: this.railHidden(), globalStrip: this.globalStrip};
	}

	private broadcastLayout(): void {
		const layout = this.layoutState();
		for (const contents of this.loadedContents()) {
			contents.send(DESKTOP_TABS_CHANNELS.layout, layout);
		}
		this.strip?.publish();
	}

	private refreshAvatar(entry: AccountEntry): void {
		const label = entry.label;
		const instanceKey = entry.accountKey === null ? null : accountKeyInstance(entry.accountKey);
		if (label === null || instanceKey === null || entry.avatarFetch !== null || entry.avatarDataUrl !== null) return;
		const controller = new AbortController();
		entry.avatarFetch = controller;
		void getDesktopLocalAppProtocol()
			.resolvePlanForRoute(instanceKey)
			.then((plan) => {
				const mediaEndpoint = plan?.endpoints.mediaEndpoint ?? null;
				return mediaEndpoint === null ? null : fetchAvatarDataUrl(label, mediaEndpoint, controller.signal);
			})
			.catch(() => null)
			.then((dataUrl) => {
				if (entry.avatarFetch !== controller) return;
				entry.avatarFetch = null;
				entry.avatarDataUrl = dataUrl;
				this.publishRail();
			});
	}

	private refreshInstanceIcons(): void {
		if (getTabsFeaturesSetting().railInstanceIcons !== true) return;
		for (const entry of this.boundEntries()) {
			const instanceKey = accountKeyInstance(entry.accountKey as string);
			if (instanceKey === null || this.instanceIcons.has(instanceKey) || this.instanceIconFetches.has(instanceKey)) {
				continue;
			}
			this.instanceIconFetches.add(instanceKey);
			void getDesktopLocalAppProtocol()
				.resolvePlanForRoute(instanceKey)
				.then((plan) => (plan?.iconUrl == null ? null : fetchInstanceIconDataUrl(plan.iconUrl)))
				.catch(() => null)
				.then((dataUrl) => {
					this.instanceIconFetches.delete(instanceKey);
					this.instanceIcons.set(instanceKey, dataUrl);
					this.publishRail();
				});
		}
	}

	private instanceIconOf(entry: AccountEntry): string | null {
		const instanceKey = entry.accountKey === null ? null : accountKeyInstance(entry.accountKey);
		return instanceKey === null ? null : (this.instanceIcons.get(instanceKey) ?? null);
	}

	private theme(): string {
		return this.active?.theme ?? getPrebootTheme() ?? 'dark';
	}

	private applyActiveTheme(): void {
		const theme = this.active?.theme ?? null;
		if (theme !== null) setPrebootTheme(theme);
		this.frame?.applyTheme();
		this.publishRail();
	}

	private railEntries(): Array<DesktopRailEntry> {
		return this.entries.map((entry) => this.railEntryOf(entry));
	}

	private railEntryOf(entry: AccountEntry): DesktopRailEntry {
		const counts =
			entry.kind === 'bound' ? desktopBadgeCountsFor(entry.accountKey as string) : {mentions: 0, unread: false};
		const label = entry.label;
		return {
			railId: entry.viewId,
			displayName: label?.displayName ?? '',
			username: label?.username ?? '',
			host: label?.host ?? '',
			selfHosted: label?.selfHosted ?? false,
			groupKey: this.groupKeyOf(entry),
			avatarDataUrl: entry.avatarDataUrl,
			instanceIconDataUrl: this.instanceIconOf(entry),
			unread: counts.unread,
			mentions: counts.mentions,
			voiceSince: this.lease.holderSince(entry.viewId),
			state: this.railState(entry),
			selected: entry === this.active,
		};
	}

	private railState(entry: AccountEntry): DesktopRailEntryState {
		if (entry.kind === 'pending') return 'pending';
		switch (entry.phase) {
			case 'ready':
				return 'ready';
			case 'loading':
				return 'loading';
			case 'crashed':
				return 'crashed';
			default:
				return 'unloaded';
		}
	}

	private syncEngineHolds(): void {
		const accountKeys = [
			...this.boundEntries()
				.filter((entry) => entry.view !== null && !entry.removed)
				.map((entry) => entry.accountKey as string),
			...this.signingOutKeys,
		];
		const joined = accountKeys.join('\n');
		if (joined === this.engineHeldKeys) return;
		this.engineHeldKeys = joined;
		holdAccountEngineShellAccounts(accountKeys);
	}

	public publishRail(): void {
		this.refreshInstanceIcons();
		this.rail?.publish();
		this.strip?.publish();
	}

	private persist(): void {
		const bound = this.boundEntries();
		const state: ShellTabsState = {
			version: SHELL_TABS_STATE_VERSION,
			railOrder: bound.map((entry) => entry.accountKey as string),
			partitionMap: Object.fromEntries(bound.map((entry) => [entry.accountKey as string, entry.partition])),
			lastFocused: this.active?.kind === 'bound' ? this.active.accountKey : (this.recent?.accountKey ?? null),
			tombstones: [...this.tombstones],
		};
		this.persistTail = this.persistTail
			.then(() => this.storage.setEntry(SHELL_TABS_STORAGE_SCOPE, SHELL_TABS_STATE_KEY, JSON.stringify(state)))
			.catch((error: unknown) => {
				log.warn('Failed to persist the tabs state', {error});
			});
	}

	private boundEntries(): Array<AccountEntry> {
		return this.entries.filter((entry) => entry.kind === 'bound');
	}

	private entryByViewId(viewId: string): AccountEntry | null {
		return this.entries.find((entry) => entry.viewId === viewId) ?? null;
	}

	private entryByAccountRef(accountRef: string): AccountEntry | null {
		return (
			this.entries.find(
				(entry) => entry.kind === 'bound' && !entry.removed && accountRefFor(entry.accountKey as string) === accountRef,
			) ?? null
		);
	}

	private entryByAccountKey(accountKey: string): AccountEntry | null {
		return this.entries.find((entry) => entry.kind === 'bound' && entry.accountKey === accountKey) ?? null;
	}

	private contentsOf(entry: AccountEntry | null): Electron.WebContents | null {
		const contents = entry?.view?.webContents;
		return contents === undefined || contents.isDestroyed() ? null : contents;
	}
}

let registry: AccountViewRegistry | null = null;

export function getAccountViewRegistry(): AccountViewRegistry | null {
	return registry;
}

export async function startAccountViewRegistry(
	storage: DesktopAppStorage,
	userDataPath: string,
	applyBadge: (badge: number) => void,
): Promise<AccountViewRegistry> {
	const created = new AccountViewRegistry(storage, userDataPath, applyBadge);
	await created.load();
	created.install();
	registry = created;
	return created;
}
