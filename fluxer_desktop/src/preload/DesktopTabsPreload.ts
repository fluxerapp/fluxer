// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	DESKTOP_TABS_CHANNELS,
	type DesktopTabCommand,
	type DesktopTabDescriptorBatch,
	type DesktopTabsAnswerRequest,
	type DesktopTabsAPI,
	type DesktopTabsChannelAck,
	type DesktopTabsFeature,
	type DesktopTabsFeatures,
	type DesktopTabsFocusTarget,
	type DesktopTabsLayout,
	type DesktopTabsMode,
	type DesktopTabsNotice,
	type DesktopTabsOtherAccountNotification,
	type DesktopTabsRoute,
	type DesktopTabsSearchAccount,
	type DesktopTabsSearchAnswer,
	type DesktopTabsSearchRequest,
	type DesktopTabsShowTab,
	type DesktopTabsSplitPair,
	type DesktopTabsTabList,
	type DesktopTabsTabListEntry,
	type DesktopTabsTabRoute,
	type DesktopTabsVoiceAcquireRequest,
	type DesktopTabsVoiceAcquireResult,
	isDesktopTabsNewTabTarget,
	isDesktopTabsNotice,
	isDesktopTabsRefusal,
	readDesktopTabsFeatures,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {TABS_LIVE_SHARED_GLOBAL_STORAGE_KEYS} from '@fluxer/desktop_ipc/src/StorageContract';
import type {IpcRenderer, IpcRendererEvent} from 'electron';

function readMode(value: unknown): DesktopTabsMode {
	if (typeof value !== 'object' || value === null) return {enabled: false, refusal: null};
	const record = value as Record<string, unknown>;
	if (record.enabled !== true) {
		return {enabled: false, refusal: isDesktopTabsRefusal(record.refusal) ? record.refusal : null};
	}
	const binding = record.binding as Record<string, unknown> | undefined;
	if (binding === undefined || (binding.state !== 'bound' && binding.state !== 'pending')) {
		return {enabled: false, refusal: null};
	}
	return {
		enabled: true,
		binding: {
			state: binding.state,
			instanceKey: typeof binding.instanceKey === 'string' ? binding.instanceKey : null,
		},
		railVisible: record.railVisible === true,
		railHidden: record.railHidden === true,
		globalStrip: record.globalStrip === true,
	};
}

function subscribe<T>(
	renderer: IpcRenderer,
	channel: string,
	read: (value: unknown) => T | null,
	callback: (value: T) => void,
): () => void {
	const handler = (_event: IpcRendererEvent, value: unknown): void => {
		const parsed = read(value);
		if (parsed !== null) callback(parsed);
	};
	renderer.on(channel, handler);
	return () => {
		renderer.removeListener(channel, handler);
	};
}

function subscribeHeld<T>(
	renderer: IpcRenderer,
	channel: string,
	read: (value: unknown) => T | null,
): (callback: (value: T) => void) => () => void {
	const callbacks = new Set<(value: T) => void>();
	let held: T | null = null;
	renderer.on(channel, (_event: IpcRendererEvent, value: unknown): void => {
		const parsed = read(value);
		if (parsed === null) return;
		if (callbacks.size === 0) held = parsed;
		for (const callback of callbacks) callback(parsed);
	});
	return (callback) => {
		callbacks.add(callback);
		const value = held;
		held = null;
		if (value !== null) queueMicrotask(() => callback(value));
		return () => {
			callbacks.delete(callback);
		};
	};
}

function readGeneration(value: unknown): number | null {
	return typeof value === 'number' && Number.isSafeInteger(value) ? value : null;
}

function readSearchRequest(value: unknown): DesktopTabsAnswerRequest | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (
		typeof record.query !== 'string' ||
		typeof record.channelLimit !== 'number' ||
		typeof record.mentionLimit !== 'number' ||
		typeof record.mentionTypes !== 'object' ||
		record.mentionTypes === null
	) {
		return null;
	}
	const mentionTypes = record.mentionTypes as Record<string, unknown>;
	return {
		query: record.query,
		channelLimit: record.channelLimit,
		mentionLimit: record.mentionLimit,
		mentionTypes: {
			includeEveryone: mentionTypes.includeEveryone !== false,
			includeRoles: mentionTypes.includeRoles !== false,
		},
		directory: record.directory === true,
	};
}

function readAck(value: unknown): DesktopTabsChannelAck | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (typeof record.channelId !== 'string' || typeof record.messageId !== 'string') return null;
	return {channelId: record.channelId, messageId: record.messageId};
}

function readSplitPair(value: unknown): DesktopTabsSplitPair | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (
		typeof record.rightTabId !== 'string' ||
		typeof record.rightRoute !== 'string' ||
		typeof record.ratio !== 'number' ||
		!Number.isFinite(record.ratio) ||
		(record.focus !== 'left' && record.focus !== 'right')
	) {
		return null;
	}
	return {rightTabId: record.rightTabId, rightRoute: record.rightRoute, ratio: record.ratio, focus: record.focus};
}

function readShowTab(value: unknown): DesktopTabsShowTab | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (typeof record.tabId !== 'string' || typeof record.route !== 'string' || !record.route.startsWith('/')) {
		return null;
	}
	return {tabId: record.tabId, route: record.route, split: readSplitPair(record.split), adopt: record.adopt === true};
}

function readTabListEntry(value: unknown): DesktopTabsTabListEntry | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	return typeof record.tabId === 'string' && typeof record.route === 'string' && record.route.startsWith('/')
		? {tabId: record.tabId, route: record.route}
		: null;
}

function readTabList(value: unknown): DesktopTabsTabList | null {
	if (typeof value !== 'object' || value === null) return null;
	const record = value as Record<string, unknown>;
	if (!Array.isArray(record.tabs) || !isDesktopTabsNewTabTarget(record.newTabTarget)) return null;
	return {
		tabs: record.tabs.flatMap((entry: unknown) => {
			const tab = readTabListEntry(entry);
			return tab === null ? [] : [tab];
		}),
		newTabTarget: record.newTabTarget,
		atCap: record.atCap === true,
	};
}

function readAcquireResult(value: unknown): DesktopTabsVoiceAcquireResult {
	if (typeof value !== 'object' || value === null) return {granted: false};
	const record = value as Record<string, unknown>;
	const gen = readGeneration(record.gen);
	const since = typeof record.since === 'number' && Number.isFinite(record.since) ? record.since : null;
	return record.granted === true && gen !== null && since !== null ? {granted: true, gen, since} : {granted: false};
}

export function createDesktopTabsPreloadAPI(renderer: IpcRenderer): {tabs: DesktopTabsAPI} {
	const onShowTab = subscribeHeld(renderer, DESKTOP_TABS_CHANNELS.showTab, readShowTab);
	const onTabList = subscribeHeld(renderer, DESKTOP_TABS_CHANNELS.tabList, readTabList);
	return {
		tabs: {
			getMode: (): DesktopTabsMode => readMode(renderer.sendSync(DESKTOP_TABS_CHANNELS.getMode)),
			getEnabledSetting: (): boolean => renderer.sendSync(DESKTOP_TABS_CHANNELS.getEnabledSetting) === true,
			setEnabled: async (enabled: boolean): Promise<boolean> =>
				(await renderer.invoke(DESKTOP_TABS_CHANNELS.setEnabled, enabled)) === true,
			getFeatures: (): DesktopTabsFeatures =>
				readDesktopTabsFeatures(renderer.sendSync(DESKTOP_TABS_CHANNELS.getFeatures)) ?? {
					locationTabs: false,
					navigationBar: false,
					railInstanceIcons: false,
					globalTabs: false,
					tabGuildIcons: false,
				},
			setFeature: async (feature: DesktopTabsFeature, enabled: boolean): Promise<void> => {
				await renderer.invoke(DESKTOP_TABS_CHANNELS.setFeature, feature, enabled);
			},
			onFeatures: (callback: (features: DesktopTabsFeatures) => void): (() => void) =>
				subscribe(renderer, DESKTOP_TABS_CHANNELS.features, readDesktopTabsFeatures, callback),
			focusAccount: (target: DesktopTabsFocusTarget): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.focusAccount, target);
			},
			addAccount: (): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.addAccount);
			},
			showAccountsMenu: (): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.showAccountsMenu);
			},
			toggleRail: (): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.toggleRail);
			},
			cancelSignIn: (): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.cancelSignIn);
			},
			onLayout: (callback: (layout: DesktopTabsLayout) => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.layout,
					(value) =>
						typeof value === 'object' && value !== null
							? {
									railVisible: (value as Record<string, unknown>).railVisible === true,
									railHidden: (value as Record<string, unknown>).railHidden === true,
									globalStrip: (value as Record<string, unknown>).globalStrip === true,
								}
							: null,
					callback,
				),
			onNotice: (callback: (notice: DesktopTabsNotice) => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.notice,
					(value) => (isDesktopTabsNotice(value) ? value : null),
					callback,
				),
			onRoute: (callback: (route: DesktopTabsRoute) => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.route,
					(value) => {
						const path = typeof value === 'object' && value !== null ? (value as Record<string, unknown>).path : null;
						return typeof path === 'string' && path.startsWith('/') ? {path} : null;
					},
					callback,
				),
			onFlush: (callback: () => Promise<void> | void): (() => void) => {
				const handler = (_event: unknown, id: unknown): void => {
					if (typeof id !== 'number' || !Number.isSafeInteger(id)) return;
					void Promise.resolve()
						.then(callback)
						.catch(() => undefined)
						.finally(() => renderer.send(DESKTOP_TABS_CHANNELS.flushDone, id));
				};
				renderer.on(DESKTOP_TABS_CHANNELS.flush, handler);
				return () => {
					renderer.removeListener(DESKTOP_TABS_CHANNELS.flush, handler);
				};
			},
			reportTabClosable: (closable: boolean): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.tabClosable, closable === true);
			},
			reportUiScale: (scale: number): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.uiScale, scale);
			},
			search: async (request: DesktopTabsSearchRequest): Promise<ReadonlyArray<DesktopTabsSearchAccount>> => {
				const accounts: unknown = await renderer.invoke(DESKTOP_TABS_CHANNELS.search, {
					query: request.query,
					channelLimit: request.channelLimit,
					mentionLimit: request.mentionLimit,
					mentionTypes: {
						includeEveryone: request.mentionTypes.includeEveryone,
						includeRoles: request.mentionTypes.includeRoles,
					},
				});
				return Array.isArray(accounts) ? (accounts as Array<DesktopTabsSearchAccount>) : [];
			},
			onSearch: (
				answer: (request: DesktopTabsAnswerRequest) => DesktopTabsSearchAnswer | Promise<DesktopTabsSearchAnswer>,
			): (() => void) => {
				const handler = (_event: unknown, id: unknown, value: unknown): void => {
					const request = readSearchRequest(value);
					if (typeof id !== 'number' || !Number.isSafeInteger(id) || request === null) return;
					void Promise.resolve()
						.then(() => answer(request))
						.then(
							(result) => renderer.send(DESKTOP_TABS_CHANNELS.searchAnswer, id, result),
							() => renderer.send(DESKTOP_TABS_CHANNELS.searchAnswer, id, null),
						);
				};
				renderer.on(DESKTOP_TABS_CHANNELS.searchRequest, handler);
				return () => {
					renderer.removeListener(DESKTOP_TABS_CHANNELS.searchRequest, handler);
				};
			},
			openAccountRoute: (railId: string, path: string | null, newTab?: boolean): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.openAccountRoute, railId, path, newTab === true);
			},
			ackAccountChannel: async (railId: string, channelId: string, messageId: string): Promise<boolean> =>
				(await renderer.invoke(DESKTOP_TABS_CHANNELS.ackAccountChannel, railId, {channelId, messageId})) === true,
			onAckChannel: (answer: (ack: DesktopTabsChannelAck) => boolean | Promise<boolean>): (() => void) => {
				const handler = (_event: unknown, id: unknown, value: unknown): void => {
					const ack = readAck(value);
					if (typeof id !== 'number' || !Number.isSafeInteger(id) || ack === null) return;
					void Promise.resolve()
						.then(() => answer(ack))
						.then(
							(acked) => renderer.send(DESKTOP_TABS_CHANNELS.ackChannelAnswer, id, acked === true),
							() => renderer.send(DESKTOP_TABS_CHANNELS.ackChannelAnswer, id, false),
						);
				};
				renderer.on(DESKTOP_TABS_CHANNELS.ackChannel, handler);
				return () => {
					renderer.removeListener(DESKTOP_TABS_CHANNELS.ackChannel, handler);
				};
			},
			onAccountsChanged: (callback: () => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.accountsChanged,
					() => true,
					() => callback(),
				),
			onMarkAccountRead: (callback: () => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.markAccountRead,
					() => true,
					() => callback(),
				),
			onSharedStorageChanged: (callback: (key: string) => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.sharedStorageChanged,
					(value) => (typeof value === 'string' && TABS_LIVE_SHARED_GLOBAL_STORAGE_KEYS.has(value) ? value : null),
					callback,
				),
			storageImportCommitted: (): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.storageImportCommitted);
			},
			onShowTab,
			onTabList,
			onQuickSwitcher: (callback: () => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.quickSwitcher,
					() => true,
					() => callback(),
				),
			onSplitDrop: (callback: (side: DesktopTabsSplitPair['focus'] | null) => void): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.splitDrop,
					(value): {side: DesktopTabsSplitPair['focus'] | null} | null =>
						value === null || value === 'left' || value === 'right' ? {side: value} : null,
					({side}) => callback(side),
				),
			onOtherAccountNotification: (
				callback: (notification: DesktopTabsOtherAccountNotification) => void,
			): (() => void) =>
				subscribe(
					renderer,
					DESKTOP_TABS_CHANNELS.otherAccountNotification,
					(value) =>
						typeof value === 'object' && value !== null ? (value as DesktopTabsOtherAccountNotification) : null,
					callback,
				),
			reportTabShown: (tabId: string, path: string): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.tabShown, tabId, path);
			},
			reportTabRoute: (route: DesktopTabsTabRoute): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.tabRoute, {tabId: route.tabId, path: route.path, cause: route.cause});
			},
			reportTabDescriptors: (batch: DesktopTabDescriptorBatch): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.tabDescriptors, batch);
			},
			sendTabCommand: (command: DesktopTabCommand): void => {
				renderer.send(DESKTOP_TABS_CHANNELS.tabCommand, command);
			},
			voice: {
				acquire: async (request: DesktopTabsVoiceAcquireRequest): Promise<DesktopTabsVoiceAcquireResult> =>
					readAcquireResult(await renderer.invoke(DESKTOP_TABS_CHANNELS.voiceAcquire, {channel: request.channel})),
				release: (gen: number): void => {
					renderer.send(DESKTOP_TABS_CHANNELS.voiceRelease, gen);
				},
				onRevoked: (callback: (gen: number) => void): (() => void) =>
					subscribe(renderer, DESKTOP_TABS_CHANNELS.voiceRevoked, readGeneration, callback),
				ack: (gen: number): void => {
					renderer.send(DESKTOP_TABS_CHANNELS.voiceAck, gen);
				},
			},
		},
	};
}
