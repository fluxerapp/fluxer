// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	getTabsEnabledSetting,
	getTabsFeaturesSetting,
	setTabsEnabledSetting,
	setTabsFeatureSetting,
} from '@electron/common/DesktopConfig';
import {createChildLogger} from '@electron/common/Logger';
import {
	type AccountViewRegistry,
	forgetStoredTabStrip,
	getAccountViewRegistry,
} from '@electron/main/AccountViewRegistry';
import {getDesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {readAccountRoute, readChannelAck, registerDesktopTabsSearchAnswers} from '@electron/main/DesktopTabsSearch';
import {createApplicationMenu, noteSingleWindowTabClosable} from '@electron/main/Menu';
import {
	isPrivilegedRendererDocumentSender,
	requirePrivilegedRendererDocumentSender,
} from '@electron/main/PrivilegedRendererDocuments';
import {getTabsRefusal, requestsGlobalStrip, resolveTabsModeAfterFirstImport} from '@electron/main/TabsMode';
import {sendToAppContentsOf} from '@electron/main/TabsViewLookup';
import {relaunchAndExit} from '@electron/main/Troubleshooting';
import {applyTitlebarScale, getMainWindow} from '@electron/main/Window';
import {
	DESKTOP_TABS_CHANNELS,
	type DesktopTabsFocusTarget,
	type DesktopTabsMode,
	isDesktopTabsFeature,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {ipcMain} from 'electron';

const log = createChildLogger('DesktopTabsIpc');

const MAX_SLOT = 9;
const UI_SCALE_MIN = 0.5;
const UI_SCALE_MAX = 2;

function readFocusTarget(value: unknown): DesktopTabsFocusTarget | null {
	if (typeof value !== 'object' || value === null || Array.isArray(value)) return null;
	const record = value as Record<string, unknown>;
	const keys = Object.keys(record);
	if (keys.length !== 1) return null;
	if (
		typeof record.slot === 'number' &&
		Number.isSafeInteger(record.slot) &&
		record.slot >= 1 &&
		record.slot <= MAX_SLOT
	) {
		return {slot: record.slot};
	}
	if (record.direction === 'next' || record.direction === 'prev' || record.direction === 'recent') {
		return {direction: record.direction};
	}
	if (record.mention === 'next') return {mention: 'next'};
	if (record.rail === true) return {rail: true};
	return null;
}

function modeFor(sender: Electron.WebContents): DesktopTabsMode {
	const registry = getAccountViewRegistry();
	const binding = registry?.bindingFor(sender) ?? null;
	if (registry === null) return {enabled: false, refusal: getTabsRefusal()};
	if (binding === null) return {enabled: false, refusal: null};
	return {
		enabled: true,
		binding: {state: binding.state, instanceKey: binding.instanceKey},
		railVisible: registry.railVisible(),
		railHidden: registry.railHidden(),
		globalStrip: registry.globalStripOn(),
	};
}

function activeSender(registry: AccountViewRegistry, sender: Electron.WebContents, channel: string): boolean {
	if (registry.isActiveSender(sender)) return true;
	if (registry.bindingFor(sender) !== null)
		log.warn('Dropped a tabs request from an account view in the background', {channel});
	return false;
}

function activeBoundSender(
	registry: AccountViewRegistry,
	event: Pick<Electron.IpcMainInvokeEvent, 'senderFrame' | 'sender'>,
	channel: string,
): boolean {
	if (!isPrivilegedRendererDocumentSender(event)) {
		log.warn('Dropped a tabs request from a frame that is not the app document', {channel});
		return false;
	}
	if (!activeSender(registry, event.sender, channel)) return false;
	if (registry.bindingFor(event.sender)?.state === 'bound') return true;
	log.warn('Dropped a tabs request from a view that is not signed in', {channel});
	return false;
}

let registered = false;

async function leaveGlobalStrip(registry: AccountViewRegistry | null): Promise<void> {
	if (registry !== null) return registry.leaveGlobalStrip();
	const storage = getDesktopAppStorage();
	if (storage !== null) await forgetStoredTabStrip(storage);
}

export function registerDesktopTabsIpc(): void {
	if (registered) return;
	registered = true;
	ipcMain.on(DESKTOP_TABS_CHANNELS.getMode, (event) => {
		event.returnValue = modeFor(event.sender);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.getEnabledSetting, (event) => {
		event.returnValue = getTabsEnabledSetting();
	});
	ipcMain.handle(DESKTOP_TABS_CHANNELS.setEnabled, async (event, enabled: unknown) => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_TABS_CHANNELS.setEnabled);
		if (typeof enabled !== 'boolean') throw new TypeError('Tabs can only be turned on or off');
		const registry = getAccountViewRegistry();
		if (registry !== null && registry.bindingFor(event.sender)?.state !== 'bound') {
			throw new Error('Only a signed-in account view can change the tabs setting');
		}
		if (registry !== null && !registry.isActiveSender(event.sender)) {
			throw new Error('Only the account in front can change the tabs setting');
		}
		if (registry === null) {
			if (!enabled) await leaveGlobalStrip(null);
			setTabsEnabledSetting(enabled);
			log.info('Tabs setting changed, it applies on the next launch', {enabled});
			return true;
		}
		if (enabled || !(await registry.confirmTurnTabsOff())) return false;
		await registry.leaveGlobalStrip();
		await registry.restartWithoutTabs(() => {
			setTabsEnabledSetting(false);
			log.info('Turned tabs off, restarting');
		});
		return true;
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.getFeatures, (event) => {
		event.returnValue = getTabsFeaturesSetting();
	});
	ipcMain.handle(DESKTOP_TABS_CHANNELS.setFeature, async (event, feature: unknown, enabled: unknown) => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_TABS_CHANNELS.setFeature);
		if (!isDesktopTabsFeature(feature) || typeof enabled !== 'boolean') {
			throw new TypeError('Only a known tabs feature can be turned on or off');
		}
		const registry = getAccountViewRegistry();
		const features = {...getTabsFeaturesSetting(), [feature]: enabled};
		const leaving = requestsGlobalStrip(getTabsFeaturesSetting()) && !requestsGlobalStrip(features);
		const restart = registry !== null && (await registry.globalStripChangesWith(features));
		if (restart && !(await registry.confirmTurnTabsOff())) return;
		setTabsFeatureSetting(feature, enabled);
		log.info('Tabs feature setting changed', {feature, enabled});
		if (restart) {
			log.info('Global tabs changed, restarting');
			await registry.prepareRestart();
			if (leaving) await registry.leaveGlobalStrip();
			relaunchAndExit();
			return;
		}
		if (leaving) await leaveGlobalStrip(registry);
		const mainWindow = getMainWindow();
		if (mainWindow !== null) sendToAppContentsOf(mainWindow, DESKTOP_TABS_CHANNELS.features, getTabsFeaturesSetting());
		getAccountViewRegistry()?.publishRail();
		createApplicationMenu();
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.storageImportCommitted, (event) => {
		if (getAccountViewRegistry() !== null || !isPrivilegedRendererDocumentSender(event)) return;
		void resolveTabsModeAfterFirstImport()
			.then((ready) => {
				if (!ready) return;
				log.info('The first account import finished, restarting into tabs');
				relaunchAndExit();
			})
			.catch((error: unknown) => log.warn('Could not decide on tabs after the first import', {error}));
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.focusAccount, (event, value: unknown) => {
		const registry = getAccountViewRegistry();
		const target = readFocusTarget(value);
		if (registry === null || target === null || !activeSender(registry, event.sender, 'focusAccount')) return;
		registry.focusTarget(event.sender, target);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.addAccount, (event) => {
		const registry = getAccountViewRegistry();
		if (registry === null || !activeSender(registry, event.sender, 'addAccount')) return;
		registry.addAccount();
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.toggleRail, (event) => {
		const registry = getAccountViewRegistry();
		if (registry === null || !activeSender(registry, event.sender, 'toggleRail')) return;
		registry.toggleRail();
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.showAccountsMenu, (event) => {
		const registry = getAccountViewRegistry();
		if (registry === null || !activeSender(registry, event.sender, 'showAccountsMenu')) return;
		registry.showAccountsMenu(event.sender);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.cancelSignIn, (event) => {
		getAccountViewRegistry()?.cancelSignIn(event.sender);
	});
	ipcMain.handle(DESKTOP_TABS_CHANNELS.voiceAcquire, async (event, request: unknown) => {
		const registry = getAccountViewRegistry();
		if (registry === null) throw new Error('The call lease only exists with tabs');
		const channel =
			typeof request === 'object' && request !== null ? (request as Record<string, unknown>).channel : undefined;
		const result = await registry.voiceAcquire(event.sender, channel);
		if (result === null) throw new Error('Only a signed-in account view can join a call');
		return result;
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.voiceRelease, (event, gen: unknown) => {
		getAccountViewRegistry()?.voiceRelease(event.sender, gen);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.voiceAck, (event, gen: unknown) => {
		getAccountViewRegistry()?.voiceAck(event.sender, gen);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.tabClosable, (event, closable: unknown) => {
		const registry = getAccountViewRegistry();
		if (registry !== null) {
			registry.noteTabClosable(event.sender, closable === true);
			return;
		}
		if (event.sender === getMainWindow()?.webContents) noteSingleWindowTabClosable(closable === true);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.tabShown, (event, tabId: unknown, path: unknown) => {
		if (!isPrivilegedRendererDocumentSender(event)) return;
		getAccountViewRegistry()?.noteTabShown(event.sender, tabId, path);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.tabRoute, (event, route: unknown) => {
		if (!isPrivilegedRendererDocumentSender(event)) return;
		getAccountViewRegistry()?.relayTabRoute(event.sender, route);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.tabDescriptors, (event, batch: unknown) => {
		if (!isPrivilegedRendererDocumentSender(event)) return;
		getAccountViewRegistry()?.relayTabDescriptors(event.sender, batch);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.tabCommand, (event, command: unknown) => {
		if (!isPrivilegedRendererDocumentSender(event)) return;
		getAccountViewRegistry()?.relayTabCommand(event.sender, command);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.uiScale, (event, value: unknown) => {
		if (typeof value !== 'number' || !Number.isFinite(value) || !isPrivilegedRendererDocumentSender(event)) return;
		const scale = Math.max(UI_SCALE_MIN, Math.min(UI_SCALE_MAX, value));
		const registry = getAccountViewRegistry();
		if (registry !== null) {
			registry.reportUiScale(event.sender, scale);
			return;
		}
		const mainWindow = getMainWindow();
		if (mainWindow !== null && event.sender === mainWindow.webContents) applyTitlebarScale(mainWindow, scale);
	});
	registerDesktopTabsSearchAnswers();
	ipcMain.handle(DESKTOP_TABS_CHANNELS.search, async (event, request: unknown) => {
		const registry = getAccountViewRegistry();
		if (registry === null || !activeBoundSender(registry, event, 'search')) return [];
		return registry.searchOtherAccounts(event.sender, request);
	});
	ipcMain.on(DESKTOP_TABS_CHANNELS.openAccountRoute, (event, railId: unknown, path: unknown, newTab: unknown) => {
		const registry = getAccountViewRegistry();
		const route = path === null ? null : readAccountRoute(path);
		if (registry === null || typeof railId !== 'string' || (path !== null && route === null)) return;
		if (!activeBoundSender(registry, event, 'openAccountRoute')) return;
		registry.openAccountRoute(railId, route, newTab === true);
	});
	ipcMain.handle(DESKTOP_TABS_CHANNELS.ackAccountChannel, async (event, railId: unknown, value: unknown) => {
		const registry = getAccountViewRegistry();
		const ack = readChannelAck(value);
		if (registry === null || typeof railId !== 'string' || ack === null) return false;
		if (!activeBoundSender(registry, event, 'ackAccountChannel')) return false;
		return registry.ackAccountChannel(event.sender, railId, ack);
	});
}
