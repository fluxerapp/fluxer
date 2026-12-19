// SPDX-License-Identifier: AGPL-3.0-or-later

import {adoptSharedAppStorageChange, flushAppStorageWrites} from '@app/features/platform/state/PersistentStorage';
import {getElectronAPI, isCanaryDesktop} from '@app/features/ui/utils/NativeUtils';
import type {DesktopTabsAPI, DesktopTabsMode, DesktopTabsRefusal} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {makeAutoObservable} from 'mobx';

let resolvedMode: DesktopTabsMode | null = null;
let requestedAtLaunch = false;
let storageBridgeInstalled = false;

export function getDesktopTabsBridge(): DesktopTabsAPI | null {
	const electron = getElectronAPI();
	if (electron?.capabilities?.tabs !== true || electron.tabs === undefined) {
		return null;
	}
	return electron.tabs;
}

export function getDesktopTabsMode(): DesktopTabsMode {
	if (resolvedMode === null) {
		const bridge = getDesktopTabsBridge();
		resolvedMode = bridge?.getMode() ?? {enabled: false, refusal: null};
		requestedAtLaunch = bridge?.getEnabledSetting() ?? false;
	}
	return resolvedMode;
}

export function didDesktopTabsFailToStart(): boolean {
	return !getDesktopTabsMode().enabled && requestedAtLaunch;
}

export function getDesktopTabsRefusal(): DesktopTabsRefusal | null {
	const mode = getDesktopTabsMode();
	return mode.enabled ? null : (mode.refusal ?? null);
}

export function isDesktopTabsActive(): boolean {
	const mode = getDesktopTabsMode();
	return mode.enabled && mode.binding.state === 'bound';
}

export function isDesktopTabsView(): boolean {
	return getDesktopTabsMode().enabled;
}

export function canToggleDesktopTabs(): boolean {
	const bridge = getDesktopTabsBridge();
	return bridge !== null && (isCanaryDesktop() || bridge.getEnabledSetting());
}

export function installDesktopTabsStorageBridge(): void {
	const bridge = getDesktopTabsBridge();
	if (storageBridgeInstalled || bridge === null || !isDesktopTabsView()) return;
	storageBridgeInstalled = true;
	bridge.onFlush(() => flushAppStorageWrites());
	bridge.onSharedStorageChanged((key) => {
		void adoptSharedAppStorageChange(key);
	});
}

export async function startDesktopTabsAfterFirstImport(): Promise<void> {
	const bridge = getDesktopTabsBridge();
	if (bridge === null || isDesktopTabsView() || !bridge.getEnabledSetting()) return;
	await flushAppStorageWrites();
	bridge.storageImportCommitted();
}

class DesktopTabsSetting {
	enabled = getDesktopTabsBridge()?.getEnabledSetting() ?? false;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	refresh(): void {
		this.enabled = getDesktopTabsBridge()?.getEnabledSetting() ?? false;
	}
}

export const desktopTabsSetting = new DesktopTabsSetting();

class DesktopTabsLayout {
	railVisible = false;
	railHidden = false;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		const mode = getDesktopTabsMode();
		if (!mode.enabled) return;
		this.railVisible = mode.railVisible;
		this.railHidden = mode.railHidden === true;
		getDesktopTabsBridge()?.onLayout((layout) => this.setLayout(layout.railVisible, layout.railHidden === true));
	}

	get hasAccountsMenu(): boolean {
		return this.railVisible || this.railHidden;
	}

	setLayout(railVisible: boolean, railHidden: boolean): void {
		this.railVisible = railVisible;
		this.railHidden = railHidden;
	}
}

export const desktopTabsLayout = new DesktopTabsLayout();
