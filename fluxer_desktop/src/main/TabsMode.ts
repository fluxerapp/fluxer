// SPDX-License-Identifier: AGPL-3.0-or-later

import {getTabsEnabledSetting, getTabsFeaturesSetting} from '@electron/common/DesktopConfig';
import {createChildLogger} from '@electron/common/Logger';
import {getDesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {isStagedHarvestReplanted, readStagedHarvest} from '@electron/main/LegacyOriginHarvestStore';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import {type DesktopTabsFeatures, DesktopTabsRefusal} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {
	DESKTOP_LEGACY_AUTHORITY_MARKER_KEY,
	DESKTOP_LEGACY_AUTHORITY_MARKER_VALUE,
	DESKTOP_LEGACY_IMPORT_MARKER_KEY,
	DesktopLegacyImportPhase,
	readDesktopLegacyImportPhase,
} from '@fluxer/desktop_ipc/src/StorageContract';

const log = createChildLogger('TabsMode');

let waitingForFirstImport = false;
let refusal: DesktopTabsRefusal | null = null;

export function getTabsRefusal(): DesktopTabsRefusal | null {
	return refusal;
}

export function recordTabsStartFailure(): void {
	refusal = DesktopTabsRefusal.START_FAILED;
}

export function isTabsModeRequested(): boolean {
	return getTabsEnabledSetting();
}

export async function resolveTabsMode(): Promise<boolean> {
	if (!getTabsEnabledSetting()) {
		return false;
	}
	refusal = null;
	const storage = getDesktopAppStorage();
	if (storage === null || !(await storage.getStoreStatus()).available) {
		refusal = DesktopTabsRefusal.STORE_UNAVAILABLE;
		log.warn('Tabs are on but the desktop app store is unavailable, starting a single window');
		return false;
	}
	const phase = readDesktopLegacyImportPhase(await storage.getMarker(DESKTOP_LEGACY_IMPORT_MARKER_KEY));
	const authority = await storage.getMarker(DESKTOP_LEGACY_AUTHORITY_MARKER_KEY);
	if (phase !== DesktopLegacyImportPhase.DONE || authority !== DESKTOP_LEGACY_AUTHORITY_MARKER_VALUE) {
		waitingForFirstImport = true;
		refusal = DesktopTabsRefusal.IMPORT_PENDING;
		log.warn('Tabs are on but the account store has not finished its first import, starting a single window');
		return false;
	}
	if ((await readStagedHarvest()) !== null && !(await isStagedHarvestReplanted())) {
		refusal = DesktopTabsRefusal.HARVEST_PENDING;
		log.warn('Tabs are on but a legacy import is still waiting to be restored, starting a single window');
		return false;
	}
	let supported = false;
	try {
		supported = await getDesktopLocalAppProtocol().readServedPayloadSupportsTabs();
	} catch (error) {
		log.warn('Could not read the renderer payload while deciding on tabs', {error});
	}
	if (!supported) {
		refusal = DesktopTabsRefusal.RENDERER_UNSUPPORTED;
		log.warn('Tabs are on but the installed renderer has no tabs support, starting a single window');
		return false;
	}
	log.info('Starting with tabs');
	return true;
}

export async function resolveTabsModeAfterFirstImport(): Promise<boolean> {
	if (!waitingForFirstImport) return false;
	waitingForFirstImport = false;
	return resolveTabsMode();
}

export function requestsGlobalStrip(features: DesktopTabsFeatures): boolean {
	return features.globalTabs === true && features.locationTabs;
}

export async function resolveGlobalStrip(
	features: DesktopTabsFeatures = getTabsFeaturesSetting(),
): Promise<'on' | 'off' | 'unknown'> {
	if (!requestsGlobalStrip(features)) return 'off';
	try {
		return (await getDesktopLocalAppProtocol().readServedPayloadSupportsGlobalTabs()) ? 'on' : 'off';
	} catch (error) {
		log.warn('Could not read the renderer payload while deciding on global tabs', {error});
		return 'unknown';
	}
}

export async function resolveShellOverlay(): Promise<boolean> {
	try {
		return await getDesktopLocalAppProtocol().readServedPayloadHasOverlay();
	} catch (error) {
		log.warn('Could not read the renderer payload while deciding on the shell overlay', {error});
		return false;
	}
}
