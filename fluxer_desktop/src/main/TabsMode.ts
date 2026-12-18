// SPDX-License-Identifier: AGPL-3.0-or-later

import {getTabsEnabledSetting} from '@electron/common/DesktopConfig';
import {createChildLogger} from '@electron/common/Logger';
import {getDesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {isStagedHarvestReplanted, readStagedHarvest} from '@electron/main/LegacyOriginHarvestStore';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import {
	DESKTOP_LEGACY_IMPORT_MARKER_KEY,
	DesktopLegacyImportPhase,
	readDesktopLegacyImportPhase,
} from '@fluxer/desktop_ipc/src/StorageContract';

const log = createChildLogger('TabsMode');

let waitingForFirstImport = false;

export function isTabsModeRequested(): boolean {
	return getTabsEnabledSetting();
}

export async function resolveTabsMode(): Promise<boolean> {
	if (!getTabsEnabledSetting()) {
		return false;
	}
	const storage = getDesktopAppStorage();
	if (storage === null || !(await storage.getStoreStatus()).available) {
		log.warn('Tabs are on but the desktop app store is unavailable, starting a single window');
		return false;
	}
	const phase = readDesktopLegacyImportPhase(await storage.getMarker(DESKTOP_LEGACY_IMPORT_MARKER_KEY));
	if (phase !== DesktopLegacyImportPhase.DONE) {
		waitingForFirstImport = true;
		log.warn('Tabs are on but the account store has not finished its first import, starting a single window');
		return false;
	}
	if ((await readStagedHarvest()) !== null && !(await isStagedHarvestReplanted())) {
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
