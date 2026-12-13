// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {getElectronAPI} from '@app/features/ui/utils/NativeUtils';
import type {LinuxAppMenuEntryState} from '@app/types/electron.d';

const logger = new Logger('LinuxAppMenuEntry');

export async function getLinuxAppMenuEntryState(): Promise<LinuxAppMenuEntryState | null> {
	const electronApi = getElectronAPI();
	if (!electronApi?.linuxAppMenuEntryGet) return null;
	try {
		return await electronApi.linuxAppMenuEntryGet();
	} catch (error) {
		logger.error('Failed to read the app menu entry state', error);
		return null;
	}
}

export async function setLinuxAppMenuEntryEnabled(enabled: boolean): Promise<LinuxAppMenuEntryState | null> {
	const electronApi = getElectronAPI();
	if (!electronApi?.linuxAppMenuEntrySet) return null;
	try {
		return await electronApi.linuxAppMenuEntrySet(enabled);
	} catch (error) {
		logger.error('Failed to update the app menu entry', error);
		return null;
	}
}

export async function dismissLinuxAppMenuEntryPrompt(): Promise<void> {
	try {
		await getElectronAPI()?.linuxAppMenuEntryDismissPrompt?.();
	} catch (error) {
		logger.error('Failed to save the app menu prompt choice', error);
	}
}
