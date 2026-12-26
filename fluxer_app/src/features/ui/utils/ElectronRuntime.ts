// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ElectronAPI} from '@app/types/electron.d';
import {
	DESKTOP_RESTART_REQUIRED_WORLD_KEY,
	type DesktopRestartRequiredBridge,
} from '@fluxer/desktop_ipc/src/RestartRequiredContract';

export function isElectron(): boolean {
	if (typeof window === 'undefined') return false;
	return (
		(
			window as {
				electron?: ElectronAPI;
			}
		).electron !== undefined
	);
}

export function hasUnavailableElectronNativeContext(): boolean {
	if (typeof window === 'undefined' || typeof navigator === 'undefined') return false;
	return (
		(
			window as {
				electron?: ElectronAPI | null;
			}
		).electron == null && /\bElectron\/\d+(?:\.\d+)*/.test(navigator.userAgent)
	);
}

export function getDesktopRestartRequiredBridge(): DesktopRestartRequiredBridge | null {
	if (typeof window === 'undefined') return null;
	return (
		(window as {[DESKTOP_RESTART_REQUIRED_WORLD_KEY]?: DesktopRestartRequiredBridge})[
			DESKTOP_RESTART_REQUIRED_WORLD_KEY
		] ?? null
	);
}
