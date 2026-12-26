// SPDX-License-Identifier: AGPL-3.0-or-later

export const DESKTOP_RESTART_REQUIRED_WORLD_KEY = 'fluxerDesktopRestartRequired';
export const DESKTOP_APP_RELAUNCH_CHANNEL = 'desktop-app-relaunch';

export interface DesktopRestartRequiredBridge {
	restart(): Promise<void>;
}
