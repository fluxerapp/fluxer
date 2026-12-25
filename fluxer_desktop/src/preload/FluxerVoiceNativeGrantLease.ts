// SPDX-License-Identifier: AGPL-3.0-or-later

import {FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';

const FLUXER_VOICE_NATIVE_IDLE_LAUNCHES_STORAGE_KEY = 'fluxer_desktop.fluxer_voice_native_idle_launches';
const FLUXER_VOICE_NATIVE_COUNTED_LAUNCH_STORAGE_KEY = 'fluxer_desktop.fluxer_voice_native_counted_launch';
const FLUXER_VOICE_NATIVE_GRANT_IDLE_LAUNCH_LIMIT = 3;

export interface FluxerVoiceNativeGrantStorage {
	getItem(key: string): string | null;
	setItem(key: string, value: string): void;
	removeItem(key: string): void;
}

function readIdleLaunches(value: string | null): number {
	if (value === null) {
		return 0;
	}
	const launches = Number(value);
	return Number.isSafeInteger(launches) && launches >= 0 ? launches : FLUXER_VOICE_NATIVE_GRANT_IDLE_LAUNCH_LIMIT;
}

function forgetIdleLaunches(storage: FluxerVoiceNativeGrantStorage): void {
	storage.removeItem(FLUXER_VOICE_NATIVE_IDLE_LAUNCHES_STORAGE_KEY);
	storage.removeItem(FLUXER_VOICE_NATIVE_COUNTED_LAUNCH_STORAGE_KEY);
}

export function takeFluxerVoiceNativeGrant(
	storage: FluxerVoiceNativeGrantStorage,
	readLaunchId: () => string | null,
): boolean {
	if (storage.getItem(FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY) !== '1') {
		forgetIdleLaunches(storage);
		return false;
	}
	const launchId = readLaunchId();
	if (launchId === null || storage.getItem(FLUXER_VOICE_NATIVE_COUNTED_LAUNCH_STORAGE_KEY) === launchId) {
		return true;
	}
	const idleLaunches = readIdleLaunches(storage.getItem(FLUXER_VOICE_NATIVE_IDLE_LAUNCHES_STORAGE_KEY));
	if (idleLaunches >= FLUXER_VOICE_NATIVE_GRANT_IDLE_LAUNCH_LIMIT) {
		storage.removeItem(FLUXER_VOICE_NATIVE_GRANT_STORAGE_KEY);
		forgetIdleLaunches(storage);
		return false;
	}
	storage.setItem(FLUXER_VOICE_NATIVE_IDLE_LAUNCHES_STORAGE_KEY, String(idleLaunches + 1));
	storage.setItem(FLUXER_VOICE_NATIVE_COUNTED_LAUNCH_STORAGE_KEY, launchId);
	return true;
}

export function renewFluxerVoiceNativeGrant(storage: FluxerVoiceNativeGrantStorage): void {
	storage.removeItem(FLUXER_VOICE_NATIVE_IDLE_LAUNCHES_STORAGE_KEY);
}
