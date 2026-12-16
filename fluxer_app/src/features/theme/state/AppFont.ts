// SPDX-License-Identifier: AGPL-3.0-or-later

import {AppStorageKey} from '@app/features/platform/state/AppStorageKeys';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {
	APP_FONT_PREBOOT_MIRROR_STORAGE_KEY,
	readRawStorageItem,
	writeRawStorageItem,
} from '@app/features/platform/state/PrebootMirror';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {getNativePlatformSync} from '@app/features/ui/utils/NativeUtils';
import type {ValueOf} from '@fluxer/constants/src/ValueOf';
import {makeAutoObservable, reaction} from 'mobx';

export const AppFontKind = Object.freeze({
	FLUXER_SANS: 'fluxer_sans',
	SYSTEM: 'system',
} as const);

export type AppFontKind = ValueOf<typeof AppFontKind>;

function isAppFontKind(value: unknown): value is AppFontKind {
	return value === AppFontKind.FLUXER_SANS || value === AppFontKind.SYSTEM;
}

function getPlatformDefaultAppFont(): AppFontKind {
	return getNativePlatformSync() === 'windows' ? AppFontKind.SYSTEM : AppFontKind.FLUXER_SANS;
}

function readPrebootAppFont(): AppFontKind | null {
	const value = readRawStorageItem(APP_FONT_PREBOOT_MIRROR_STORAGE_KEY);
	return isAppFontKind(value) ? value : null;
}

class AppFontState {
	choice: AppFontKind | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makePersistent(this, AppStorageKey.APP_FONT, ['choice'], {syncAcrossTabs: true});
		this.migrateWindowsFont();
		if (!isAppFontKind(this.choice)) this.choice = this.font;
		reaction(
			() => this.font,
			(font) => writeRawStorageItem(APP_FONT_PREBOOT_MIRROR_STORAGE_KEY, font),
			{fireImmediately: true},
		);
	}

	private migrateWindowsFont(): void {
		const legacy = AppStorage.getJSON<{useFluxerSans?: unknown}>(AppStorageKey.WINDOWS_FONT_LEGACY);
		if (legacy == null) return;
		if (this.choice === null && legacy.useFluxerSans === true) this.choice = AppFontKind.FLUXER_SANS;
		AppStorage.removeItem(AppStorageKey.WINDOWS_FONT_LEGACY);
	}

	get font(): AppFontKind {
		if (isAppFontKind(this.choice)) return this.choice;
		return readPrebootAppFont() ?? getPlatformDefaultAppFont();
	}

	get usesSystemFont(): boolean {
		return this.font === AppFontKind.SYSTEM;
	}

	setFont(font: AppFontKind): void {
		this.choice = font;
	}
}

export default new AppFontState();
