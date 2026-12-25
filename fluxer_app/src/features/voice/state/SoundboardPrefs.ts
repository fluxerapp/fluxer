// SPDX-License-Identifier: AGPL-3.0-or-later

import AppStorage from '@app/features/platform/state/PersistentStorage';
import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {makeAutoObservable} from 'mobx';

const STORAGE_KEY = 'SoundboardPrefs';
const LEGACY_STORAGE_KEY = 'EntranceSoundListenerPrefs';
const SOUNDBOARD_VOLUME_DEFAULT = 100;

function clampSoundboardVolume(volume: number): number {
	if (!Number.isFinite(volume)) return SOUNDBOARD_VOLUME_DEFAULT;
	return Math.max(0, Math.min(100, volume));
}

interface LegacyListenerPrefs {
	localMutes?: unknown;
	playOthersEntranceSounds?: unknown;
}

class SoundboardPrefs {
	soundboardVolume = SOUNDBOARD_VOLUME_DEFAULT;
	soundboardMuted: Record<string, boolean> = {};
	playOthersEntranceSounds = true;

	constructor() {
		makeAutoObservable(this, {isSoundboardMuted: false}, {autoBind: true});
		initializeStore(this, () => this.initPersistence());
	}

	private adoptLegacyPrefs(): void {
		if (AppStorage.getItem(STORAGE_KEY) !== null) return;
		const legacy = AppStorage.getJSON<LegacyListenerPrefs>(LEGACY_STORAGE_KEY);
		if (legacy === null || typeof legacy !== 'object') return;
		if (legacy.localMutes !== null && typeof legacy.localMutes === 'object') {
			const muted: Record<string, boolean> = {};
			for (const [userId, value] of Object.entries(legacy.localMutes)) {
				if (value === true) muted[userId] = true;
			}
			this.soundboardMuted = muted;
		}
		if (typeof legacy.playOthersEntranceSounds === 'boolean') {
			this.playOthersEntranceSounds = legacy.playOthersEntranceSounds;
		}
	}

	private async initPersistence(): Promise<void> {
		this.adoptLegacyPrefs();
		await makePersistent(this, STORAGE_KEY, ['soundboardVolume', 'soundboardMuted', 'playOthersEntranceSounds']);
		AppStorage.removeItem(LEGACY_STORAGE_KEY);
	}

	isSoundboardMuted(userId: string): boolean {
		return this.soundboardMuted[userId] === true;
	}

	setSoundboardMuted(userId: string, muted: boolean): void {
		const next = {...this.soundboardMuted};
		if (muted) next[userId] = true;
		else delete next[userId];
		this.soundboardMuted = next;
	}

	setSoundboardVolume(volume: number): void {
		this.soundboardVolume = clampSoundboardVolume(volume);
	}

	setPlayOthersEntranceSounds(play: boolean): void {
		this.playOthersEntranceSounds = play;
	}

	resetListenerDefaults(): void {
		this.soundboardVolume = SOUNDBOARD_VOLUME_DEFAULT;
		this.playOthersEntranceSounds = true;
	}
}

export default new SoundboardPrefs();
