// SPDX-License-Identifier: AGPL-3.0-or-later

import {makePersistent} from '@app/features/platform/utils/MobXPersistence';
import {initializeStore} from '@app/features/platform/utils/StoreInitialization';
import {makeAutoObservable} from 'mobx';

class VoiceSavedIdentity {
	enabled = false;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
		initializeStore(this, () => this.initPersistence());
	}

	private async initPersistence(): Promise<void> {
		await makePersistent(this, 'VoiceSavedIdentity', ['enabled']);
	}

	setEnabled(enabled: boolean): void {
		this.enabled = enabled;
	}
}

const voiceSavedIdentity = new VoiceSavedIdentity();

const DEVICE_IDENTITY_SAVED_KEY = 'voice.device_identity_saved';

export function noteDeviceVoiceIdentitySaved(): void {
	try {
		window.localStorage.setItem(DEVICE_IDENTITY_SAVED_KEY, '1');
	} catch {}
}

export function mayHoldSavedVoiceIdentity(): boolean {
	if (voiceSavedIdentity.enabled) return true;
	try {
		return window.localStorage.getItem(DEVICE_IDENTITY_SAVED_KEY) === '1';
	} catch {
		return true;
	}
}

export default voiceSavedIdentity;
