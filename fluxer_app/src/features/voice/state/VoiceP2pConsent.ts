// SPDX-License-Identifier: AGPL-3.0-or-later

import {AppStorageKey} from '@app/features/platform/state/AppStorageKeys';
import AppStorage from '@app/features/platform/state/PersistentStorage';
import {makeAutoObservable} from 'mobx';

class VoiceP2pConsent {
	agreedChannelId: string | null = null;
	pendingChannelId: string | null = null;
	relayOnlyChoice: boolean | null = null;
	seq = Date.now();

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	agree(channelId: string): void {
		this.pendingChannelId = channelId;
		this.seq += 1;
	}

	commit(channelId: string): void {
		this.agreedChannelId = this.isAgreed(channelId) ? channelId : null;
		this.pendingChannelId = null;
		this.seq += 1;
	}

	isAgreed(channelId: string): boolean {
		return this.agreedChannelId === channelId || this.pendingChannelId === channelId;
	}

	revoke(channelId: string): void {
		if (this.agreedChannelId === channelId) this.agreedChannelId = null;
		if (this.pendingChannelId === channelId) this.pendingChannelId = null;
		this.seq += 1;
	}

	clear(): void {
		this.agreedChannelId = null;
		this.pendingChannelId = null;
		this.seq += 1;
	}

	get relayOnly(): boolean {
		return this.relayOnlyChoice ?? AppStorage.getItem(AppStorageKey.VOICE_DIRECT_RELAY_ONLY) === '1';
	}

	setRelayOnly(relayOnly: boolean): void {
		this.relayOnlyChoice = relayOnly;
		this.seq += 1;
		if (relayOnly) AppStorage.setItem(AppStorageKey.VOICE_DIRECT_RELAY_ONLY, '1');
		else AppStorage.removeItem(AppStorageKey.VOICE_DIRECT_RELAY_ONLY);
	}
}

export default new VoiceP2pConsent();
