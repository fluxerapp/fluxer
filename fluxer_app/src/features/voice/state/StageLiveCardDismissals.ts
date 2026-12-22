// SPDX-License-Identifier: AGPL-3.0-or-later

import AppStorage from '@app/features/platform/state/PersistentStorage';
import {makeAutoObservable} from 'mobx';

const STORAGE_KEY = 'StageLiveCardDismissed';
const MAX_REMEMBERED = 50;

function readDismissed(): Array<string> {
	const stored = AppStorage.getJSON<unknown>(STORAGE_KEY);
	return Array.isArray(stored) ? stored.filter((value): value is string => typeof value === 'string') : [];
}

class StageLiveCardDismissals {
	private dismissed: Array<string> = readDismissed();
	private dismissedForSession: Array<string> = [];
	private cardChannels: Array<string> = [];

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	isDismissed(instanceId: string): boolean {
		return this.dismissed.includes(instanceId) || this.dismissedForSession.includes(instanceId);
	}

	dismiss(instanceId: string, remember = true): void {
		if (this.isDismissed(instanceId)) return;
		if (!remember) {
			this.dismissedForSession = [...this.dismissedForSession, instanceId].slice(-MAX_REMEMBERED);
			return;
		}
		this.dismissed = [...this.dismissed, instanceId].slice(-MAX_REMEMBERED);
		AppStorage.setJSON(STORAGE_KEY, this.dismissed);
	}

	isOnCard(channelId: string): boolean {
		return this.cardChannels.includes(channelId);
	}

	showOnCard(channelId: string): () => void {
		this.cardChannels = [...this.cardChannels, channelId];
		return () => this.hideFromCard(channelId);
	}

	private hideFromCard(channelId: string): void {
		const index = this.cardChannels.indexOf(channelId);
		if (index >= 0) this.cardChannels = this.cardChannels.filter((_, at) => at !== index);
	}

	restore(instanceId: string): void {
		this.dismissedForSession = this.dismissedForSession.filter((id) => id !== instanceId);
		if (!this.dismissed.includes(instanceId)) return;
		this.dismissed = this.dismissed.filter((id) => id !== instanceId);
		AppStorage.setJSON(STORAGE_KEY, this.dismissed);
	}
}

export default new StageLiveCardDismissals();
