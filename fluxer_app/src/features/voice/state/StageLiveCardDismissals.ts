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

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	isDismissed(instanceId: string): boolean {
		return this.dismissed.includes(instanceId);
	}

	dismiss(instanceId: string): void {
		if (this.dismissed.includes(instanceId)) return;
		this.dismissed = [...this.dismissed, instanceId].slice(-MAX_REMEMBERED);
		AppStorage.setJSON(STORAGE_KEY, this.dismissed);
	}
}

export default new StageLiveCardDismissals();
