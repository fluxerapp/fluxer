// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ExpressionPickerTabType} from '@app/features/expressions/components/popouts/ExpressionPickerPopout';
import {AccountScopedWork} from '@app/features/platform/state/AccountScopedWork';
import {makeAutoObservable} from 'mobx';

class ExpressionPicker {
	isOpen = false;
	selectedTab: ExpressionPickerTabType = 'emojis';
	channelId: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	isOpenFor(channelId: string): boolean {
		return this.isOpen && this.channelId === channelId;
	}

	open(channelId: string, tab: ExpressionPickerTabType): void {
		this.isOpen = true;
		this.selectedTab = tab;
		this.channelId = channelId;
	}

	toggle(channelId: string, tab: ExpressionPickerTabType): void {
		if (this.isOpenFor(channelId) && this.selectedTab === tab) {
			this.isOpen = false;
			return;
		}
		this.open(channelId, tab);
	}

	setTab(tab: ExpressionPickerTabType): void {
		this.selectedTab = tab;
	}

	close(): void {
		this.isOpen = false;
	}

	closeFor(channelId: string): void {
		if (this.channelId === channelId) {
			this.isOpen = false;
		}
	}
}

const expressionPicker = new ExpressionPicker();

AccountScopedWork.registerCancellation(() => expressionPicker.close());

export default expressionPicker;
