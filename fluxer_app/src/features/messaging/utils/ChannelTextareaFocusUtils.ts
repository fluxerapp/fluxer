// SPDX-License-Identifier: AGPL-3.0-or-later

import {CHANNEL_MESSAGE_ID_PREFIX} from '@app/features/messaging/utils/MessageNodeSelectors';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';

const JUMP_FOCUS_DELAY_MS = 300;
const JUMP_FOCUS_TIMEOUT_MS = 3000;

export function focusChannelTextareaAfterNavigation(channelId: string): void {
	const requestFocus = () => {
		ComponentBus.dispatch('FOCUS_TEXTAREA', {channelId});
	};
	window.requestAnimationFrame(requestFocus);
	window.setTimeout(requestFocus, 300);
}

export function focusChannelTextareaFromKeybind(channelId: string): void {
	ComponentBus.dispatch('FOCUS_TEXTAREA', {channelId, enterKeyboardMode: true});
}

export function focusChannelTextareaIfFocusLost(channelId: string): void {
	const focusIfLost = () => {
		const active = document.activeElement;
		if (active != null && active !== document.body && active.isConnected) return;
		ComponentBus.dispatch('FOCUS_TEXTAREA', {channelId});
	};
	window.requestAnimationFrame(focusIfLost);
	window.setTimeout(focusIfLost, 300);
}

export function focusMessageAfterJump(channelId: string, messageId: string): void {
	if (!KeyboardMode.keyboardModeEnabled) {
		focusChannelTextareaAfterNavigation(channelId);
		return;
	}
	const deadline = performance.now() + JUMP_FOCUS_TIMEOUT_MS;
	const attempt = () => {
		const article = document.getElementById(`${CHANNEL_MESSAGE_ID_PREFIX}-${channelId}-${messageId}`);
		if (article instanceof HTMLElement) {
			article.focus({preventScroll: true});
			return;
		}
		if (performance.now() < deadline) {
			window.requestAnimationFrame(attempt);
			return;
		}
		ComponentBus.dispatch('FOCUS_TEXTAREA', {channelId});
	};
	window.setTimeout(attempt, JUMP_FOCUS_DELAY_MS);
}
