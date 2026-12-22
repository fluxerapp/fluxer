// SPDX-License-Identifier: AGPL-3.0-or-later

import KeyboardMode from '@app/features/ui/state/KeyboardMode';

export const CHANNEL_MESSAGE_ID_PREFIX = 'chat-messages';

const escapeSelectorValue = (value: string): string =>
	value.replace(/[\\"]/gu, '\\$&').replace(/[\n\r\f]/gu, (char) => `\\${char.charCodeAt(0).toString(16)} `);

export const getMessageSelector = (channelId?: string, messageId?: string): string => {
	const channelSelector = channelId ? `[data-channel-id="${escapeSelectorValue(channelId)}"]` : '[data-channel-id]';
	const messageSelector = messageId ? `[data-message-id="${escapeSelectorValue(messageId)}"]` : '[data-message-id]';
	return `${channelSelector}${messageSelector}`;
};

export const findMessageElement = (
	doc: Document | null | undefined,
	viewport: HTMLElement | null | undefined,
	channelId: string,
	messageId: string,
): HTMLElement | null => {
	const byId = doc?.getElementById(`${CHANNEL_MESSAGE_ID_PREFIX}-${channelId}-${messageId}`) ?? null;
	if (byId != null) {
		return byId as HTMLElement;
	}
	return viewport?.querySelector<HTMLElement>(getMessageSelector(channelId, messageId)) ?? null;
};

export const focusEnclosingMessage = (): boolean => {
	const active = document.activeElement;
	if (!(active instanceof HTMLElement)) return false;
	const article = active.closest<HTMLElement>(`[role="article"]${getMessageSelector()}`);
	if (!article || article === active) return false;
	article.focus({preventScroll: true});
	return true;
};

export const createEnclosingMessageReturnFocusRef = (anchorRef: {
	readonly current: HTMLElement | null;
}): {readonly current: HTMLElement | null} => {
	let messageElement: HTMLElement | null = null;
	return {
		get current(): HTMLElement | null {
			const found = anchorRef.current?.closest<HTMLElement>(`[role="article"]${getMessageSelector()}`);
			if (found) messageElement = found;
			if (messageElement != null && !messageElement.isConnected && messageElement.id) {
				messageElement = document.getElementById(messageElement.id) ?? messageElement;
			}
			return KeyboardMode.keyboardModeEnabled && messageElement?.isConnected ? messageElement : null;
		},
	};
};
