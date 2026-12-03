// SPDX-License-Identifier: AGPL-3.0-or-later

import {isEditableElement} from '@app/features/app/keybindings/utils/EditableElement';
import MessageFocus from '@app/features/messaging/state/MessageFocus';
import {getMessageSelector} from '@app/features/messaging/utils/MessageNodeSelectors';
import type {ScrollerHandle} from '@app/features/ui/components/Scroller';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import {type RefObject, useEffect, useRef} from 'react';

interface MessageListKeyboardNavigationOptions {
	containerRef?: RefObject<ScrollerHandle | HTMLElement | null>;
	channelId?: string;
	onFocusMessage?: (messageId: string) => void;
	onLoadMoreBefore?: () => void;
	onLoadMoreAfter?: () => void;
	onJumpToNewest?: () => void;
	hasMoreBefore?: boolean;
	hasMoreAfter?: boolean;
	isLoadingMore?: boolean;
	onEscape?: () => void;
	onNavigatePastNewest?: () => void;
	allowWhenInactive?: boolean;
	enterMessageActions?: boolean;
}

const MESSAGE_ACTIONS_SELECTOR = '[data-message-actions="true"]';
const MESSAGE_ACTION_TARGET_SELECTOR = `${MESSAGE_ACTIONS_SELECTOR} button:not([disabled]):not([aria-hidden="true"])`;
const ARROW_KEY_OWNER_SELECTOR =
	'[role="slider"], [role="listbox"], [role="menu"], [role="radiogroup"], [role="tablist"], [role="grid"], select, video, audio';

const getViewportElement = (value: ScrollerHandle | HTMLElement | null | undefined): HTMLElement | null => {
	if (!value) return null;
	if ('getViewportElement' in value && typeof value.getViewportElement === 'function') {
		return value.getViewportElement();
	}
	if (value instanceof HTMLElement) {
		return value;
	}
	return null;
};
const hasShortcutModifier = (event: KeyboardEvent): boolean =>
	event.altKey || event.ctrlKey || event.metaKey || event.shiftKey;

const getMessageArticle = (element: Element | null, channelId: string | undefined): HTMLElement | null => {
	const article = element?.closest<HTMLElement>(getMessageSelector(channelId));
	return article ?? null;
};

export function useMessageListKeyboardNavigation(options: MessageListKeyboardNavigationOptions): void {
	const optionsRef = useRef(options);
	optionsRef.current = options;
	const {containerRef, channelId} = options;
	useEffect(() => {
		const getMessageNodes = (): Array<HTMLElement> => {
			const container = getViewportElement(containerRef?.current ?? null);
			if (!container && containerRef) return [];
			const root = container ?? document;
			return Array.from(root.querySelectorAll<HTMLElement>(getMessageSelector(channelId)));
		};
		const hasFocusInside = (node: HTMLElement): boolean => {
			const activeElement = node.ownerDocument?.activeElement ?? document.activeElement;
			return activeElement != null && (activeElement === node || node.contains(activeElement));
		};
		const focusNode = (node: HTMLElement) => {
			const messageId = node.dataset.messageId;
			const {onFocusMessage} = optionsRef.current;
			if (messageId && onFocusMessage) {
				onFocusMessage(messageId);
				if (hasFocusInside(node)) return;
			}
			node.focus({preventScroll: true});
			node.scrollIntoView({block: 'nearest', inline: 'nearest'});
		};
		const resolveCurrentIndex = (nodes: Array<HTMLElement>): number => {
			const article = getMessageArticle(document.activeElement, channelId);
			if (article) return nodes.indexOf(article);
			const focusedId = MessageFocus.focusedMessageId;
			if (!focusedId) return -1;
			return nodes.findIndex((node) => node.dataset.messageId === focusedId);
		};
		const focusByDelta = (delta: number) => {
			const {onLoadMoreBefore, onLoadMoreAfter, onNavigatePastNewest, hasMoreBefore, hasMoreAfter, isLoadingMore} =
				optionsRef.current;
			const nodes = getMessageNodes();
			if (!nodes.length) return;
			let index = resolveCurrentIndex(nodes);
			if (index === -1) {
				index = delta > 0 ? -1 : nodes.length;
			}
			const nextIndex = index + delta;
			if (nextIndex < 0) {
				if (hasMoreBefore && onLoadMoreBefore && !isLoadingMore) onLoadMoreBefore();
				return;
			}
			if (nextIndex >= nodes.length) {
				if (hasMoreAfter && onLoadMoreAfter && !isLoadingMore) {
					onLoadMoreAfter();
				} else if (!hasMoreAfter && onNavigatePastNewest) {
					onNavigatePastNewest();
				}
				return;
			}
			const nextNode = nodes[nextIndex];
			if (nextNode) focusNode(nextNode);
		};
		const focusEdge = (edge: 'oldest' | 'newest') => {
			const {hasMoreAfter, onJumpToNewest} = optionsRef.current;
			if (edge === 'newest' && hasMoreAfter && onJumpToNewest) {
				onJumpToNewest();
				return;
			}
			const nodes = getMessageNodes();
			const node = edge === 'oldest' ? nodes[0] : nodes[nodes.length - 1];
			if (node) focusNode(node);
		};
		const focusMessageActions = (article: HTMLElement): boolean => {
			const target = article.querySelector<HTMLElement>(MESSAGE_ACTION_TARGET_SELECTOR);
			if (!target) return false;
			target.focus();
			return true;
		};
		const canHandleInsideContainer = (container: HTMLElement): boolean => {
			const activeElement = container.ownerDocument?.activeElement ?? document.activeElement;
			if (activeElement && container.contains(activeElement)) {
				return true;
			}
			if (activeElement != null && activeElement !== document.body && activeElement !== document.documentElement) {
				return false;
			}
			const focusedId = MessageFocus.focusedMessageId;
			if (focusedId && container.querySelector(getMessageSelector(channelId, focusedId)) != null) {
				return true;
			}
			return (
				optionsRef.current.allowWhenInactive === true &&
				KeyboardMode.keyboardModeEnabled &&
				(activeElement === document.body || activeElement === document.documentElement || !activeElement)
			);
		};
		const handleKeyDown = (event: KeyboardEvent) => {
			if (event.defaultPrevented) return;
			const activeElement = document.activeElement;
			if (isEditableElement(activeElement)) return;
			const isArrow = event.key === 'ArrowUp' || event.key === 'ArrowDown';
			const isEdge = event.key === 'Home' || event.key === 'End';
			const isActivation = event.key === 'Enter';
			const isEscape = event.key === 'Escape';
			if (!isArrow && !isEdge && !isActivation && !isEscape) return;
			if ((isArrow || isEdge || isActivation) && hasShortcutModifier(event)) return;
			const container = getViewportElement(containerRef?.current ?? null);
			if (containerRef && !container) return;
			if (container && !canHandleInsideContainer(container)) return;
			const article = getMessageArticle(activeElement, channelId);
			if ((isArrow || isEdge) && activeElement?.closest(ARROW_KEY_OWNER_SELECTOR)) return;
			if (isArrow) {
				event.preventDefault();
				KeyboardMode.enterKeyboardMode(false);
				focusByDelta(event.key === 'ArrowUp' ? -1 : 1);
				return;
			}
			if (isEdge) {
				event.preventDefault();
				KeyboardMode.enterKeyboardMode(false);
				focusEdge(event.key === 'Home' ? 'oldest' : 'newest');
				return;
			}
			const {enterMessageActions, onEscape} = optionsRef.current;
			if (isActivation) {
				if (enterMessageActions && article && activeElement === article && focusMessageActions(article)) {
					event.preventDefault();
				}
				return;
			}
			if (onEscape) {
				event.preventDefault();
				onEscape();
			}
		};
		window.addEventListener('keydown', handleKeyDown, true);
		return () => {
			window.removeEventListener('keydown', handleKeyDown, true);
		};
	}, [containerRef, channelId]);
}
