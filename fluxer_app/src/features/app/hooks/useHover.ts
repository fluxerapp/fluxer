// SPDX-License-Identifier: AGPL-3.0-or-later

import ContextMenu from '@app/features/ui/state/ContextMenu';
import MediaViewer from '@app/features/ui/state/MediaViewer';
import Modal from '@app/features/ui/state/Modal';
import Popout from '@app/features/ui/state/Popout';
import {
	canUseWindowFocusedHoverControls,
	subscribeWindowHoverControlsChange,
} from '@app/features/ui/utils/WindowFocusInteractionGuard';
import {reaction} from 'mobx';
import type React from 'react';
import {useCallback, useEffect, useRef, useState} from 'react';

type HoverHook = [React.RefCallback<HTMLElement>, boolean];

const hoverResyncListeners = new Set<() => void>();
let disposeHoverResyncBridge: (() => void) | null = null;

function notifyHoverResyncListeners(): void {
	for (const listener of Array.from(hoverResyncListeners)) {
		listener();
	}
}

function readOverlayLayerSignature(): string {
	const contextMenuId = ContextMenu.contextMenu?.id ?? '';
	return `${MediaViewer.isOpen}:${Modal.modals.length}:${Popout.popoutOrder.length}:${contextMenuId}`;
}

export function subscribeHoverResync(listener: () => void): () => void {
	hoverResyncListeners.add(listener);
	if (disposeHoverResyncBridge == null) {
		const unsubscribeHoverControls = subscribeWindowHoverControlsChange(notifyHoverResyncListeners);
		const disposeOverlayReaction = reaction(readOverlayLayerSignature, notifyHoverResyncListeners);
		window.addEventListener('blur', notifyHoverResyncListeners);
		disposeHoverResyncBridge = () => {
			unsubscribeHoverControls();
			disposeOverlayReaction();
			window.removeEventListener('blur', notifyHoverResyncListeners);
		};
	}
	return () => {
		hoverResyncListeners.delete(listener);
		if (hoverResyncListeners.size > 0 || disposeHoverResyncBridge == null) return;
		disposeHoverResyncBridge();
		disposeHoverResyncBridge = null;
	};
}

export function isElementHoverable(element: Element | null): boolean {
	return element != null && canUseWindowFocusedHoverControls() && element.matches(':hover');
}

export const useHover = (delay = 0): HoverHook => {
	const [isHovering, setHovering] = useState(false);
	const hoveringRef = useRef(false);
	const previousNode = useRef<HTMLElement | null>(null);
	const timeoutId = useRef<NodeJS.Timeout | null>(null);
	const clearHoverTimeout = useCallback(() => {
		if (!timeoutId.current) return;
		clearTimeout(timeoutId.current);
		timeoutId.current = null;
	}, []);
	const sendHoverEvent = useCallback((next: boolean) => {
		if (hoveringRef.current === next) return;
		hoveringRef.current = next;
		setHovering(next);
	}, []);
	const handleMouseEnter = useCallback(() => {
		clearHoverTimeout();
		if (!canUseWindowFocusedHoverControls()) {
			sendHoverEvent(false);
			return;
		}
		timeoutId.current = setTimeout(() => {
			if (isElementHoverable(previousNode.current)) {
				sendHoverEvent(true);
			}
		}, delay);
	}, [clearHoverTimeout, delay, sendHoverEvent]);
	const handleMouseLeave = useCallback(() => {
		clearHoverTimeout();
		sendHoverEvent(false);
	}, [clearHoverTimeout, sendHoverEvent]);
	const resyncHover = useCallback(() => {
		clearHoverTimeout();
		if (!isElementHoverable(previousNode.current)) {
			sendHoverEvent(false);
			return;
		}
		timeoutId.current = setTimeout(() => {
			if (isElementHoverable(previousNode.current)) {
				sendHoverEvent(true);
			}
		}, delay);
	}, [clearHoverTimeout, delay, sendHoverEvent]);
	useEffect(() => {
		const unsubscribe = subscribeHoverResync(resyncHover);
		return () => {
			unsubscribe();
			clearHoverTimeout();
		};
	}, [clearHoverTimeout, resyncHover]);
	const customRef = useCallback(
		(node: HTMLElement | null) => {
			if (previousNode.current === node) return;
			if (previousNode.current) {
				previousNode.current.removeEventListener('mouseenter', handleMouseEnter);
				previousNode.current.removeEventListener('mouseleave', handleMouseLeave);
			}
			clearHoverTimeout();
			sendHoverEvent(false);
			previousNode.current = node;
			if (node) {
				node.addEventListener('mouseenter', handleMouseEnter);
				node.addEventListener('mouseleave', handleMouseLeave);
				if (node.matches(':hover')) handleMouseEnter();
			}
		},
		[clearHoverTimeout, handleMouseEnter, handleMouseLeave, sendHoverEvent],
	);
	return [customRef, isHovering];
};
