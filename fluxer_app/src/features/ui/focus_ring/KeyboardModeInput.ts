// SPDX-License-Identifier: AGPL-3.0-or-later

import {isEditableElement} from '@app/features/app/keybindings/utils/EditableElement';
import FocusRingManager from '@app/features/ui/focus_ring/FocusRingManager';

const KEYBOARD_MODE_NAVIGATION_KEYS = new Set(['F6', 'ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight', 'Home', 'End']);
const TEXT_CARET_KEYS = new Set(['ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight', 'Home', 'End']);
const REFOCUS_THRESHOLD_MS = 100;

interface KeyboardModeInputHandlers {
	readonly onTab: (event: KeyboardEvent) => void;
	readonly onNavigationKey: () => void;
	readonly onPointer: (event: MouseEvent | PointerEvent) => void;
	readonly onLeave: () => void;
}

const isPointerFromRealDevice = (event: MouseEvent | PointerEvent): boolean => {
	if (!event.isTrusted) return false;
	if (event instanceof PointerEvent) return event.pointerType !== '';
	return event.detail > 0 || event.screenX !== 0 || event.screenY !== 0;
};

const shouldEnterKeyboardModeForKey = (event: KeyboardEvent): boolean => {
	if (!KEYBOARD_MODE_NAVIGATION_KEYS.has(event.key)) return false;
	if (event.ctrlKey || event.altKey || event.metaKey) return false;
	if (TEXT_CARET_KEYS.has(event.key) && isEditableElement(document.activeElement)) return false;
	return true;
};

export function listenForKeyboardMode(view: Window, handlers: KeyboardModeInputHandlers): () => void {
	let lastWindowFocusTime = view.document.hasFocus() ? 0 : -Infinity;
	const handleWindowFocused = () => {
		lastWindowFocusTime = performance.now();
	};
	const handleKeyDown = (event: KeyboardEvent) => {
		if (event.key === 'Tab') handlers.onTab(event);
		else if (shouldEnterKeyboardModeForKey(event)) handlers.onNavigationKey();
	};
	const handlePointer = (event: MouseEvent | PointerEvent) => {
		if (!isPointerFromRealDevice(event)) return;
		handlers.onPointer(event);
		if (performance.now() - lastWindowFocusTime > REFOCUS_THRESHOLD_MS) handlers.onLeave();
	};
	view.addEventListener('focus', handleWindowFocused);
	view.addEventListener('keydown', handleKeyDown, true);
	view.addEventListener('mousedown', handlePointer, true);
	view.addEventListener('pointerdown', handlePointer, true);
	return () => {
		view.removeEventListener('focus', handleWindowFocused);
		view.removeEventListener('keydown', handleKeyDown, true);
		view.removeEventListener('mousedown', handlePointer, true);
		view.removeEventListener('pointerdown', handlePointer, true);
	};
}

export function installFocusRingKeyboardMode(view: Window): () => void {
	FocusRingManager.setRingsEnabled(false);
	const enter = () => FocusRingManager.setRingsEnabled(true);
	return listenForKeyboardMode(view, {
		onTab: enter,
		onNavigationKey: enter,
		onPointer: () => undefined,
		onLeave: () => FocusRingManager.setRingsEnabled(false),
	});
}
