// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {installJumpSectionFocusMemory} from '@app/features/accessibility/utils/JumpSections';
import {
	CHANNEL_TEXTAREA_SELECTOR,
	isChannelTextareaElement,
	isEditableElement,
} from '@app/features/app/keybindings/utils/EditableElement';
import {useLocation} from '@app/features/platform/components/router/RouterReact';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import FocusRingManager from '@app/features/ui/focus_ring/FocusRingManager';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import {
	getActivatableFocusTarget,
	recordPointerActivationFocusTarget,
} from '@app/features/ui/utils/PointerActivationFocus';
import {observer} from 'mobx-react-lite';
import {useEffect, useLayoutEffect, useMemo} from 'react';

const FOCUS_TRAPPING_OVERLAY_SELECTOR = [
	'[role="dialog"]',
	'[role="alertdialog"]',
	'[role="menu"]',
	'[role="listbox"]',
	'[data-floating-ui-portal]',
	'[data-popouts-root]',
	'[data-rsbs-overlay]',
].join(',');

const isElementInert = (element: Element | null): boolean => element != null && element.closest('[inert]') != null;

const KEYBOARD_MODE_NAVIGATION_KEYS = new Set(['F6', 'ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight', 'Home', 'End']);
const TEXT_CARET_KEYS = new Set(['ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight', 'Home', 'End']);

const isNothingFocused = (active: Element | null): boolean =>
	active == null || active === document.body || active === document.documentElement;

const canRedirectTabToComposer = (
	composer: HTMLTextAreaElement | null,
	event: KeyboardEvent,
): composer is HTMLTextAreaElement => {
	if (event.shiftKey) return false;
	if (composer == null || composer.disabled || composer.getAttribute('aria-disabled') === 'true') return false;
	if (isElementInert(composer)) return false;
	const active = document.activeElement;
	if (!isNothingFocused(active) && !(isEditableElement(active) && isChannelTextareaElement(active))) return false;
	return !(active instanceof Element && active.closest(FOCUS_TRAPPING_OVERLAY_SELECTOR) != null);
};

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

export const KeyboardModeListener = observer(() => {
	const keyboardModeEnabled = KeyboardMode.keyboardModeEnabled;
	const location = useLocation();
	const isAuthRoute = useMemo(() => {
		const path = location.pathname;
		return (
			path.startsWith(Routes.LOGIN) ||
			path.startsWith(Routes.REGISTER) ||
			path.startsWith(Routes.FORGOT_PASSWORD) ||
			path.startsWith(Routes.RESET_PASSWORD) ||
			path.startsWith(Routes.RECOVER_ACCOUNT) ||
			path.startsWith(Routes.VERIFY_EMAIL) ||
			path.startsWith(Routes.AUTHORIZE_IP) ||
			path.startsWith(Routes.OAUTH_AUTHORIZE) ||
			path.startsWith('/invite/') ||
			path.startsWith('/gift/')
		);
	}, [location.pathname]);
	useEffect(() => {
		let lastWindowFocusTime = document.hasFocus() ? 0 : -Infinity;
		const REFOCUS_THRESHOLD_MS = 100;
		const handleWindowFocused = () => {
			lastWindowFocusTime = performance.now();
		};
		let pendingComposerTab: KeyboardEvent | null = null;
		const handleTab = (event: KeyboardEvent) => {
			if (!KeyboardMode.keyboardModeEnabled) {
				const composer = document.querySelector<HTMLTextAreaElement>(CHANNEL_TEXTAREA_SELECTOR);
				if (canRedirectTabToComposer(composer, event)) {
					event.preventDefault();
					ComponentBus.dispatch('FOCUS_TEXTAREA', {enterKeyboardMode: true});
					return;
				}
			}
			KeyboardMode.enterKeyboardMode(!isAuthRoute);
		};
		const handleKeyDown = (event: KeyboardEvent) => {
			if (event.key !== 'Tab') {
				if (shouldEnterKeyboardModeForKey(event)) KeyboardMode.enterKeyboardMode(false);
				return;
			}
			pendingComposerTab = null;
			const active = document.activeElement;
			if (isEditableElement(active) && isChannelTextareaElement(active)) {
				pendingComposerTab = event;
				return;
			}
			handleTab(event);
		};
		const handleComposerTabAfterDispatch = (event: KeyboardEvent) => {
			if (event !== pendingComposerTab) return;
			pendingComposerTab = null;
			if (event.defaultPrevented) return;
			handleTab(event);
		};
		const handlePointer = (event: MouseEvent | PointerEvent) => {
			if (!isPointerFromRealDevice(event)) return;
			recordPointerActivationFocusTarget(getActivatableFocusTarget(event.target));
			const timeSinceFocus = performance.now() - lastWindowFocusTime;
			if (timeSinceFocus > REFOCUS_THRESHOLD_MS) {
				KeyboardMode.exitKeyboardMode();
			}
		};
		window.addEventListener('focus', handleWindowFocused);
		window.addEventListener('keydown', handleKeyDown, true);
		window.addEventListener('keydown', handleComposerTabAfterDispatch);
		window.addEventListener('mousedown', handlePointer, true);
		window.addEventListener('pointerdown', handlePointer, true);
		return () => {
			window.removeEventListener('focus', handleWindowFocused);
			window.removeEventListener('keydown', handleKeyDown, true);
			window.removeEventListener('keydown', handleComposerTabAfterDispatch);
			window.removeEventListener('mousedown', handlePointer, true);
			window.removeEventListener('pointerdown', handlePointer, true);
		};
	}, [isAuthRoute]);
	useEffect(() => installJumpSectionFocusMemory(), []);
	useLayoutEffect(() => {
		FocusRingManager.setRingsEnabled(keyboardModeEnabled);
	}, [keyboardModeEnabled]);
	useEffect(() => {
		const pendingFrames = new Set<number>();
		const handlePointerActivation = (event: MouseEvent) => {
			if (event.detail === 0) return;
			const control = getActivatableFocusTarget(event.target);
			if (!control) return;
			recordPointerActivationFocusTarget(control);
			if (document.activeElement !== control) return;
			const frame = requestAnimationFrame(() => {
				pendingFrames.delete(frame);
				if (document.activeElement === control) {
					control.blur();
				}
			});
			pendingFrames.add(frame);
		};
		window.addEventListener('click', handlePointerActivation, true);
		return () => {
			window.removeEventListener('click', handlePointerActivation, true);
			for (const frame of pendingFrames) cancelAnimationFrame(frame);
			pendingFrames.clear();
		};
	}, []);
	return null;
});
