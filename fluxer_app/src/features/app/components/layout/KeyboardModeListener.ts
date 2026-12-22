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
import {listenForKeyboardMode} from '@app/features/ui/focus_ring/KeyboardModeInput';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';
import {
	defocusOnFocusTargetClick,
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
		const handleTabKeyDown = (event: KeyboardEvent) => {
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
		const stopListening = listenForKeyboardMode(window, {
			onTab: handleTabKeyDown,
			onNavigationKey: () => KeyboardMode.enterKeyboardMode(false),
			onPointer: (event) => recordPointerActivationFocusTarget(getActivatableFocusTarget(event.target)),
			onLeave: () => KeyboardMode.exitKeyboardMode(),
		});
		window.addEventListener('keydown', handleComposerTabAfterDispatch);
		return () => {
			stopListening();
			window.removeEventListener('keydown', handleComposerTabAfterDispatch);
		};
	}, [isAuthRoute]);
	useEffect(() => installJumpSectionFocusMemory(), []);
	useLayoutEffect(() => {
		FocusRingManager.setRingsEnabled(keyboardModeEnabled);
	}, [keyboardModeEnabled]);
	useEffect(() => defocusOnFocusTargetClick(window), []);
	return null;
});
