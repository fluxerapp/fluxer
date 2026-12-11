// SPDX-License-Identifier: AGPL-3.0-or-later

interface PopoutReturnFocusInput<TReturnFocusRef extends {readonly current: HTMLElement | null}> {
	restoreFocusPolicy: boolean;
	isKeyboardModeEnabled: boolean;
	returnFocusRef?: TReturnFocusRef | null;
	keyboardDismissRef: TReturnFocusRef;
	isTargetInDOM: boolean;
}

const isFocusableButNotTabbable = (element: HTMLElement | null): boolean =>
	element?.hasAttribute('tabindex') === true && element.tabIndex < 0;

export function resolvePopoutReturnFocus<TReturnFocusRef extends {readonly current: HTMLElement | null}>({
	restoreFocusPolicy,
	isKeyboardModeEnabled,
	returnFocusRef,
	keyboardDismissRef,
	isTargetInDOM,
}: PopoutReturnFocusInput<TReturnFocusRef>): boolean | TReturnFocusRef {
	if (!restoreFocusPolicy && !isKeyboardModeEnabled) {
		return keyboardDismissRef;
	}
	if (returnFocusRef != null) {
		return isFocusableButNotTabbable(returnFocusRef.current) ? false : returnFocusRef;
	}
	return isTargetInDOM;
}

interface PopoutKeyboardDismissInput {
	ownerWindow: Window;
	keyboardDismissRef: {current: HTMLElement | null};
	resolveFocusTarget: () => HTMLElement | null;
}

export function observePopoutKeyboardDismiss({
	ownerWindow,
	keyboardDismissRef,
	resolveFocusTarget,
}: PopoutKeyboardDismissInput): () => void {
	const handleKeyDown = (event: KeyboardEvent): void => {
		if (event.key !== 'Escape') {
			return;
		}
		keyboardDismissRef.current = resolveFocusTarget();
	};
	ownerWindow.addEventListener('keydown', handleKeyDown, true);
	return () => {
		ownerWindow.removeEventListener('keydown', handleKeyDown, true);
	};
}
