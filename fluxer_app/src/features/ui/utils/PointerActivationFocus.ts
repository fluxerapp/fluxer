// SPDX-License-Identifier: AGPL-3.0-or-later

const ACTIVATABLE_FOCUS_TARGET_SELECTOR = 'button, [role="button"]';

let pointerActivationFocusTarget: HTMLElement | null = null;

export function getActivatableFocusTarget(target: EventTarget | null): HTMLElement | null {
	if (!target || !('ownerDocument' in target)) return null;
	const view = (target as Node).ownerDocument?.defaultView;
	if (!view || !(target instanceof view.Element)) return null;
	const control = target.closest(ACTIVATABLE_FOCUS_TARGET_SELECTOR);
	return control instanceof view.HTMLElement ? control : null;
}

export function recordPointerActivationFocusTarget(target: HTMLElement | null): void {
	pointerActivationFocusTarget = target;
}

function isSamePointerActivation(target: HTMLElement, activated: HTMLElement | null): boolean {
	if (activated == null) return false;
	return target === activated || target.contains(activated) || activated.contains(target);
}

export function shouldRestoreFocusToTarget(target: HTMLElement | null, keyboardModeEnabled: boolean): boolean {
	if (target == null) return false;
	if (keyboardModeEnabled) return true;
	return !isSamePointerActivation(target, pointerActivationFocusTarget);
}

export function defocusOnFocusTargetClick(targetWindow: Window): () => void {
	const pendingFrames = new Set<number>();
	const handlePointerActivation = (event: MouseEvent) => {
		if (event.detail === 0) return;
		const control = getActivatableFocusTarget(event.target);
		if (!control) return;
		recordPointerActivationFocusTarget(control);
		if (targetWindow.document.activeElement !== control) return;
		const frame = targetWindow.requestAnimationFrame(() => {
			pendingFrames.delete(frame);
			if (targetWindow.document.activeElement === control) {
				control.blur();
			}
		});
		pendingFrames.add(frame);
	};
	targetWindow.addEventListener('click', handlePointerActivation, true);
	return () => {
		targetWindow.removeEventListener('click', handlePointerActivation, true);
		for (const frame of pendingFrames) targetWindow.cancelAnimationFrame(frame);
		pendingFrames.clear();
	};
}
