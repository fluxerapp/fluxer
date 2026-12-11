// SPDX-License-Identifier: AGPL-3.0-or-later

const CONTEXT_MENU_POINTER_INSET_PX = 16;

export function openContextMenuForFocusedElement(): boolean {
	const target = document.activeElement;
	if (!(target instanceof HTMLElement) || target === document.body) return false;
	const rect = target.getBoundingClientRect();
	const event = new MouseEvent('contextmenu', {
		bubbles: true,
		cancelable: true,
		composed: true,
		view: window,
		button: 2,
		clientX: rect.left + Math.min(rect.width / 2, CONTEXT_MENU_POINTER_INSET_PX),
		clientY: rect.top + Math.min(rect.height / 2, CONTEXT_MENU_POINTER_INSET_PX),
	});
	target.dispatchEvent(event);
	return event.defaultPrevented;
}
