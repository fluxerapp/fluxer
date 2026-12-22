// SPDX-License-Identifier: AGPL-3.0-or-later

import {appZoomPx} from '@app/features/ui/utils/AppZoomUtils';

const CONTEXT_MENU_POINTER_INSET_PX = 16;

export function openContextMenuForFocusedElement(): boolean {
	const target = document.activeElement;
	if (!(target instanceof HTMLElement) || target === document.body) return false;
	const rect = target.getBoundingClientRect();
	const pointerInset = appZoomPx(CONTEXT_MENU_POINTER_INSET_PX, target.ownerDocument);
	const event = new MouseEvent('contextmenu', {
		bubbles: true,
		cancelable: true,
		composed: true,
		view: window,
		button: 2,
		clientX: rect.left + Math.min(rect.width / 2, pointerInset),
		clientY: rect.top + Math.min(rect.height / 2, pointerInset),
	});
	target.dispatchEvent(event);
	return event.defaultPrevented;
}
