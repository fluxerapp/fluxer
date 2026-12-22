// SPDX-License-Identifier: AGPL-3.0-or-later

export function isOverflowSlotHidden(slot: HTMLElement | null | undefined): slot is HTMLElement {
	return slot != null && slot.ownerDocument.defaultView?.getComputedStyle(slot).visibility === 'hidden';
}

export function clickOverflowSlot(slot: HTMLElement | null | undefined): void {
	if (!slot) return;
	requestAnimationFrame(() => {
		slot.querySelector<HTMLButtonElement>('button:not([disabled])')?.click();
	});
}
