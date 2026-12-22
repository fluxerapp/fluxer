// SPDX-License-Identifier: AGPL-3.0-or-later

const VIEWPORT_MARGIN_PX = 8;

export type MenuFocusStep = 1 | -1 | 'first' | 'last';

export function clampMenuStart(start: number, size: number, viewport: number): number {
	return Math.max(VIEWPORT_MARGIN_PX, Math.min(start, viewport - size - VIEWPORT_MARGIN_PX));
}

export function fitsMenuEnd(end: number, viewport: number): boolean {
	return end <= viewport - VIEWPORT_MARGIN_PX;
}

export function fitsMenuStart(start: number): boolean {
	return start >= VIEWPORT_MARGIN_PX;
}

function enabledItems(container: HTMLElement | null): Array<HTMLElement> {
	if (container === null) return [];
	return Array.from(container.querySelectorAll<HTMLElement>(':scope > [role="menuitem"]:not([aria-disabled="true"])'));
}

export function moveMenuFocus(container: HTMLElement | null, step: MenuFocusStep): void {
	const items = enabledItems(container);
	if (items.length === 0) return;
	if (step === 'first' || step === 'last') {
		items[step === 'first' ? 0 : items.length - 1]?.focus();
		return;
	}
	const index = items.indexOf(document.activeElement as HTMLElement);
	if (index === -1) {
		items[step === 1 ? 0 : items.length - 1]?.focus();
		return;
	}
	items[(index + step + items.length) % items.length]?.focus();
}
