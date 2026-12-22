// SPDX-License-Identifier: AGPL-3.0-or-later

export const FOCUSABLE_SELECTOR = [
	'a[href]',
	'button:not([disabled])',
	'input:not([disabled]):not([type="hidden"])',
	'select:not([disabled])',
	'textarea:not([disabled])',
	'[contenteditable="true"]',
	'[tabindex]',
].join(',');

const hasRenderedBox = (element: Element): boolean => {
	if (element.getClientRects().length > 0) return true;
	for (const child of element.children) {
		if (child.getClientRects().length > 0) return true;
	}
	return false;
};

export const isHiddenFromUser = (element: Element): boolean =>
	element.closest('[inert], [aria-hidden="true"]') != null || !hasRenderedBox(element);

export const isFocusable = (element: Element): element is HTMLElement => {
	if (!(element instanceof HTMLElement)) return false;
	if (!element.matches(FOCUSABLE_SELECTOR)) return false;
	return !isHiddenFromUser(element);
};

export const isTabbable = (element: Element): element is HTMLElement => isFocusable(element) && element.tabIndex >= 0;

export function getTabbableElements(root: ParentNode): Array<HTMLElement> {
	return Array.from(root.querySelectorAll(FOCUSABLE_SELECTOR)).filter(isTabbable);
}

export function findTabbableOutside(boundary: Element, direction: 'before' | 'after'): HTMLElement | null {
	const candidates = getTabbableElements(boundary.ownerDocument).filter((element) => !boundary.contains(element));
	if (direction === 'after') {
		return (
			candidates.find(
				(element) => (boundary.compareDocumentPosition(element) & Node.DOCUMENT_POSITION_FOLLOWING) !== 0,
			) ?? null
		);
	}
	for (let index = candidates.length - 1; index >= 0; index--) {
		const element = candidates[index];
		if (element && (boundary.compareDocumentPosition(element) & Node.DOCUMENT_POSITION_PRECEDING) !== 0) {
			return element;
		}
	}
	return null;
}
