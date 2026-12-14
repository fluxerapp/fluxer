// SPDX-License-Identifier: AGPL-3.0-or-later

let lastPointerDownTarget: Node | null = null;

const recordPointerDown = (event: Event) => {
	const target = event.target;
	lastPointerDownTarget = target instanceof Node ? target : null;
};

if (typeof document !== 'undefined') {
	document.addEventListener('mousedown', recordPointerDown, true);
	document.addEventListener('touchstart', recordPointerDown, true);
	document.addEventListener('pointerdown', recordPointerDown, true);
}

export function wasPointerDownInside(container: Element | null | undefined): boolean {
	if (!container || !lastPointerDownTarget) return false;
	return container.contains(lastPointerDownTarget);
}

const NON_DISMISSING_LAYER_SELECTOR = '[data-non-dismissing-layer]';

export function isInsideNonDismissingLayer(target: EventTarget | null): boolean {
	if (target == null || !('nodeType' in target)) return false;
	const node = target as Node;
	const element = node.nodeType === 1 ? (node as Element) : node.parentElement;
	return element?.closest(NON_DISMISSING_LAYER_SELECTOR) != null;
}
