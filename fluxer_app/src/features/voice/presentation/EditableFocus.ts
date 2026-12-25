// SPDX-License-Identifier: AGPL-3.0-or-later

const NON_TEXT_INPUT_TYPES: ReadonlySet<string> = new Set([
	'button',
	'checkbox',
	'color',
	'file',
	'hidden',
	'image',
	'radio',
	'range',
	'reset',
	'submit',
]);

export function isEditableTarget(node: EventTarget | null): boolean {
	if (typeof HTMLElement === 'undefined' || !(node instanceof HTMLElement)) return false;
	if (node.isContentEditable) return true;
	if (node instanceof HTMLTextAreaElement) return !node.readOnly && !node.disabled;
	if (node instanceof HTMLSelectElement) return !node.disabled;
	if (node instanceof HTMLInputElement) {
		if (node.readOnly || node.disabled) return false;
		return !NON_TEXT_INPUT_TYPES.has(node.type);
	}
	return node.getAttribute('role') === 'textbox';
}

export function isEditableFocused(): boolean {
	return typeof document !== 'undefined' && isEditableTarget(document.activeElement);
}
