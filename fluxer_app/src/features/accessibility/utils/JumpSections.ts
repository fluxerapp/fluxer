// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	FOCUSABLE_SELECTOR,
	isFocusable,
	isHiddenFromUser,
	isTabbable,
} from '@app/features/accessibility/utils/FocusableElements';
import KeyboardMode from '@app/features/ui/state/KeyboardMode';

type JumpSection = 'communities' | 'channels' | 'user-area' | 'call' | 'messages' | 'composer' | 'side-panel';

const JUMP_SECTION_ORDER: ReadonlyArray<JumpSection> = [
	'communities',
	'channels',
	'user-area',
	'call',
	'messages',
	'composer',
	'side-panel',
];

const JUMP_SECTION_ATTRIBUTE = 'data-jump-section';
const JUMP_SECTION_SELECTOR = `[${JUMP_SECTION_ATTRIBUTE}]`;
const JUMP_SECTION_ENTRY_ATTRIBUTE = 'data-jump-section-entry';
const SELECTED_ITEM_SELECTOR = '[aria-current="page"], [aria-selected="true"]';

type JumpSectionFocusHandler = () => boolean;

const focusHandlers = new Map<HTMLElement, JumpSectionFocusHandler>();
const lastFocusedBySection = new WeakMap<Element, HTMLElement>();

export function registerJumpSectionFocusHandler(element: HTMLElement, handler: JumpSectionFocusHandler): () => void {
	focusHandlers.set(element, handler);
	return () => {
		if (focusHandlers.get(element) === handler) focusHandlers.delete(element);
	};
}

const findFocusableWithin = (root: Element, predicate: (element: Element) => boolean): HTMLElement | null => {
	if (predicate(root)) return root as HTMLElement;
	for (const candidate of root.querySelectorAll(FOCUSABLE_SELECTOR)) {
		if (predicate(candidate)) return candidate as HTMLElement;
	}
	return null;
};

const sectionRank = (element: Element): number => {
	const index = JUMP_SECTION_ORDER.indexOf(element.getAttribute(JUMP_SECTION_ATTRIBUTE) as JumpSection);
	return index === -1 ? JUMP_SECTION_ORDER.length : index;
};

const collectJumpSections = (): Array<HTMLElement> => {
	const sections = Array.from(document.querySelectorAll<HTMLElement>(JUMP_SECTION_SELECTOR)).filter(
		(section) => !isHiddenFromUser(section) && section.parentElement?.closest(JUMP_SECTION_SELECTOR) == null,
	);
	return sections
		.map((section, domIndex) => ({section, domIndex, rank: sectionRank(section)}))
		.sort((left, right) => left.rank - right.rank || left.domIndex - right.domIndex)
		.map(({section}) => section);
};

const resolveSectionTarget = (section: HTMLElement): HTMLElement | null => {
	const entry = section.querySelector(`[${JUMP_SECTION_ENTRY_ATTRIBUTE}]`);
	if (entry) {
		const target = findFocusableWithin(entry, isFocusable);
		if (target) return target;
	}
	for (const selected of section.querySelectorAll(SELECTED_ITEM_SELECTOR)) {
		const target = findFocusableWithin(selected, isFocusable);
		if (target) return target;
	}
	const remembered = lastFocusedBySection.get(section);
	if (remembered?.isConnected && section.contains(remembered) && isFocusable(remembered)) return remembered;
	return findFocusableWithin(section, isTabbable);
};

const focusSection = (section: HTMLElement): boolean => {
	for (const [element, handler] of focusHandlers) {
		if (section.contains(element) && handler()) return true;
	}
	const target = resolveSectionTarget(section);
	if (!target) return false;
	target.focus();
	return document.activeElement === target || target.contains(document.activeElement);
};

export function focusJumpSection(name: JumpSection): boolean {
	const section = collectJumpSections().find((candidate) => candidate.getAttribute(JUMP_SECTION_ATTRIBUTE) === name);
	if (!section) return false;
	KeyboardMode.enterKeyboardMode(false);
	return focusSection(section);
}

export function focusJumpSectionIfFocusLost(name: JumpSection): void {
	const focusIfLost = () => {
		const active = document.activeElement;
		if (active != null && active !== document.body && active.isConnected) return;
		focusJumpSection(name);
	};
	window.requestAnimationFrame(focusIfLost);
	window.setTimeout(focusIfLost, 300);
}

export function isAtJumpSectionEdge(direction: 1 | -1): boolean {
	const sections = collectJumpSections();
	const active = document.activeElement;
	const current = active instanceof Element ? active.closest<HTMLElement>(JUMP_SECTION_SELECTOR) : null;
	if (current === null) return false;
	const index = sections.findIndex((section) => section === current || section.contains(current));
	return index === (direction > 0 ? sections.length - 1 : 0);
}

export function moveToAdjacentJumpSection(direction: 1 | -1): boolean {
	const sections = collectJumpSections();
	if (sections.length === 0) return false;
	KeyboardMode.enterKeyboardMode(false);
	const active = document.activeElement;
	const current = active instanceof Element ? active.closest<HTMLElement>(JUMP_SECTION_SELECTOR) : null;
	const currentIndex = current ? sections.findIndex((section) => section === current || section.contains(current)) : -1;
	const count = sections.length;
	const outsideStart = direction > 0 ? -1 : count;
	const start = currentIndex === -1 ? outsideStart : currentIndex;
	for (let step = 1; step <= count; step++) {
		const index = (((start + direction * step) % count) + count) % count;
		const section = sections[index];
		if (section && section !== current && focusSection(section)) return true;
	}
	return false;
}

const rememberFocusedElement = (event: FocusEvent) => {
	const target = event.target;
	if (!(target instanceof HTMLElement)) return;
	const section = target.closest(JUMP_SECTION_SELECTOR);
	if (section) lastFocusedBySection.set(section, target);
};

export function installJumpSectionFocusMemory(): () => void {
	document.addEventListener('focusin', rememberFocusedElement, true);
	return () => document.removeEventListener('focusin', rememberFocusedElement, true);
}
