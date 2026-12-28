// SPDX-License-Identifier: AGPL-3.0-or-later

import buttonStyles from '@app/features/ui/button/Button.module.css';

const PANEL_SELECTOR = [
	'[data-flx="app.guild-sidebar.guild-navbar"]',
	'[data-flx="channel.direct-message.dm-layout.dm-list-column--2"]',
	'[data-flx*="-layout.guild-main-content"]',
	'[data-flx="channel.direct-message.dm-layout.content-column--2"]',
	'[data-flx="app.modal.surface"]',
	'[data-flx="ui.action-menu.context-menu.popup"]',
].join(',');
const CONTROL_SELECTOR = [
	'[data-flx="ui.form.switch.switch-root"]',
	'[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]',
	'[data-flx="app.user-area.user-area-inner.section"]',
	'[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-icon"]',
	'[data-flx="app.sidebar-nav.fluxer-button.fluxer-button-icon"]',
	'[data-flx="app.sidebar-nav.favorites-button.fluxer-button-icon"]',
	`.${buttonStyles.button}`,
].join(',');
/** How far from the pointer something still catches light. The theme draws the glow just as wide. */
const PANEL_REACH_PX = 320;
const CONTROL_REACH_PX = 120;
/** Things open, close and resize all the time, so where they are is only trusted for a moment. */
const REMEASURE_MS = 200;
const KIND = 'data-cursor-light';
const LIT = 'data-cursor-lit';
const X = '--cursor-light-x';
const Y = '--cursor-light-y';

interface Surface {
	element: HTMLElement;
	left: number;
	top: number;
	right: number;
	bottom: number;
	reach: number;
}

export function isWithinReach(surface: Omit<Surface, 'element'>, x: number, y: number): boolean {
	const {left, top, right, bottom, reach} = surface;
	const awayX = Math.max(left - x, 0, x - right);
	const awayY = Math.max(top - y, 0, y - bottom);
	return awayX * awayX + awayY * awayY < reach * reach;
}

/** Lights up the panels and controls near the mouse. The mod's theme draws the light, this says where it falls. */
export function startCursorLight(): () => void {
	let surfaces: Array<Surface> = [];
	let lit = new Set<HTMLElement>();
	let measuredAt = Number.NEGATIVE_INFINITY;
	let frame = 0;
	let x = 0;
	let y = 0;

	const measure = (selector: string, kind: string, reach: number): Array<Surface> =>
		Array.from(document.querySelectorAll<HTMLElement>(selector), (element) => {
			const {left, top, right, bottom} = element.getBoundingClientRect();
			return {element, left, top, right, bottom, reach};
		}).filter((surface) => {
			const isSeen = surface.right > surface.left && surface.bottom > 0 && surface.top < window.innerHeight;
			if (isSeen && surface.element.getAttribute(KIND) !== kind) surface.element.setAttribute(KIND, kind);
			return isSeen;
		});
	const step = (time: number) => {
		frame = 0;
		if (time - measuredAt > REMEASURE_MS) {
			measuredAt = time;
			surfaces = [
				...measure(PANEL_SELECTOR, 'panel', PANEL_REACH_PX),
				...measure(CONTROL_SELECTOR, 'control', CONTROL_REACH_PX),
			];
		}
		const near = new Set<HTMLElement>();
		for (const surface of surfaces) {
			if (!isWithinReach(surface, x, y)) continue;
			const {element, left, top} = surface;
			near.add(element);
			element.style.setProperty(X, `${Math.round(x - left)}px`);
			element.style.setProperty(Y, `${Math.round(y - top)}px`);
			if (!lit.has(element)) element.setAttribute(LIT, '');
		}
		// The position stays behind, so that the light fades out where it was.
		for (const element of lit) if (!near.has(element)) element.removeAttribute(LIT);
		lit = near;
	};
	const schedule = () => {
		if (frame === 0) frame = requestAnimationFrame(step);
	};
	const onPointerMove = (event: PointerEvent) => {
		if (event.pointerType !== 'mouse') return;
		x = event.clientX;
		y = event.clientY;
		schedule();
	};
	const onScroll = () => {
		if (lit.size === 0) return;
		measuredAt = Number.NEGATIVE_INFINITY;
		schedule();
	};
	const putOut = () => {
		cancelAnimationFrame(frame);
		frame = 0;
		for (const element of lit) element.removeAttribute(LIT);
		lit = new Set();
	};

	window.addEventListener('pointermove', onPointerMove, {passive: true});
	window.addEventListener('scroll', onScroll, {passive: true, capture: true});
	window.addEventListener('blur', putOut);
	document.documentElement.addEventListener('pointerleave', putOut);
	return () => {
		window.removeEventListener('pointermove', onPointerMove);
		window.removeEventListener('scroll', onScroll, {capture: true});
		window.removeEventListener('blur', putOut);
		document.documentElement.removeEventListener('pointerleave', putOut);
		putOut();
		for (const element of document.querySelectorAll<HTMLElement>(`[${KIND}]`)) {
			element.removeAttribute(KIND);
			element.style.removeProperty(X);
			element.style.removeProperty(Y);
		}
	};
}
