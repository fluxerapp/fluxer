// SPDX-License-Identifier: AGPL-3.0-or-later

import {appZoomLayoutPx} from '@app/features/ui/utils/AppZoomUtils';
import type React from 'react';
import {useLayoutEffect, useRef, useState} from 'react';

const GAP_PX = 8;

function overlapsHorizontally(a: DOMRect, b: DOMRect): boolean {
	return a.left < b.right + GAP_PX && b.left - GAP_PX < a.right;
}

/**
 * How far an element anchored to the bottom of a tile must rise to stay clear of the call chrome:
 * level with the members toggle when the tile runs under the control bar, and above corner controls it would cover.
 */
export function useCallControlsLift(
	elementRef: React.RefObject<HTMLElement | null>,
	tileRef: React.RefObject<HTMLElement | null>,
): number {
	const [lift, setLift] = useState(0);
	// Screen pixels the element is currently raised by, so its unlifted position can be recovered.
	const appliedRef = useRef(0);

	useLayoutEffect(() => {
		const element = elementRef.current;
		const callRoot = element?.closest('[data-voice-call-root]');
		if (!element || !callRoot || typeof ResizeObserver === 'undefined') return;
		const ownedBy = (candidate: Element) => candidate.closest('[data-voice-call-root]') === callRoot;
		const findAll = (selector: string) => Array.from(callRoot.querySelectorAll(selector)).filter(ownedBy);
		const observed = new Set<Element>();
		let frame: number | null = null;

		const measure = () => {
			frame = null;
			// Read lazily: the tile's ref is attached after this child's layout effect when both mount together.
			const tile = tileRef.current;
			if (!tile) return;
			const bar = findAll('[data-voice-call-control-bar]')[0] ?? null;
			const membersToggle = findAll('[data-voice-call-members-toggle]')[0] ?? null;
			const corners = findAll('[data-voice-call-corner]');
			const targets = new Set<Element>([element, tile, callRoot, ...corners]);
			if (bar) targets.add(bar);
			if (membersToggle) targets.add(membersToggle);
			for (const target of observed) {
				if (!targets.has(target)) {
					resizeObserver.unobserve(target);
					observed.delete(target);
				}
			}
			for (const target of targets) {
				if (!observed.has(target)) {
					resizeObserver.observe(target);
					observed.add(target);
				}
			}

			const rect = element.getBoundingClientRect();
			const naturalBottom = rect.bottom + appliedRef.current;
			let bottom = naturalBottom;

			const tileRect = tile.getBoundingClientRect();
			const barRect = bar?.getBoundingClientRect();
			if (barRect && barRect.width > 0 && tileRect.bottom > barRect.top && overlapsHorizontally(tileRect, barRect)) {
				const toggleRect = membersToggle?.getBoundingClientRect();
				bottom = Math.min(bottom, toggleRect && toggleRect.height > 0 ? toggleRect.bottom : barRect.top - GAP_PX);
			}

			for (const corner of corners) {
				const cornerRect = corner.getBoundingClientRect();
				if (cornerRect.width === 0 || !overlapsHorizontally(rect, cornerRect)) continue;
				const top = bottom - rect.height;
				if (bottom > cornerRect.top - GAP_PX && top < cornerRect.bottom) bottom = cornerRect.top - GAP_PX;
			}

			const next = Math.max(0, Math.ceil(naturalBottom - bottom));
			if (next !== appliedRef.current) {
				appliedRef.current = next;
				setLift(next === 0 ? 0 : Math.ceil(appZoomLayoutPx(next)));
			}
		};
		const schedule = () => {
			if (frame == null) frame = requestAnimationFrame(measure);
		};

		const resizeObserver = new ResizeObserver(schedule);
		const treeObserver = new MutationObserver(schedule);
		// The call root's inline style carries the corner lift that moves the corner controls.
		const styleObserver = new MutationObserver(schedule);
		treeObserver.observe(callRoot, {childList: true, subtree: true});
		styleObserver.observe(callRoot, {attributes: true, attributeFilter: ['style']});
		schedule();
		return () => {
			if (frame != null) cancelAnimationFrame(frame);
			resizeObserver.disconnect();
			treeObserver.disconnect();
			styleObserver.disconnect();
		};
	}, [elementRef, tileRef]);

	return lift;
}
