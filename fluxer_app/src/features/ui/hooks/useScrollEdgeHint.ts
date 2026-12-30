// SPDX-License-Identifier: AGPL-3.0-or-later

import {type RefObject, useEffect} from 'react';

const MORE_BELOW_ATTRIBUTE = 'data-more-below';
const EDGE_TOLERANCE_PX = 1;

export function useScrollEdgeHint(ref: RefObject<HTMLElement | null>): void {
	useEffect(() => {
		const element = ref.current;
		if (element === null) return;
		const update = () => {
			const moreBelow = element.scrollHeight - element.clientHeight - element.scrollTop > EDGE_TOLERANCE_PX;
			element.toggleAttribute(MORE_BELOW_ATTRIBUTE, moreBelow);
		};
		update();
		element.addEventListener('scroll', update, {passive: true});
		const observer = typeof ResizeObserver === 'undefined' ? null : new ResizeObserver(update);
		observer?.observe(element);
		for (const child of Array.from(element.children)) observer?.observe(child);
		const mutations = new MutationObserver(() => {
			observer?.disconnect();
			observer?.observe(element);
			for (const child of Array.from(element.children)) observer?.observe(child);
			update();
		});
		mutations.observe(element, {childList: true});
		return () => {
			element.removeEventListener('scroll', update);
			observer?.disconnect();
			mutations.disconnect();
			element.removeAttribute(MORE_BELOW_ATTRIBUTE);
		};
	}, [ref]);
}
