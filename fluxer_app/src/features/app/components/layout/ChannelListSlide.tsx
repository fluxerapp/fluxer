// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {LayoutHoldScopeContext} from '@app/features/ui/hooks/useLayoutHeldUntilInput';
import {createContext, type ReactNode, type RefObject, useContext, useEffect, useLayoutEffect, useRef} from 'react';

const SLIDE_MS = 200;
const SLIDE_EASING = 'cubic-bezier(0.2, 0, 0, 1)';

const ChannelListScrollContext = createContext<() => HTMLElement | null>(() => null);

export function ChannelListScope({
	holdScopeRef,
	getScrollElement,
	children,
}: {
	holdScopeRef: RefObject<HTMLElement | null>;
	getScrollElement: () => HTMLElement | null;
	children: ReactNode;
}) {
	return (
		<LayoutHoldScopeContext.Provider value={holdScopeRef}>
			<ChannelListScrollContext.Provider value={getScrollElement}>{children}</ChannelListScrollContext.Provider>
		</LayoutHoldScopeContext.Provider>
	);
}

export function useChannelListScrollElement(): () => HTMLElement | null {
	return useContext(ChannelListScrollContext);
}

export function slideIn(element: Element, offset: number): Animation {
	return element.animate(
		[
			{transform: `translateY(${offset}px)`, clipPath: `inset(${-offset}px 0 0 0)`, pointerEvents: 'none'},
			{transform: 'translateY(0)', clipPath: 'inset(0 0 0 0)', pointerEvents: 'none'},
		],
		{duration: SLIDE_MS, easing: SLIDE_EASING},
	);
}

export function slideBy(element: Element, offset: number): Animation {
	const from: Keyframe = {transform: `translateY(${offset}px)`, pointerEvents: 'none'};
	const to: Keyframe = {transform: 'translateY(0)', pointerEvents: 'none'};
	return element.animate([from, to], {
		duration: SLIDE_MS,
		easing: SLIDE_EASING,
		composite: 'add',
	});
}

function ignoreTaps(element: Element): Animation {
	return element.animate([{pointerEvents: 'none'}, {pointerEvents: 'none'}], {duration: SLIDE_MS});
}

function childTops(element: HTMLElement | null | undefined): Array<number> {
	if (!element) return [];
	return Array.from(element.children, (child) => (child instanceof HTMLElement ? child.offsetTop : 0));
}

function slideChildrenBack(element: HTMLElement, before: Array<number>): Array<Animation> {
	const after = childTops(element);
	if (after.length !== before.length) return [];
	const running: Array<Animation> = [];
	for (const [index, top] of after.entries()) {
		const offset = before[index] - top;
		if (offset !== 0) running.push(slideBy(element.children[index], offset));
	}
	return running;
}

function topOf(box: HTMLElement): number {
	if (box.getClientRects().length > 0 || !box.parentElement) return box.getBoundingClientRect().top;
	return box.parentElement.getBoundingClientRect().bottom;
}

function slideRowsAfter(box: Element, scroller: Element, offset: number): Array<Animation> {
	const running: Array<Animation> = [];
	for (let level: Element | null = box; level && level !== scroller; level = level.parentElement) {
		for (let row = level.nextElementSibling; row; row = row.nextElementSibling) running.push(slideBy(row, offset));
	}
	return running;
}

interface LineSlide {
	readonly shown: boolean;
	readonly boxRef: RefObject<HTMLElement | null>;
	readonly lineRef: RefObject<HTMLElement | null>;
	readonly rowRef?: RefObject<HTMLElement | null>;
}

export function useChannelListLineSlide({shown, boxRef, lineRef, rowRef}: LineSlide): void {
	const getScrollElement = useChannelListScrollElement();
	const heightRef = useRef<number | null>(null);
	const boxTopsRef = useRef<Array<number>>([]);
	const rowTopsRef = useRef<Array<number>>([]);
	const wasShownRef = useRef(shown);
	const runningRef = useRef<Array<Animation>>([]);
	useLayoutEffect(() => {
		const box = boxRef.current;
		const previous = heightRef.current ?? 0;
		heightRef.current = box?.isConnected ? box.offsetHeight : null;
		const boxTops = boxTopsRef.current;
		boxTopsRef.current = childTops(box);
		const row = rowRef?.current;
		const rowTops = rowTopsRef.current;
		rowTopsRef.current = childTops(row);
		if (wasShownRef.current === shown) return;
		wasShownRef.current = shown;
		const scroller = getScrollElement();
		if (!box?.isConnected || !scroller || Accessibility.useReducedMotion) return;
		const offset = previous - box.offsetHeight;
		if (offset === 0 || topOf(box) + previous <= scroller.getBoundingClientRect().top) return;
		for (const animation of runningRef.current) animation.cancel();
		const running = slideRowsAfter(box, scroller, offset);
		const line = lineRef.current;
		if (shown && line) running.push(slideIn(line, Math.min(offset, -line.offsetHeight)));
		running.push(...slideChildrenBack(box, boxTops));
		if (row) running.push(...slideChildrenBack(row, rowTops));
		if (shown && row) running.push(ignoreTaps(row));
		runningRef.current = running;
	});
	useEffect(
		() => () => {
			for (const animation of runningRef.current) animation.cancel();
		},
		[],
	);
}
