// SPDX-License-Identifier: AGPL-3.0-or-later

import type React from 'react';
import {useEffect, useLayoutEffect, useRef} from 'react';

const DRAG_THRESHOLD_PX = 4;
const ITEM_SELECTOR = '[data-strip-item]';
const DRAGGABLE_SELECTOR = '[data-strip-draggable]';

interface ItemBox {
	readonly id: string;
	readonly element: HTMLElement;
	readonly left: number;
	readonly width: number;
}

interface DragSession {
	readonly pointerId: number;
	readonly startX: number;
	readonly dragged: ItemBox;
	active: boolean;
	others: ReadonlyArray<ItemBox>;
	origin: number;
	gap: number;
	rtl: boolean;
	startIndex: number;
	targetIndex: number;
	offset: number;
	shifts: Map<string, number>;
}

function readBoxes(tablist: HTMLElement): Array<ItemBox> {
	return Array.from(tablist.querySelectorAll<HTMLElement>(ITEM_SELECTOR)).map((element) => ({
		id: element.dataset.stripItem ?? '',
		element,
		left: element.offsetLeft,
		width: element.offsetWidth,
	}));
}

function arrange(order: ReadonlyArray<ItemBox>, origin: number, gap: number, rtl: boolean): Map<string, number> {
	const lefts = new Map<string, number>();
	let edge = origin;
	for (const box of order) {
		if (rtl) {
			lefts.set(box.id, edge - box.width);
			edge -= box.width + gap;
		} else {
			lefts.set(box.id, edge);
			edge += box.width + gap;
		}
	}
	return lefts;
}

function setOffset(element: HTMLElement, offset: number): void {
	element.style.transform = offset === 0 ? '' : `translateX(${offset}px)`;
}

export interface TabStripMotion {
	readonly onPointerDown: (event: React.PointerEvent<HTMLElement>) => void;
	readonly onPointerMove: (event: React.PointerEvent<HTMLElement>) => void;
	readonly onPointerUp: (event: React.PointerEvent<HTMLElement>) => void;
	readonly onPointerCancel: (event: React.PointerEvent<HTMLElement>) => void;
}

export function useTabStripMotion(
	tablistRef: React.RefObject<HTMLElement | null>,
	orderKey: string,
	onReorder: (id: string, index: number) => void,
): TabStripMotion {
	const positions = useRef(new Map<string, number>());
	const session = useRef<DragSession | null>(null);

	const recordPositions = () => {
		const tablist = tablistRef.current;
		if (tablist === null) return;
		positions.current = new Map(readBoxes(tablist).map((box) => [box.id, box.left]));
	};

	const release = (drag: DragSession) => {
		session.current = null;
		delete drag.dragged.element.dataset.dragging;
		const tablist = tablistRef.current;
		if (tablist?.hasPointerCapture(drag.pointerId)) tablist.releasePointerCapture(drag.pointerId);
	};

	const settleInPlace = (drag: DragSession) => {
		release(drag);
		setOffset(drag.dragged.element, 0);
		for (const box of drag.others) setOffset(box.element, 0);
	};

	useLayoutEffect(() => {
		const tablist = tablistRef.current;
		if (tablist === null) return;
		const drag = session.current;
		if (drag !== null) release(drag);
		const previous = positions.current;
		const boxes = readBoxes(tablist);
		for (const box of boxes) {
			const before = previous.get(box.id);
			box.element.style.transition = 'none';
			setOffset(box.element, before === undefined ? 0 : before - box.left);
		}
		void tablist.offsetWidth;
		for (const box of boxes) {
			box.element.style.transition = '';
			setOffset(box.element, 0);
		}
	}, [orderKey]);

	useLayoutEffect(recordPositions);

	useEffect(() => {
		const tablist = tablistRef.current;
		if (tablist === null) return;
		const observer = new ResizeObserver(recordPositions);
		observer.observe(tablist);
		const cancelOnEscape = (event: KeyboardEvent) => {
			const drag = session.current;
			if (event.key !== 'Escape' || drag === null || !drag.active) return;
			event.preventDefault();
			event.stopPropagation();
			settleInPlace(drag);
		};
		window.addEventListener('keydown', cancelOnEscape, {capture: true});
		return () => {
			observer.disconnect();
			window.removeEventListener('keydown', cancelOnEscape, {capture: true});
		};
	}, []);

	const begin = (drag: DragSession, tablist: HTMLElement) => {
		const boxes = readBoxes(tablist);
		const rtl = getComputedStyle(tablist).direction === 'rtl';
		const first = boxes[0] ?? drag.dragged;
		drag.active = true;
		drag.rtl = rtl;
		drag.gap = Number.parseFloat(getComputedStyle(tablist).columnGap) || 0;
		drag.origin = rtl ? first.left + first.width : first.left;
		drag.startIndex = boxes.findIndex((box) => box.id === drag.dragged.id);
		drag.targetIndex = drag.startIndex;
		drag.others = boxes.filter((box) => box.id !== drag.dragged.id);
		drag.dragged.element.dataset.dragging = '';
		tablist.setPointerCapture(drag.pointerId);
	};

	const follow = (drag: DragSession, clientX: number) => {
		const wanted = drag.dragged.left + clientX - drag.startX;
		let best = {index: drag.startIndex, distance: Number.POSITIVE_INFINITY, lefts: new Map<string, number>()};
		let lowest = Number.POSITIVE_INFINITY;
		let highest = Number.NEGATIVE_INFINITY;
		for (let index = 0; index <= drag.others.length; index++) {
			const order = [...drag.others.slice(0, index), drag.dragged, ...drag.others.slice(index)];
			const lefts = arrange(order, drag.origin, drag.gap, drag.rtl);
			const candidate = lefts.get(drag.dragged.id) ?? drag.dragged.left;
			lowest = Math.min(lowest, candidate);
			highest = Math.max(highest, candidate);
			const distance = Math.abs(candidate - wanted);
			if (distance < best.distance) best = {index, distance, lefts};
		}
		drag.targetIndex = best.index;
		drag.offset = Math.min(highest, Math.max(lowest, wanted)) - drag.dragged.left;
		setOffset(drag.dragged.element, drag.offset);
		for (const box of drag.others) {
			const shift = (best.lefts.get(box.id) ?? box.left) - box.left;
			drag.shifts.set(box.id, shift);
			setOffset(box.element, shift);
		}
	};

	const finish = (drag: DragSession) => {
		if (!drag.active || drag.targetIndex === drag.startIndex) {
			settleInPlace(drag);
			return;
		}
		const visual = new Map(drag.others.map((box) => [box.id, box.left + (drag.shifts.get(box.id) ?? 0)]));
		visual.set(drag.dragged.id, drag.dragged.left + drag.offset);
		positions.current = visual;
		release(drag);
		onReorder(drag.dragged.id, drag.targetIndex);
	};

	return {
		onPointerDown: (event) => {
			if (event.button !== 0 || session.current !== null) return;
			const target = event.target as HTMLElement;
			if (target.closest('button') !== null) return;
			const element = target.closest<HTMLElement>(DRAGGABLE_SELECTOR);
			if (element === null) return;
			session.current = {
				pointerId: event.pointerId,
				startX: event.clientX,
				dragged: {
					id: element.dataset.stripItem ?? '',
					element,
					left: element.offsetLeft,
					width: element.offsetWidth,
				},
				active: false,
				others: [],
				origin: 0,
				gap: 0,
				rtl: false,
				startIndex: 0,
				targetIndex: 0,
				offset: 0,
				shifts: new Map(),
			};
		},
		onPointerMove: (event) => {
			const drag = session.current;
			const tablist = tablistRef.current;
			if (drag === null || tablist === null || event.pointerId !== drag.pointerId) return;
			if (!drag.active) {
				if (Math.abs(event.clientX - drag.startX) < DRAG_THRESHOLD_PX) return;
				begin(drag, tablist);
			}
			follow(drag, event.clientX);
		},
		onPointerUp: (event) => {
			const drag = session.current;
			if (drag !== null && event.pointerId === drag.pointerId) finish(drag);
		},
		onPointerCancel: (event) => {
			const drag = session.current;
			if (drag !== null && event.pointerId === drag.pointerId) settleInPlace(drag);
		},
	};
}
