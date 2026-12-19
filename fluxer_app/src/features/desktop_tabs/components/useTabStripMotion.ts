// SPDX-License-Identifier: AGPL-3.0-or-later

import type {StripSlot} from '@app/features/desktop_tabs/state/LocationTabs';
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
	slots: ReadonlyArray<StripSlot>;
	origin: number;
	gap: number;
	rtl: boolean;
	startSlot: number;
	targetSlot: number;
	offset: number;
	shifts: Map<string, number>;
	dropTarget: HTMLElement | null;
}

export interface TabStripDragRules {
	readonly slotsFor: (id: string) => {readonly slots: ReadonlyArray<StripSlot>; readonly current: number};
	readonly colorOf: (groupId: string | null) => string;
	readonly place: (id: string, slot: StripSlot) => void;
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

function slotBias(slots: ReadonlyArray<StripSlot>, position: number, width: number, rtl: boolean): number {
	const slot = slots[position];
	const shared = slots[position - 1]?.index === slot.index || slots[position + 1]?.index === slot.index;
	if (!shared) return 0;
	const towardsNext = slot.groupId === null ? 1 : -1;
	return (towardsNext * (rtl ? -1 : 1) * width) / 4;
}

function markDropTarget(drag: DragSession, element: HTMLElement | null): void {
	if (drag.dropTarget === element) return;
	if (drag.dropTarget !== null) delete drag.dropTarget.dataset.dropTarget;
	if (element !== null) element.dataset.dropTarget = '';
	drag.dropTarget = element;
}

function collapsedGroupUnder(drag: DragSession, center: number): number {
	const index = drag.others.findIndex(
		(box) => box.element.dataset.collapsedGroup !== undefined && center >= box.left && center <= box.left + box.width,
	);
	if (index === -1) return -1;
	const groupId = drag.others[index].element.dataset.collapsedGroup;
	return drag.slots.findIndex((slot) => slot.index === index + 1 && slot.groupId === groupId);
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
	rules: TabStripDragRules,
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
		delete drag.dragged.element.dataset.dragGroupColor;
		markDropTarget(drag, null);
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
		const firstLayout = previous.size === 0;
		const boxes = readBoxes(tablist);
		for (const box of boxes) {
			const before = previous.get(box.id);
			box.element.style.transition = 'none';
			setOffset(box.element, before === undefined ? 0 : before - box.left);
			box.element.style.opacity = before === undefined && !firstLayout ? '0' : '';
		}
		void tablist.offsetWidth;
		for (const box of boxes) {
			box.element.style.transition = '';
			box.element.style.opacity = '';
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
		const style = getComputedStyle(tablist);
		const rtl = style.direction === 'rtl';
		const first = boxes[0] ?? drag.dragged;
		const {slots, current} = rules.slotsFor(drag.dragged.id);
		drag.active = true;
		drag.rtl = rtl;
		drag.gap = Number.parseFloat(style.columnGap) || 0;
		drag.origin = rtl ? first.left + first.width : first.left;
		drag.others = boxes.filter((box) => box.id !== drag.dragged.id);
		drag.slots = slots;
		drag.startSlot = current;
		drag.targetSlot = current;
		drag.dragged.element.dataset.dragging = '';
		tablist.setPointerCapture(drag.pointerId);
	};

	const follow = (drag: DragSession, clientX: number) => {
		const wanted = drag.dragged.left + clientX - drag.startX;
		const into = collapsedGroupUnder(drag, wanted + drag.dragged.width / 2);
		if (into !== -1) {
			drag.targetSlot = into;
			drag.offset = wanted - drag.dragged.left;
			drag.dragged.element.dataset.dragGroupColor = rules.colorOf(drag.slots[into].groupId);
			markDropTarget(drag, drag.others[drag.slots[into].index - 1].element);
			setOffset(drag.dragged.element, drag.offset);
			for (const box of drag.others) {
				drag.shifts.set(box.id, 0);
				setOffset(box.element, 0);
			}
			return;
		}
		markDropTarget(drag, null);
		let best = {slot: drag.startSlot, distance: Number.POSITIVE_INFINITY, lefts: new Map<string, number>()};
		let lowest = Number.POSITIVE_INFINITY;
		let highest = Number.NEGATIVE_INFINITY;
		drag.slots.forEach((slot, position) => {
			const order = [...drag.others.slice(0, slot.index), drag.dragged, ...drag.others.slice(slot.index)];
			const lefts = arrange(order, drag.origin, drag.gap, drag.rtl);
			const candidate = lefts.get(drag.dragged.id) ?? drag.dragged.left;
			lowest = Math.min(lowest, candidate);
			highest = Math.max(highest, candidate);
			const distance = Math.abs(candidate + slotBias(drag.slots, position, drag.dragged.width, drag.rtl) - wanted);
			if (distance < best.distance) best = {slot: position, distance, lefts};
		});
		drag.targetSlot = best.slot;
		drag.offset = Math.min(highest, Math.max(lowest, wanted)) - drag.dragged.left;
		drag.dragged.element.dataset.dragGroupColor = rules.colorOf(drag.slots[best.slot]?.groupId ?? null);
		setOffset(drag.dragged.element, drag.offset);
		for (const box of drag.others) {
			const shift = (best.lefts.get(box.id) ?? box.left) - box.left;
			drag.shifts.set(box.id, shift);
			setOffset(box.element, shift);
		}
	};

	const finish = (drag: DragSession) => {
		const slot = drag.slots[drag.targetSlot];
		if (!drag.active || drag.targetSlot === drag.startSlot || slot === undefined) {
			settleInPlace(drag);
			return;
		}
		const visual = new Map(drag.others.map((box) => [box.id, box.left + (drag.shifts.get(box.id) ?? 0)]));
		visual.set(drag.dragged.id, drag.dragged.left + drag.offset);
		positions.current = visual;
		release(drag);
		rules.place(drag.dragged.id, slot);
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
				slots: [],
				origin: 0,
				gap: 0,
				rtl: false,
				startSlot: -1,
				targetSlot: -1,
				offset: 0,
				shifts: new Map(),
				dropTarget: null,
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
