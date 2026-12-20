// SPDX-License-Identifier: AGPL-3.0-or-later

import type {SplitSide, StripSlot} from '@app/features/desktop_tabs/model/TabStripModel';
import {appZoomPx} from '@app/features/ui/utils/AppZoomUtils';
import type React from 'react';
import {useEffect, useLayoutEffect, useRef} from 'react';

const DRAG_THRESHOLD_PX = 4;
const SPLIT_DROP_GAP_PX = 16;
const SPLIT_DROP_ZONE_SHARE = 0.25;
const ITEM_SELECTOR = '[data-strip-item]';
const DRAGGABLE_SELECTOR = '[data-strip-draggable]';
const SPLIT_DROP_ROOT_SELECTOR = '[data-split-drop-root]';

interface ItemBox {
	readonly id: string;
	readonly element: HTMLElement;
	readonly left: number;
	readonly width: number;
}

interface DragSession {
	readonly pointerId: number;
	readonly startX: number;
	readonly startY: number;
	dragged: ItemBox;
	members: ReadonlyArray<ItemBox>;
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
	splitSide: SplitSide | null;
}

export interface TabStripDragRules {
	readonly slotsFor: (id: string) => {readonly slots: ReadonlyArray<StripSlot>; readonly current: number};
	readonly blockOf: (id: string) => ReadonlyArray<string>;
	readonly colorOf: (id: string, groupId: string | null) => string | undefined;
	readonly place: (id: string, slot: StripSlot) => void;
	readonly canSplit: (id: string, side: SplitSide) => boolean;
	readonly split: (id: string, side: SplitSide) => void;
	readonly showSplitDrop: (side: SplitSide | null) => void;
	readonly dragging?: (id: string | null) => void;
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

function moveDragged(drag: DragSession, offset: number): void {
	for (const member of drag.members) setOffset(member.element, offset);
}

function tintDragged(drag: DragSession, groupId: string | null, rules: TabStripDragRules): void {
	const color = rules.colorOf(drag.dragged.id, groupId);
	if (color === undefined) delete drag.dragged.element.dataset.dragGroupColor;
	else drag.dragged.element.dataset.dragGroupColor = color;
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

function splitSideAt(
	drag: DragSession,
	tablist: HTMLElement,
	point: {readonly x: number; readonly y: number},
	rules: TabStripDragRules,
): SplitSide | null {
	if (point.y < tablist.getBoundingClientRect().bottom + appZoomPx(SPLIT_DROP_GAP_PX, tablist.ownerDocument))
		return null;
	const root = document.querySelector<HTMLElement>(SPLIT_DROP_ROOT_SELECTOR);
	if (root === null) return null;
	const rect = root.getBoundingClientRect();
	if (point.y > rect.bottom) return null;
	const zone = rect.width * SPLIT_DROP_ZONE_SHARE;
	let side: SplitSide | null = null;
	if (point.x >= rect.right - zone) side = drag.rtl ? 'left' : 'right';
	else if (point.x <= rect.left + zone) side = drag.rtl ? 'right' : 'left';
	return side !== null && rules.canSplit(drag.dragged.id, side) ? side : null;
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
		for (const member of drag.members) delete member.element.dataset.dragMember;
		markDropTarget(drag, null);
		if (drag.splitSide !== null) rules.showSplitDrop(null);
		if (drag.active) rules.dragging?.(null);
		const tablist = tablistRef.current;
		if (tablist?.hasPointerCapture(drag.pointerId)) tablist.releasePointerCapture(drag.pointerId);
	};

	const settleInPlace = (drag: DragSession) => {
		release(drag);
		moveDragged(drag, 0);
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
		const block = new Set(rules.blockOf(drag.dragged.id));
		const members = boxes.filter((box) => block.has(box.id));
		const left = Math.min(...members.map((box) => box.left));
		const right = Math.max(...members.map((box) => box.left + box.width));
		const first = boxes[0] ?? drag.dragged;
		const {slots, current} = rules.slotsFor(drag.dragged.id);
		drag.dragged = {id: drag.dragged.id, element: drag.dragged.element, left, width: right - left};
		drag.members = members;
		drag.active = true;
		drag.rtl = rtl;
		drag.gap = Number.parseFloat(style.columnGap) || 0;
		drag.origin = rtl ? first.left + first.width : first.left;
		drag.others = boxes.filter((box) => !block.has(box.id));
		drag.slots = slots;
		drag.startSlot = current;
		drag.targetSlot = current;
		drag.dragged.element.dataset.dragging = '';
		for (const member of members) {
			if (member.element !== drag.dragged.element) member.element.dataset.dragMember = '';
		}
		tablist.setPointerCapture(drag.pointerId);
		rules.dragging?.(drag.dragged.id);
	};

	const followSplit = (drag: DragSession, tablist: HTMLElement, clientX: number, clientY: number): boolean => {
		const side = splitSideAt(drag, tablist, {x: clientX, y: clientY}, rules);
		if (side !== drag.splitSide) {
			drag.splitSide = side;
			rules.showSplitDrop(side);
		}
		if (side === null) return false;
		markDropTarget(drag, null);
		drag.targetSlot = drag.startSlot;
		drag.offset = 0;
		moveDragged(drag, 0);
		for (const box of drag.others) {
			drag.shifts.set(box.id, 0);
			setOffset(box.element, 0);
		}
		return true;
	};

	const follow = (drag: DragSession, clientX: number) => {
		const wanted = drag.dragged.left + clientX - drag.startX;
		const into = collapsedGroupUnder(drag, wanted + drag.dragged.width / 2);
		if (into !== -1) {
			drag.targetSlot = into;
			drag.offset = wanted - drag.dragged.left;
			tintDragged(drag, drag.slots[into].groupId, rules);
			markDropTarget(drag, drag.others[drag.slots[into].index - 1].element);
			moveDragged(drag, drag.offset);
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
		tintDragged(drag, drag.slots[best.slot]?.groupId ?? null, rules);
		moveDragged(drag, drag.offset);
		for (const box of drag.others) {
			const shift = (best.lefts.get(box.id) ?? box.left) - box.left;
			drag.shifts.set(box.id, shift);
			setOffset(box.element, shift);
		}
	};

	const finish = (drag: DragSession) => {
		const side = drag.splitSide;
		if (drag.active && side !== null) {
			settleInPlace(drag);
			rules.split(drag.dragged.id, side);
			return;
		}
		const slot = drag.slots[drag.targetSlot];
		if (!drag.active || drag.targetSlot === drag.startSlot || slot === undefined) {
			settleInPlace(drag);
			return;
		}
		const visual = new Map(drag.others.map((box) => [box.id, box.left + (drag.shifts.get(box.id) ?? 0)]));
		for (const member of drag.members) visual.set(member.id, member.left + drag.offset);
		positions.current = visual;
		release(drag);
		rules.place(drag.dragged.id, slot);
	};

	return {
		onPointerDown: (event) => {
			if (event.button !== 0 || session.current !== null) return;
			const target = event.target as HTMLElement;
			const element = target.closest<HTMLElement>(DRAGGABLE_SELECTOR);
			if (element === null || target.closest('button') !== element.closest('button')) return;
			const dragged = {
				id: element.dataset.stripItem ?? '',
				element,
				left: element.offsetLeft,
				width: element.offsetWidth,
			};
			session.current = {
				pointerId: event.pointerId,
				startX: event.clientX,
				startY: event.clientY,
				dragged,
				members: [dragged],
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
				splitSide: null,
			};
		},
		onPointerMove: (event) => {
			const drag = session.current;
			const tablist = tablistRef.current;
			if (drag === null || tablist === null || event.pointerId !== drag.pointerId) return;
			if (!drag.active) {
				if (Math.hypot(event.clientX - drag.startX, event.clientY - drag.startY) < DRAG_THRESHOLD_PX) return;
				begin(drag, tablist);
			}
			if (!followSplit(drag, tablist, event.clientX, event.clientY)) follow(drag, event.clientX);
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
