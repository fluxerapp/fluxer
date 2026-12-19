// SPDX-License-Identifier: AGPL-3.0-or-later

import type React from 'react';
import {useCallback, useEffect, useRef, useState} from 'react';

export type RoleRowDropSide = 'before' | 'after';

interface UseRoleRowReorderOptions {
	readonly ids: ReadonlyArray<string>;
	readonly enabled: boolean;
	readonly onMove: (id: string, toIndex: number) => void;
	readonly describeMove: (id: string, toIndex: number) => string;
}

interface DragState {
	readonly id: string;
	readonly fromIndex: number;
	readonly pointerId: number;
	readonly target: number | null;
}

const AUTO_SCROLL_EDGE = 48;
const AUTO_SCROLL_SPEED = 12;

function findScrollParent(node: HTMLElement | null): HTMLElement | null {
	let current = node?.parentElement ?? null;
	while (current) {
		const style = getComputedStyle(current);
		if (/(auto|scroll)/.test(style.overflowY) && current.scrollHeight > current.clientHeight) return current;
		current = current.parentElement;
	}
	return null;
}

export function useRoleRowReorder({ids, enabled, onMove, describeMove}: UseRoleRowReorderOptions) {
	const rowNodes = useRef(new Map<string, HTMLElement>());
	const [drag, setDrag] = useState<DragState | null>(null);
	const dragRef = useRef<DragState | null>(null);
	const [announcement, setAnnouncement] = useState('');
	const pointerY = useRef(0);
	const frame = useRef<number | null>(null);
	const latest = useRef({ids, onMove, describeMove});
	latest.current = {ids, onMove, describeMove};

	const announce = useCallback((message: string) => {
		setAnnouncement((previous) => (previous === message ? `${message} ` : message));
	}, []);

	const updateDrag = useCallback((next: DragState | null) => {
		dragRef.current = next;
		setDrag(next);
	}, []);

	const rowRef = useCallback(
		(id: string) => (node: HTMLElement | null) => {
			if (node) rowNodes.current.set(id, node);
			else rowNodes.current.delete(id);
		},
		[],
	);

	const computeTarget = useCallback((fromIndex: number, y: number) => {
		const {ids: currentIds} = latest.current;
		let gap = 0;
		for (const rowId of currentIds) {
			const node = rowNodes.current.get(rowId);
			if (!node) continue;
			const rect = node.getBoundingClientRect();
			if (y > rect.top + rect.height / 2) gap++;
		}
		const toIndex = gap > fromIndex ? gap - 1 : gap;
		return toIndex === fromIndex ? null : gap;
	}, []);

	const dragId = drag?.id ?? null;
	const dragPointer = drag?.pointerId ?? null;

	useEffect(() => {
		if (dragId == null || dragPointer == null) return;
		const scroller = findScrollParent(rowNodes.current.get(dragId) ?? null);
		const refresh = () => {
			const current = dragRef.current;
			if (!current) return;
			const target = computeTarget(current.fromIndex, pointerY.current);
			if (target !== current.target) updateDrag({...current, target});
		};
		const tick = () => {
			if (scroller) {
				const rect = scroller.getBoundingClientRect();
				const y = pointerY.current;
				const before = scroller.scrollTop;
				if (y < rect.top + AUTO_SCROLL_EDGE) scroller.scrollTop -= AUTO_SCROLL_SPEED;
				else if (y > rect.bottom - AUTO_SCROLL_EDGE) scroller.scrollTop += AUTO_SCROLL_SPEED;
				if (scroller.scrollTop !== before) refresh();
			}
			frame.current = window.requestAnimationFrame(tick);
		};
		frame.current = window.requestAnimationFrame(tick);
		const handleMove = (event: PointerEvent) => {
			if (event.pointerId !== dragPointer) return;
			pointerY.current = event.clientY;
			refresh();
		};
		const finish = (event: PointerEvent, commit: boolean) => {
			if (event.pointerId !== dragPointer) return;
			const current = dragRef.current;
			updateDrag(null);
			if (!current || !commit || current.target == null) return;
			const toIndex = current.target > current.fromIndex ? current.target - 1 : current.target;
			latest.current.onMove(current.id, toIndex);
			announce(latest.current.describeMove(current.id, toIndex));
		};
		const handleUp = (event: PointerEvent) => finish(event, true);
		const handleCancel = (event: PointerEvent) => finish(event, false);
		const handleKey = (event: KeyboardEvent) => {
			if (event.key !== 'Escape') return;
			event.preventDefault();
			event.stopPropagation();
			updateDrag(null);
		};
		window.addEventListener('pointermove', handleMove);
		window.addEventListener('pointerup', handleUp);
		window.addEventListener('pointercancel', handleCancel);
		window.addEventListener('keydown', handleKey, true);
		return () => {
			if (frame.current != null) window.cancelAnimationFrame(frame.current);
			window.removeEventListener('pointermove', handleMove);
			window.removeEventListener('pointerup', handleUp);
			window.removeEventListener('pointercancel', handleCancel);
			window.removeEventListener('keydown', handleKey, true);
		};
	}, [dragId, dragPointer, computeTarget, updateDrag, announce]);

	const handleProps = useCallback(
		(id: string): React.HTMLAttributes<HTMLSpanElement> => ({
			onPointerDown: (event) => {
				if (!enabled || event.button !== 0) return;
				const fromIndex = latest.current.ids.indexOf(id);
				if (fromIndex === -1) return;
				event.preventDefault();
				pointerY.current = event.clientY;
				updateDrag({id, fromIndex, pointerId: event.pointerId, target: null});
			},
		}),
		[enabled, updateDrag],
	);

	const keyMove = useCallback(
		(id: string, delta: -1 | 1) => {
			if (!enabled) return;
			const {ids: currentIds, onMove: move, describeMove: describe} = latest.current;
			const fromIndex = currentIds.indexOf(id);
			const toIndex = fromIndex + delta;
			if (fromIndex === -1 || toIndex < 0 || toIndex >= currentIds.length) return;
			move(id, toIndex);
			announce(describe(id, toIndex));
		},
		[enabled, announce],
	);

	const indicatorFor = useCallback(
		(id: string): RoleRowDropSide | null => {
			if (drag == null || drag.target == null) return null;
			const index = ids.indexOf(id);
			if (drag.target === index) return 'before';
			if (drag.target === ids.length && index === ids.length - 1) return 'after';
			return null;
		},
		[drag, ids],
	);

	return {draggingId: drag?.id ?? null, rowRef, handleProps, keyMove, indicatorFor, announcement};
}
