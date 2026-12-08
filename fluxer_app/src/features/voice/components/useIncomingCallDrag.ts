// SPDX-License-Identifier: AGPL-3.0-or-later

import Accessibility from '@app/features/accessibility/state/Accessibility';
import {clampPoint, type DragBounds, type Point} from '@app/features/ui/floating_pane';
import {appZoomClientPoint, getAppZoomViewportSize} from '@app/features/ui/utils/AppZoomUtils';
import {
	getAnchorPoint,
	getCentredPoint,
	getIncomingCallBounds,
	type IncomingCallMode,
	pickAnchorForRelease,
	readStoredAnchor,
	readStoredPosition,
	storeAnchor,
	storePosition,
} from '@app/features/voice/components/IncomingCallPlacement';
import {SNAP_SPRING} from '@app/features/voice/components/pip_overlay/shared';
import {type AnimationPlaybackControls, animate, type MotionValue, useMotionValue} from 'framer-motion';
import type React from 'react';
import {useCallback, useEffect, useLayoutEffect, useRef, useState} from 'react';

const DRAG_THRESHOLD_SQ = 4 ** 2;

interface DragSession {
	pointerId: number;
	startPointer: Point;
	startPosition: Point;
	bounds: DragBounds;
	last: Point;
	lastTime: number;
	velocity: Point;
	dragging: boolean;
}

interface IncomingCallDrag {
	x: MotionValue<number>;
	y: MotionValue<number>;
	placed: boolean;
	dragging: boolean;
	onPointerDown: (event: React.PointerEvent<HTMLElement>) => void;
}

export function useIncomingCallDrag(
	mode: IncomingCallMode,
	cardRef: React.RefObject<HTMLElement | null>,
): IncomingCallDrag {
	const x = useMotionValue(0);
	const y = useMotionValue(0);
	const [placed, setPlaced] = useState(false);
	const [dragging, setDragging] = useState(false);
	const sessionRef = useRef<DragSession | null>(null);
	const frameRef = useRef<number | null>(null);
	const pendingRef = useRef<{pointerId: number; point: Point; time: number} | null>(null);
	const animationsRef = useRef<Array<AnimationPlaybackControls>>([]);
	const detachRef = useRef<(() => void) | null>(null);

	const stopAnimations = useCallback(() => {
		for (const animation of animationsRef.current) animation.stop();
		animationsRef.current = [];
	}, []);

	const measureBounds = useCallback((): DragBounds | null => {
		const element = cardRef.current;
		if (!element) return null;
		return getIncomingCallBounds(getAppZoomViewportSize(), {
			width: element.offsetWidth,
			height: element.offsetHeight,
		});
	}, [cardRef]);

	const moveTo = useCallback(
		(target: Point, animated: boolean) => {
			stopAnimations();
			if (!animated || Accessibility.useReducedMotion) {
				x.set(target.x);
				y.set(target.y);
				return;
			}
			animationsRef.current = [animate(x, target.x, SNAP_SPRING), animate(y, target.y, SNAP_SPRING)];
		},
		[stopAnimations, x, y],
	);

	const resolveRestingPoint = useCallback(
		(bounds: DragBounds): Point => {
			if (mode === 'free') return clampPoint(readStoredPosition() ?? getCentredPoint(bounds), bounds);
			return getAnchorPoint(readStoredAnchor(), bounds);
		},
		[mode],
	);

	const place = useCallback(() => {
		if (mode === 'banner' || sessionRef.current?.dragging) return;
		const bounds = measureBounds();
		if (!bounds) return;
		moveTo(resolveRestingPoint(bounds), false);
		setPlaced(true);
	}, [measureBounds, mode, moveTo, resolveRestingPoint]);

	const endSession = useCallback(() => {
		detachRef.current?.();
		detachRef.current = null;
		if (frameRef.current !== null) cancelAnimationFrame(frameRef.current);
		frameRef.current = null;
		pendingRef.current = null;
		sessionRef.current = null;
		setDragging(false);
	}, []);

	useLayoutEffect(() => {
		endSession();
		stopAnimations();
		if (mode === 'banner') {
			x.set(0);
			y.set(0);
			return;
		}
		place();
	}, [mode]);

	useEffect(() => {
		if (mode === 'banner') return;
		const element = cardRef.current;
		const observer = element ? new ResizeObserver(place) : null;
		if (element && observer) observer.observe(element);
		window.addEventListener('resize', place);
		return () => {
			observer?.disconnect();
			window.removeEventListener('resize', place);
		};
	}, [cardRef, mode, place]);

	useEffect(
		() => () => {
			endSession();
			stopAnimations();
		},
		[endSession, stopAnimations],
	);

	const flushMove = useCallback(() => {
		frameRef.current = null;
		const session = sessionRef.current;
		const pending = pendingRef.current;
		pendingRef.current = null;
		if (!session || !pending || pending.pointerId !== session.pointerId) return;
		const deltaX = pending.point.x - session.startPointer.x;
		const deltaY = pending.point.y - session.startPointer.y;
		if (!session.dragging) {
			if (deltaX * deltaX + deltaY * deltaY <= DRAG_THRESHOLD_SQ) return;
			stopAnimations();
			session.dragging = true;
			setDragging(true);
		}
		const elapsed = Math.max(1, pending.time - session.lastTime);
		session.velocity = {
			x: ((pending.point.x - session.last.x) / elapsed) * 1000,
			y: ((pending.point.y - session.last.y) / elapsed) * 1000,
		};
		session.last = pending.point;
		session.lastTime = pending.time;
		const next = clampPoint({x: session.startPosition.x + deltaX, y: session.startPosition.y + deltaY}, session.bounds);
		x.set(next.x);
		y.set(next.y);
	}, [stopAnimations, x, y]);

	const handlePointerMove = useCallback(
		(event: PointerEvent) => {
			const session = sessionRef.current;
			if (!session || session.pointerId !== event.pointerId) return;
			pendingRef.current = {
				pointerId: event.pointerId,
				point: appZoomClientPoint(event.clientX, event.clientY),
				time: event.timeStamp,
			};
			if (frameRef.current === null) frameRef.current = requestAnimationFrame(flushMove);
		},
		[flushMove],
	);

	const handlePointerUp = useCallback(
		(event: PointerEvent) => {
			const session = sessionRef.current;
			if (!session || session.pointerId !== event.pointerId) return;
			if (frameRef.current !== null) {
				cancelAnimationFrame(frameRef.current);
				flushMove();
			}
			const wasDragging = session.dragging;
			const released = {x: x.get(), y: y.get()};
			const {velocity, bounds} = session;
			endSession();
			if (!wasDragging) return;
			if (mode === 'free') {
				storePosition(released);
				place();
				return;
			}
			const anchor = pickAnchorForRelease(released, velocity, bounds);
			storeAnchor(anchor);
			moveTo(getAnchorPoint(anchor, bounds), true);
		},
		[endSession, flushMove, mode, moveTo, place, x, y],
	);

	const onPointerDown = useCallback(
		(event: React.PointerEvent<HTMLElement>) => {
			if (mode === 'banner' || event.button !== 0) return;
			if ((event.target as HTMLElement | null)?.closest('button, a')) return;
			const bounds = measureBounds();
			if (!bounds) return;
			endSession();
			const point = appZoomClientPoint(event.clientX, event.clientY);
			sessionRef.current = {
				pointerId: event.pointerId,
				startPointer: point,
				startPosition: {x: x.get(), y: y.get()},
				bounds,
				last: point,
				lastTime: event.timeStamp,
				velocity: {x: 0, y: 0},
				dragging: false,
			};
			window.addEventListener('pointermove', handlePointerMove);
			window.addEventListener('pointerup', handlePointerUp);
			window.addEventListener('pointercancel', handlePointerUp);
			detachRef.current = () => {
				window.removeEventListener('pointermove', handlePointerMove);
				window.removeEventListener('pointerup', handlePointerUp);
				window.removeEventListener('pointercancel', handlePointerUp);
			};
		},
		[endSession, handlePointerMove, handlePointerUp, measureBounds, mode, x, y],
	);

	return {x, y, placed, dragging, onPointerDown};
}
