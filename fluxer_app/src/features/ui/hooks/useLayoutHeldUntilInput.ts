// SPDX-License-Identifier: AGPL-3.0-or-later

import {createContext, type RefObject, useContext, useEffect, useRef, useState} from 'react';

const RECENT_INPUT_MS = 400;

export const LayoutHoldScopeContext = createContext<RefObject<HTMLElement | null> | null>(null);

let lastInputAt = Number.NEGATIVE_INFINITY;
let lastInputTarget: EventTarget | null = null;
let lastKeyDownTarget: EventTarget | null = null;
let tracking = false;

function isTextEntry(event: Event): boolean {
	if (!(event instanceof KeyboardEvent)) return false;
	const target = event.target;
	if (!(target instanceof HTMLElement)) return false;
	return target.isContentEditable || target.matches('input, textarea, select');
}

function trackInput(event: Event): void {
	if (event.type === 'keydown') lastKeyDownTarget = event.target;
	if (isTextEntry(event)) return;
	lastInputAt = performance.now();
	lastInputTarget = event.target;
}

function ensureInputTracking(): void {
	if (tracking) return;
	tracking = true;
	window.addEventListener('pointerdown', trackInput, true);
	window.addEventListener('keydown', trackInput, true);
}

function isOutside(scope: RefObject<HTMLElement | null> | null, target: EventTarget | null): boolean {
	const element = scope?.current;
	return !(element && target instanceof Node && element.contains(target));
}

function useLayoutHoldScope(): RefObject<HTMLElement | null> | null {
	useEffect(ensureInputTracking, []);
	return useContext(LayoutHoldScopeContext);
}

function releaseOnInputOutside(scope: RefObject<HTMLElement | null> | null, release: () => void): () => void {
	if (performance.now() - lastInputAt < RECENT_INPUT_MS && isOutside(scope, lastInputTarget)) {
		release();
		return () => {};
	}
	const handle = (event: Event) => {
		if (isTextEntry(event) || !isOutside(scope, event.target)) return;
		if (event.type === 'keyup' && !isOutside(scope, lastKeyDownTarget)) return;
		requestAnimationFrame(release);
	};
	window.addEventListener('click', handle, true);
	window.addEventListener('keyup', handle, true);
	return () => {
		window.removeEventListener('click', handle, true);
		window.removeEventListener('keyup', handle, true);
	};
}

export function useLayoutHeldUntilInput<T>(value: T | null, immediate = false): T | null {
	const scope = useLayoutHoldScope();
	const [shown, setShown] = useState<T | null>(value);
	const latestRef = useRef(value);
	latestRef.current = value;
	const held = !immediate && (value == null) !== (shown == null);
	useEffect(() => {
		if (!held) {
			if (shown !== value) setShown(value);
			return;
		}
		return releaseOnInputOutside(scope, () => setShown(latestRef.current));
	}, [held, shown, value, scope]);
	return held ? shown : value;
}

export function useClearedOnInput(active: boolean, clear: () => void): void {
	const scope = useLayoutHoldScope();
	const clearRef = useRef(clear);
	clearRef.current = clear;
	useEffect(() => {
		if (!active) return;
		return releaseOnInputOutside(scope, () => clearRef.current());
	}, [active, scope]);
}
