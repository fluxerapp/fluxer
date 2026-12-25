// SPDX-License-Identifier: AGPL-3.0-or-later

import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';

type ResizeCallback = (entry: ResizeObserverEntry) => void;

interface WindowResizeObserver {
	readonly observer: ResizeObserver;
	readonly callbacks: Map<Element, Map<ResizeCallback, number>>;
}

type OwnerWindow = Document['defaultView'];

const observersByWindow = new Map<OwnerWindow, WindowResizeObserver>();

function createWindowObserver(ownerWindow: OwnerWindow): WindowResizeObserver {
	const Observer = ownerWindow?.ResizeObserver ?? ResizeObserver;
	const callbacks = new Map<Element, Map<ResizeCallback, number>>();
	const shared: WindowResizeObserver = {
		callbacks,
		observer: new Observer((entries) => {
			for (const entry of entries) {
				if (observersByWindow.get(ownerWindow) !== shared) return;
				const handlers = callbacks.get(entry.target);
				if (!handlers) continue;
				for (const callback of [...handlers.keys()]) {
					if (callbacks.get(entry.target) !== handlers) break;
					if (!handlers.has(callback)) continue;
					try {
						callback(entry);
					} catch (error) {
						console.error('SharedResizeObserver callback threw:', error);
					}
				}
			}
		}),
	};
	return shared;
}

function retireWindowObserver(ownerWindow: OwnerWindow, shared: WindowResizeObserver): void {
	if (observersByWindow.get(ownerWindow) === shared) {
		observersByWindow.delete(ownerWindow);
	}
	shared.observer.disconnect();
}

export function observeResize(element: Element, callback: ResizeCallback): () => void {
	const ownerWindow = isFluxerVoiceSwitchOn() ? element.ownerDocument.defaultView : null;
	let shared = observersByWindow.get(ownerWindow);
	if (!shared) {
		shared = createWindowObserver(ownerWindow);
		observersByWindow.set(ownerWindow, shared);
	}
	const {observer, callbacks} = shared;
	let handlers = callbacks.get(element);
	if (!handlers) {
		try {
			observer.observe(element);
		} catch (error) {
			if (callbacks.size === 0) {
				retireWindowObserver(ownerWindow, shared);
			}
			throw error;
		}
		handlers = new Map();
		callbacks.set(element, handlers);
	}
	handlers.set(callback, (handlers.get(callback) ?? 0) + 1);
	const owner = shared;
	let released = false;
	return () => {
		if (released) return;
		released = true;
		const count = handlers.get(callback);
		if (!count) throw new Error('Resize subscription has no active callback');
		if (count > 1) {
			handlers.set(callback, count - 1);
			return;
		}
		handlers.delete(callback);
		if (handlers.size > 0) return;
		callbacks.delete(element);
		if (callbacks.size === 0) {
			retireWindowObserver(ownerWindow, owner);
		} else {
			observer.unobserve(element);
		}
	};
}
