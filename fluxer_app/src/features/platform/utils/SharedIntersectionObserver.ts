// SPDX-License-Identifier: AGPL-3.0-or-later

type Callback = (entry: IntersectionObserverEntry) => void;

interface SharedObserverState {
	observer: IntersectionObserver;
	callbacks: WeakMap<Element, Set<Callback>>;
	refCount: number;
}

interface ObserverOptions {
	root?: Element | null;
	rootMargin?: string;
	threshold?: number | Array<number>;
}

const pools = new WeakMap<Document, Map<string, SharedObserverState>>();

function poolFor(ownerDocument: Document): Map<string, SharedObserverState> {
	let pool = pools.get(ownerDocument);
	if (pool === undefined) {
		pool = new Map();
		pools.set(ownerDocument, pool);
	}
	return pool;
}

function thresholdKey(threshold: number | Array<number> | undefined): string {
	if (threshold === undefined) return '0';
	if (typeof threshold === 'number') return String(threshold);
	return threshold.join(',');
}

const rootIds = new WeakMap<Element, string>();
let rootIdCounter = 0;

function rootKey(root: Element | null | undefined): string {
	if (!root) return 'document';
	let id = rootIds.get(root);
	if (id === undefined) {
		id = `r${++rootIdCounter}`;
		rootIds.set(root, id);
	}
	return `el:${id}`;
}

function buildKey(options: ObserverOptions): string {
	return `${rootKey(options.root ?? null)}|${options.rootMargin ?? '0px'}|${thresholdKey(options.threshold)}`;
}

function acquirePooledObserver(
	pool: Map<string, SharedObserverState>,
	key: string,
	view: Window & typeof globalThis,
	options: ObserverOptions,
): SharedObserverState {
	let state = pool.get(key);
	if (state) return state;
	const callbacks = new WeakMap<Element, Set<Callback>>();
	const observer = new view.IntersectionObserver(
		(entries) => {
			for (let i = 0; i < entries.length; i++) {
				const entry = entries[i];
				const handlers = callbacks.get(entry.target);
				if (!handlers) continue;
				for (const cb of handlers) {
					try {
						cb(entry);
					} catch (error) {
						console.error('SharedIntersectionObserver callback threw:', error);
					}
				}
			}
		},
		{
			root: options.root ?? null,
			rootMargin: options.rootMargin,
			threshold: Array.isArray(options.threshold) ? options.threshold.slice() : options.threshold,
		},
	);
	state = {observer, callbacks, refCount: 0};
	pool.set(key, state);
	return state;
}

export function observeIntersection(element: Element, callback: Callback, options: ObserverOptions = {}): () => void {
	const {ownerDocument} = element;
	const pool = poolFor(ownerDocument);
	const key = buildKey(options);
	const state = acquirePooledObserver(pool, key, ownerDocument.defaultView ?? window, options);
	let handlers = state.callbacks.get(element);
	if (!handlers) {
		handlers = new Set();
		state.callbacks.set(element, handlers);
		state.observer.observe(element);
		state.refCount++;
	}
	handlers.add(callback);
	return () => {
		const current = pool.get(key);
		if (!current) return;
		const set = current.callbacks.get(element);
		if (!set) return;
		set.delete(callback);
		if (set.size === 0) {
			current.callbacks.delete(element);
			current.observer.unobserve(element);
			current.refCount--;
			if (current.refCount === 0) {
				current.observer.disconnect();
				pool.delete(key);
			}
		}
	};
}
