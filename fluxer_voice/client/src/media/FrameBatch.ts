// SPDX-License-Identifier: AGPL-3.0-or-later

export type RequestFrame = (run: () => void) => () => void;

const FRAME_MS = 16;
const HIDDEN_FRAME_MS = 100;

export function animationFrame(run: () => void): () => void {
	const frames = typeof requestAnimationFrame === 'function';
	const timer = setTimeout(fire, frames ? HIDDEN_FRAME_MS : FRAME_MS);
	const frame = frames ? requestAnimationFrame(fire) : 0;
	function cancel(): void {
		clearTimeout(timer);
		if (frames) {
			cancelAnimationFrame(frame);
		}
	}
	function fire(): void {
		cancel();
		run();
	}
	return cancel;
}

export class FrameBatch<K, V> {
	private readonly pending = new Map<K, V>();
	private cancel: (() => void) | null = null;

	constructor(
		private readonly deliver: (values: ReadonlyArray<V>) => void,
		private readonly requestFrame: RequestFrame = animationFrame,
	) {}

	add(key: K, value: V): void {
		this.pending.set(key, value);
		if (this.cancel === null) {
			this.cancel = this.requestFrame(() => this.flush());
		}
	}

	flush(): void {
		this.cancel = null;
		if (this.pending.size === 0) {
			return;
		}
		const values = [...this.pending.values()];
		this.pending.clear();
		this.deliver(values);
	}

	dispose(): void {
		this.cancel?.();
		this.cancel = null;
		this.pending.clear();
	}
}
