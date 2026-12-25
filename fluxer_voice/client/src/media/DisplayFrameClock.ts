// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Micros} from './core/ClientCoreBinding';
import type {TimeoutScheduler} from './PromiseTimeout';

export const DISPLAY_FRAME_INTERVAL_DEFAULT_US = 16_667;
export const DISPLAY_FRAME_INTERVAL_MIN_US = 4_000;
export const DISPLAY_FRAME_INTERVAL_MAX_US = 50_000;
export const DISPLAY_FRAME_INTERVAL_SAMPLES = 9;
export const DISPLAY_FRAME_BACKGROUND_TIMEOUT_US = 250_000;

export interface AnimationFrameScheduler {
	request(callback: (timeMs: number) => void): number;
	cancel(handle: number): void;
}

export interface DisplayFrameClockEnvironment {
	readonly frames: AnimationFrameScheduler | null;
	readonly scheduler: TimeoutScheduler;
	readonly now: () => Micros;
	readonly wantMainThreadFrames: (wanted: boolean) => void;
	readonly frame: (now: Micros, interval: Micros) => void;
}

export class DisplayFrameClock {
	private intervalUs: Micros = DISPLAY_FRAME_INTERVAL_DEFAULT_US;
	private handle: number | null = null;
	private requested = false;
	private mainThreadWanted = false;
	private hidden = false;
	private background = false;
	private fallback: number | null = null;
	private previousUs: Micros | null = null;
	private readonly deltas: Array<Micros> = [];

	constructor(private readonly env: DisplayFrameClockEnvironment) {}

	request(): void {
		this.requested = true;
		const frames = this.env.frames;
		if (frames == null) {
			if (!this.mainThreadWanted) {
				this.mainThreadWanted = true;
				this.env.wantMainThreadFrames(true);
			}
		} else if (this.handle == null) {
			this.handle = frames.request((timeMs) => {
				this.handle = null;
				this.animationFrame(Math.round(timeMs * 1_000));
			});
		}
		this.armFallback();
	}

	mainThreadFrame(frameUs: Micros): void {
		if (this.env.frames != null) {
			return;
		}
		this.animationFrame(frameUs);
	}

	setHidden(hidden: boolean): void {
		if (this.hidden === hidden) {
			return;
		}
		this.hidden = hidden;
		if (this.fallback != null && hidden && !this.background) {
			this.cancelFallback();
			this.armFallback();
		}
	}

	dispose(): void {
		if (this.handle != null) {
			this.env.frames?.cancel(this.handle);
		}
		this.handle = null;
		this.requested = false;
		this.cancelFallback();
		this.background = false;
		if (this.mainThreadWanted) {
			this.mainThreadWanted = false;
			this.env.wantMainThreadFrames(false);
		}
		this.previousUs = null;
		this.deltas.length = 0;
	}

	private animationFrame(frameUs: Micros): void {
		this.background = false;
		if (!this.requested) {
			if (this.env.frames == null && this.mainThreadWanted) {
				this.mainThreadWanted = false;
				this.env.wantMainThreadFrames(false);
			}
			this.previousUs = null;
			return;
		}
		this.learn(frameUs);
		this.run(frameUs);
		if (this.env.frames != null && this.handle == null) {
			this.previousUs = null;
		}
	}

	private fallbackFrame(): void {
		if (!this.requested) {
			return;
		}
		this.background = true;
		this.previousUs = null;
		this.run(this.env.now());
	}

	private run(nowUs: Micros): void {
		this.requested = false;
		this.cancelFallback();
		this.env.frame(nowUs, this.intervalUs);
	}

	private armFallback(): void {
		if (this.fallback != null) {
			return;
		}
		const delayUs = this.hidden || this.background ? this.intervalUs : DISPLAY_FRAME_BACKGROUND_TIMEOUT_US;
		this.fallback = this.env.scheduler.setTimeout(() => {
			this.fallback = null;
			this.fallbackFrame();
		}, delayUs / 1_000);
	}

	private cancelFallback(): void {
		if (this.fallback != null) {
			this.env.scheduler.clearTimeout(this.fallback);
		}
		this.fallback = null;
	}

	private learn(frameUs: Micros): void {
		const previous = this.previousUs;
		this.previousUs = frameUs;
		if (previous == null) {
			return;
		}
		const delta = frameUs - previous;
		if (delta < DISPLAY_FRAME_INTERVAL_MIN_US || delta > DISPLAY_FRAME_INTERVAL_MAX_US) {
			return;
		}
		this.deltas.push(delta);
		if (this.deltas.length > DISPLAY_FRAME_INTERVAL_SAMPLES) {
			this.deltas.shift();
		}
		const sorted = [...this.deltas].sort((left, right) => left - right);
		this.intervalUs = sorted[Math.floor(sorted.length / 2)] ?? DISPLAY_FRAME_INTERVAL_DEFAULT_US;
	}
}

export interface DisplayVisibility {
	hidden(): boolean;
	watch(listener: () => void): () => void;
}

export interface MainThreadDisplayFramesEnvironment {
	readonly frames: AnimationFrameScheduler | null;
	readonly timeOriginMs: number;
	readonly visibility: DisplayVisibility | null;
	readonly tick: (atEpochUs: Micros) => void;
	readonly hidden: (hidden: boolean) => void;
}

export class MainThreadDisplayFrames {
	private handle: number | null = null;
	private readonly unwatch: (() => void) | null;
	private hidden = false;

	constructor(private readonly env: MainThreadDisplayFramesEnvironment) {
		const visibility = env.visibility;
		this.unwatch = visibility?.watch(() => this.setHidden(visibility.hidden())) ?? null;
		if (visibility != null) {
			this.setHidden(visibility.hidden());
		}
	}

	setWanted(wanted: boolean): void {
		if (!wanted) {
			this.stop();
			return;
		}
		if (this.handle != null) {
			return;
		}
		if (this.hidden) {
			this.env.hidden(true);
		}
		this.request();
	}

	stop(): void {
		if (this.handle != null) {
			this.env.frames?.cancel(this.handle);
		}
		this.handle = null;
	}

	dispose(): void {
		this.stop();
		this.unwatch?.();
	}

	private setHidden(hidden: boolean): void {
		if (this.hidden === hidden) {
			return;
		}
		this.hidden = hidden;
		this.env.hidden(hidden);
	}

	private request(): void {
		const frames = this.env.frames;
		if (frames == null) {
			return;
		}
		this.handle = frames.request((timeMs) => {
			this.request();
			this.env.tick(Math.round((this.env.timeOriginMs + timeMs) * 1_000));
		});
	}
}

export interface VisibilityDocument {
	readonly visibilityState: string;
	addEventListener(type: 'visibilitychange', listener: () => void): void;
	removeEventListener(type: 'visibilitychange', listener: () => void): void;
}

export function documentVisibility(document: VisibilityDocument | null | undefined): DisplayVisibility | null {
	if (document == null) {
		return null;
	}
	return {
		hidden: () => document.visibilityState === 'hidden',
		watch: (listener) => {
			document.addEventListener('visibilitychange', listener);
			return () => document.removeEventListener('visibilitychange', listener);
		},
	};
}

export interface AnimationFrameScope {
	readonly requestAnimationFrame?: (callback: (timeMs: number) => void) => number;
	readonly cancelAnimationFrame?: (handle: number) => void;
}

export function workerAnimationFrames(scope: AnimationFrameScope): AnimationFrameScheduler | null {
	const request = scope.requestAnimationFrame;
	const cancel = scope.cancelAnimationFrame;
	if (typeof request !== 'function' || typeof cancel !== 'function') {
		return null;
	}
	return {
		request: (callback) => request.call(scope, callback),
		cancel: (handle) => cancel.call(scope, handle),
	};
}
