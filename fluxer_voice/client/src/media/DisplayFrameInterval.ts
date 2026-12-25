// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Micros} from './core/ClientCoreBinding';
import {
	type AnimationFrameScheduler,
	DISPLAY_FRAME_INTERVAL_DEFAULT_US,
	DISPLAY_FRAME_INTERVAL_MAX_US,
	DISPLAY_FRAME_INTERVAL_MIN_US,
	DISPLAY_FRAME_INTERVAL_SAMPLES,
} from './DisplayFrameClock';

export const DISPLAY_FRAME_INTERVAL_RESAMPLE_US = 5_000_000;

export class DisplayFrameInterval {
	private intervalUs: Micros = DISPLAY_FRAME_INTERVAL_DEFAULT_US;
	private sampledAt: Micros | null = null;
	private handle: number | null = null;
	private previousMs: number | null = null;
	private readonly deltas: Array<Micros> = [];

	constructor(
		private readonly frames: AnimationFrameScheduler | null,
		private readonly now: () => Micros,
		private readonly onChange: ((intervalUs: Micros, previousUs: Micros) => void) | null = null,
	) {}

	start(): void {
		this.sample();
	}

	current(): Micros {
		this.sample();
		return this.intervalUs;
	}

	dispose(): void {
		if (this.handle != null) {
			this.frames?.cancel(this.handle);
		}
		this.handle = null;
		this.previousMs = null;
		this.deltas.length = 0;
		this.sampledAt = null;
	}

	private sample(): void {
		if (this.frames == null || this.handle != null) {
			return;
		}
		const now = this.now();
		if (this.sampledAt != null && now - this.sampledAt < DISPLAY_FRAME_INTERVAL_RESAMPLE_US) {
			return;
		}
		this.sampledAt = now;
		this.previousMs = null;
		this.deltas.length = 0;
		this.request();
	}

	private request(): void {
		const frames = this.frames;
		if (frames == null) {
			return;
		}
		this.handle = frames.request((timeMs) => this.frame(timeMs));
	}

	private frame(timeMs: number): void {
		this.handle = null;
		const previous = this.previousMs;
		this.previousMs = timeMs;
		if (previous != null) {
			const delta = Math.round((timeMs - previous) * 1_000);
			if (delta >= DISPLAY_FRAME_INTERVAL_MIN_US && delta <= DISPLAY_FRAME_INTERVAL_MAX_US) {
				this.deltas.push(delta);
			}
		}
		if (this.deltas.length < DISPLAY_FRAME_INTERVAL_SAMPLES) {
			this.request();
			return;
		}
		const sorted = [...this.deltas].sort((left, right) => left - right);
		const previousUs = this.intervalUs;
		this.intervalUs = sorted[Math.floor(sorted.length / 2)] ?? DISPLAY_FRAME_INTERVAL_DEFAULT_US;
		this.deltas.length = 0;
		this.previousMs = null;
		if (this.intervalUs !== previousUs) {
			this.onChange?.(this.intervalUs, previousUs);
		}
	}
}
