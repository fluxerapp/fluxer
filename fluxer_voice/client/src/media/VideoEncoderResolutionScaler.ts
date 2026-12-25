// SPDX-License-Identifier: AGPL-3.0-or-later

const WINDOW_US = 2_000_000;
const WINDOW_FRAMES_MIN = 20;
const DROP_SHARE_STEP_DOWN = 0.1;
const STEP_FACTOR = 3 / 4;
const SCALE_MIN = 1 / 2;
const PROBE_DELAY_START_US = 20_000_000;
const PROBE_DELAY_MAX_US = 160_000_000;
const PROBE_BACKOFF_FACTOR = 2;
const TARGET_RISE_RESTORE = 1.5;

export class VideoEncoderResolutionScaler {
	private steps = 0;
	private windowStartUs: number | null = null;
	private offered = 0;
	private dropped = 0;
	private changedUs: number | null = null;
	private probeDelayUs = PROBE_DELAY_START_US;
	private probing = false;
	private stepTargetBps: number | null = null;

	scale(): number {
		return Math.max(SCALE_MIN, STEP_FACTOR ** this.steps);
	}

	observe(nowUs: number, dropped: boolean, targetBps: number): boolean {
		const windowStartUs = this.windowStartUs ?? nowUs;
		this.windowStartUs = windowStartUs;
		this.offered += 1;
		this.dropped += dropped ? 1 : 0;
		if (this.steps > 0 && this.probeDue(nowUs, targetBps)) {
			this.steps -= 1;
			this.probing = true;
			this.stepTargetBps = null;
			this.changed(nowUs);
			return true;
		}
		if (nowUs - windowStartUs < WINDOW_US) {
			return false;
		}
		const overshooting = this.offered >= WINDOW_FRAMES_MIN && this.dropped >= this.offered * DROP_SHARE_STEP_DOWN;
		if (overshooting && this.scale() > SCALE_MIN) {
			this.probeDelayUs = this.probing
				? Math.min(this.probeDelayUs * PROBE_BACKOFF_FACTOR, PROBE_DELAY_MAX_US)
				: this.probeDelayUs;
			this.probing = false;
			this.steps += 1;
			this.stepTargetBps = targetBps;
			this.changed(nowUs);
			return true;
		}
		if (this.probing && !overshooting) {
			this.probing = false;
			this.probeDelayUs = PROBE_DELAY_START_US;
		}
		this.resetWindow(nowUs);
		return false;
	}

	private probeDue(nowUs: number, targetBps: number): boolean {
		const changedUs = this.changedUs ?? nowUs;
		return (
			nowUs - changedUs >= this.probeDelayUs ||
			(this.stepTargetBps != null && targetBps >= this.stepTargetBps * TARGET_RISE_RESTORE)
		);
	}

	private changed(nowUs: number): void {
		this.changedUs = nowUs;
		this.resetWindow(nowUs);
	}

	private resetWindow(nowUs: number): void {
		this.windowStartUs = nowUs;
		this.offered = 0;
		this.dropped = 0;
	}
}
