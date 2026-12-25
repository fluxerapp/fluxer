// SPDX-License-Identifier: AGPL-3.0-or-later

const FRAME_SIZE_ALPHA = 0.9;
const KEY_FRAME_RATIO_ALPHA = 0.99;
const KEY_FRAME_RATIO_START = 1 / 300;
const DROP_RATIO_ALPHA = 0.9;
const DROP_RATIO_FAST_ALPHA = 0.8;
const DROP_RATIO_FAST_LEVEL = 1.3;
const MAX_DROP_DURATION_SECONDS = 4;
const CAMERA_DELTA_INTERVAL_US = 300_000;
const CAMERA_DELTA_BUDGET_SECONDS = 0.1;
const START_TARGET_KBPS = 300;
const START_FRAMERATE = 30;
const LEAKY_BUCKET_SECONDS = 0.5;
const ACCUMULATOR_CAP_SECONDS = 3;
const LARGE_DELTA_FACTOR = 3;
const LARGE_FRAME_SPREAD_START = 4.5;
const LARGE_FRAME_SPREAD_MIN = 5;
const LARGE_FRAME_SPREAD_SECONDS = 0.5;
const RATIO_DENOMINATOR_MIN = 1e-5;
const INPUT_RATE_WINDOW_US = 1_000_000;
const INPUT_RATE_RESOLUTION_US = 1_000;

class ExpFilter {
	private filtered: number | null = null;

	constructor(private alpha: number) {}

	value(): number | null {
		return this.filtered;
	}

	updateBase(alpha: number): void {
		this.alpha = alpha;
	}

	apply(exponent: number, sample: number): void {
		const filtered = this.filtered;
		if (filtered == null) {
			this.filtered = sample;
			return;
		}
		const weight = exponent === 1 ? this.alpha : this.alpha ** exponent;
		this.filtered = weight * filtered + (1 - weight) * sample;
	}
}

export class VideoFrameDropper {
	private readonly keyFrameRatio = new ExpFilter(KEY_FRAME_RATIO_ALPHA);
	private readonly deltaFrameSizeKbits = new ExpFilter(FRAME_SIZE_ALPHA);
	private readonly dropRatio = new ExpFilter(DROP_RATIO_ALPHA);
	private accumulatorKbits = 0;
	private accumulatorMaxKbits = START_TARGET_KBPS * LEAKY_BUCKET_SECONDS;
	private targetKbps = START_TARGET_KBPS;
	private incomingFramerate = START_FRAMERATE;
	private largeFrameSpread = LARGE_FRAME_SPREAD_START;
	private largeFrameChunks = 0;
	private largeFrameChunkKbits = 0;
	private dropNext = false;
	private dropCount = 0;
	private wasBelowMax = true;
	private nextCameraDeltaUs: number | null = null;

	constructor() {
		this.keyFrameRatio.apply(1, KEY_FRAME_RATIO_START);
		this.dropRatio.apply(0, 0);
	}

	setRates(targetKbps: number, incomingFramerate: number): void {
		this.accumulatorMaxKbits = targetKbps * LEAKY_BUCKET_SECONDS;
		if (this.targetKbps > 0 && targetKbps < this.targetKbps && this.accumulatorKbits > this.accumulatorMaxKbits) {
			this.accumulatorKbits = (targetKbps / this.targetKbps) * this.accumulatorKbits;
		}
		this.targetKbps = targetKbps;
		this.capAccumulator();
		this.incomingFramerate = incomingFramerate;
	}

	fill(frameBytes: number, deltaFrame: boolean): void {
		if (frameBytes <= 0) {
			return;
		}
		let frameKbits = (8 * frameBytes) / 1_000;
		if (!deltaFrame) {
			this.keyFrameRatio.apply(1, 1);
			if (this.largeFrameChunks === 0) {
				const ratio = this.keyFrameRatio.value() ?? 0;
				this.largeFrameChunks =
					ratio > 1e-5 && 1 / ratio < this.largeFrameSpread
						? Math.trunc(1 / ratio + 0.5)
						: Math.trunc(this.largeFrameSpread + 0.5);
				this.largeFrameChunkKbits = frameKbits / this.largeFrameChunks;
				frameKbits = 0;
			}
		} else {
			const average = this.deltaFrameSizeKbits.value();
			if (average != null && frameKbits > LARGE_DELTA_FACTOR * average && this.largeFrameChunks === 0) {
				this.largeFrameChunks = Math.trunc(this.largeFrameSpread + 0.5);
				this.largeFrameChunkKbits = frameKbits / this.largeFrameChunks;
				frameKbits = 0;
			} else {
				this.deltaFrameSizeKbits.apply(1, frameKbits);
			}
			this.keyFrameRatio.apply(1, 0);
		}
		this.accumulatorKbits += frameKbits;
		this.capAccumulator();
	}

	leak(inputFramerate: number): void {
		if (inputFramerate < 1 || this.targetKbps < 0) {
			return;
		}
		this.largeFrameSpread = Math.max(LARGE_FRAME_SPREAD_SECONDS * inputFramerate, LARGE_FRAME_SPREAD_MIN);
		let expectedKbits = this.targetKbps / inputFramerate;
		if (this.largeFrameChunks > 0) {
			expectedKbits -= this.largeFrameChunkKbits;
			this.largeFrameChunks -= 1;
		}
		this.accumulatorKbits = Math.max(0, this.accumulatorKbits - expectedKbits);
		this.updateRatio();
	}

	dropCameraDelta(nowUs: number): boolean {
		const dropped = this.dropFrame();
		if (dropped) {
			const average = this.deltaFrameSizeKbits.value();
			if (
				this.nextCameraDeltaUs == null ||
				nowUs < this.nextCameraDeltaUs ||
				average == null ||
				average > this.targetKbps * CAMERA_DELTA_BUDGET_SECONDS
			) {
				return true;
			}
			this.dropCount = 0;
		}
		this.nextCameraDeltaUs = nowUs + CAMERA_DELTA_INTERVAL_US;
		return false;
	}

	dropFrame(): boolean {
		if (this.dropNext) {
			this.dropNext = false;
			this.dropCount = 0;
		}
		const ratio = this.dropRatio.value() ?? 0;
		if (ratio >= 0.5) {
			const maxLimit = Math.trunc(this.incomingFramerate * MAX_DROP_DURATION_SECONDS);
			const limit = Math.min(Math.trunc(1 / Math.max(1 - ratio, RATIO_DENOMINATOR_MIN) - 1 + 0.5), maxLimit);
			if (this.dropCount < 0) {
				this.dropCount = -this.dropCount;
			}
			if (this.dropCount < limit) {
				this.dropCount += 1;
				return true;
			}
			this.dropCount = 0;
			return false;
		}
		if (ratio > 0) {
			const limit = -Math.trunc(1 / Math.max(ratio, RATIO_DENOMINATOR_MIN) - 1 + 0.5);
			if (this.dropCount > 0) {
				this.dropCount = -this.dropCount;
			}
			if (this.dropCount > limit) {
				const drop = this.dropCount === 0;
				this.dropCount -= 1;
				return drop;
			}
			this.dropCount = 0;
			return false;
		}
		this.dropCount = 0;
		return false;
	}

	private updateRatio(): void {
		this.dropRatio.updateBase(
			this.accumulatorKbits > DROP_RATIO_FAST_LEVEL * this.accumulatorMaxKbits
				? DROP_RATIO_FAST_ALPHA
				: DROP_RATIO_ALPHA,
		);
		if (this.accumulatorKbits > this.accumulatorMaxKbits) {
			if (this.wasBelowMax) {
				this.dropNext = true;
			}
			this.dropRatio.apply(1, 1);
			this.dropRatio.updateBase(DROP_RATIO_ALPHA);
		} else {
			this.dropRatio.apply(1, 0);
		}
		this.wasBelowMax = this.accumulatorKbits < this.accumulatorMaxKbits;
	}

	private capAccumulator(): void {
		this.accumulatorKbits = Math.min(this.accumulatorKbits, this.targetKbps * ACCUMULATOR_CAP_SECONDS);
	}
}

export class VideoInputFrameRate {
	private readonly samples: Array<number> = [];
	private firstUs: number | null = null;

	observe(timestampUs: number): number | null {
		const samples = this.samples;
		const last = samples.at(-1);
		if (last != null && timestampUs < last) {
			samples.length = 0;
			this.firstUs = null;
		}
		while ((samples[0] ?? timestampUs) <= timestampUs - INPUT_RATE_WINDOW_US) {
			samples.shift();
		}
		const firstUs = this.firstUs;
		this.firstUs ??= timestampUs;
		const rate =
			firstUs == null
				? null
				: this.rate(Math.min(timestampUs - firstUs + INPUT_RATE_RESOLUTION_US, INPUT_RATE_WINDOW_US));
		samples.push(timestampUs);
		return rate;
	}

	private rate(activeUs: number): number | null {
		const count = this.samples.length;
		if (count === 0 || activeUs <= INPUT_RATE_RESOLUTION_US || (count <= 1 && activeUs < INPUT_RATE_WINDOW_US)) {
			return null;
		}
		return Math.round((count * 1_000_000) / activeUs);
	}
}
