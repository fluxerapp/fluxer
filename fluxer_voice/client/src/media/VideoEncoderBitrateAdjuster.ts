// SPDX-License-Identifier: AGPL-3.0-or-later

const WINDOW_MS = 3_000;
const MIN_FRAMES_SINCE_LAYOUT_CHANGE = 30;
const DEFAULT_UTILIZATION_FACTOR = 1.2;
const MAX_UTILIZATION_FACTOR = 2;
const MIN_BITRATE_BPS = 30_000;
const RECONFIGURE_MIN_CHANGE = 0.01;

interface UtilizationSample {
	readonly factor: number;
	readonly timeMs: number;
}

class EncoderOvershootDetector {
	private readonly samples: Array<UtilizationSample> = [];
	private sumFactors = 0;
	private timeLastUpdateMs: number | null = null;
	private targetBps = 0;
	private targetFramerate = 0;
	private bufferBits = 0;

	setTargetRate(targetBps: number, targetFramerate: number, timeMs: number): void {
		if (this.targetBps !== 0) {
			this.leakBits(timeMs);
		} else if (targetBps !== 0) {
			this.timeLastUpdateMs = timeMs;
			this.samples.length = 0;
			this.sumFactors = 0;
			this.bufferBits = 0;
		}
		this.targetBps = targetBps;
		this.targetFramerate = targetFramerate;
	}

	onEncodedFrame(bytes: number, timeMs: number): void {
		if (bytes === 0) {
			if (this.timeLastUpdateMs != null) {
				this.timeLastUpdateMs = Math.max(this.timeLastUpdateMs, timeMs);
			}
			return;
		}
		this.leakBits(timeMs);
		const frameBits = bytes * 8;
		const idealBits = this.idealFrameSizeBits();
		if (idealBits === 0) {
			return;
		}
		const bitsum = frameBits + this.bufferBits;
		const overshootBits = bitsum > idealBits ? Math.min(this.bufferBits, bitsum - idealBits) : 0;
		const factor = this.samples.length === 0 ? Math.max(1, frameBits / idealBits) : 1 + overshootBits / idealBits;
		this.bufferBits += frameBits - overshootBits;
		this.sumFactors += factor;
		this.samples.push({factor, timeMs});
	}

	utilizationFactor(timeMs: number): number | null {
		const cutoffMs = timeMs - WINDOW_MS;
		while ((this.samples[0]?.timeMs ?? cutoffMs) < cutoffMs) {
			const oldest = this.samples.shift();
			this.sumFactors = Math.max(0, this.sumFactors - (oldest?.factor ?? 0));
		}
		return this.samples.length === 0 ? null : this.sumFactors / this.samples.length;
	}

	private idealFrameSizeBits(): number {
		if (this.targetFramerate <= 0 || this.targetBps === 0) {
			return 0;
		}
		return Math.trunc((this.targetBps + this.targetFramerate / 2) / this.targetFramerate);
	}

	private leakBits(timeMs: number): void {
		const lastMs = this.timeLastUpdateMs;
		if (lastMs != null && this.targetBps > 0) {
			const leakedBits = Math.trunc((this.targetBps * (timeMs - lastMs)) / 1_000);
			this.bufferBits = Math.max(0, this.bufferBits - leakedBits);
		}
		this.timeLastUpdateMs = timeMs;
	}
}

export class VideoEncoderBitrateAdjuster {
	private detector: EncoderOvershootDetector | null = null;
	private framesSinceLayoutChange = 0;
	private targetBps: number | null = null;
	private encoderBps: number | null = null;

	encoderBitrate(targetBps: number, framerate: number, timeMs: number): number {
		if (targetBps <= 0 || framerate <= 0) {
			this.detector = null;
			this.framesSinceLayoutChange = 0;
			this.targetBps = targetBps;
			this.encoderBps = targetBps;
			return targetBps;
		}
		if (this.detector == null) {
			this.detector = new EncoderOvershootDetector();
			this.framesSinceLayoutChange = 0;
		}
		const adjusted = this.adjusted(this.detector, targetBps, timeMs);
		const previous = this.encoderBps;
		const encoderBps =
			previous != null &&
			this.targetBps === targetBps &&
			previous <= targetBps &&
			Math.abs(adjusted - previous) < previous * RECONFIGURE_MIN_CHANGE
				? previous
				: adjusted;
		this.targetBps = targetBps;
		this.encoderBps = encoderBps;
		this.detector.setTargetRate(encoderBps, framerate, timeMs);
		return encoderBps;
	}

	onEncodedFrame(bytes: number, timeMs: number): void {
		this.framesSinceLayoutChange += 1;
		this.detector?.onEncodedFrame(bytes, timeMs);
	}

	onFrameDropped(timeMs: number): void {
		this.detector?.onEncodedFrame(0, timeMs);
	}

	private adjusted(detector: EncoderOvershootDetector, targetBps: number, timeMs: number): number {
		let factor =
			this.framesSinceLayoutChange < MIN_FRAMES_SINCE_LAYOUT_CHANGE
				? DEFAULT_UTILIZATION_FACTOR
				: (detector.utilizationFactor(timeMs) ?? DEFAULT_UTILIZATION_FACTOR);
		factor = factor < 1 ? 1 : Math.min(factor, MAX_UTILIZATION_FACTOR);
		if (MIN_BITRATE_BPS < targetBps) {
			factor = Math.min(factor, targetBps / MIN_BITRATE_BPS);
		}
		return Math.min(Math.floor(targetBps / factor + 0.5), targetBps);
	}
}
