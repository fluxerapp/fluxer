// SPDX-License-Identifier: AGPL-3.0-or-later

const VIDEO_FRAME_PACER_RESYNC_INTERVALS = 2;
const VIDEO_FRAME_PACER_SOURCE_SMOOTHING = 8;

export class VideoFramePacer {
	private nextDueUs: number | null = null;
	private lastTimestampUs: number | null = null;
	private sourceIntervalUs: number | null = null;
	private sourceSamples = 0;

	keep(timestampUs: number, intervalUs: number, captureIntervalUs: number): boolean {
		const sourceIntervalUs = this.observeSource(timestampUs, intervalUs, captureIntervalUs);
		const dueUs = this.nextDueUs;
		if (dueUs != null) {
			const earlyUs = dueUs - timestampUs;
			if (earlyUs < intervalUs * VIDEO_FRAME_PACER_RESYNC_INTERVALS) {
				if (earlyUs > Math.min(intervalUs, sourceIntervalUs) / 2) {
					return false;
				}
				if (-earlyUs <= intervalUs) {
					this.nextDueUs = dueUs + intervalUs;
					return true;
				}
			}
		}
		this.nextDueUs = timestampUs + intervalUs;
		return true;
	}

	private observeSource(timestampUs: number, intervalUs: number, captureIntervalUs: number): number {
		const lastTimestampUs = this.lastTimestampUs;
		this.lastTimestampUs = timestampUs;
		const estimateUs = this.sourceIntervalUs ?? captureIntervalUs;
		if (lastTimestampUs == null || timestampUs <= lastTimestampUs) {
			this.sourceIntervalUs = estimateUs;
			return estimateUs;
		}
		const deltaUs = Math.min(timestampUs - lastTimestampUs, intervalUs * VIDEO_FRAME_PACER_RESYNC_INTERVALS);
		this.sourceSamples = Math.min(this.sourceSamples + 1, VIDEO_FRAME_PACER_SOURCE_SMOOTHING);
		const smoothedUs = estimateUs + (deltaUs - estimateUs) / this.sourceSamples;
		this.sourceIntervalUs = smoothedUs;
		return smoothedUs;
	}
}
