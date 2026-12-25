// SPDX-License-Identifier: AGPL-3.0-or-later

import {VIDEO_RTP_TICKS_PER_MS} from './VideoCodecSupport';

const RTP_TIMESTAMP_HALF_RANGE = 2 ** 31;

interface VideoRtpOrigin {
	readonly capture: object;
	readonly frameUs: number;
	readonly rtp: number;
}

interface VideoRtpLatest {
	readonly rtp: number;
	readonly wallUs: number;
}

function ticks(us: number): number {
	return Math.round((us * VIDEO_RTP_TICKS_PER_MS) / 1_000);
}

function rtpNewer(candidate: number, last: number): boolean {
	const distance = (candidate - last) >>> 0;
	return distance !== 0 && distance < RTP_TIMESTAMP_HALF_RANGE;
}

export class VideoRtpClock {
	private origin: VideoRtpOrigin | null = null;
	private latest: VideoRtpLatest | null = null;

	start(capture: object, frameUs: number, wallUs: number): void {
		if (this.origin?.capture === capture) {
			return;
		}
		const latest = this.latest;
		const rtp = latest == null ? ticks(frameUs) >>> 0 : (latest.rtp + Math.max(1, ticks(wallUs - latest.wallUs))) >>> 0;
		this.origin = {capture, frameUs, rtp};
	}

	timestamp(capture: object, frameUs: number, wallUs: number): number {
		this.start(capture, frameUs, wallUs);
		const origin = this.origin;
		if (origin == null) {
			throw new Error('Video RTP clock has no origin after start');
		}
		const rtp = (origin.rtp + ticks(frameUs - origin.frameUs)) >>> 0;
		if (this.latest == null || rtpNewer(rtp, this.latest.rtp)) {
			this.latest = {rtp, wallUs};
		}
		return rtp;
	}
}
