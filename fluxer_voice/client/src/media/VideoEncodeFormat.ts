// SPDX-License-Identifier: AGPL-3.0-or-later

import {PumpDegradation} from './MediaPumpProtocol';

export const DEGRADE_BITS_PER_PIXEL_MILLI = 10;
export const RESTORE_BITS_PER_PIXEL_MILLI = 20;
export const DEGRADE_FRAMERATE_STEPS: ReadonlyArray<number> = [120, 60, 30, 15, 10, 5];
export const DEGRADE_SHORT_EDGE_STEPS: ReadonlyArray<number> = [2_160, 1_440, 1_080, 720, 540, 360, 180];
export const BANDWIDTH_WINDOW_US = 2_000_000;
export const BANDWIDTH_LIMITED_WINDOWS_MIN = 2;
export const BANDWIDTH_RESTORE_DELAY_US = 10_000_000;
const LOWERINGS_MAX = DEGRADE_FRAMERATE_STEPS.length + DEGRADE_SHORT_EDGE_STEPS.length;

export interface VideoFormat {
	readonly width: number;
	readonly height: number;
	readonly framerate: number;
}

function evenEdge(value: number): number {
	return Math.max(2, Math.floor(value) & ~1);
}

export function bitsPerPixelFits(format: VideoFormat, bps: number, milli: number): boolean {
	return bps * 1_000 >= format.width * format.height * format.framerate * milli;
}

export function nextFramerateStep(framerate: number): number | null {
	return DEGRADE_FRAMERATE_STEPS.find((step) => step < framerate) ?? null;
}

export function nextSizeStep(width: number, height: number): {readonly width: number; readonly height: number} | null {
	const shortEdge = Math.min(width, height);
	const step = DEGRADE_SHORT_EDGE_STEPS.find((candidate) => candidate < shortEdge);
	if (step == null) {
		return null;
	}
	const scale = (edge: number): number => evenEdge((edge * step) / Math.max(1, shortEdge));
	return {width: scale(width), height: scale(height)};
}

export function degradeStep(
	format: VideoFormat,
	preference: PumpDegradation,
	framerateNext: boolean,
): VideoFormat | null {
	const framerate = nextFramerateStep(format.framerate);
	const size = nextSizeStep(format.width, format.height);
	const byFramerate = framerate == null ? null : {...format, framerate};
	const bySize = size == null ? null : {...format, ...size};
	const framerateFirst =
		preference === PumpDegradation.MAINTAIN_RESOLUTION || (preference === PumpDegradation.BALANCED && framerateNext);
	return framerateFirst ? (byFramerate ?? bySize) : (bySize ?? byFramerate);
}

export function defaultDegradation(screen: boolean): PumpDegradation {
	return screen ? PumpDegradation.MAINTAIN_RESOLUTION : PumpDegradation.MAINTAIN_FRAMERATE;
}

export interface BandwidthCaps {
	readonly framerate: number | null;
	readonly shortEdge: number | null;
}

interface Lowering {
	readonly from: VideoFormat;
	readonly caps: BandwidthCaps;
}

const NO_CAPS: BandwidthCaps = Object.freeze({framerate: null, shortEdge: null});

export class BandwidthStepDown {
	private capsValue: BandwidthCaps = NO_CAPS;
	private readonly lowerings: Array<Lowering> = [];
	private windowStartUs: number | null = null;
	private windowMaxBps = 0;
	private limitedWindows = 0;
	private steadySinceUs: number | null = null;
	private framerateNext = true;

	get caps(): BandwidthCaps {
		return this.capsValue;
	}

	reset(): void {
		this.capsValue = NO_CAPS;
		this.lowerings.length = 0;
		this.windowStartUs = null;
		this.windowMaxBps = 0;
		this.limitedWindows = 0;
		this.steadySinceUs = null;
		this.framerateNext = true;
	}

	record(nowUs: number, targetBps: number, format: VideoFormat, preference: PumpDegradation): boolean {
		const start = this.windowStartUs ?? nowUs;
		this.windowStartUs = start;
		this.windowMaxBps = Math.max(this.windowMaxBps, targetBps);
		if (nowUs - start < BANDWIDTH_WINDOW_US) {
			return false;
		}
		const delivered = this.windowMaxBps;
		this.windowMaxBps = 0;
		this.windowStartUs = nowUs;
		if (!bitsPerPixelFits(format, delivered, DEGRADE_BITS_PER_PIXEL_MILLI)) {
			this.steadySinceUs = null;
			this.limitedWindows += 1;
			if (this.limitedWindows < BANDWIDTH_LIMITED_WINDOWS_MIN) {
				return false;
			}
			this.limitedWindows = 0;
			return this.lower(format, preference);
		}
		this.limitedWindows = 0;
		const lowering = this.lowerings.at(-1);
		if (lowering == null || !bitsPerPixelFits(lowering.from, delivered, RESTORE_BITS_PER_PIXEL_MILLI)) {
			this.steadySinceUs = null;
			return false;
		}
		const steadySince = this.steadySinceUs ?? start;
		this.steadySinceUs = steadySince;
		if (nowUs - steadySince < BANDWIDTH_RESTORE_DELAY_US) {
			return false;
		}
		this.steadySinceUs = null;
		this.lowerings.pop();
		this.capsValue = lowering.caps;
		return true;
	}

	private lower(format: VideoFormat, preference: PumpDegradation): boolean {
		if (this.lowerings.length >= LOWERINGS_MAX) {
			return false;
		}
		const lowered = degradeStep(format, preference, this.framerateNext);
		if (lowered == null) {
			return false;
		}
		this.lowerings.push({from: format, caps: this.capsValue});
		const framerateLowered = lowered.framerate !== format.framerate;
		this.framerateNext = !framerateLowered;
		this.capsValue = framerateLowered
			? {...this.capsValue, framerate: lowered.framerate}
			: {...this.capsValue, shortEdge: Math.min(lowered.width, lowered.height)};
		return true;
	}
}
