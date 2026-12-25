// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceMediaGraphTrackInfo} from '@app/features/voice/engine/VoiceMediaGraphStats';

const FRAME_RATE_WINDOW_MS = 1000;
const PRESENTED_FRAME_ELEMENT_LIMIT = 64;

export type PresentedFrameSource = Pick<HTMLVideoElement, 'requestVideoFrameCallback' | 'cancelVideoFrameCallback'>;

interface PresentedFrameMeter {
	handle: number;
	width: number;
	height: number;
	fps: number;
	windowStartMs: number | null;
	windowStartFrames: number;
}

function isPresentedFrameSource(element: unknown): element is PresentedFrameSource {
	if (typeof element !== 'object' || element === null) return false;
	const candidate = element as Partial<PresentedFrameSource>;
	return (
		typeof candidate.requestVideoFrameCallback === 'function' &&
		typeof candidate.cancelVideoFrameCallback === 'function'
	);
}

function isPositiveDimension(value: number): boolean {
	return Number.isFinite(value) && value > 0;
}

function areTrackInfosEqual(left: VoiceMediaGraphTrackInfo | null, right: VoiceMediaGraphTrackInfo | null): boolean {
	if (left == null || right == null) return left === right;
	return left.width === right.width && left.height === right.height && left.fps === right.fps;
}

export class StreamTrackPresentedFrames {
	private readonly meters = new Map<PresentedFrameSource, PresentedFrameMeter>();
	private emitted: VoiceMediaGraphTrackInfo | null = null;
	private stopped = false;

	constructor(private readonly onChange: (info: VoiceMediaGraphTrackInfo | null) => void) {}

	sync(elements: ReadonlyArray<unknown>): void {
		if (this.stopped) return;
		const next = new Set<PresentedFrameSource>();
		for (const element of elements) {
			if (isPresentedFrameSource(element)) next.add(element);
		}
		if (next.size > PRESENTED_FRAME_ELEMENT_LIMIT) {
			throw new Error('Presented frame element limit exceeded');
		}
		for (const [element, meter] of this.meters) {
			if (next.has(element)) continue;
			element.cancelVideoFrameCallback(meter.handle);
			this.meters.delete(element);
		}
		for (const element of next) {
			if (this.meters.has(element)) continue;
			const meter: PresentedFrameMeter = {
				handle: 0,
				width: 0,
				height: 0,
				fps: 0,
				windowStartMs: null,
				windowStartFrames: 0,
			};
			this.meters.set(element, meter);
			this.request(element, meter);
		}
		this.emit();
	}

	stop(): void {
		this.stopped = true;
		for (const [element, meter] of this.meters) {
			element.cancelVideoFrameCallback(meter.handle);
		}
		this.meters.clear();
	}

	private request(element: PresentedFrameSource, meter: PresentedFrameMeter): void {
		meter.handle = element.requestVideoFrameCallback((now, metadata) => {
			if (this.stopped || this.meters.get(element) !== meter) return;
			this.observe(meter, now, metadata);
			this.request(element, meter);
			this.emit();
		});
	}

	private observe(meter: PresentedFrameMeter, now: number, metadata: VideoFrameCallbackMetadata): void {
		if (!isPositiveDimension(metadata.width) || !isPositiveDimension(metadata.height)) return;
		meter.width = metadata.width;
		meter.height = metadata.height;
		if (meter.windowStartMs === null) {
			meter.windowStartMs = now;
			meter.windowStartFrames = metadata.presentedFrames;
			return;
		}
		const elapsedMs = now - meter.windowStartMs;
		if (elapsedMs < FRAME_RATE_WINDOW_MS) return;
		meter.fps = ((metadata.presentedFrames - meter.windowStartFrames) * 1000) / elapsedMs;
		meter.windowStartMs = now;
		meter.windowStartFrames = metadata.presentedFrames;
	}

	private current(): VoiceMediaGraphTrackInfo | null {
		let largest: PresentedFrameMeter | null = null;
		for (const meter of this.meters.values()) {
			if (meter.width <= 0 || meter.height <= 0) continue;
			if (largest === null || meter.width * meter.height > largest.width * largest.height) {
				largest = meter;
			}
		}
		if (largest === null) return null;
		return {width: largest.width, height: largest.height, fps: Math.round(largest.fps)};
	}

	private emit(): void {
		const next = this.current();
		if (areTrackInfosEqual(this.emitted, next)) return;
		this.emitted = next;
		this.onChange(next);
	}
}
