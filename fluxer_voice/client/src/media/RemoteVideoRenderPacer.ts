// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Micros} from './core/ClientCoreBinding';

export const REMOTE_VIDEO_RENDER_JITTER_WINDOW_US = 2_000_000;
export const REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX = 256;
export const REMOTE_VIDEO_RENDER_DELAY_MAX_US = 100_000;
export const REMOTE_VIDEO_RENDER_DELAY_DECAY_PER_SECOND_US = 100_000;
export const REMOTE_VIDEO_RENDER_DISCONTINUITY_US = 1_000_000;
export const REMOTE_VIDEO_RENDER_QUEUE_MAX = 4;
export const REMOTE_VIDEO_RENDER_SYNC_QUEUE_MAX = 16;
export const REMOTE_VIDEO_RENDER_SYNC_DELAY_MAX_US = 1_000_000;
export const REMOTE_VIDEO_RENDER_ENCODED_MAX = 64;
export const REMOTE_VIDEO_FRAME_SIZE_OUTLIER_STDDEVS = 3;
export const REMOTE_VIDEO_FRAME_SIZE_STARTUP_FRAMES = 30;
export const REMOTE_VIDEO_RENDER_JITTER_QUANTILE = 0.95;

const FRAME_SIZE_FILTER_PHI = 0.97;
const FRAME_SIZE_AVERAGE_STDDEVS = 2;

export interface RemoteVideoRenderPacerEnvironment {
	readonly now: () => Micros;
	readonly present: (frame: VideoFrame) => void;
	readonly dropped: () => void;
	readonly requestDisplayFrame: () => void;
}

class SortedOffsets {
	private readonly values = new Float64Array(REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX);
	private size = 0;

	get length(): number {
		return this.size;
	}

	at(index: number): Micros {
		return this.values[index] ?? 0;
	}

	insert(value: Micros): void {
		const index = this.firstAtLeast(value);
		this.values.copyWithin(index + 1, index, this.size);
		this.values[index] = value;
		this.size += 1;
	}

	remove(value: Micros): void {
		const index = this.firstAtLeast(value);
		if (index >= this.size || this.values[index] !== value) {
			return;
		}
		this.values.copyWithin(index, index + 1, this.size);
		this.size -= 1;
	}

	clear(): void {
		this.size = 0;
	}

	private firstAtLeast(value: Micros): number {
		let low = 0;
		let high = this.size;
		while (low < high) {
			const middle = (low + high) >>> 1;
			if ((this.values[middle] ?? 0) < value) {
				low = middle + 1;
			} else {
				high = middle;
			}
		}
		return low;
	}
}

class WindowMinimum {
	private readonly sequences = new Float64Array(REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX);
	private readonly values = new Float64Array(REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX);
	private head = 0;
	private size = 0;

	get lowest(): Micros | null {
		return this.size === 0 ? null : (this.values[this.head] ?? null);
	}

	push(sequence: number, value: Micros): void {
		while (this.size > 0) {
			const last = (this.head + this.size - 1) % REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX;
			if ((this.values[last] ?? 0) <= value) {
				break;
			}
			this.size -= 1;
		}
		const slot = (this.head + this.size) % REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX;
		this.sequences[slot] = sequence;
		this.values[slot] = value;
		this.size += 1;
	}

	evict(sequence: number): void {
		if (this.size > 0 && this.sequences[this.head] === sequence) {
			this.head = (this.head + 1) % REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX;
			this.size -= 1;
		}
	}

	clear(): void {
		this.head = 0;
		this.size = 0;
	}
}

class ArrivalWindow {
	private readonly at = new Float64Array(REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX);
	private readonly offsets = new Float64Array(REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX);
	private readonly submitted = new Uint8Array(REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX);
	private readonly jitter = new Uint8Array(REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX);
	private readonly offsetMinimum = new WindowMinimum();
	private readonly submitMinimum = new WindowMinimum();
	private readonly jitterOffsets = new SortedOffsets();
	private head = 0;
	private size = 0;
	private nextSequence = 0;

	get length(): number {
		return this.size;
	}

	get lowest(): Micros | null {
		return this.offsetMinimum.lowest;
	}

	get submitLowest(): Micros | null {
		return this.submitMinimum.lowest;
	}

	observe(now: Micros, offset: Micros, submitOffset: Micros | null, jitter: boolean): void {
		if (this.size === REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX) {
			this.evictOldest();
		}
		const slot = (this.head + this.size) % REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX;
		const sequence = this.nextSequence;
		this.nextSequence += 1;
		this.at[slot] = now;
		this.offsets[slot] = offset;
		this.submitted[slot] = submitOffset == null ? 0 : 1;
		this.jitter[slot] = jitter ? 1 : 0;
		this.size += 1;
		this.offsetMinimum.push(sequence, offset);
		if (submitOffset != null) {
			this.submitMinimum.push(sequence, submitOffset);
		}
		if (jitter) {
			this.jitterOffsets.insert(offset);
		}
		while (this.size > 0 && (this.at[this.head] ?? 0) < now - REMOTE_VIDEO_RENDER_JITTER_WINDOW_US) {
			this.evictOldest();
		}
	}

	jitterQuantile(lowest: Micros): Micros {
		const count = this.jitterOffsets.length;
		if (count === 0) {
			return 0;
		}
		const index = Math.ceil(count * REMOTE_VIDEO_RENDER_JITTER_QUANTILE) - 1;
		return index < 0 || index >= count ? 0 : this.jitterOffsets.at(index) - lowest;
	}

	clear(): void {
		this.head = 0;
		this.size = 0;
		this.offsetMinimum.clear();
		this.submitMinimum.clear();
		this.jitterOffsets.clear();
	}

	private evictOldest(): void {
		const sequence = this.nextSequence - this.size;
		const slot = this.head;
		this.offsetMinimum.evict(sequence);
		if (this.submitted[slot] === 1) {
			this.submitMinimum.evict(sequence);
		}
		if (this.jitter[slot] === 1) {
			this.jitterOffsets.remove(this.offsets[slot] ?? 0);
		}
		this.head = (this.head + 1) % REMOTE_VIDEO_RENDER_JITTER_SAMPLES_MAX;
		this.size -= 1;
	}
}

interface EncodedFrame {
	readonly timestamp: Micros;
	readonly bytes: number;
	readonly keyframe: boolean;
	readonly submittedAt: Micros;
}

interface PendingFrame {
	readonly frame: VideoFrame;
	readonly renderAt: Micros;
}

export class RemoteVideoRenderPacer {
	private readonly samples = new ArrivalWindow();
	private readonly queue: Array<PendingFrame> = [];
	private readonly encodedFrames: Array<EncodedFrame> = [];
	private baseOffset: Micros = 0;
	private submitBase: Micros | null = null;
	private delay: Micros = 0;
	private syncDelay: Micros = 0;
	private minimumDelay: Micros = 0;
	private lastTimestamp: Micros | null = null;
	private heldUntil: Micros | null = null;
	private frameBytesAverage = 0;
	private frameBytesVariance = 0;
	private frameSizeSamples = 0;

	constructor(private readonly env: RemoteVideoRenderPacerEnvironment) {}

	setMinimumDelay(delay: Micros): void {
		this.minimumDelay = Math.min(Math.max(0, Math.round(delay)), REMOTE_VIDEO_RENDER_SYNC_DELAY_MAX_US);
	}

	currentDelay(): Micros | null {
		if (this.submitBase == null) {
			return null;
		}
		return this.renderOffset() - this.submitBase;
	}

	encoded(timestamp: Micros, bytes: number, keyframe: boolean): void {
		this.encodedFrames.push({timestamp, bytes, keyframe, submittedAt: this.env.now()});
		if (this.encodedFrames.length > REMOTE_VIDEO_RENDER_ENCODED_MAX) {
			this.encodedFrames.shift();
		}
	}

	push(frame: VideoFrame): void {
		const now = this.env.now();
		const offset = now - frame.timestamp;
		const encoded = this.takeEncoded(frame.timestamp);
		if (this.samples.length > 0 && Math.abs(offset - this.baseOffset) > REMOTE_VIDEO_RENDER_DISCONTINUITY_US) {
			this.resetClock();
		}
		const congested = this.congested(now, frame.timestamp, encoded);
		const submitOffset = encoded == null ? null : encoded.submittedAt - frame.timestamp;
		this.observe(now, frame.timestamp, offset, submitOffset, !congested);
		let renderAt = frame.timestamp + this.renderOffset();
		const last = this.queue.at(-1);
		if (last != null && renderAt < last.renderAt) {
			renderAt = last.renderAt;
		}
		this.queue.push({frame, renderAt});
		const queueMax =
			this.minimumDelay > 0 || this.syncDelay > 0 ? REMOTE_VIDEO_RENDER_SYNC_QUEUE_MAX : REMOTE_VIDEO_RENDER_QUEUE_MAX;
		while (this.queue.length > queueMax) {
			const oldest = this.queue[0];
			if (oldest == null || oldest.renderAt === Number.NEGATIVE_INFINITY) {
				this.dropOldest();
				continue;
			}
			this.queue[0] = {frame: oldest.frame, renderAt: Number.NEGATIVE_INFINITY};
			break;
		}
		this.env.requestDisplayFrame();
	}

	displayFrame(now: Micros, interval: Micros): void {
		const horizon = now + interval / 2;
		while (this.queue[1] != null && this.queue[1].renderAt <= horizon) {
			this.dropOldest();
		}
		const due = this.queue[0];
		if (due != null && due.renderAt <= horizon) {
			this.queue.shift();
			this.env.present(due.frame);
		}
		if (this.queue.length > 0) {
			this.env.requestDisplayFrame();
		}
	}

	clear(): void {
		for (const pending of this.queue) {
			pending.frame.close();
		}
		this.queue.length = 0;
		this.samples.clear();
		this.encodedFrames.length = 0;
		this.baseOffset = 0;
		this.submitBase = null;
		this.delay = 0;
		this.syncDelay = 0;
		this.lastTimestamp = null;
		this.heldUntil = null;
		this.frameBytesAverage = 0;
		this.frameBytesVariance = 0;
		this.frameSizeSamples = 0;
	}

	private takeEncoded(timestamp: Micros): EncodedFrame | null {
		const index = this.encodedFrames.findIndex((encoded) => encoded.timestamp === timestamp);
		if (index < 0) {
			return null;
		}
		const encoded = this.encodedFrames[index] ?? null;
		this.encodedFrames.copyWithin(0, index + 1);
		this.encodedFrames.length -= index + 1;
		return encoded;
	}

	private congested(now: Micros, timestamp: Micros, encoded: EncodedFrame | null): boolean {
		const outlier = encoded != null && this.observeSize(encoded);
		const held = this.heldUntil != null && this.samples.length > 0 && timestamp + this.baseOffset <= this.heldUntil;
		const late = this.samples.length > 0 && timestamp + this.renderOffset() < now;
		this.heldUntil = outlier || held || late ? now : null;
		return outlier || held;
	}

	private observeSize(encoded: EncodedFrame): boolean {
		if (encoded.keyframe) {
			return true;
		}
		const deviation = Math.sqrt(this.frameBytesVariance);
		const warm = this.frameSizeSamples >= REMOTE_VIDEO_FRAME_SIZE_STARTUP_FRAMES;
		const outlier =
			warm && encoded.bytes > this.frameBytesAverage + REMOTE_VIDEO_FRAME_SIZE_OUTLIER_STDDEVS * deviation;
		const average =
			this.frameSizeSamples === 0
				? encoded.bytes
				: FRAME_SIZE_FILTER_PHI * this.frameBytesAverage + (1 - FRAME_SIZE_FILTER_PHI) * encoded.bytes;
		if (!warm || encoded.bytes < this.frameBytesAverage + FRAME_SIZE_AVERAGE_STDDEVS * deviation) {
			this.frameBytesAverage = average;
		}
		const delta = encoded.bytes - average;
		this.frameBytesVariance =
			FRAME_SIZE_FILTER_PHI * this.frameBytesVariance + (1 - FRAME_SIZE_FILTER_PHI) * delta * delta;
		this.frameSizeSamples += 1;
		return outlier;
	}

	private renderOffset(): Micros {
		return this.baseOffset + Math.max(this.delay, this.syncDelay);
	}

	private observe(now: Micros, timestamp: Micros, offset: Micros, submitOffset: Micros | null, jitter: boolean): void {
		this.samples.observe(now, offset, submitOffset, jitter);
		const lowest = this.samples.lowest ?? offset;
		const submitLowest = this.samples.submitLowest;
		const moved = this.lastTimestamp == null ? 0 : this.baseOffset - lowest;
		const delay = Math.min(Math.max(0, this.delay + moved), REMOTE_VIDEO_RENDER_DELAY_MAX_US);
		this.baseOffset = lowest;
		this.submitBase = submitLowest;
		const target = Math.min(this.samples.jitterQuantile(lowest), REMOTE_VIDEO_RENDER_DELAY_MAX_US);
		const elapsed =
			this.lastTimestamp == null
				? 0
				: Math.min(Math.max(timestamp - this.lastTimestamp, 0), REMOTE_VIDEO_RENDER_JITTER_WINDOW_US);
		this.lastTimestamp = timestamp;
		const decay = (elapsed * REMOTE_VIDEO_RENDER_DELAY_DECAY_PER_SECOND_US) / 1_000_000;
		this.delay = target >= delay ? target : Math.max(target, delay - decay);
		const syncTarget =
			this.submitBase == null || this.minimumDelay === 0
				? 0
				: Math.max(0, this.submitBase + this.minimumDelay - this.baseOffset);
		const syncDelay = Math.min(Math.max(0, this.syncDelay + moved), Math.max(this.syncDelay, syncTarget));
		this.syncDelay =
			syncTarget >= syncDelay ? Math.min(syncTarget, syncDelay + decay) : Math.max(syncTarget, syncDelay - decay);
	}

	private resetClock(): void {
		while (this.queue.length > 0) {
			this.dropOldest();
		}
		this.samples.clear();
		this.submitBase = null;
		this.delay = 0;
		this.syncDelay = 0;
		this.lastTimestamp = null;
		this.heldUntil = null;
	}

	private dropOldest(): void {
		const pending = this.queue.shift();
		if (pending == null) {
			return;
		}
		pending.frame.close();
		this.env.dropped();
	}
}
