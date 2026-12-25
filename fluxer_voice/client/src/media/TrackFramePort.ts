// SPDX-License-Identifier: AGPL-3.0-or-later

export const TrackFramePortMessageKind = Object.freeze({
	FRAME: 'frame',
	CREDIT: 'credit',
	CANCEL: 'cancel',
	END: 'end',
	ERROR: 'error',
} as const);

export const TRACK_FRAME_PORT_AUDIO_CREDITS = 4;
const TRACK_FRAME_VIDEO_STALL_TOLERANCE_US = 125_000;
const TRACK_FRAME_VIDEO_BUFFER_MIN = 2;

export interface TrackFrame {
	close(): void;
}

export type PumpTrackFrames<T extends TrackFrame> = ReadableStream<T> | MessagePort;

export function trackFrameVideoBuffer(framerate: number): number {
	if (!Number.isFinite(framerate) || framerate <= 0) {
		throw new RangeError('Video capture frame rate must be a positive finite number');
	}
	return Math.max(
		TRACK_FRAME_VIDEO_BUFFER_MIN,
		Math.ceil((framerate * TRACK_FRAME_VIDEO_STALL_TOLERANCE_US) / 1_000_000),
	);
}

type TrackFramePortMessage =
	| {readonly type: typeof TrackFramePortMessageKind.FRAME; readonly frame: TrackFrame}
	| {readonly type: typeof TrackFramePortMessageKind.CREDIT; readonly credits: number}
	| {readonly type: typeof TrackFramePortMessageKind.CANCEL}
	| {readonly type: typeof TrackFramePortMessageKind.END}
	| {readonly type: typeof TrackFramePortMessageKind.ERROR; readonly message: string};

function messageType(data: unknown): unknown {
	if (data == null || typeof data !== 'object') {
		return null;
	}
	return (data as {readonly type?: unknown}).type;
}

function messageFrame(data: unknown): TrackFrame | null {
	const frame = (data as {readonly frame?: unknown}).frame;
	if (frame == null || typeof frame !== 'object' || typeof (frame as TrackFrame).close !== 'function') {
		return null;
	}
	return frame as TrackFrame;
}

function messageCredits(data: unknown): number {
	const credits = (data as {readonly credits?: unknown}).credits;
	if (typeof credits !== 'number' || !Number.isSafeInteger(credits) || credits <= 0) {
		throw new RangeError('Track frame port credit must be a positive safe integer');
	}
	return credits;
}

function messageError(data: unknown): Error {
	const message = (data as {readonly message?: unknown}).message;
	return new Error(typeof message === 'string' ? message : 'Track frame capture failed');
}

function postControl(port: MessagePort, message: TrackFramePortMessage): void {
	port.postMessage(message);
}

export class TrackFramePortSender<T extends TrackFrame> {
	private credits = 0;
	private closed = false;

	constructor(
		private readonly port: MessagePort,
		private readonly onCancel: () => void,
	) {
		port.onmessage = (event: MessageEvent<unknown>): void => {
			this.receive(event.data);
		};
	}

	get wantsFrame(): boolean {
		return !this.closed && this.credits > 0;
	}

	offer(frame: T): boolean {
		if (!this.wantsFrame) {
			frame.close();
			return false;
		}
		try {
			this.port.postMessage({type: TrackFramePortMessageKind.FRAME, frame}, [frame as unknown as Transferable]);
		} catch (error) {
			frame.close();
			throw error;
		}
		this.credits -= 1;
		return true;
	}

	end(): void {
		this.finish({type: TrackFramePortMessageKind.END});
	}

	fail(error: unknown): void {
		this.finish({
			type: TrackFramePortMessageKind.ERROR,
			message: error instanceof Error ? error.message : String(error),
		});
	}

	private finish(message: TrackFramePortMessage): void {
		if (this.closed) {
			return;
		}
		this.closed = true;
		try {
			postControl(this.port, message);
		} finally {
			this.detach();
		}
	}

	private receive(data: unknown): void {
		if (this.closed) {
			return;
		}
		switch (messageType(data)) {
			case TrackFramePortMessageKind.CREDIT:
				this.credits += messageCredits(data);
				return;
			case TrackFramePortMessageKind.CANCEL:
				this.closed = true;
				this.detach();
				this.onCancel();
				return;
			default:
				return;
		}
	}

	private detach(): void {
		this.port.onmessage = null;
		this.port.close();
	}
}

class TrackFramePortSource<T extends TrackFrame> implements UnderlyingDefaultSource<T> {
	private readonly pending: Array<T> = [];
	private controller: ReadableStreamDefaultController<T> | null = null;
	private waiter: (() => void) | null = null;
	private ended = false;
	private settled = false;

	constructor(
		private readonly port: MessagePort,
		private readonly creditWindow: number,
	) {}

	start(controller: ReadableStreamDefaultController<T>): void {
		this.controller = controller;
		this.port.onmessage = (event: MessageEvent<unknown>): void => {
			this.receive(event.data);
		};
		postControl(this.port, {type: TrackFramePortMessageKind.CREDIT, credits: this.creditWindow});
	}

	pull(controller: ReadableStreamDefaultController<T>): Promise<void> | undefined {
		const next = this.pending.shift();
		if (next !== undefined) {
			controller.enqueue(next);
			this.grant();
			this.closeIfDrained(controller);
			return undefined;
		}
		if (this.closeIfDrained(controller)) {
			return undefined;
		}
		return new Promise<void>((resolve) => {
			this.waiter = resolve;
		});
	}

	cancel(): void {
		if (!this.settled) {
			this.settled = true;
			try {
				postControl(this.port, {type: TrackFramePortMessageKind.CANCEL});
			} finally {
				this.detach();
			}
		}
		this.release();
	}

	private receive(data: unknown): void {
		const type = messageType(data);
		if (type === TrackFramePortMessageKind.FRAME) {
			this.deliver(data);
			return;
		}
		if (this.settled) {
			return;
		}
		if (type === TrackFramePortMessageKind.END) {
			this.ended = true;
			this.settled = true;
			this.detach();
			if (this.controller != null) {
				this.closeIfDrained(this.controller);
			}
			return;
		}
		if (type === TrackFramePortMessageKind.ERROR) {
			this.settled = true;
			this.detach();
			this.release();
			this.controller?.error(messageError(data));
		}
	}

	private deliver(data: unknown): void {
		const frame = messageFrame(data);
		if (frame == null) {
			return;
		}
		const controller = this.controller;
		if (this.settled || controller == null) {
			frame.close();
			return;
		}
		const waiter = this.waiter;
		if (waiter == null) {
			this.pending.push(frame as T);
			return;
		}
		this.waiter = null;
		controller.enqueue(frame as T);
		this.grant();
		waiter();
	}

	private grant(): void {
		if (this.settled) {
			return;
		}
		postControl(this.port, {type: TrackFramePortMessageKind.CREDIT, credits: 1});
	}

	private closeIfDrained(controller: ReadableStreamDefaultController<T>): boolean {
		if (!this.ended || this.pending.length > 0) {
			return false;
		}
		this.ended = false;
		controller.close();
		this.wake();
		return true;
	}

	private release(): void {
		for (const frame of this.pending.splice(0)) {
			frame.close();
		}
		this.wake();
	}

	private wake(): void {
		const waiter = this.waiter;
		this.waiter = null;
		waiter?.();
	}

	private detach(): void {
		this.port.onmessage = null;
		this.port.close();
	}
}

function isReadableStream<T extends TrackFrame>(frames: PumpTrackFrames<T>): frames is ReadableStream<T> {
	return typeof (frames as {readonly getReader?: unknown}).getReader === 'function';
}

export function trackFramesReadable<T extends TrackFrame>(
	frames: PumpTrackFrames<T>,
	creditWindow: number,
): ReadableStream<T> {
	if (isReadableStream(frames)) {
		return frames;
	}
	if (!Number.isSafeInteger(creditWindow) || creditWindow <= 0) {
		throw new RangeError('Track frame port credit window must be a positive safe integer');
	}
	return new ReadableStream<T>(new TrackFramePortSource<T>(frames, creditWindow), {highWaterMark: 0});
}
