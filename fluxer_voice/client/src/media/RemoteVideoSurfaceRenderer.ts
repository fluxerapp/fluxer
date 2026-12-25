// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	MEDIA_PUMP_REMOTE_VIDEO_FRAMES_IN_FLIGHT_MAX,
	RemoteVideoFrameMessageKind,
	type RemoteVideoSurface,
	RemoteVideoSurfaceKind,
} from './MediaPumpProtocol';
import type {TimeoutScheduler} from './PromiseTimeout';

const HELD_FRAME_BYTES_PER_PIXEL = 4;

export interface RemoteVideoSurfaceRendererLimits {
	readonly surfacesMax: number;
	readonly surfacesPerTargetMax: number;
	readonly frameEdgeMax: number;
	readonly framePixelsMax: number;
	readonly surfacePixelsMax: number;
	readonly heldTargetsMax: number;
	readonly heldBytesMax: number;
	readonly heldFramePixelsMax: number;
	readonly heldFrameMs: number;
}

export interface RemoteVideoSurfaceRendererEnvironment {
	readonly scheduler: TimeoutScheduler;
	readonly nowMs: () => number;
	createHoldCanvas(width: number, height: number): OffscreenCanvas;
	createVideoFrame(source: CanvasImageSource, init: VideoFrameInit): VideoFrame;
}

export interface RemoteVideoSurfaceAttachment {
	readonly surfaceId: number;
	readonly targetId: string;
	readonly surface: RemoteVideoSurface;
}

export type RemoteVideoSurfaceAttachResult =
	| {readonly ok: true; readonly latestFramePaintFailed: boolean; readonly painted: boolean}
	| {readonly ok: false; readonly error: string};

export interface RemoteVideoRenderResult {
	readonly paintFailures: number;
	readonly framePortDrops: number;
	readonly firstPaintedSurfaceIds: ReadonlyArray<number>;
}

interface FramePortOutput {
	readonly port: MessagePort;
	inFlight: number;
}

interface MutableRemoteVideoRenderSurface {
	readonly targetId: string;
	readonly context: OffscreenCanvasRenderingContext2D | null;
	readonly framePort: FramePortOutput | null;
	pixels: number;
	painted: boolean;
}

type RemoteVideoSurfaceCreateResult =
	| {readonly ok: true; readonly surface: MutableRemoteVideoRenderSurface}
	| {readonly ok: false; readonly error: string};

interface RemoteVideoFrameDimensions {
	readonly width: number;
	readonly height: number;
	readonly pixels: number;
}

type RemoteVideoPicture =
	| {readonly kind: 'frame'; readonly frame: VideoFrame; readonly dimensions: RemoteVideoFrameDimensions}
	| {
			readonly kind: 'image';
			readonly image: ImageBitmap | OffscreenCanvas;
			readonly dimensions: RemoteVideoFrameDimensions;
	  };

type HeldRemoteVideoPicture =
	| {readonly kind: 'frame'; readonly frame: VideoFrame}
	| {readonly kind: 'bitmap'; readonly bitmap: ImageBitmap};

interface HeldRemoteVideoFrame {
	readonly picture: HeldRemoteVideoPicture;
	readonly dimensions: RemoteVideoFrameDimensions;
	readonly bytes: number;
	readonly expiresAtMs: number;
}

const VIDEO_FRAME_BYTES_PER_PIXEL: Readonly<Record<string, number>> = {
	I420: 1.5,
	I420P10: 3,
	I420P12: 3,
	I420A: 2.5,
	I420AP10: 5,
	I420AP12: 5,
	I422: 2,
	I422P10: 4,
	I422P12: 4,
	I422A: 3,
	I422AP10: 6,
	I422AP12: 6,
	I444: 3,
	I444P10: 6,
	I444P12: 6,
	I444A: 4,
	I444AP10: 8,
	I444AP12: 8,
	NV12: 1.5,
	RGBA: 4,
	RGBX: 4,
	BGRA: 4,
	BGRX: 4,
};

export class RemoteVideoSurfaceRenderer {
	private readonly surfaces = new Map<number, MutableRemoteVideoRenderSurface>();
	private readonly surfaceIdsByTarget = new Map<string, Set<number>>();
	private readonly heldFrames = new Map<string, HeldRemoteVideoFrame>();
	private heldBytes = 0;
	private surfacePixels = 0;
	private holdCanvas: OffscreenCanvas | null = null;
	private holdContext: OffscreenCanvasRenderingContext2D | null = null;
	private expiryTimer: number | null = null;
	private expiryDueMs: number | null = null;

	constructor(
		private readonly limits: RemoteVideoSurfaceRendererLimits,
		private readonly env: RemoteVideoSurfaceRendererEnvironment,
	) {
		this.requirePositiveLimit(limits.surfacesMax, 'surface count');
		this.requirePositiveLimit(limits.surfacesPerTargetMax, 'per-target surface count');
		this.requirePositiveLimit(limits.frameEdgeMax, 'frame edge');
		this.requirePositiveLimit(limits.framePixelsMax, 'frame pixel');
		this.requirePositiveLimit(limits.surfacePixelsMax, 'surface pixel');
		this.requirePositiveLimit(limits.heldTargetsMax, 'held-frame count');
		this.requirePositiveLimit(limits.heldBytesMax, 'held-frame byte');
		this.requirePositiveLimit(limits.heldFramePixelsMax, 'held-frame pixel');
		this.requirePositiveLimit(limits.heldFrameMs, 'held-frame age');
		if (limits.heldFramePixelsMax * HELD_FRAME_BYTES_PER_PIXEL > limits.heldBytesMax) {
			throw new Error('Remote video held-frame byte limit must fit one held frame');
		}
		if (limits.surfacePixelsMax < limits.framePixelsMax) {
			throw new Error('Remote video surface pixel limit must fit one maximum frame');
		}
	}

	get heldFrameCount(): number {
		return this.heldFrames.size;
	}

	get heldFrameBytes(): number {
		return this.heldBytes;
	}

	hasSurfaces(targetId: string): boolean {
		return this.surfaceIdsByTarget.has(targetId);
	}

	attach(attachment: RemoteVideoSurfaceAttachment): RemoteVideoSurfaceAttachResult {
		if (!Number.isSafeInteger(attachment.surfaceId)) {
			return {ok: false, error: 'Remote video surface ID must be a safe integer'};
		}
		if (attachment.surfaceId <= 0) {
			return {ok: false, error: 'Remote video surface ID must be a positive safe integer'};
		}
		if (attachment.targetId.length === 0) {
			return {ok: false, error: 'Remote video surface target must not be empty'};
		}
		if (this.surfaces.has(attachment.surfaceId)) {
			return {ok: false, error: 'Remote video surface ID is already attached'};
		}
		if (this.surfaces.size >= this.limits.surfacesMax) {
			return {ok: false, error: 'Remote video surface limit reached'};
		}
		const targetSurfaceIds = this.surfaceIdsByTarget.get(attachment.targetId);
		if (targetSurfaceIds != null && targetSurfaceIds.size >= this.limits.surfacesPerTargetMax) {
			return {ok: false, error: 'Remote video per-target surface limit reached'};
		}
		const created = this.createSurface(attachment);
		if (!created.ok) {
			return created;
		}
		const surface = created.surface;
		const latest = this.latestPicture(attachment.targetId);
		const surfaceIds = targetSurfaceIds ?? new Set<number>();
		surfaceIds.add(attachment.surfaceId);
		this.surfaceIdsByTarget.set(attachment.targetId, surfaceIds);
		this.surfaces.set(attachment.surfaceId, surface);
		this.surfacePixels += surface.pixels;
		let latestFramePaintFailed = false;
		if (latest != null) {
			latestFramePaintFailed = !this.paint(surface, latest);
		}
		if (surface.context != null && surface.painted) {
			this.dropHeldFrame(attachment.targetId);
		}
		return {ok: true, latestFramePaintFailed, painted: surface.painted};
	}

	detach(surfaceId: number): string | null {
		const surface = this.surfaces.get(surfaceId);
		if (surface == null) {
			return null;
		}
		const surfaceIds = this.surfaceIdsByTarget.get(surface.targetId);
		if (surfaceIds == null) {
			throw new Error('Remote video surface target index is missing');
		}
		if (surfaceIds.size === 1 && surface.context != null && surface.painted && !this.heldFrames.has(surface.targetId)) {
			const canvas = surface.context.canvas;
			const dimensions = this.canvasDimensions(canvas);
			if (dimensions != null) {
				this.holdPicture(surface.targetId, {kind: 'image', image: canvas, dimensions});
			}
		}
		this.removeSurface(surfaceId, surface);
		surfaceIds.delete(surfaceId);
		if (surfaceIds.size > 0) {
			return null;
		}
		this.surfaceIdsByTarget.delete(surface.targetId);
		return surface.targetId;
	}

	detachTarget(targetId: string): void {
		const surfaceIds = this.surfaceIdsByTarget.get(targetId);
		if (surfaceIds != null) {
			for (const surfaceId of surfaceIds) {
				const surface = this.surfaces.get(surfaceId);
				if (surface != null) {
					this.removeSurface(surfaceId, surface);
				}
			}
			this.surfaceIdsByTarget.delete(targetId);
		}
		this.dropHeldFrame(targetId);
	}

	render(targetId: string, frame: VideoFrame): RemoteVideoRenderResult {
		const dimensions = this.frameDimensions(frame);
		if (dimensions == null) {
			frame.close();
			return {paintFailures: 1, framePortDrops: 0, firstPaintedSurfaceIds: []};
		}
		const picture: RemoteVideoPicture = {kind: 'frame', frame, dimensions};
		const surfaceIds = this.surfaceIdsByTarget.get(targetId);
		let paintFailures = 0;
		let framePortDrops = 0;
		const firstPaintedSurfaceIds: Array<number> = [];
		let paintedCanvas = false;
		if (surfaceIds != null) {
			for (const surfaceId of surfaceIds) {
				const surface = this.surfaces.get(surfaceId);
				if (surface == null) {
					paintFailures += 1;
					continue;
				}
				if (surface.framePort != null && surface.framePort.inFlight >= MEDIA_PUMP_REMOTE_VIDEO_FRAMES_IN_FLIGHT_MAX) {
					framePortDrops += 1;
					continue;
				}
				const wasPainted = surface.painted;
				if (!this.paint(surface, picture)) {
					paintFailures += 1;
					continue;
				}
				if (surface.context != null) {
					paintedCanvas = true;
				}
				if (!wasPainted) {
					firstPaintedSurfaceIds.push(surfaceId);
				}
			}
		}
		if (paintedCanvas) {
			this.dropHeldFrame(targetId);
			frame.close();
		} else {
			this.holdFrame(targetId, frame, dimensions);
		}
		return {paintFailures, framePortDrops, firstPaintedSurfaceIds};
	}

	forgetLatestFrame(targetId: string): void {
		this.dropHeldFrame(targetId);
	}

	clear(): void {
		for (const held of this.heldFrames.values()) {
			this.closeHeld(held);
		}
		for (const surface of this.surfaces.values()) {
			this.closeFramePort(surface);
		}
		this.heldFrames.clear();
		this.surfaceIdsByTarget.clear();
		this.surfaces.clear();
		this.heldBytes = 0;
		this.surfacePixels = 0;
		this.holdCanvas = null;
		this.holdContext = null;
		this.cancelExpiry();
	}

	private createSurface(attachment: RemoteVideoSurfaceAttachment): RemoteVideoSurfaceCreateResult {
		if (attachment.surface.kind === RemoteVideoSurfaceKind.FRAME_PORT) {
			const framePort: FramePortOutput = {port: attachment.surface.port, inFlight: 0};
			framePort.port.onmessage = (event: MessageEvent<unknown>) => {
				const data = event.data as {readonly type?: unknown} | null;
				if (data?.type === RemoteVideoFrameMessageKind.FRAME_RELEASED) {
					framePort.inFlight = Math.max(0, framePort.inFlight - 1);
				}
			};
			framePort.port.start();
			return {
				ok: true,
				surface: {targetId: attachment.targetId, context: null, framePort, pixels: 0, painted: false},
			};
		}
		const pixels = this.canvasPixels(attachment.surface.canvas);
		if (pixels == null) {
			return {ok: false, error: 'Remote video surface dimensions are outside supported bounds'};
		}
		if (this.surfacePixels + pixels > this.limits.surfacePixelsMax) {
			return {ok: false, error: 'Remote video aggregate surface pixel limit reached'};
		}
		const context = attachment.surface.canvas.getContext('2d', {alpha: false, desynchronized: true});
		if (context == null) {
			return {ok: false, error: 'Remote video OffscreenCanvas 2D context is unavailable'};
		}
		return {
			ok: true,
			surface: {targetId: attachment.targetId, context, framePort: null, pixels, painted: false},
		};
	}

	private latestPicture(targetId: string): RemoteVideoPicture | null {
		this.expireHeldFrames();
		const held = this.heldFrames.get(targetId);
		if (held != null) {
			return held.picture.kind === 'frame'
				? {kind: 'frame', frame: held.picture.frame, dimensions: held.dimensions}
				: {kind: 'image', image: held.picture.bitmap, dimensions: held.dimensions};
		}
		const surfaceIds = this.surfaceIdsByTarget.get(targetId);
		if (surfaceIds == null) {
			return null;
		}
		for (const surfaceId of surfaceIds) {
			const sibling = this.surfaces.get(surfaceId);
			if (sibling?.context == null || !sibling.painted) {
				continue;
			}
			const canvas = sibling.context.canvas;
			const dimensions = this.canvasDimensions(canvas);
			if (dimensions != null) {
				return {kind: 'image', image: canvas, dimensions};
			}
		}
		return null;
	}

	private requirePositiveLimit(value: number, name: string): void {
		if (!Number.isSafeInteger(value) || value <= 0) {
			throw new Error(`Remote video ${name} limit must be a positive safe integer`);
		}
	}

	private frameDimensions(frame: VideoFrame): RemoteVideoFrameDimensions | null {
		return this.boundedDimensions(frame.displayWidth, frame.displayHeight, 1);
	}

	private canvasDimensions(canvas: OffscreenCanvas): RemoteVideoFrameDimensions | null {
		return this.boundedDimensions(canvas.width, canvas.height, 1);
	}

	private canvasPixels(canvas: OffscreenCanvas): number | null {
		return this.boundedDimensions(canvas.width, canvas.height, 0)?.pixels ?? null;
	}

	private boundedDimensions(width: number, height: number, minimumEdge: number): RemoteVideoFrameDimensions | null {
		if (!Number.isSafeInteger(width) || !Number.isSafeInteger(height)) {
			return null;
		}
		if (width < minimumEdge || height < minimumEdge) {
			return null;
		}
		if (width > this.limits.frameEdgeMax || height > this.limits.frameEdgeMax) {
			return null;
		}
		const pixels = width * height;
		if (!Number.isSafeInteger(pixels) || pixels > this.limits.framePixelsMax) {
			return null;
		}
		return {width, height, pixels};
	}

	private holdFrame(targetId: string, frame: VideoFrame, dimensions: RemoteVideoFrameDimensions): void {
		this.releaseHeldFrame(targetId);
		const bytes = Math.ceil(dimensions.pixels * this.videoFrameBytesPerPixel(frame));
		if (!this.makeHeldRoom(bytes)) {
			frame.close();
			this.cancelExpiryWhenIdle();
			return;
		}
		this.storeHeld(targetId, {picture: {kind: 'frame', frame}, dimensions, bytes, expiresAtMs: this.heldExpiryMs()});
	}

	private holdPicture(targetId: string, picture: RemoteVideoPicture): void {
		const source = picture.dimensions;
		const scale = Math.min(1, Math.sqrt(this.limits.heldFramePixelsMax / source.pixels));
		const width = Math.max(1, Math.floor(source.width * scale));
		const height = Math.max(1, Math.floor(source.height * scale));
		const bytes = width * height * HELD_FRAME_BYTES_PER_PIXEL;
		this.releaseHeldFrame(targetId);
		if (!this.makeHeldRoom(bytes)) {
			this.cancelExpiryWhenIdle();
			return;
		}
		const bitmap = this.copyToBitmap(picture, width, height);
		if (bitmap == null) {
			this.cancelExpiryWhenIdle();
			return;
		}
		this.storeHeld(targetId, {
			picture: {kind: 'bitmap', bitmap},
			dimensions: source,
			bytes,
			expiresAtMs: this.heldExpiryMs(),
		});
	}

	private videoFrameBytesPerPixel(frame: VideoFrame): number {
		const format = frame.format;
		return (format == null ? undefined : VIDEO_FRAME_BYTES_PER_PIXEL[format]) ?? HELD_FRAME_BYTES_PER_PIXEL;
	}

	private heldExpiryMs(): number {
		return this.env.nowMs() + this.limits.heldFrameMs;
	}

	private makeHeldRoom(bytes: number): boolean {
		if (bytes > this.limits.heldBytesMax) {
			return false;
		}
		while (this.heldFrames.size >= this.limits.heldTargetsMax || this.heldBytes + bytes > this.limits.heldBytesMax) {
			const oldest = this.heldFrames.keys().next();
			if (oldest.done) {
				throw new Error('Remote video held-frame eviction exceeded its bounded capacity');
			}
			this.dropHeldFrame(oldest.value);
		}
		return true;
	}

	private storeHeld(targetId: string, held: HeldRemoteVideoFrame): void {
		this.heldFrames.set(targetId, held);
		this.heldBytes += held.bytes;
		if (this.expiryTimer == null) {
			this.scheduleExpiry();
		}
	}

	private closeHeld(held: HeldRemoteVideoFrame): void {
		if (held.picture.kind === 'frame') {
			held.picture.frame.close();
		} else {
			held.picture.bitmap.close();
		}
	}

	private copyToBitmap(picture: RemoteVideoPicture, width: number, height: number): ImageBitmap | null {
		try {
			if (this.holdCanvas == null || this.holdContext == null) {
				const canvas = this.env.createHoldCanvas(width, height);
				const context = canvas.getContext('2d', {alpha: false});
				if (context == null) {
					return null;
				}
				this.holdCanvas = canvas;
				this.holdContext = context;
			}
			if (this.holdCanvas.width !== width) {
				this.holdCanvas.width = width;
			}
			if (this.holdCanvas.height !== height) {
				this.holdCanvas.height = height;
			}
			const image = picture.kind === 'frame' ? picture.frame : picture.image;
			this.holdContext.drawImage(image, 0, 0, width, height);
			return this.holdCanvas.transferToImageBitmap();
		} catch {
			return null;
		}
	}

	private dropHeldFrame(targetId: string): void {
		this.releaseHeldFrame(targetId);
		this.cancelExpiryWhenIdle();
	}

	private releaseHeldFrame(targetId: string): void {
		const held = this.heldFrames.get(targetId);
		if (held == null) {
			return;
		}
		this.heldFrames.delete(targetId);
		this.heldBytes -= held.bytes;
		this.closeHeld(held);
	}

	private cancelExpiryWhenIdle(): void {
		if (this.heldFrames.size === 0) {
			this.cancelExpiry();
		}
	}

	private expireHeldFrames(): void {
		const nowMs = this.env.nowMs();
		for (const [targetId, held] of Array.from(this.heldFrames)) {
			if (held.expiresAtMs <= nowMs) {
				this.dropHeldFrame(targetId);
			}
		}
	}

	private scheduleExpiry(): void {
		let dueMs: number | null = null;
		for (const held of this.heldFrames.values()) {
			if (dueMs == null || held.expiresAtMs < dueMs) {
				dueMs = held.expiresAtMs;
			}
		}
		if (dueMs === this.expiryDueMs) {
			return;
		}
		this.cancelExpiry();
		if (dueMs == null) {
			return;
		}
		this.expiryDueMs = dueMs;
		this.expiryTimer = this.env.scheduler.setTimeout(
			() => {
				this.expiryTimer = null;
				this.expiryDueMs = null;
				this.expireHeldFrames();
				this.scheduleExpiry();
			},
			Math.max(0, dueMs - this.env.nowMs()),
		);
	}

	private cancelExpiry(): void {
		if (this.expiryTimer != null) {
			this.env.scheduler.clearTimeout(this.expiryTimer);
		}
		this.expiryTimer = null;
		this.expiryDueMs = null;
	}

	private closeFramePort(surface: MutableRemoteVideoRenderSurface): void {
		if (surface.framePort == null) {
			return;
		}
		surface.framePort.port.onmessage = null;
		surface.framePort.port.close();
	}

	private removeSurface(surfaceId: number, surface: MutableRemoteVideoRenderSurface): void {
		this.surfaces.delete(surfaceId);
		this.closeFramePort(surface);
		const nextSurfacePixels = this.surfacePixels - surface.pixels;
		if (nextSurfacePixels < 0) {
			throw new Error('Remote video surface pixel accounting became negative');
		}
		this.surfacePixels = nextSurfacePixels;
	}

	private paint(surface: MutableRemoteVideoRenderSurface, picture: RemoteVideoPicture): boolean {
		const painted =
			surface.framePort != null ? this.postPicture(surface.framePort, picture) : this.draw(surface, picture);
		if (painted) {
			surface.painted = true;
		}
		return painted;
	}

	private draw(surface: MutableRemoteVideoRenderSurface, picture: RemoteVideoPicture): boolean {
		if (surface.context == null) {
			return false;
		}
		const {width, height, pixels} = picture.dimensions;
		const nextSurfacePixels = this.surfacePixels - surface.pixels + pixels;
		if (nextSurfacePixels > this.limits.surfacePixelsMax) {
			return false;
		}
		try {
			const canvas = surface.context.canvas;
			if (canvas.width !== width) {
				canvas.width = width;
			}
			if (canvas.height !== height) {
				canvas.height = height;
			}
			this.surfacePixels = nextSurfacePixels;
			surface.pixels = pixels;
			surface.context.drawImage(picture.kind === 'frame' ? picture.frame : picture.image, 0, 0, width, height);
			return true;
		} catch {
			const currentPixels = this.canvasPixels(surface.context.canvas);
			if (currentPixels != null) {
				this.surfacePixels = this.surfacePixels - surface.pixels + currentPixels;
				surface.pixels = currentPixels;
			}
			return false;
		}
	}

	private postPicture(output: FramePortOutput, picture: RemoteVideoPicture): boolean {
		let copy: VideoFrame;
		try {
			copy =
				picture.kind === 'frame'
					? picture.frame.clone()
					: this.env.createVideoFrame(picture.image, {
							timestamp: 0,
							displayWidth: picture.dimensions.width,
							displayHeight: picture.dimensions.height,
						});
		} catch {
			return false;
		}
		try {
			output.port.postMessage({type: RemoteVideoFrameMessageKind.FRAME, frame: copy}, [copy]);
		} catch {
			copy.close();
			return false;
		}
		output.inFlight += 1;
		return true;
	}
}
