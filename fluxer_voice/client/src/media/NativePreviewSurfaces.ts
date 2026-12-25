// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	FLUXER_VOICE_PREVIEW_SURFACES_MESSAGE_TYPE,
	type FluxerVoicePreviewSurfaceRequest,
	FluxerVoicePreviewSurfaceRequestKind,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';

export const NATIVE_PREVIEW_SURFACE_FRAME_TIMEOUT_MS = 1_000;

export interface NativePreviewSurfaceSource {
	frame(portId: number, slot: number, timestampUs: number): Promise<VideoFrame | null>;
	retire(portId: number, slot: number): void;
	clear(portId: number): void;
}

export interface NativePreviewSurfacePort {
	onmessage: ((event: MessageEvent) => void) | null;
	postMessage(message: FluxerVoicePreviewSurfaceRequest): void;
	close(): void;
}

export interface NativePreviewSurfaceWindowMessage {
	readonly data: unknown;
	readonly ports: ReadonlyArray<NativePreviewSurfacePort>;
	readonly source: unknown;
}

export interface NativePreviewSurfaceWindow {
	addEventListener(type: 'message', listener: (event: NativePreviewSurfaceWindowMessage) => void): void;
	removeEventListener(type: 'message', listener: (event: NativePreviewSurfaceWindowMessage) => void): void;
}

export interface NativePreviewSurfaceBridge {
	openPreviewSurfaces(): boolean;
}

export interface NativePreviewSurfaceTimers {
	setTimeout(callback: () => void, delayMs: number): unknown;
	clearTimeout(handle: unknown): void;
}

interface PendingFrame {
	readonly portId: number;
	readonly resolve: (frame: VideoFrame | null) => void;
	readonly timer: unknown;
}

function readReply(data: unknown): {readonly id: number; readonly frame: VideoFrame | null} | null {
	const reply = data as {type?: unknown; id?: unknown; frame?: unknown} | null;
	if (reply?.type !== FluxerVoicePreviewSurfaceRequestKind.FRAME || typeof reply.id !== 'number') {
		return null;
	}
	const frame = reply.frame;
	return {
		id: reply.id,
		frame:
			typeof frame === 'object' && frame !== null && typeof (frame as VideoFrame).close === 'function'
				? (frame as VideoFrame)
				: null,
	};
}

export class NativePreviewSurfaces implements NativePreviewSurfaceSource {
	private port: NativePreviewSurfacePort | null = null;
	private nextId = 0;
	private disposed = false;
	private readonly pending = new Map<number, PendingFrame>();
	private readonly onWindowMessage = (event: NativePreviewSurfaceWindowMessage): void => this.adopt(event);

	constructor(
		private readonly window: NativePreviewSurfaceWindow,
		private readonly timers: NativePreviewSurfaceTimers,
	) {}

	static open(
		window: NativePreviewSurfaceWindow,
		bridge: Partial<NativePreviewSurfaceBridge>,
		timers: NativePreviewSurfaceTimers,
	): NativePreviewSurfaces | null {
		if (typeof bridge.openPreviewSurfaces !== 'function') {
			return null;
		}
		const surfaces = new NativePreviewSurfaces(window, timers);
		window.addEventListener('message', surfaces.onWindowMessage);
		if (!bridge.openPreviewSurfaces()) {
			surfaces.dispose();
			return null;
		}
		return surfaces;
	}

	get connected(): boolean {
		return this.port !== null;
	}

	frame(portId: number, slot: number, timestampUs: number): Promise<VideoFrame | null> {
		const port = this.port;
		if (port === null || this.disposed) {
			return Promise.resolve(null);
		}
		this.nextId += 1;
		const id = this.nextId;
		return new Promise((resolve) => {
			const timer = this.timers.setTimeout(() => this.settle(id, null), NATIVE_PREVIEW_SURFACE_FRAME_TIMEOUT_MS);
			this.pending.set(id, {portId, resolve, timer});
			port.postMessage({type: FluxerVoicePreviewSurfaceRequestKind.FRAME, id, portId, slot, timestampUs});
		});
	}

	retire(portId: number, slot: number): void {
		this.port?.postMessage({type: FluxerVoicePreviewSurfaceRequestKind.RETIRE, portId, slot});
	}

	clear(portId: number): void {
		this.port?.postMessage({type: FluxerVoicePreviewSurfaceRequestKind.CLEAR, portId});
		for (const [id, pending] of [...this.pending]) {
			if (pending.portId === portId) {
				this.settle(id, null);
			}
		}
	}

	dispose(): void {
		if (this.disposed) {
			return;
		}
		this.disposed = true;
		this.window.removeEventListener('message', this.onWindowMessage);
		this.settleAll();
		this.port?.close();
		this.port = null;
	}

	private adopt(event: NativePreviewSurfaceWindowMessage): void {
		const data = event.data as {type?: unknown} | null;
		if (data?.type !== FLUXER_VOICE_PREVIEW_SURFACES_MESSAGE_TYPE || event.source !== this.window) {
			return;
		}
		const [port, ...extra] = event.ports;
		for (const unexpected of extra) {
			unexpected.close();
		}
		if (port === undefined) {
			return;
		}
		if (this.disposed) {
			port.close();
			return;
		}
		this.settleAll();
		this.port?.close();
		this.port = port;
		port.onmessage = (message) => {
			const reply = readReply(message.data);
			if (reply !== null) {
				this.settle(reply.id, reply.frame);
			}
		};
	}

	private settle(id: number, frame: VideoFrame | null): void {
		const pending = this.pending.get(id);
		if (pending === undefined) {
			frame?.close();
			return;
		}
		this.pending.delete(id);
		this.timers.clearTimeout(pending.timer);
		pending.resolve(frame);
	}

	private settleAll(): void {
		for (const id of [...this.pending.keys()]) {
			this.settle(id, null);
		}
	}
}
