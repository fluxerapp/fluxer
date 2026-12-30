// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	FLUXER_VOICE_CHANNELS,
	FLUXER_VOICE_PORT_DELIVERY_TIMEOUT_MS,
	FLUXER_VOICE_PREVIEW_SURFACES_MESSAGE_TYPE,
	FLUXER_VOICE_WINDOW_PORT_MESSAGE_TYPE,
	type FluxerVoiceHostExit,
	FluxerVoiceHostExitCode,
	FluxerVoicePortRefusal,
	type FluxerVoicePortResult,
	type FluxerVoicePreviewSurfaceReply,
	FluxerVoicePreviewSurfaceRequestKind,
	type FluxerVoicePreviewSurfacesWindowMessage,
	type FluxerVoiceRendererAPI,
	type FluxerVoiceWindowPortMessage,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';

interface FluxerVoicePreloadRenderer {
	invoke: (channel: string, ...args: Array<unknown>) => Promise<unknown>;
	on: (
		channel: string,
		listener: (event: {ports?: ReadonlyArray<MessagePort>}, ...args: Array<unknown>) => void,
	) => void;
}

interface FluxerVoicePortTarget {
	postMessage(
		message: FluxerVoiceWindowPortMessage | FluxerVoicePreviewSurfacesWindowMessage,
		targetOrigin: string,
		transfer: Array<Transferable>,
	): void;
}

interface FluxerVoicePreloadImportedTexture {
	getVideoFrame(): VideoFrame;
	release(): void;
}

interface FluxerVoicePreloadSharedTexture {
	setSharedTextureReceiver(
		callback: (
			data: {readonly importedSharedTexture: FluxerVoicePreloadImportedTexture},
			...args: Array<unknown>
		) => Promise<void>,
	): void;
}

interface FluxerVoicePreviewPort {
	onmessage: ((event: MessageEvent) => void) | null;
	postMessage(message: FluxerVoicePreviewSurfaceReply<VideoFrame>, transfer: Array<Transferable>): void;
	close(): void;
}

interface FluxerVoicePreviewFrameInit {
	readonly timestamp: number;
	readonly displayWidth: number;
	readonly displayHeight: number;
}

export interface FluxerVoicePreviewSurfaceDependencies {
	readonly sharedTexture: FluxerVoicePreloadSharedTexture;
	readonly createChannel: () => {readonly port1: FluxerVoicePreviewPort; readonly port2: Transferable};
	readonly rewrap: (frame: VideoFrame, init: FluxerVoicePreviewFrameInit) => VideoFrame;
}

const SAME_ORIGIN_TARGET = '/';

const FLUXER_VOICE_PREVIEW_SLOTS_PER_PORT_MAX = 12;
const FLUXER_VOICE_PREVIEW_PORTS_MAX = 6;

function readSlot(value: unknown): number | null {
	return typeof value === 'number' && Number.isInteger(value) && value > 0 && value <= 0xffff_ffff ? value : null;
}

function readTexturePortId(value: unknown): number | null {
	return typeof value === 'number' && Number.isSafeInteger(value) && value > 0 ? value : null;
}

class FluxerVoicePreviewTextures {
	private readonly ports = new Map<number, Map<number, FluxerVoicePreloadImportedTexture>>();
	private readonly livePorts = new Set<number>();
	private port: FluxerVoicePreviewPort | null = null;

	constructor(
		private readonly deps: FluxerVoicePreviewSurfaceDependencies,
		private readonly target: FluxerVoicePortTarget,
	) {
		deps.sharedTexture.setSharedTextureReceiver(async ({importedSharedTexture}, portId, slot) => {
			this.receive(importedSharedTexture, portId, slot);
		});
	}

	receive(texture: FluxerVoicePreloadImportedTexture, portIdValue: unknown, slotValue: unknown): void {
		const portId = readTexturePortId(portIdValue);
		const slot = readSlot(slotValue);
		if (portId === null || slot === null || !this.livePorts.has(portId)) {
			texture.release();
			return;
		}
		const slots = this.slotsOf(portId);
		const replaced = slots.get(slot);
		if (replaced !== undefined) {
			slots.delete(slot);
			replaced.release();
		}
		if (slots.size === FLUXER_VOICE_PREVIEW_SLOTS_PER_PORT_MAX) {
			const [oldest] = slots;
			if (oldest !== undefined) {
				slots.delete(oldest[0]);
				oldest[1].release();
			}
		}
		slots.set(slot, texture);
	}

	private slotsOf(portId: number): Map<number, FluxerVoicePreloadImportedTexture> {
		const slots = this.ports.get(portId);
		if (slots !== undefined) {
			return slots;
		}
		if (this.ports.size === FLUXER_VOICE_PREVIEW_PORTS_MAX) {
			const [oldest] = this.ports.keys();
			if (oldest !== undefined) {
				this.clear(oldest);
			}
		}
		const created = new Map<number, FluxerVoicePreloadImportedTexture>();
		this.ports.set(portId, created);
		return created;
	}

	grant(portId: number): void {
		this.livePorts.add(portId);
	}

	end(portId: number): void {
		this.livePorts.delete(portId);
		this.clear(portId);
	}

	frame(portId: number, slot: number, timestampUs: number): VideoFrame | null {
		const texture = this.ports.get(portId)?.get(slot);
		if (texture === undefined) {
			return null;
		}
		let source: VideoFrame | null = null;
		try {
			source = texture.getVideoFrame();
			const visible = source.visibleRect;
			if (visible === null) {
				return null;
			}
			return this.deps.rewrap(source, {
				timestamp: timestampUs,
				displayWidth: visible.width,
				displayHeight: visible.height,
			});
		} catch {
			return null;
		} finally {
			source?.close();
		}
	}

	retire(portId: number, slot: number): void {
		const slots = this.ports.get(portId);
		const texture = slots?.get(slot);
		if (slots === undefined || texture === undefined) {
			return;
		}
		slots.delete(slot);
		texture.release();
		if (slots.size === 0) {
			this.ports.delete(portId);
		}
	}

	clear(portId: number): void {
		const slots = this.ports.get(portId);
		if (slots === undefined) {
			return;
		}
		this.ports.delete(portId);
		for (const texture of slots.values()) {
			texture.release();
		}
	}

	open(): boolean {
		this.port?.close();
		const {port1, port2} = this.deps.createChannel();
		this.port = port1;
		port1.onmessage = (event) => this.onRequest(port1, event.data);
		this.target.postMessage({type: FLUXER_VOICE_PREVIEW_SURFACES_MESSAGE_TYPE}, SAME_ORIGIN_TARGET, [port2]);
		return true;
	}

	private onRequest(port: FluxerVoicePreviewPort, data: unknown): void {
		const request = data as {
			type?: unknown;
			id?: unknown;
			portId?: unknown;
			slot?: unknown;
			timestampUs?: unknown;
		} | null;
		const portId = readTexturePortId(request?.portId);
		switch (request?.type) {
			case FluxerVoicePreviewSurfaceRequestKind.FRAME: {
				const slot = readSlot(request.slot);
				const id = request.id;
				if (typeof id !== 'number' || !Number.isSafeInteger(id)) {
					return;
				}
				const timestampUs =
					typeof request.timestampUs === 'number' && Number.isFinite(request.timestampUs) ? request.timestampUs : 0;
				const frame = portId === null || slot === null ? null : this.frame(portId, slot, timestampUs);
				port.postMessage({type: FluxerVoicePreviewSurfaceRequestKind.FRAME, id, frame}, frame === null ? [] : [frame]);
				return;
			}
			case FluxerVoicePreviewSurfaceRequestKind.RETIRE: {
				const slot = readSlot(request.slot);
				if (portId !== null && slot !== null) {
					this.retire(portId, slot);
				}
				return;
			}
			case FluxerVoicePreviewSurfaceRequestKind.CLEAR:
				if (portId !== null) {
					this.clear(portId);
				}
				return;
		}
	}
}

interface FluxerVoicePreloadAPI {
	readonly fluxerVoice: FluxerVoiceRendererAPI;
}

interface PortWaiter {
	readonly resolve: (port: MessagePort | null) => void;
	readonly timer: ReturnType<typeof setTimeout>;
}

function readPortId(value: unknown): number | null {
	const portId = (value as {portId?: unknown} | null)?.portId;
	return typeof portId === 'number' && Number.isSafeInteger(portId) && portId > 0 ? portId : null;
}

function readHostExit(value: unknown): FluxerVoiceHostExit | null {
	const portId = readPortId(value);
	const record = value as {code?: unknown; restartable?: unknown} | null;
	if (portId === null || typeof record?.code !== 'number' || typeof record.restartable !== 'boolean') {
		return null;
	}
	return {portId, code: record.code, restartable: record.restartable};
}

function readPortResult(value: unknown): FluxerVoicePortResult {
	const record = value as {ok?: unknown; reason?: unknown} | null;
	if (record?.ok === true) {
		const portId = readPortId(record);
		return portId === null ? {ok: false, reason: FluxerVoicePortRefusal.IPC_FAILED} : {ok: true, portId};
	}
	const reasons: ReadonlyArray<unknown> = Object.values(FluxerVoicePortRefusal);
	return {
		ok: false,
		reason: reasons.includes(record?.reason)
			? (record?.reason as FluxerVoicePortRefusal)
			: FluxerVoicePortRefusal.IPC_FAILED,
	};
}

export function createFluxerVoicePreloadAPI(
	renderer: FluxerVoicePreloadRenderer,
	native: boolean,
	target: FluxerVoicePortTarget,
	previewSurfaces: FluxerVoicePreviewSurfaceDependencies | null = null,
	onNativePortDelivered: () => void = () => {},
): FluxerVoicePreloadAPI {
	let nativeEnabled = native;
	let enabling: Promise<boolean> | null = null;
	let textures: FluxerVoicePreviewTextures | null = null;
	const attachTextures = (): void => {
		if (previewSurfaces !== null) {
			textures = new FluxerVoicePreviewTextures(previewSurfaces, target);
		}
	};
	if (nativeEnabled) {
		attachTextures();
	}
	const delivered = new Map<number, MessagePort>();
	const waiters = new Map<number, PortWaiter>();
	const timedOut = new Set<number>();
	const exitListeners = new Set<(exit: FluxerVoiceHostExit) => void>();

	renderer.on(FLUXER_VOICE_CHANNELS.port, (event, payload) => {
		const port = event.ports?.[0];
		const portId = readPortId(payload);
		if (port == null) {
			return;
		}
		if (portId === null) {
			port.close();
			return;
		}
		if (timedOut.delete(portId)) {
			port.close();
			return;
		}
		const waiter = waiters.get(portId);
		if (waiter === undefined) {
			delivered.get(portId)?.close();
			delivered.set(portId, port);
			return;
		}
		waiters.delete(portId);
		clearTimeout(waiter.timer);
		waiter.resolve(port);
	});

	renderer.on(FLUXER_VOICE_CHANNELS.hostExited, (_event, payload) => {
		const exit = readHostExit(payload);
		if (exit === null) {
			return;
		}
		textures?.end(exit.portId);
		if (exit.code === FluxerVoiceHostExitCode.CLEAN) {
			return;
		}
		for (const listener of Array.from(exitListeners)) {
			try {
				listener(exit);
			} catch {}
		}
	});

	const awaitPort = (portId: number): Promise<MessagePort | null> => {
		const ready = delivered.get(portId);
		if (ready !== undefined) {
			delivered.delete(portId);
			return Promise.resolve(ready);
		}
		return new Promise((resolve) => {
			const timer = setTimeout(() => {
				waiters.delete(portId);
				timedOut.add(portId);
				resolve(null);
			}, FLUXER_VOICE_PORT_DELIVERY_TIMEOUT_MS);
			waiters.set(portId, {resolve, timer});
		});
	};

	const requestPort = async (): Promise<FluxerVoicePortResult> => {
		if (!nativeEnabled) {
			return {ok: false, reason: FluxerVoicePortRefusal.UNAVAILABLE};
		}
		let result: FluxerVoicePortResult;
		try {
			result = readPortResult(await renderer.invoke(FLUXER_VOICE_CHANNELS.requestPort));
		} catch {
			return {ok: false, reason: FluxerVoicePortRefusal.IPC_FAILED};
		}
		if (!result.ok) {
			return result;
		}
		for (const [portId, stale] of delivered) {
			if (portId < result.portId) {
				delivered.delete(portId);
				stale.close();
			}
		}
		const port = await awaitPort(result.portId);
		if (port === null) {
			return {ok: false, reason: FluxerVoicePortRefusal.DELIVERY_TIMEOUT};
		}
		textures?.grant(result.portId);
		onNativePortDelivered();
		target.postMessage({type: FLUXER_VOICE_WINDOW_PORT_MESSAGE_TYPE, portId: result.portId}, SAME_ORIGIN_TARGET, [
			port,
		]);
		return result;
	};

	const prewarm = async (): Promise<boolean> => {
		if (!nativeEnabled) {
			return false;
		}
		try {
			return (await renderer.invoke(FLUXER_VOICE_CHANNELS.prewarm)) === true;
		} catch {
			return false;
		}
	};

	const enableNative = (): Promise<boolean> => {
		if (nativeEnabled) {
			return Promise.resolve(true);
		}
		enabling ??= renderer.invoke(FLUXER_VOICE_CHANNELS.enableNative).then(
			(available) => {
				if (available === true && !nativeEnabled) {
					nativeEnabled = true;
					attachTextures();
				}
				enabling = null;
				return nativeEnabled;
			},
			() => {
				enabling = null;
				return false;
			},
		);
		return enabling;
	};

	return Object.freeze({
		fluxerVoice: Object.freeze<FluxerVoiceRendererAPI>({
			capabilities: Object.freeze({native}),
			requestPort,
			prewarm,
			enableNative,
			onHostExit: (listener) => {
				exitListeners.add(listener);
				return () => {
					exitListeners.delete(listener);
				};
			},
			openPreviewSurfaces: () => textures?.open() ?? false,
		}),
	});
}
