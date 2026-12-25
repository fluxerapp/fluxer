// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND,
	type FluxerVoiceHostExit,
	FluxerVoiceHostMessageKind,
	type FluxerVoiceNativeCapabilities,
	parseFluxerVoiceNativeCapabilities,
} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {VideoTrack} from './core/ClientCoreBinding';
import {
	type MediaPumpChannel,
	type MediaPumpChannelError,
	type MediaPumpChannelMessage,
	MediaPumpCommandKind,
	MediaPumpEventKind,
	type PumpCommand,
	type PumpEngineStats,
	type PumpEvent,
	type PumpScreenStats,
	type PumpStreamDecodeDrops,
	type PumpVideoRenderStats,
	type PumpVideoSendStats,
} from './MediaPumpProtocol';
import type {NativePreviewSurfaceSource} from './NativePreviewSurfaces';
import {
	emptyNativeVideoStats,
	NATIVE_VIDEO_PUMP_COMMAND_KINDS,
	type NativeHostVideoCommand,
	type NativeHostVideoEvent,
	NativeHostVideoEventKind,
	type NativeVideoCommand,
	NativeVideoControlKind,
	type NativeVideoEvent,
	NativeVideoEventKind,
	NativeVideoGateKind,
	type NativeVideoPumpCommand,
	type NativeVideoStats,
} from './NativeVideoPump';
import type {TimeoutScheduler} from './PromiseTimeout';

const NATIVE_HOST_EARLY_EVENTS_MAX = 1_024;
const NATIVE_PUMP_QUEUED_COMMANDS_MAX = 1_024;
export const NATIVE_HOST_EXIT_GRACE_MS = 500;
const NATIVE_VIDEO_RETIRE_MAX_MS = 1_000;

const NativeVideoWorkerState = Object.freeze({
	RUNNING: 'running',
	DESTROYING: 'destroying',
	DESTROYED: 'destroyed',
	TERMINATED: 'terminated',
} as const);

type NativeVideoWorkerState = (typeof NativeVideoWorkerState)[keyof typeof NativeVideoWorkerState];

export const NativeHostPreviewEventKind = Object.freeze({
	SURFACE: 'screenPreviewSurface',
	RETIRED: 'screenPreviewSurfaceRetired',
} as const);

interface NativeHostPreviewSurface {
	readonly generation: number;
	readonly slot: number;
	readonly seq: number;
	readonly timestampUs: number;
}

function readPreviewSurface(event: unknown): NativeHostPreviewSurface | null {
	const record = event as Record<string, unknown>;
	const {generation, slot, seq, timestampUs} = record;
	if (
		typeof generation !== 'number' ||
		!Number.isSafeInteger(generation) ||
		typeof slot !== 'number' ||
		!Number.isInteger(slot) ||
		slot <= 0 ||
		typeof seq !== 'number' ||
		!Number.isInteger(seq) ||
		seq <= 0 ||
		typeof timestampUs !== 'number' ||
		!Number.isFinite(timestampUs)
	) {
		return null;
	}
	return {generation, slot, seq, timestampUs};
}

export const NativeEngineStopCause = Object.freeze({
	PORT_CLOSED: 'port_closed',
	HOST_EXITED: 'host_exited',
	HOST_FAILED: 'host_failed',
	MESSAGE_ERROR: 'message_error',
	CONNECT_REJECTED: 'connect_rejected',
	HOST_UNAVAILABLE: 'host_unavailable',
	EVENT_OVERFLOW: 'event_overflow',
	COMMAND_OVERFLOW: 'command_overflow',
} as const);

export type NativeEngineStopCause = (typeof NativeEngineStopCause)[keyof typeof NativeEngineStopCause];

export const NativeHostStartFailure = Object.freeze({
	STOPPED: 'stopped',
	HOST_FAILED: 'host_failed',
	CAPABILITIES: 'capabilities',
	DAVE_UNAVAILABLE: 'dave_unavailable',
} as const);

export type NativeHostStartFailure = (typeof NativeHostStartFailure)[keyof typeof NativeHostStartFailure];

export class NativeHostStartError extends Error {
	constructor(
		readonly failure: NativeHostStartFailure,
		readonly detail: string | null,
		readonly stop: NativeHostStop | null = null,
	) {
		super(`The native voice host did not start: ${failure}${detail === null ? '' : ` (${detail})`}`);
		this.name = 'NativeHostStartError';
	}
}

export interface NativeHostPort {
	postMessage(message: unknown): void;
	addEventListener(type: 'message', listener: (event: {readonly data: unknown}) => void): void;
	addEventListener(type: 'messageerror' | 'close', listener: () => void): void;
	start(): void;
	close(): void;
}

export interface NativeHostExitSource {
	onHostExit(listener: (exit: FluxerVoiceHostExit) => void): () => void;
}

export interface NativeHostStop {
	readonly cause: NativeEngineStopCause;
	readonly detail: string | null;
}

interface NativeHostSink {
	event(event: PumpEvent): void;
	stopped(stop: NativeHostStop): void;
}

export interface NativeHostConnectionOptions {
	readonly portId: number;
	readonly port: NativeHostPort;
	readonly exits: NativeHostExitSource;
	readonly scheduler: TimeoutScheduler;
	readonly logger: VoiceClientLogger;
	readonly onStopped: (connection: NativeHostConnection, stop: NativeHostStop) => void;
}

const NativeHostConnectionState = Object.freeze({
	STARTING: 'starting',
	READY: 'ready',
	STOPPING: 'stopping',
	STOPPED: 'stopped',
	CLOSED: 'closed',
} as const);

type NativeHostConnectionState = (typeof NativeHostConnectionState)[keyof typeof NativeHostConnectionState];

interface ReadyWaiter {
	readonly resolve: (capabilities: FluxerVoiceNativeCapabilities) => void;
	readonly reject: (error: NativeHostStartError) => void;
}

function messageKind(data: unknown): string | null {
	if (typeof data !== 'object' || data === null) {
		return null;
	}
	const kind = (data as {kind?: unknown}).kind;
	return typeof kind === 'string' ? kind : null;
}

function readString(data: unknown, field: string): string | null {
	const value = (data as Record<string, unknown>)[field];
	return typeof value === 'string' ? value : null;
}

function readGeneration(data: unknown): number | null {
	const value = (data as {generation?: unknown}).generation;
	return typeof value === 'number' && Number.isSafeInteger(value) ? value : null;
}

export class NativeHostConnection {
	readonly portId: number;
	private readonly options: NativeHostConnectionOptions;
	private state: NativeHostConnectionState = NativeHostConnectionState.STARTING;
	private capabilitiesValue: FluxerVoiceNativeCapabilities | null = null;
	private readyWaiter: ReadyWaiter | null = null;
	private startError: NativeHostStartError | null = null;
	private stopValue: NativeHostStop | null = null;
	private sink: NativeHostSink | null = null;
	private exitGrace: number | null = null;
	private readonly early: Array<PumpEvent> = [];
	private readonly unsubscribeExit: () => void;

	constructor(options: NativeHostConnectionOptions) {
		this.options = options;
		this.portId = options.portId;
		options.port.addEventListener('message', (event) => this.onMessage(event.data));
		options.port.addEventListener('messageerror', () => this.stop(NativeEngineStopCause.MESSAGE_ERROR, null));
		options.port.addEventListener('close', () => this.stop(NativeEngineStopCause.PORT_CLOSED, null));
		this.unsubscribeExit = options.exits.onHostExit((exit) => {
			if (exit.portId === this.portId) {
				this.stop(NativeEngineStopCause.HOST_EXITED, String(exit.code));
			}
		});
		options.port.start();
	}

	get capabilities(): FluxerVoiceNativeCapabilities | null {
		return this.capabilitiesValue;
	}

	get live(): boolean {
		return this.state === NativeHostConnectionState.READY;
	}

	waitReady(): Promise<FluxerVoiceNativeCapabilities> {
		const capabilities = this.capabilitiesValue;
		if (this.state === NativeHostConnectionState.READY && capabilities !== null) {
			return Promise.resolve(capabilities);
		}
		if (this.state !== NativeHostConnectionState.STARTING && this.state !== NativeHostConnectionState.STOPPING) {
			return Promise.reject(this.startError ?? new NativeHostStartError(NativeHostStartFailure.STOPPED, null));
		}
		return new Promise((resolve, reject) => {
			this.readyWaiter = {resolve, reject};
		});
	}

	attach(sink: NativeHostSink): void {
		if (this.sink !== null) {
			throw new Error('A native voice host connection supplies one media pump');
		}
		this.sink = sink;
		const stop = this.stopValue;
		if (stop !== null) {
			sink.stopped(stop);
			return;
		}
		const early = this.early.splice(0);
		for (const event of early) {
			sink.event(event);
		}
	}

	post(message: unknown): void {
		if (this.state === NativeHostConnectionState.READY) {
			this.options.port.postMessage(message);
		}
	}

	close(): void {
		if (this.state !== NativeHostConnectionState.STARTING && this.state !== NativeHostConnectionState.READY) {
			return;
		}
		this.state = NativeHostConnectionState.CLOSED;
		this.release(new NativeHostStartError(NativeHostStartFailure.STOPPED, 'closed'));
	}

	private release(error: NativeHostStartError): void {
		this.early.length = 0;
		this.unsubscribeExit();
		this.options.port.close();
		this.startError = error;
		const waiter = this.readyWaiter;
		this.readyWaiter = null;
		waiter?.reject(error);
	}

	private stop(cause: NativeEngineStopCause, detail: string | null): void {
		switch (this.state) {
			case NativeHostConnectionState.STOPPED:
			case NativeHostConnectionState.CLOSED:
				return;
			case NativeHostConnectionState.STOPPING:
				if (cause === NativeEngineStopCause.HOST_EXITED) {
					this.settle(cause, detail);
				}
				return;
			case NativeHostConnectionState.STARTING:
			case NativeHostConnectionState.READY:
				if (cause === NativeEngineStopCause.PORT_CLOSED) {
					this.awaitExit();
					return;
				}
				this.settle(cause, detail);
		}
	}

	private awaitExit(): void {
		this.state = NativeHostConnectionState.STOPPING;
		this.early.length = 0;
		this.exitGrace = this.options.scheduler.setTimeout(() => {
			this.exitGrace = null;
			this.settle(NativeEngineStopCause.PORT_CLOSED, null);
		}, NATIVE_HOST_EXIT_GRACE_MS);
	}

	private settle(cause: NativeEngineStopCause, detail: string | null): void {
		const grace = this.exitGrace;
		if (grace !== null) {
			this.exitGrace = null;
			this.options.scheduler.clearTimeout(grace);
		}
		const wasReady = this.capabilitiesValue !== null;
		this.state = NativeHostConnectionState.STOPPED;
		const stop: NativeHostStop = {cause, detail};
		this.stopValue = stop;
		this.options.logger.warn('voice.fluxer_voice_native_host.stopped', {portId: this.portId, cause, detail, wasReady});
		this.release(
			this.startError ??
				new NativeHostStartError(NativeHostStartFailure.STOPPED, detail === null ? cause : `${cause}:${detail}`, stop),
		);
		this.options.onStopped(this, stop);
		this.sink?.stopped(stop);
	}

	private failStart(failure: NativeHostStartFailure, detail: string | null): void {
		this.startError = new NativeHostStartError(failure, detail);
		this.stop(NativeEngineStopCause.HOST_FAILED, detail ?? failure);
	}

	private onReady(data: unknown): void {
		if (this.state !== NativeHostConnectionState.STARTING) {
			return;
		}
		const capabilities = parseFluxerVoiceNativeCapabilities((data as {capabilities?: unknown}).capabilities);
		if (capabilities === null) {
			this.failStart(NativeHostStartFailure.CAPABILITIES, null);
			return;
		}
		if (!capabilities.daveReady) {
			this.failStart(NativeHostStartFailure.DAVE_UNAVAILABLE, null);
			return;
		}
		this.capabilitiesValue = capabilities;
		this.state = NativeHostConnectionState.READY;
		const waiter = this.readyWaiter;
		this.readyWaiter = null;
		waiter?.resolve(capabilities);
	}

	private onMessage(data: unknown): void {
		if (this.state !== NativeHostConnectionState.STARTING && this.state !== NativeHostConnectionState.READY) {
			return;
		}
		const kind = messageKind(data);
		switch (kind) {
			case FluxerVoiceHostMessageKind.READY:
				this.onReady(data);
				return;
			case FluxerVoiceHostMessageKind.FAILED:
				this.failStart(NativeHostStartFailure.HOST_FAILED, readString(data, 'stage'));
				return;
			case FluxerVoiceHostMessageKind.COMMAND_REJECTED: {
				const commandKind = readString(data, 'commandKind');
				this.options.logger.warn('voice.fluxer_voice_native_command.rejected', {
					portId: this.portId,
					commandKind,
					reason: readString(data, 'reason'),
					message: readString(data, 'message'),
				});
				if (commandKind === MediaPumpCommandKind.CONNECT) {
					this.stop(NativeEngineStopCause.CONNECT_REJECTED, readString(data, 'reason'));
				}
				return;
			}
			case FluxerVoiceHostMessageKind.PERMISSION_DENIED: {
				const generation = readGeneration(data);
				this.options.logger.warn('voice.fluxer_voice_native_microphone.denied', {
					portId: this.portId,
					status: readString(data, 'status'),
				});
				if (generation !== null) {
					this.deliver(
						readString(data, 'commandKind') === MediaPumpCommandKind.START_MIC_TEST
							? {kind: MediaPumpEventKind.MIC_TEST_ENDED, generation}
							: {kind: MediaPumpEventKind.LOCAL_MICROPHONE_ENDED, generation},
					);
				}
				return;
			}
			case null:
				this.options.logger.warn('voice.fluxer_voice_native_event.rejected', {portId: this.portId});
				return;
			default:
				this.deliver(data as PumpEvent);
		}
	}

	private deliver(event: PumpEvent): void {
		const sink = this.sink;
		if (sink !== null) {
			sink.event(event);
			return;
		}
		if (this.early.length >= NATIVE_HOST_EARLY_EVENTS_MAX) {
			this.stop(NativeEngineStopCause.EVENT_OVERFLOW, null);
			return;
		}
		this.early.push(event);
	}
}

interface TransferableRelease {
	close?: () => void;
	cancel?: () => Promise<void>;
	abort?: () => Promise<void>;
}

function holdsTransferable(value: unknown, transferred: ReadonlySet<unknown>): boolean {
	if (transferred.has(value)) {
		return true;
	}
	if (typeof value !== 'object' || value === null || Array.isArray(value)) {
		return false;
	}
	return Object.values(value).some((field) => transferred.has(field));
}

function zeroQueuedSecrets(message: unknown): void {
	if (messageKind(message) !== MediaPumpCommandKind.CONNECT) {
		return;
	}
	const request = (message as {request?: unknown}).request;
	if (typeof request !== 'object' || request === null) {
		return;
	}
	const key = (request as {identityPrivateKey?: unknown}).identityPrivateKey;
	if (key instanceof Uint8Array) {
		key.fill(0);
	}
}

const RENDERER_ONLY_COMMAND_FIELDS: ReadonlySet<string> = new Set(['previewInWorker']);

export function nativePumpCommand(command: PumpCommand, transfer: ReadonlyArray<Transferable>): unknown {
	const transferred: ReadonlySet<unknown> = new Set<unknown>(transfer);
	const message: Record<string, unknown> = {};
	for (const [field, value] of Object.entries(command)) {
		if (value !== null && !RENDERER_ONLY_COMMAND_FIELDS.has(field) && !holdsTransferable(value, transferred)) {
			message[field] = nativeFieldValue(value);
		}
	}
	return message;
}

function nativeFieldValue(value: unknown): unknown {
	if (Array.isArray(value)) {
		return value.map(nativeFieldValue);
	}
	if (!isPlainRecord(value)) {
		return value;
	}
	const fields: Record<string, unknown> = {};
	for (const [field, inner] of Object.entries(value)) {
		if (inner !== null) {
			fields[field] = nativeFieldValue(inner);
		}
	}
	return fields;
}

function isPlainRecord(value: unknown): value is Record<string, unknown> {
	if (typeof value !== 'object' || value === null) {
		return false;
	}
	const prototype: unknown = Object.getPrototypeOf(value);
	return prototype === Object.prototype || prototype === null;
}

export interface NativeVideoChannel {
	postMessage(command: NativeVideoCommand, transfer: Array<Transferable>): void;
	addEventListener(type: 'message', listener: (event: {readonly data: NativeVideoEvent}) => void): void;
	addEventListener(type: 'error', listener: (event: {readonly error?: unknown}) => void): void;
	terminate(): void;
}

export function createNativeVideoWorker(): NativeVideoChannel {
	return new Worker(
		new URL(/* webpackChunkName: "fluxer-voice-native-video.worker" */ './nativeVideoWorker.ts', import.meta.url),
		{type: 'module'},
	);
}

export interface NativePumpPortOptions {
	readonly host: Promise<NativeHostConnection>;
	readonly video: NativeVideoChannel;
	readonly logger: VoiceClientLogger;
	readonly previewSurfaces?: NativePreviewSurfaceSource | null;
}

type MessageListener = (event: MediaPumpChannelMessage) => void;
type ErrorListener = (event: MediaPumpChannelError) => void;

const NATIVE_HOST_VIDEO_EVENT_KINDS: ReadonlySet<string> = new Set(Object.values(NativeHostVideoEventKind));

const NATIVE_VIDEO_WORKER_ONLY_COMMAND_KINDS: ReadonlySet<PumpCommand['kind']> = new Set([
	MediaPumpCommandKind.DISPLAY_FRAME,
	MediaPumpCommandKind.DISPLAY_HIDDEN,
]);

function isNativeVideoCommand(command: PumpCommand): command is NativeVideoPumpCommand {
	return NATIVE_VIDEO_PUMP_COMMAND_KINDS.has(command.kind);
}

function transferableBytes(data: Uint8Array): Uint8Array<ArrayBuffer> {
	const buffer = data.buffer;
	if (buffer instanceof ArrayBuffer && data.byteOffset === 0 && data.byteLength === buffer.byteLength) {
		return new Uint8Array(buffer);
	}
	return data.slice();
}

function nativeScreenSend(screen: PumpScreenStats | null): PumpVideoSendStats | null {
	if (screen == null || screen.framesEncoded === undefined) {
		return null;
	}
	return {
		source: VideoTrack.SCREEN,
		framesEncoded: screen.framesEncoded,
		framesDroppedBySender: screen.encoderDrops,
		encodeMicros: (screen.totalEncodeTimeMs ?? 0) * 1000,
	};
}

interface NativeVideoQoe {
	readonly decodeDrops: ReadonlyArray<PumpStreamDecodeDrops>;
	readonly render: ReadonlyArray<PumpVideoRenderStats>;
	readonly send: ReadonlyArray<PumpVideoSendStats>;
}

function withVideoStats(
	event: Extract<PumpEvent, {kind: 'stats'}>,
	video: NativeVideoStats,
	qoe: NativeVideoQoe,
): PumpEvent {
	const host = event.stats.host;
	const screenSend = nativeScreenSend(event.stats.screen);
	const stats: PumpEngineStats = {
		...event.stats,
		decodeDrops: [...event.stats.decodeDrops, ...qoe.decodeDrops],
		videoRender: qoe.render,
		videoSend:
			screenSend === null ? qoe.send : [...qoe.send.filter((send) => send.source !== VideoTrack.SCREEN), screenSend],
		host: {
			...host,
			videoEncodeDrops: host.videoEncodeDrops + video.videoEncodeDrops,
			videoRateDrops: video.videoRateDrops,
			remoteVideoDecodeDrops: host.remoteVideoDecodeDrops + video.remoteVideoDecodeDrops,
			remoteVideoPaintFailures: host.remoteVideoPaintFailures + video.remoteVideoPaintFailures,
			remoteVideoFramePortDrops: host.remoteVideoFramePortDrops + video.remoteVideoFramePortDrops,
			remoteVideoRenderDrops: host.remoteVideoRenderDrops + video.remoteVideoRenderDrops,
			remoteVideoKeyframeRequests: video.remoteVideoKeyframeRequests,
		},
	};
	return {kind: MediaPumpEventKind.STATS, stats};
}

export class NativePumpPort implements MediaPumpChannel {
	private readonly logger: VoiceClientLogger;
	private readonly video: NativeVideoChannel;
	private readonly previewSurfaces: NativePreviewSurfaceSource | null;
	private connection: NativeHostConnection | null = null;
	private readonly queued: Array<unknown> = [];
	private terminated = false;
	private stopped = false;
	private videoState: NativeVideoWorkerState = NativeVideoWorkerState.RUNNING;
	private videoRetireDeadline: ReturnType<typeof globalThis.setTimeout> | null = null;
	private videoStats: NativeVideoStats = emptyNativeVideoStats();
	private videoDecodeDrops: ReadonlyArray<PumpStreamDecodeDrops> = [];
	private videoRender: ReadonlyArray<PumpVideoRenderStats> = [];
	private videoSend: ReadonlyArray<PumpVideoSendStats> = [];
	private unsentVideoUnits = 0;
	private readonly messageListeners = new Set<MessageListener>();
	private readonly errorListeners = new Set<ErrorListener>();

	constructor(options: NativePumpPortOptions) {
		this.logger = options.logger;
		this.video = options.video;
		this.previewSurfaces = options.previewSurfaces ?? null;
		this.video.addEventListener('message', (event) => this.onVideoEvent(event.data));
		this.video.addEventListener('error', (event) => this.onVideoError(event.error));
		options.host.then(
			(connection) => this.onConnection(connection),
			() => this.onStopped({cause: NativeEngineStopCause.HOST_UNAVAILABLE, detail: null}),
		);
	}

	get running(): boolean {
		return !this.terminated && !this.stopped;
	}

	postMessage(command: PumpCommand, transfer: Array<Transferable>): void {
		if (this.terminated || this.stopped) {
			this.releaseTransferables(transfer);
			return;
		}
		if (NATIVE_VIDEO_WORKER_ONLY_COMMAND_KINDS.has(command.kind)) {
			this.video.postMessage(command as NativeVideoPumpCommand, transfer);
			return;
		}
		const message = nativePumpCommand(command, transfer);
		if (command.kind === MediaPumpCommandKind.SET_SCREEN_PREVIEW_SURFACES && this.previewSurfaces === null) {
			return;
		}
		if (command.kind === MediaPumpCommandKind.PUSH_SCREEN_AUDIO_PCM) {
			this.connection?.post(message);
			return;
		}
		const toVideo = isNativeVideoCommand(command);
		if (!toVideo) {
			this.releaseTransferables(transfer);
		}
		this.postHost(message);
		if (this.stopped) {
			if (toVideo) {
				this.releaseTransferables(transfer);
			}
			return;
		}
		if (command.kind === MediaPumpCommandKind.DESTROY) {
			this.destroyVideo();
		} else if (toVideo) {
			this.video.postMessage(command, transfer);
		}
		if (command.kind === MediaPumpCommandKind.START_SCREEN_NATIVE) {
			this.video.postMessage({kind: MediaPumpCommandKind.UNPUBLISH_VIDEO, source: VideoTrack.SCREEN}, []);
		}
		if (command.kind === MediaPumpCommandKind.CONNECT) {
			this.video.postMessage({kind: NativeVideoControlKind.SET_LOCAL_GRANTS, grants: command.request.localGrants}, []);
		}
	}

	private postHost(message: unknown): void {
		const connection = this.connection;
		if (connection !== null) {
			connection.post(message);
			return;
		}
		if (this.queued.length >= NATIVE_PUMP_QUEUED_COMMANDS_MAX) {
			this.onStopped({cause: NativeEngineStopCause.COMMAND_OVERFLOW, detail: null});
			return;
		}
		this.queued.push(structuredClone(message));
	}

	addEventListener(type: 'message', listener: MessageListener): void;
	addEventListener(type: 'error', listener: ErrorListener): void;
	addEventListener(type: 'message' | 'error', listener: MessageListener | ErrorListener): void {
		if (type === 'message') {
			this.messageListeners.add(listener as MessageListener);
		} else {
			this.errorListeners.add(listener as ErrorListener);
		}
	}

	removeEventListener(type: 'message', listener: MessageListener): void;
	removeEventListener(type: 'error', listener: ErrorListener): void;
	removeEventListener(type: 'message' | 'error', listener: MessageListener | ErrorListener): void {
		if (type === 'message') {
			this.messageListeners.delete(listener as MessageListener);
		} else {
			this.errorListeners.delete(listener as ErrorListener);
		}
	}

	terminate(): void {
		if (this.terminated) {
			return;
		}
		this.terminated = true;
		this.dropQueued();
		this.messageListeners.clear();
		this.errorListeners.clear();
		this.retireVideo();
		this.clearPreviewSurfaces();
		this.connection?.close();
	}

	private destroyVideo(): void {
		if (this.videoState !== NativeVideoWorkerState.RUNNING) {
			return;
		}
		this.videoState = NativeVideoWorkerState.DESTROYING;
		this.video.postMessage({kind: MediaPumpCommandKind.DESTROY}, []);
	}

	private retireVideo(): void {
		this.destroyVideo();
		if (this.videoState === NativeVideoWorkerState.DESTROYED) {
			this.terminateVideo();
			return;
		}
		this.videoRetireDeadline = globalThis.setTimeout(() => this.terminateVideo(), NATIVE_VIDEO_RETIRE_MAX_MS);
	}

	private onVideoDestroyed(): void {
		if (this.videoState !== NativeVideoWorkerState.DESTROYING) {
			return;
		}
		this.videoState = NativeVideoWorkerState.DESTROYED;
		if (this.terminated) {
			this.terminateVideo();
		}
	}

	private terminateVideo(): void {
		if (this.videoState === NativeVideoWorkerState.TERMINATED) {
			return;
		}
		this.videoState = NativeVideoWorkerState.TERMINATED;
		if (this.videoRetireDeadline !== null) {
			globalThis.clearTimeout(this.videoRetireDeadline);
			this.videoRetireDeadline = null;
		}
		this.video.terminate();
	}

	private onConnection(connection: NativeHostConnection): void {
		if (this.terminated) {
			connection.close();
			return;
		}
		this.connection = connection;
		connection.attach({
			event: (event) => this.onHostEvent(event),
			stopped: (stop) => this.onStopped(stop),
		});
		const queued = this.queued.splice(0);
		for (const message of queued) {
			try {
				connection.post(message);
			} finally {
				zeroQueuedSecrets(message);
			}
		}
	}

	private clearPreviewSurfaces(): void {
		const connection = this.connection;
		if (connection !== null) {
			this.previewSurfaces?.clear(connection.portId);
		}
	}

	private dropQueued(): void {
		for (const message of this.queued.splice(0)) {
			zeroQueuedSecrets(message);
		}
	}

	private onStopped(stop: NativeHostStop): void {
		if (this.terminated || this.stopped) {
			return;
		}
		this.stopped = true;
		this.dropQueued();
		this.clearPreviewSurfaces();
		this.destroyVideo();
		this.dispatch({
			kind: MediaPumpEventKind.ENGINE_STOPPED,
			cause: stop.detail === null ? stop.cause : `${stop.cause}:${stop.detail}`,
		});
	}

	private onHostEvent(event: PumpEvent): void {
		const kind: string = event.kind;
		if (kind === NativeHostPreviewEventKind.SURFACE) {
			this.presentPreviewSurface(event);
			return;
		}
		if (kind === NativeHostPreviewEventKind.RETIRED) {
			const slot = (event as unknown as {slot?: unknown}).slot;
			const connection = this.connection;
			if (typeof slot === 'number' && connection !== null) {
				this.previewSurfaces?.retire(connection.portId, slot);
			}
			return;
		}
		if (NATIVE_HOST_VIDEO_EVENT_KINDS.has(kind)) {
			const video = event as unknown as NativeHostVideoEvent;
			if (video.kind === NativeHostVideoEventKind.REMOTE_VIDEO_ACCESS_UNIT) {
				const data = transferableBytes(video.data);
				this.video.postMessage({...video, data}, [data.buffer]);
			} else {
				this.video.postMessage(video, []);
			}
			return;
		}
		if (event.kind === MediaPumpEventKind.REMOTE_VIDEO_SINKS) {
			this.video.postMessage(event, []);
		}
		if (
			event.kind === MediaPumpEventKind.REMOTE_VIDEO_REFUSED ||
			event.kind === MediaPumpEventKind.REMOTE_VIDEO_RESTORED
		) {
			this.video.postMessage(
				{
					kind:
						event.kind === MediaPumpEventKind.REMOTE_VIDEO_REFUSED
							? NativeVideoGateKind.REMOTE_VIDEO_REFUSED
							: NativeVideoGateKind.REMOTE_VIDEO_RESTORED,
					key: event.key,
					track: event.track,
				},
				[],
			);
		}
		if (event.kind === MediaPumpEventKind.STATS) {
			const stats = {...this.videoStats, videoEncodeDrops: this.videoStats.videoEncodeDrops + this.unsentVideoUnits};
			const inbound = event.stats.streams.filter(
				(stream) => stream.source === VideoTrack.CAMERA || stream.source === VideoTrack.SCREEN,
			);
			this.video.postMessage({kind: NativeVideoControlKind.COLLECT_STATS, inbound}, []);
			this.dispatch(
				withVideoStats(event, stats, {
					decodeDrops: this.videoDecodeDrops,
					render: this.videoRender,
					send: this.videoSend,
				}),
			);
			return;
		}
		this.dispatch(event);
	}

	private presentPreviewSurface(event: unknown): void {
		const surface = readPreviewSurface(event);
		if (surface === null) {
			return;
		}
		const source = this.previewSurfaces;
		const connection = this.connection;
		const acknowledge = (): void => {
			if (!this.terminated && !this.stopped) {
				this.postHost({kind: MediaPumpCommandKind.ACK_SCREEN_PREVIEW_SURFACE, seq: surface.seq});
			}
		};
		if (source === null || connection === null) {
			acknowledge();
			return;
		}
		void source.frame(connection.portId, surface.slot, surface.timestampUs).then((frame) => {
			if (frame === null || this.terminated || this.stopped || this.messageListeners.size === 0) {
				frame?.close();
				acknowledge();
				return;
			}
			this.dispatch({
				kind: MediaPumpEventKind.SCREEN_PREVIEW_SURFACE_FRAME,
				generation: surface.generation,
				seq: surface.seq,
				frame,
			});
		});
	}

	private onVideoEvent(event: NativeVideoEvent): void {
		if (event.kind === NativeVideoEventKind.PUMP && event.event.kind === MediaPumpEventKind.DESTROYED) {
			this.onVideoDestroyed();
			return;
		}
		if (this.terminated) {
			if (
				event.kind === NativeVideoEventKind.PUMP &&
				event.event.kind === MediaPumpEventKind.LOCAL_VIDEO_PREVIEW_READY
			) {
				event.event.track?.stop();
			}
			return;
		}
		switch (event.kind) {
			case NativeVideoEventKind.HOST:
				this.postVideoToHost(event.message);
				return;
			case NativeVideoEventKind.PUMP:
				this.dispatch(event.event);
				return;
			case NativeVideoEventKind.STATS:
				this.videoStats = event.stats;
				this.videoDecodeDrops = event.decodeDrops;
				this.videoRender = event.videoRender;
				this.videoSend = event.videoSend;
				return;
		}
	}

	private postVideoToHost(message: NativeHostVideoCommand): void {
		if (this.stopped) {
			return;
		}
		const connection = this.connection;
		if (message.kind === FLUXER_VOICE_PUSH_ENCODED_VIDEO_KIND && connection === null) {
			this.unsentVideoUnits += 1;
			return;
		}
		this.postHost(message);
	}

	private onVideoError(error: unknown): void {
		if (this.terminated) {
			this.terminateVideo();
			return;
		}
		this.logger.warn('voice.fluxer_voice_native_video_worker.failed', {error});
		for (const listener of Array.from(this.errorListeners)) {
			listener({error});
		}
	}

	private dispatch(event: PumpEvent): void {
		for (const listener of Array.from(this.messageListeners)) {
			listener({data: event});
		}
	}

	private releaseTransferables(transfer: ReadonlyArray<Transferable>): void {
		for (const value of transfer) {
			const release = value as TransferableRelease;
			const settle = typeof release.cancel === 'function' ? release.cancel : release.abort;
			if (typeof settle === 'function') {
				settle.call(release).catch((error: unknown) => {
					this.logger.warn('voice.fluxer_voice_native_transfer_release.failed', {error});
				});
			} else if (typeof release.close === 'function') {
				release.close();
			}
		}
	}
}
