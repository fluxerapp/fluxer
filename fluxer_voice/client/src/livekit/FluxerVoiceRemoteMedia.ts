// SPDX-License-Identifier: AGPL-3.0-or-later

import {throwCollectedFailures} from '../internal/AggregateOperations';
import type {MediaEngineVideoSource} from '../internal/MediaBridgeProtocolTypes';
import {audioClockOffsetSeconds} from '../media/AudioClockOrigin';
import type {AudioSource} from '../media/core/ClientCoreBinding';
import type {RemoteAudioPlayoutAttachment, RemoteSpeakingEdge} from '../media/FluxerVoiceMediaPump';
import {
	type PumpReferenceClock,
	type PumpRemoteAudioMix,
	RemoteVideoFrameMessageKind,
	type RemoteVideoSurface,
	RemoteVideoSurfaceKind,
} from '../media/MediaPumpProtocol';
import {createReferenceTapNode, releaseReferenceTapNode} from '../media/ReferenceTapWorklet';
import {registerRemoteVideoFirstPaint} from '../media/RemoteVideoFirstPaint';
import {attachTrackCaptureDelivery} from '../media/TrackCaptureWorklet';
import type {VoicePlayoutSpeakingEdge} from '../media/VoicePlayoutProtocol';
import {createVoicePlayoutNode, type VoicePlayoutHandle} from '../media/VoicePlayoutWorklet';
import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';

const REMOTE_AUDIO_VOLUME_MAX = 8;
const REMOTE_AUDIO_STREAM_ID_MAX = 0xffff_ffff;
const PLAYOUT_RESTARTS_MAX = 3;
const PLAYOUT_STABLE_MS = 10_000;

export interface FluxerVoiceRemoteMediaPump {
	readonly native: boolean;
	attachPlayoutPort(port: MessagePort): void;
	detachPlayoutPort(): void;
	attachRemoteAudioPlayout(attachment: RemoteAudioPlayoutAttachment): void;
	detachRemoteAudioPlayout(key: ParticipantKey, source: AudioSource): void;
	setRemoteAudioMix(key: ParticipantKey, source: AudioSource, mix: PumpRemoteAudioMix): void;
	attachRemoteVideoSurface(key: ParticipantKey, source: MediaEngineVideoSource, surface: RemoteVideoSurface): number;
	detachRemoteVideoSurface(surfaceId: number): void;
	onRemoteVideoSurfacePainted(listener: (surfaceId: number) => void): () => void;
	attachReferencePort(port: MessagePort, clock: PumpReferenceClock): void;
	setReferenceClock(clock: PumpReferenceClock): void;
	detachReferencePort(): void;
}

export interface FluxerVoiceRemoteMediaOptions {
	readonly pump: FluxerVoiceRemoteMediaPump;
	readonly logger: VoiceClientLogger;
	readonly videoSurfaceKind: RemoteVideoSurfaceKind;
	readonly loadPlayoutModule: () => Promise<WebAssembly.Module>;
	readonly now?: () => number;
}

export type FluxerVoiceRemoteSpeakingListener = (edges: ReadonlyArray<RemoteSpeakingEdge>) => void;

export interface FluxerVoiceRemoteAudio {
	readonly track: MediaStreamTrack;
	setPan(value: number): void;
	setGain(value: number): void;
	setVolume(volume: number, muted: boolean): void;
	dispose(): void;
}

export interface FluxerVoiceRemoteVideo {
	readonly track: MediaStreamTrack;
	dispose(): void;
}

export class FluxerVoiceRemoteAudioSupersededError extends Error {
	constructor(readonly source: AudioSource) {
		super(`Fluxer voice remote ${source} playout was superseded before it attached`);
		this.name = 'FluxerVoiceRemoteAudioSupersededError';
	}
}

export function remoteVideoSurfaceKindForUserAgent(userAgent: string): RemoteVideoSurfaceKind {
	return /\bGecko\/\d/.test(userAgent) ? RemoteVideoSurfaceKind.FRAME_PORT : RemoteVideoSurfaceKind.CANVAS;
}

export function clampPan(value: number): number {
	if (Number.isNaN(value)) {
		return 0;
	}
	return Math.min(1, Math.max(-1, value));
}

export function clampGain(value: number): number {
	if (Number.isNaN(value)) {
		return 1;
	}
	return Math.min(1, Math.max(0, value));
}

export function clampVolume(value: number): number {
	if (!Number.isFinite(value)) {
		return 1;
	}
	return Math.min(REMOTE_AUDIO_VOLUME_MAX, Math.max(0, value));
}

function remoteAudioId(key: ParticipantKey, source: AudioSource): string {
	return `${key.userId}:${key.sessionId}:${source}`;
}

export class FluxerVoiceRemotePlayoutFailedError extends Error {
	constructor() {
		super('Fluxer voice playout failed too often on this audio context');
		this.name = 'FluxerVoiceRemotePlayoutFailedError';
	}
}

class FluxerVoicePlayoutSupersededError extends Error {
	constructor() {
		super('Fluxer voice playout was replaced before it attached');
		this.name = 'FluxerVoicePlayoutSupersededError';
	}
}

function firstTrack(tracks: ReadonlyArray<MediaStreamTrack>, kind: string): MediaStreamTrack {
	const track = tracks[0];
	if (track == null) {
		throw new Error(`Remote ${kind} capture produced no track`);
	}
	return track;
}

function runAll(operations: ReadonlyArray<() => void>, message: string): void {
	const failures: Array<unknown> = [];
	for (const operation of operations) {
		try {
			operation();
		} catch (error) {
			failures.push(error);
		}
	}
	throwCollectedFailures({failures, message});
}

function isVideoFrameMessage(data: unknown): data is {readonly frame: VideoFrame} {
	if (data == null || typeof data !== 'object') {
		return false;
	}
	const message = data as {readonly type?: unknown; readonly frame?: unknown};
	return message.type === RemoteVideoFrameMessageKind.FRAME && message.frame != null;
}

interface RemoteAudioSlot {
	pending: number;
	attached: number;
	live: boolean;
}

interface RemoteAudioStreamRef {
	readonly key: ParticipantKey;
	readonly source: AudioSource;
}

interface PlayoutAttachment {
	readonly context: AudioContext;
	readonly onStateChange: () => void;
	handle: Promise<VoicePlayoutHandle | null>;
}

interface PlayoutFailures {
	readonly context: AudioContext;
	readonly count: number;
	readonly at: number;
}

interface ReferenceTapAttachment {
	readonly context: AudioContext;
	readonly afterNode: AudioNode;
	readonly node: AudioWorkletNode;
	readonly onStateChange: () => void;
}

function finiteLatency(value: number | undefined): number {
	return value != null && Number.isFinite(value) && value > 0 ? value : 0;
}

export function referenceClockOf(context: AudioContext): PumpReferenceClock {
	return {
		outputLatencySeconds: finiteLatency(context.baseLatency) + finiteLatency(context.outputLatency),
		clockOffsetSeconds: audioClockOffsetSeconds(context),
	};
}

export class FluxerVoiceRemoteMedia {
	private readonly audioSlots = new Map<string, RemoteAudioSlot>();
	private readonly audioStreams = new Map<number, RemoteAudioStreamRef>();
	private readonly speakingListeners = new Set<FluxerVoiceRemoteSpeakingListener>();
	private readonly mixes = new Set<() => void>();
	private playoutHeld = false;
	private playout: PlayoutAttachment | null = null;
	private playoutFailures: PlayoutFailures | null = null;
	private nextStream = 0;
	private audioRequest = 0;
	private tap: ReferenceTapAttachment | null = null;
	private tapRequest = 0;
	private disposed = false;

	constructor(private readonly options: FluxerVoiceRemoteMediaOptions) {}

	async attachReferenceTap(context: AudioContext, afterNode: AudioNode): Promise<void> {
		if (this.disposed) {
			return;
		}
		this.detachReferenceTap();
		this.tapRequest += 1;
		const request = this.tapRequest;
		const node = await createReferenceTapNode(context);
		if (this.disposed || request !== this.tapRequest) {
			releaseReferenceTapNode(node);
			return;
		}
		const {pump} = this.options;
		let connected = false;
		try {
			afterNode.connect(node);
			connected = true;
			pump.attachReferencePort(attachTrackCaptureDelivery({port: node.port}), referenceClockOf(context));
		} catch (error) {
			runAll(
				[() => (connected ? afterNode.disconnect(node) : undefined), () => releaseReferenceTapNode(node)],
				'Reference tap attach rollback failed',
			);
			throw error;
		}
		const onStateChange = (): void => {
			if (context.state === 'running') {
				pump.setReferenceClock(referenceClockOf(context));
			}
		};
		context.addEventListener('statechange', onStateChange);
		this.tap = {context, afterNode, node, onStateChange};
	}

	detachReferenceTap(): void {
		const tap = this.tap;
		if (tap == null) {
			return;
		}
		this.tap = null;
		runAll(
			[
				() => tap.context.removeEventListener('statechange', tap.onStateChange),
				() => tap.afterNode.disconnect(tap.node),
				() => releaseReferenceTapNode(tap.node),
				() => this.options.pump.detachReferencePort(),
			],
			'Reference tap detach failed',
		);
	}

	dispose(): void {
		this.disposed = true;
		this.tapRequest += 1;
		this.speakingListeners.clear();
		runAll([() => this.detachReferenceTap(), () => this.releasePlayout()], 'Remote media dispose failed');
	}

	onRemoteSpeaking(listener: FluxerVoiceRemoteSpeakingListener): () => void {
		this.speakingListeners.add(listener);
		return () => this.speakingListeners.delete(listener);
	}

	setPlayoutHeld(held: boolean): void {
		if (this.playoutHeld === held) {
			return;
		}
		this.playoutHeld = held;
		for (const sync of this.mixes) {
			sync();
		}
	}

	private deliverSpeakingEdges(edges: ReadonlyArray<VoicePlayoutSpeakingEdge>): void {
		const delivered: Array<RemoteSpeakingEdge> = [];
		for (const edge of edges) {
			const stream = this.audioStreams.get(edge.stream);
			if (stream !== undefined) {
				delivered.push({key: stream.key, source: stream.source, speaking: edge.speaking});
			}
		}
		if (delivered.length === 0) {
			return;
		}
		for (const listener of this.speakingListeners) {
			listener(delivered);
		}
	}

	private syncPlayoutClock(context: AudioContext): void {
		if (this.tap === null || this.tap.context === context) {
			this.options.pump.setReferenceClock(referenceClockOf(context));
		}
	}

	private ensurePlayout(context: AudioContext): Promise<VoicePlayoutHandle | null> {
		const current = this.playout;
		if (current !== null && current.context === context) {
			return current.handle;
		}
		const failures = this.playoutFailures;
		if (failures !== null && failures.context === context && failures.count > PLAYOUT_RESTARTS_MAX) {
			return Promise.reject(new FluxerVoiceRemotePlayoutFailedError());
		}
		if (failures !== null && failures.context !== context) {
			this.playoutFailures = null;
		}
		this.releasePlayout();
		const {pump, loadPlayoutModule} = this.options;
		const attachment: PlayoutAttachment = {
			context,
			onStateChange: () => {
				if (context.state === 'running' && this.playout === attachment) {
					this.syncPlayoutClock(context);
				}
			},
			handle: Promise.resolve(null),
		};
		this.playout = attachment;
		context.addEventListener('statechange', attachment.onStateChange);
		const handle = (async () => {
			const module = await loadPlayoutModule();
			const created = await createVoicePlayoutNode({
				context,
				module,
				onSpeakingEdges: (edges) => this.deliverSpeakingEdges(edges),
				onProcessorError: (error) => this.restartPlayout(attachment, error),
			});
			if (this.disposed || this.playout !== attachment) {
				created.dispose();
				throw new FluxerVoicePlayoutSupersededError();
			}
			try {
				created.node.connect(context.destination);
				pump.attachPlayoutPort(created.replaceDeliveryPort());
				this.syncPlayoutClock(context);
			} catch (error) {
				runAll([() => created.dispose()], 'Voice playout attach rollback failed');
				throw error;
			}
			return created;
		})();
		attachment.handle = handle;
		handle.catch(() => {
			if (this.playout === attachment) {
				this.playout = null;
				context.removeEventListener('statechange', attachment.onStateChange);
			}
		});
		return handle;
	}

	private restartPlayout(attachment: PlayoutAttachment, error: Error): void {
		if (this.disposed || this.playout !== attachment) {
			return;
		}
		const {logger} = this.options;
		const {context} = attachment;
		const at = this.options.now?.() ?? performance.now();
		const prior = this.playoutFailures;
		const count =
			prior !== null && prior.context === context && at - prior.at < PLAYOUT_STABLE_MS ? prior.count + 1 : 1;
		this.playoutFailures = {context, count, at};
		this.releasePlayout();
		if (count > PLAYOUT_RESTARTS_MAX) {
			logger.error('voice.fluxer_voice_remote_playout.exhausted', {error, failures: count});
			return;
		}
		logger.warn('voice.fluxer_voice_remote_playout.restarted', {error, failures: count});
		this.ensurePlayout(context).catch((restartError: unknown) => {
			if (!(restartError instanceof FluxerVoicePlayoutSupersededError)) {
				logger.warn('voice.fluxer_voice_remote_playout.restart_failed', {error: restartError});
			}
		});
	}

	private releasePlayout(): void {
		const attachment = this.playout;
		if (attachment === null) {
			return;
		}
		this.playout = null;
		attachment.context.removeEventListener('statechange', attachment.onStateChange);
		this.options.pump.detachPlayoutPort();
		this.deliverSpeakingEdges([...this.audioStreams.keys()].map((stream) => ({stream, speaking: false})));
		attachment.handle.then(
			(handle) => handle?.dispose(),
			() => {},
		);
	}

	private allocateStream(key: ParticipantKey, source: AudioSource): number {
		for (;;) {
			this.nextStream = this.nextStream >= REMOTE_AUDIO_STREAM_ID_MAX ? 1 : this.nextStream + 1;
			if (!this.audioStreams.has(this.nextStream)) {
				this.audioStreams.set(this.nextStream, {key, source});
				return this.nextStream;
			}
		}
	}

	async createRemoteAudioNode(
		key: ParticipantKey,
		source: AudioSource,
		context: AudioContext,
	): Promise<FluxerVoiceRemoteAudio> {
		const {pump} = this.options;
		const id = remoteAudioId(key, source);
		this.audioRequest += 1;
		const request = this.audioRequest;
		const slot = this.audioSlot(id);
		slot.pending += 1;
		try {
			if (!pump.native) {
				await this.ensurePlayout(context);
			}
		} catch (error) {
			slot.pending -= 1;
			this.releaseAudioSlot(id, slot);
			throw error instanceof FluxerVoicePlayoutSupersededError
				? new FluxerVoiceRemoteAudioSupersededError(source)
				: error;
		}
		slot.pending -= 1;
		if (slot.attached > request || this.disposed) {
			this.releaseAudioSlot(id, slot);
			throw new FluxerVoiceRemoteAudioSupersededError(source);
		}
		const destination = context.createMediaStreamDestination();
		let stream = 0;
		let track: MediaStreamTrack | null = null;
		const teardown = (): void =>
			runAll(
				[
					() => (stream !== 0 ? this.audioStreams.delete(stream) : undefined),
					() => destination.disconnect(),
					() => track?.stop(),
				],
				'Remote audio node teardown failed',
			);
		try {
			track = firstTrack(destination.stream.getAudioTracks(), 'audio');
			stream = this.allocateStream(key, source);
			pump.attachRemoteAudioPlayout({key, source, stream});
		} catch (error) {
			this.releaseAudioSlot(id, slot);
			teardown();
			throw error;
		}
		slot.attached = request;
		slot.live = true;
		const ownTrack = track;
		let disposed = false;
		const mix = {gain: 1, volume: 1, muted: false, pan: 0};
		const syncMix = (): void => {
			pump.setRemoteAudioMix(key, source, {
				volume: mix.gain * mix.volume,
				muted: mix.muted || this.playoutHeld,
				pan: mix.pan,
			});
		};
		this.mixes.add(syncMix);
		if (this.playoutHeld) {
			syncMix();
		}
		return {
			track: ownTrack,
			setPan: (value) => {
				if (!disposed) {
					mix.pan = clampPan(value);
					syncMix();
				}
			},
			setGain: (value) => {
				if (!disposed) {
					mix.gain = clampGain(value);
					syncMix();
				}
			},
			setVolume: (volume, muted) => {
				if (!disposed) {
					mix.volume = clampVolume(volume);
					mix.muted = muted;
					syncMix();
				}
			},
			dispose: () => {
				if (disposed) {
					return;
				}
				disposed = true;
				this.mixes.delete(syncMix);
				const current = slot.live && slot.attached === request;
				if (current) {
					slot.live = false;
					this.releaseAudioSlot(id, slot);
				}
				runAll(
					[() => (current ? pump.detachRemoteAudioPlayout(key, source) : undefined), () => teardown()],
					'Remote audio node dispose failed',
				);
			},
		};
	}

	private audioSlot(id: string): RemoteAudioSlot {
		const existing = this.audioSlots.get(id);
		if (existing != null) {
			return existing;
		}
		const slot: RemoteAudioSlot = {pending: 0, attached: 0, live: false};
		this.audioSlots.set(id, slot);
		return slot;
	}

	private releaseAudioSlot(id: string, slot: RemoteAudioSlot): void {
		if (slot.pending === 0 && !slot.live && this.audioSlots.get(id) === slot) {
			this.audioSlots.delete(id);
		}
	}

	attachRemoteVideoCanvas(
		key: ParticipantKey,
		source: MediaEngineVideoSource,
		ownerDocument: Document = document,
	): FluxerVoiceRemoteVideo {
		if (this.options.videoSurfaceKind === RemoteVideoSurfaceKind.FRAME_PORT) {
			return this.attachFramePortCanvas(key, source, ownerDocument);
		}
		const canvas = ownerDocument.createElement('canvas');
		const track = firstTrack(canvas.captureStream().getVideoTracks(), 'video');
		const painted = this.watchFirstPaint(track);
		let surfaceId: number;
		try {
			surfaceId = this.options.pump.attachRemoteVideoSurface(key, source, {
				kind: RemoteVideoSurfaceKind.CANVAS,
				canvas: canvas.transferControlToOffscreen(),
			});
		} catch (error) {
			painted.release();
			track.stop();
			throw error;
		}
		painted.bind(surfaceId);
		return this.remoteVideo(track, surfaceId, [() => painted.release()]);
	}

	private attachFramePortCanvas(
		key: ParticipantKey,
		source: MediaEngineVideoSource,
		ownerDocument: Document,
	): FluxerVoiceRemoteVideo {
		const canvas = ownerDocument.createElement('canvas');
		const context = canvas.getContext('2d');
		if (context == null) {
			throw new Error('Remote video canvas has no 2D context');
		}
		const track = firstTrack(canvas.captureStream().getVideoTracks(), 'video');
		const painted = registerRemoteVideoFirstPaint(track);
		const channel = new MessageChannel();
		const port = channel.port1;
		port.onmessage = (event: MessageEvent<unknown>) => {
			if (!isVideoFrameMessage(event.data)) {
				return;
			}
			const frame = event.data.frame;
			try {
				if (canvas.width !== frame.displayWidth || canvas.height !== frame.displayHeight) {
					canvas.width = frame.displayWidth;
					canvas.height = frame.displayHeight;
				}
				context.drawImage(frame, 0, 0, frame.displayWidth, frame.displayHeight);
				painted.markPainted();
			} catch (error) {
				this.options.logger.warn('voice.fluxer_voice_remote_video_draw.failed', {error, source});
			} finally {
				frame.close();
				port.postMessage({type: RemoteVideoFrameMessageKind.FRAME_RELEASED});
			}
		};
		let surfaceId: number;
		try {
			surfaceId = this.options.pump.attachRemoteVideoSurface(key, source, {
				kind: RemoteVideoSurfaceKind.FRAME_PORT,
				port: channel.port2,
			});
		} catch (error) {
			port.onmessage = null;
			port.close();
			painted.release();
			track.stop();
			throw error;
		}
		return this.remoteVideo(track, surfaceId, [
			() => {
				port.onmessage = null;
			},
			() => port.close(),
			() => painted.release(),
		]);
	}

	private watchFirstPaint(track: MediaStreamTrack): {bind(surfaceId: number): void; release(): void} {
		const painted = registerRemoteVideoFirstPaint(track);
		let unsubscribe: (() => void) | null = null;
		const stop = (): void => {
			unsubscribe?.();
			unsubscribe = null;
		};
		return {
			bind: (surfaceId) => {
				unsubscribe = this.options.pump.onRemoteVideoSurfacePainted((paintedSurfaceId) => {
					if (paintedSurfaceId !== surfaceId) {
						return;
					}
					stop();
					painted.markPainted();
				});
			},
			release: () => {
				stop();
				painted.release();
			},
		};
	}

	private remoteVideo(
		track: MediaStreamTrack,
		surfaceId: number,
		release: ReadonlyArray<() => void>,
	): FluxerVoiceRemoteVideo {
		let disposed = false;
		return {
			track,
			dispose: () => {
				if (disposed) {
					return;
				}
				disposed = true;
				runAll(
					[() => this.options.pump.detachRemoteVideoSurface(surfaceId), ...release, () => track.stop()],
					'Remote video dispose failed',
				);
			},
		};
	}
}
