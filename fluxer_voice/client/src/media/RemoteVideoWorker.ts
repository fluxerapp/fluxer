// SPDX-License-Identifier: AGPL-3.0-or-later

import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import type {MediaEngineVideoSource} from '../internal/MediaBridgeProtocolTypes';
import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import {type DecodeTiming, type Micros, type SsrcAssignment, VideoTrack} from './core/ClientCoreBinding';
import {type AnimationFrameScheduler, MainThreadDisplayFrames} from './DisplayFrameClock';
import {
	MediaPumpEventKind,
	type PumpEvent,
	type PumpRemoteVideoSink,
	type PumpStreamDecodeDrops,
	type PumpStreamStats,
	type PumpVideoRenderStats,
	type RemoteVideoSurface,
	RemoteVideoSurfaceKind,
} from './MediaPumpProtocol';
import type {TimeoutScheduler} from './PromiseTimeout';
import {
	closeRemoteVideoSurface,
	type RemoteVideoDecoderFactory,
	RemoteVideoDecoding,
	type RemoteVideoDecodingStats,
	type RemoteVideoPlayoutDelay,
	type RemoteVideoUnit,
} from './RemoteVideoDecoding';
import {participantKeyId} from './VideoCodecSupport';

export const REMOTE_VIDEO_STATS_PENDING_MAX = 2;
const REMOTE_VIDEO_STATS_REQUEST_MAX = 0x7fff_ffff;

export const RemoteVideoRequestKind = Object.freeze({
	DECODE: 'decode',
	RENDER_VERDICT: 'renderVerdict',
	SET_SINKS: 'setSinks',
	SET_GRANTED: 'setGranted',
	SET_PARTICIPANT_SSRCS: 'setParticipantSsrcs',
	RELEASE_PARTICIPANT: 'releaseParticipant',
	SET_MINIMUM_DELAY: 'setMinimumDelay',
	ATTACH_SURFACE: 'attachSurface',
	DETACH_SURFACE: 'detachSurface',
	DISPLAY_FRAME: 'displayFrame',
	SET_DISPLAY_HIDDEN: 'setDisplayHidden',
	STATS: 'stats',
	CLOSE_STREAMS: 'closeStreams',
	CLEAR: 'clear',
} as const);

export type RemoteVideoRequest =
	| {readonly kind: typeof RemoteVideoRequestKind.DECODE; readonly unit: RemoteVideoUnit}
	| {readonly kind: typeof RemoteVideoRequestKind.RENDER_VERDICT; readonly request: number; readonly render: boolean}
	| {readonly kind: typeof RemoteVideoRequestKind.SET_SINKS; readonly sinks: ReadonlyArray<PumpRemoteVideoSink>}
	| {
			readonly kind: typeof RemoteVideoRequestKind.SET_GRANTED;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly granted: boolean;
	  }
	| {
			readonly kind: typeof RemoteVideoRequestKind.SET_PARTICIPANT_SSRCS;
			readonly key: ParticipantKey;
			readonly ssrcs: ReadonlyArray<SsrcAssignment>;
	  }
	| {readonly kind: typeof RemoteVideoRequestKind.RELEASE_PARTICIPANT; readonly key: ParticipantKey}
	| {
			readonly kind: typeof RemoteVideoRequestKind.SET_MINIMUM_DELAY;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly delay: Micros;
	  }
	| {
			readonly kind: typeof RemoteVideoRequestKind.ATTACH_SURFACE;
			readonly surfaceId: number;
			readonly key: ParticipantKey;
			readonly source: MediaEngineVideoSource;
			readonly surface: RemoteVideoSurface;
	  }
	| {readonly kind: typeof RemoteVideoRequestKind.DETACH_SURFACE; readonly surfaceId: number}
	| {readonly kind: typeof RemoteVideoRequestKind.DISPLAY_FRAME; readonly atEpochUs: Micros}
	| {readonly kind: typeof RemoteVideoRequestKind.SET_DISPLAY_HIDDEN; readonly hidden: boolean}
	| {
			readonly kind: typeof RemoteVideoRequestKind.STATS;
			readonly id: number;
			readonly inbound: ReadonlyArray<PumpStreamStats>;
	  }
	| {readonly kind: typeof RemoteVideoRequestKind.CLOSE_STREAMS}
	| {readonly kind: typeof RemoteVideoRequestKind.CLEAR};

export const RemoteVideoReplyKind = Object.freeze({
	EVENT: 'event',
	KEYFRAME_REQUEST: 'keyframeRequest',
	DECODED: 'decoded',
	DROPPED: 'dropped',
	STATS: 'stats',
} as const);

export interface RemoteVideoStatsSnapshot {
	readonly decodeDrops: ReadonlyArray<PumpStreamDecodeDrops>;
	readonly videoRender: ReadonlyArray<PumpVideoRenderStats>;
	readonly playoutDelays: ReadonlyArray<RemoteVideoPlayoutDelay>;
	readonly counters: Readonly<RemoteVideoDecodingStats>;
}

export type RemoteVideoReply =
	| {readonly kind: typeof RemoteVideoReplyKind.EVENT; readonly event: PumpEvent}
	| {
			readonly kind: typeof RemoteVideoReplyKind.KEYFRAME_REQUEST;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
	  }
	| {
			readonly kind: typeof RemoteVideoReplyKind.DECODED;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly width: number;
			readonly height: number;
			readonly timing: DecodeTiming;
			readonly verdictRequest: number | null;
	  }
	| {
			readonly kind: typeof RemoteVideoReplyKind.DROPPED;
			readonly key: ParticipantKey;
			readonly track: VideoTrack;
			readonly frames: number;
	  }
	| {
			readonly kind: typeof RemoteVideoReplyKind.STATS;
			readonly id: number;
			readonly snapshot: RemoteVideoStatsSnapshot;
	  };

export interface RemoteVideoWorkerPort {
	postMessage(request: RemoteVideoRequest, transfer: Array<Transferable>): void;
	terminate(): void;
}

export type RemoteVideoWorkerStart = (
	receive: (reply: RemoteVideoReply) => void,
	lost: (error: unknown) => void,
) => RemoteVideoWorkerPort;

export function bindRemoteVideoWorker(
	worker: Worker,
	receive: (reply: RemoteVideoReply) => void,
	lost: (error: unknown) => void,
): RemoteVideoWorkerPort {
	worker.addEventListener('message', (event: MessageEvent<RemoteVideoReply>) => receive(event.data));
	worker.addEventListener('error', (event: Event) => {
		event.preventDefault();
		const message = 'message' in event && typeof event.message === 'string' ? event.message : null;
		lost(new Error(message == null ? 'Remote video worker failed to load' : `Remote video worker failed: ${message}`));
	});
	worker.addEventListener('messageerror', () => lost(new Error('Remote video worker reply could not be read')));
	return worker;
}

export interface RemoteVideoWorkerHostEnvironment {
	readonly media: RemoteVideoDecoderFactory;
	readonly scheduler: TimeoutScheduler;
	readonly now: () => Micros;
	readonly epochOffsetMicros: Micros;
	readonly reply: (reply: RemoteVideoReply) => void;
	readonly close: () => void;
}

export function createRemoteVideoDecodingStats(): RemoteVideoDecodingStats {
	return {
		remoteVideoDecodeDrops: 0,
		remoteVideoPaintFailures: 0,
		remoteVideoFramePortDrops: 0,
		remoteVideoRenderDrops: 0,
		remoteVideoKeyframeRequests: 0,
	};
}

interface KnownVerdict {
	readonly width: number;
	readonly height: number;
	readonly render: boolean;
}

interface AskedVerdict {
	readonly target: string;
	readonly width: number;
	readonly height: number;
}

function verdictTarget(key: ParticipantKey, track: VideoTrack): string {
	return `${participantKeyId(key)}:${track}`;
}

export class RemoteVideoWorkerHost {
	private readonly stats = createRemoteVideoDecodingStats();
	private readonly decoding: RemoteVideoDecoding;
	private readonly knownVerdicts = new Map<string, KnownVerdict>();
	private readonly askedVerdicts = new Map<number, AskedVerdict>();

	constructor(private readonly env: RemoteVideoWorkerHostEnvironment) {
		this.decoding = new RemoteVideoDecoding({
			media: env.media,
			scheduler: env.scheduler,
			animationFrames: null,
			now: env.now,
			epochOffsetMicros: env.epochOffsetMicros,
			stats: this.stats,
			post: (event) => env.reply({kind: RemoteVideoReplyKind.EVENT, event}),
			warn: (operation, error) =>
				env.reply({
					kind: RemoteVideoReplyKind.EVENT,
					event: {kind: MediaPumpEventKind.MEDIA_WARNING, operation, errorType: getErrorDiagnosticType(error)},
				}),
			requestKeyframe: (key, track) => env.reply({kind: RemoteVideoReplyKind.KEYFRAME_REQUEST, key, track}),
			decoded: (key, track, width, height, timing, verdictRequest) =>
				this.decoded(key, track, width, height, timing, verdictRequest),
			dropped: (key, track, frames) => env.reply({kind: RemoteVideoReplyKind.DROPPED, key, track, frames}),
		});
	}

	receive(request: RemoteVideoRequest): void {
		switch (request.kind) {
			case RemoteVideoRequestKind.DECODE:
				this.decoding.decode(request.unit);
				return;
			case RemoteVideoRequestKind.RENDER_VERDICT:
				this.renderVerdict(request.request, request.render);
				return;
			case RemoteVideoRequestKind.SET_SINKS:
				this.decoding.setSinks(request.sinks);
				return;
			case RemoteVideoRequestKind.SET_GRANTED:
				this.knownVerdicts.delete(verdictTarget(request.key, request.track));
				this.decoding.setGranted(request.key, request.track, request.granted);
				return;
			case RemoteVideoRequestKind.SET_PARTICIPANT_SSRCS:
				this.decoding.setParticipantSsrcs(request.key, request.ssrcs);
				return;
			case RemoteVideoRequestKind.RELEASE_PARTICIPANT:
				for (const track of Object.values(VideoTrack)) {
					this.knownVerdicts.delete(verdictTarget(request.key, track));
				}
				this.decoding.releaseParticipant(request.key);
				return;
			case RemoteVideoRequestKind.SET_MINIMUM_DELAY:
				this.decoding.setMinimumDelay(request.key, request.track, request.delay);
				return;
			case RemoteVideoRequestKind.ATTACH_SURFACE:
				this.decoding.attachSurface(request.surfaceId, request.key, request.source, request.surface);
				return;
			case RemoteVideoRequestKind.DETACH_SURFACE:
				this.decoding.detachSurface(request.surfaceId);
				return;
			case RemoteVideoRequestKind.DISPLAY_FRAME:
				this.decoding.mainThreadDisplayFrame(request.atEpochUs);
				return;
			case RemoteVideoRequestKind.SET_DISPLAY_HIDDEN:
				this.decoding.setDisplayHidden(request.hidden);
				return;
			case RemoteVideoRequestKind.STATS:
				this.env.reply({
					kind: RemoteVideoReplyKind.STATS,
					id: request.id,
					snapshot: {
						decodeDrops: this.decoding.streamDecodeDrops(),
						videoRender: this.decoding.renderStats(request.inbound),
						playoutDelays: this.decoding.playoutDelays(),
						counters: {...this.stats},
					},
				});
				return;
			case RemoteVideoRequestKind.CLOSE_STREAMS:
				this.knownVerdicts.clear();
				this.askedVerdicts.clear();
				this.decoding.closeStreams();
				return;
			case RemoteVideoRequestKind.CLEAR:
				this.knownVerdicts.clear();
				this.askedVerdicts.clear();
				this.decoding.clear();
				this.env.close();
				return;
		}
	}

	private decoded(
		key: ParticipantKey,
		track: VideoTrack,
		width: number,
		height: number,
		timing: DecodeTiming,
		verdictRequest: number | null,
	): boolean | null {
		if (verdictRequest == null) {
			this.env.reply({kind: RemoteVideoReplyKind.DECODED, key, track, width, height, timing, verdictRequest});
			return null;
		}
		const target = verdictTarget(key, track);
		const known = this.knownVerdicts.get(target);
		if (known != null && known.width === width && known.height === height) {
			this.env.reply({kind: RemoteVideoReplyKind.DECODED, key, track, width, height, timing, verdictRequest: null});
			return known.render;
		}
		this.askedVerdicts.set(verdictRequest, {target, width, height});
		this.env.reply({kind: RemoteVideoReplyKind.DECODED, key, track, width, height, timing, verdictRequest});
		return null;
	}

	private renderVerdict(request: number, render: boolean): void {
		const asked = this.askedVerdicts.get(request);
		if (asked == null) {
			return;
		}
		this.askedVerdicts.delete(request);
		this.knownVerdicts.set(asked.target, {width: asked.width, height: asked.height, render});
		this.decoding.renderVerdict(request, render);
	}
}

export interface RemoteVideoWorkerClientEnvironment {
	readonly start: RemoteVideoWorkerStart;
	readonly animationFrames: AnimationFrameScheduler | null;
	readonly epochOffsetMicros: Micros;
	readonly post: (event: PumpEvent) => void;
	readonly requestKeyframe: (key: ParticipantKey, track: VideoTrack) => void;
	readonly decoded: (
		key: ParticipantKey,
		track: VideoTrack,
		width: number,
		height: number,
		timing: DecodeTiming,
	) => boolean;
	readonly dropped: (key: ParticipantKey, track: VideoTrack, frames: number) => void;
}

interface PendingStats {
	readonly id: number;
	readonly done: RemoteVideoStatsDone;
}

export type RemoteVideoStatsDone = (snapshot: RemoteVideoStatsSnapshot, fresh: boolean) => void;

type RemoteVideoWorkerState =
	| {readonly kind: 'idle'; readonly held: Map<string, RemoteVideoRequest>}
	| {readonly kind: 'running'; readonly port: RemoteVideoWorkerPort}
	| {readonly kind: 'lost'}
	| {readonly kind: 'closed'};

const HELD_SINKS = 'sinks';
const HELD_DISPLAY_HIDDEN = 'displayHidden';

function heldTarget(kind: string, key: ParticipantKey, track: VideoTrack): string {
	return `${kind}:${verdictTarget(key, track)}`;
}

function heldParticipant(key: ParticipantKey): string {
	return `ssrcs:${participantKeyId(key)}`;
}

function idleSnapshot(counters: Readonly<RemoteVideoDecodingStats>): RemoteVideoStatsSnapshot {
	return {decodeDrops: [], videoRender: [], playoutDelays: [], counters};
}

function unitTransfer(unit: RemoteVideoUnit): Array<Transferable> {
	const buffer = unit.data.buffer;
	return buffer instanceof ArrayBuffer && unit.data.byteOffset === 0 && unit.data.byteLength === buffer.byteLength
		? [buffer]
		: [];
}

export class RemoteVideoWorkerClient {
	private readonly displayFrames: MainThreadDisplayFrames | null;
	private readonly pendingStats: Array<PendingStats> = [];
	private state: RemoteVideoWorkerState = {kind: 'idle', held: new Map()};
	private lastStats: RemoteVideoStatsSnapshot = idleSnapshot(createRemoteVideoDecodingStats());
	private nextStatsId = 1;

	constructor(private readonly env: RemoteVideoWorkerClientEnvironment) {
		this.displayFrames =
			env.animationFrames == null
				? null
				: new MainThreadDisplayFrames({
						frames: env.animationFrames,
						timeOriginMs: env.epochOffsetMicros / 1_000,
						visibility: null,
						tick: (atEpochUs) => this.mainThreadDisplayFrame(atEpochUs),
						hidden: () => {},
					});
	}

	decode(unit: RemoteVideoUnit): void {
		this.start()?.postMessage({kind: RemoteVideoRequestKind.DECODE, unit}, unitTransfer(unit));
	}

	setSinks(sinks: ReadonlyArray<PumpRemoteVideoSink>): void {
		this.sendOrHold(HELD_SINKS, {kind: RemoteVideoRequestKind.SET_SINKS, sinks});
	}

	setGranted(key: ParticipantKey, track: VideoTrack, granted: boolean): void {
		this.sendOrHold(heldTarget('granted', key, track), {kind: RemoteVideoRequestKind.SET_GRANTED, key, track, granted});
	}

	setParticipantSsrcs(key: ParticipantKey, ssrcs: ReadonlyArray<SsrcAssignment>): void {
		this.sendOrHold(heldParticipant(key), {kind: RemoteVideoRequestKind.SET_PARTICIPANT_SSRCS, key, ssrcs});
	}

	releaseParticipant(key: ParticipantKey): void {
		if (this.state.kind === 'idle') {
			this.state.held.delete(heldParticipant(key));
			for (const track of Object.values(VideoTrack)) {
				this.state.held.delete(heldTarget('granted', key, track));
				this.state.held.delete(heldTarget('delay', key, track));
			}
			return;
		}
		this.send({kind: RemoteVideoRequestKind.RELEASE_PARTICIPANT, key});
	}

	setMinimumDelay(key: ParticipantKey, track: VideoTrack, delay: Micros): void {
		this.sendOrHold(heldTarget('delay', key, track), {
			kind: RemoteVideoRequestKind.SET_MINIMUM_DELAY,
			key,
			track,
			delay,
		});
	}

	attachSurface(
		surfaceId: number,
		key: ParticipantKey,
		source: MediaEngineVideoSource,
		surface: RemoteVideoSurface,
	): void {
		const port = this.start();
		if (port == null) {
			closeRemoteVideoSurface(surface);
			return;
		}
		port.postMessage({kind: RemoteVideoRequestKind.ATTACH_SURFACE, surfaceId, key, source, surface}, [
			surface.kind === RemoteVideoSurfaceKind.CANVAS ? surface.canvas : surface.port,
		]);
	}

	detachSurface(surfaceId: number): void {
		this.send({kind: RemoteVideoRequestKind.DETACH_SURFACE, surfaceId});
	}

	mainThreadDisplayFrame(atEpochUs: Micros): void {
		this.send({kind: RemoteVideoRequestKind.DISPLAY_FRAME, atEpochUs});
	}

	setDisplayHidden(hidden: boolean): void {
		this.sendOrHold(HELD_DISPLAY_HIDDEN, {kind: RemoteVideoRequestKind.SET_DISPLAY_HIDDEN, hidden});
	}

	stats(inbound: ReadonlyArray<PumpStreamStats>, done: RemoteVideoStatsDone): void {
		if (this.state.kind !== 'running') {
			done(this.lastStats, true);
			return;
		}
		while (this.pendingStats.length >= REMOTE_VIDEO_STATS_PENDING_MAX) {
			this.pendingStats.shift()?.done(this.lastStats, false);
		}
		const id = this.nextStatsId;
		this.nextStatsId = id === REMOTE_VIDEO_STATS_REQUEST_MAX ? 1 : id + 1;
		this.pendingStats.push({id, done});
		this.state.port.postMessage({kind: RemoteVideoRequestKind.STATS, id, inbound}, []);
	}

	closeStreams(): void {
		this.settleStats(false);
		this.lastStats = idleSnapshot(this.lastStats.counters);
		if (this.state.kind === 'idle') {
			const hidden = this.state.held.get(HELD_DISPLAY_HIDDEN);
			this.state.held.clear();
			if (hidden != null) {
				this.state.held.set(HELD_DISPLAY_HIDDEN, hidden);
			}
			return;
		}
		this.send({kind: RemoteVideoRequestKind.CLOSE_STREAMS});
	}

	clear(): void {
		this.displayFrames?.dispose();
		this.settleStats(false);
		this.send({kind: RemoteVideoRequestKind.CLEAR});
		this.state = {kind: 'closed'};
	}

	private start(): RemoteVideoWorkerPort | null {
		switch (this.state.kind) {
			case 'running':
				return this.state.port;
			case 'lost':
			case 'closed':
				return null;
			case 'idle': {
				const held = [...this.state.held.values()];
				const port = this.env.start(
					(reply) => this.receive(port, reply),
					(error) => this.lost(port, error),
				);
				this.state = {kind: 'running', port};
				for (const request of held) {
					port.postMessage(request, []);
				}
				return port;
			}
		}
	}

	private lost(port: RemoteVideoWorkerPort, error: unknown): void {
		if (this.state.kind !== 'running' || this.state.port !== port) {
			return;
		}
		this.state = {kind: 'lost'};
		port.terminate();
		this.displayFrames?.dispose();
		this.lastStats = idleSnapshot(this.lastStats.counters);
		this.settleStats(true);
		this.env.post({
			kind: MediaPumpEventKind.REMOTE_VIDEO_WORKER_FAILED,
			errorType: getErrorDiagnosticType(error),
			message: error instanceof Error ? error.message : String(error),
		});
	}

	private settleStats(fresh: boolean): void {
		for (const pending of this.pendingStats.splice(0)) {
			pending.done(this.lastStats, fresh);
		}
	}

	private receive(port: RemoteVideoWorkerPort, reply: RemoteVideoReply): void {
		if (this.state.kind !== 'running' || this.state.port !== port) {
			return;
		}
		switch (reply.kind) {
			case RemoteVideoReplyKind.EVENT:
				if (reply.event.kind === MediaPumpEventKind.DISPLAY_FRAMES_WANTED && this.displayFrames != null) {
					this.displayFrames.setWanted(reply.event.wanted);
					return;
				}
				this.env.post(reply.event);
				return;
			case RemoteVideoReplyKind.KEYFRAME_REQUEST:
				this.env.requestKeyframe(reply.key, reply.track);
				return;
			case RemoteVideoReplyKind.DECODED: {
				const render = this.env.decoded(reply.key, reply.track, reply.width, reply.height, reply.timing);
				if (reply.verdictRequest != null) {
					this.send({kind: RemoteVideoRequestKind.RENDER_VERDICT, request: reply.verdictRequest, render});
				}
				return;
			}
			case RemoteVideoReplyKind.DROPPED:
				this.env.dropped(reply.key, reply.track, reply.frames);
				return;
			case RemoteVideoReplyKind.STATS: {
				const index = this.pendingStats.findIndex((pending) => pending.id === reply.id);
				if (index >= 0) {
					const [pending] = this.pendingStats.splice(index, 1);
					this.lastStats = reply.snapshot;
					pending?.done(reply.snapshot, true);
				}
				return;
			}
		}
	}

	private sendOrHold(held: string, request: RemoteVideoRequest): void {
		if (this.state.kind === 'idle') {
			this.state.held.delete(held);
			this.state.held.set(held, request);
			return;
		}
		this.send(request);
	}

	private send(request: RemoteVideoRequest): void {
		if (this.state.kind === 'running') {
			this.state.port.postMessage(request, []);
		}
	}
}
