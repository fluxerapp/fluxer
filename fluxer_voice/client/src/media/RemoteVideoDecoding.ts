// SPDX-License-Identifier: AGPL-3.0-or-later

import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import type {MediaEngineVideoSource} from '../internal/MediaBridgeProtocolTypes';
import type {ParticipantKey} from '../protocol/MediaEngineTypes';
import type {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import {
	type DecodeTiming,
	type Micros,
	RemoteVideoSinkState,
	type SsrcAssignment,
	VideoTrack,
} from './core/ClientCoreBinding';
import {type AnimationFrameScheduler, DisplayFrameClock} from './DisplayFrameClock';
import {
	MEDIA_PUMP_REMOTE_VIDEO_STREAMS_MAX,
	MEDIA_PUMP_REMOTE_VIDEO_SURFACES_MAX,
	MEDIA_PUMP_REMOTE_VIDEO_SURFACES_PER_TARGET_MAX,
	MediaPumpEventKind,
	MediaPumpWarningOperation,
	type PumpEvent,
	type PumpRemoteVideoSink,
	type PumpStreamDecodeDrops,
	type PumpStreamStats,
	type PumpVideoRenderStats,
	type RemoteVideoSurface,
	RemoteVideoSurfaceKind,
} from './MediaPumpProtocol';
import type {TimeoutScheduler} from './PromiseTimeout';
import {VideoRenderMeter} from './QoeCounters';
import {RemoteVideoRenderPacer} from './RemoteVideoRenderPacer';
import {RemoteVideoSurfaceRenderer} from './RemoteVideoSurfaceRenderer';
import {StreamDecodeDrops} from './StreamDecodeDrops';
import {
	closeMediaResource,
	type MediaPumpWarn,
	participantKeyId,
	VIDEO_CODEC_QUEUE_MAX,
	VIDEO_RTP_TICKS_PER_MS,
	videoCodecForRtpCodec,
} from './VideoCodecSupport';
import {
	supportedVideoDecoderPreference,
	videoDecoderDecodesInSoftware,
	webVideoDecoderConfig,
} from './WebCodecsVideoConfig';

const REMOTE_VIDEO_EDGE_MAX = 7_680;
const REMOTE_VIDEO_FRAME_PIXELS_MAX = 7_680 * 4_320;
const REMOTE_VIDEO_HELD_TARGETS_MAX = 16;
const REMOTE_VIDEO_HELD_BYTES_MAX = 64 * 1_024 * 1_024;
const REMOTE_VIDEO_HELD_FRAME_PIXELS_MAX = 2_560 * 1_440;
const REMOTE_VIDEO_HELD_FRAME_MS = 2_000;
const REMOTE_VIDEO_UNCONFIRMED_UNITS_MAX = 120;
const REMOTE_VIDEO_UNCONFIRMED_BYTES_MAX = 8 * 1_024 * 1_024;
const REMOTE_VIDEO_KEYFRAME_REQUEST_INTERVAL_US = 500_000;
const REMOTE_VIDEO_KEYFRAME_RETRY_MAX_US = 8_000_000;
const REMOTE_VIDEO_FRAME_WAIT_US = 3_000_000;
const REMOTE_VIDEO_KEYFRAME_ONLY_ANSWERS_MAX = 5;
const REMOTE_VIDEO_SETTLED_KEYFRAME_PROBE_US = 16_000_000;
const REMOTE_VIDEO_DECODE_STALL_US = 1_000_000;
const REMOTE_VIDEO_DECODE_STARTS_MAX = 2 * VIDEO_CODEC_QUEUE_MAX;
const REMOTE_VIDEO_DECODE_BURST_US = 16_000;
const CAMERA_DECODE_WAIT_US = 2 * REMOTE_VIDEO_DECODE_BURST_US;
const CAMERA_DECODE_WAIT_BYTES = 512 * 1_024;
const REMOTE_VIDEO_AWAITED_VERDICTS_MAX = VIDEO_CODEC_QUEUE_MAX;
const REMOTE_VIDEO_VERDICT_REQUEST_MAX = 0x7fff_ffff;
export const REMOTE_VIDEO_FREEZE_CUE_US = 400_000;

export interface RemoteVideoUnit {
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly codec: number;
	readonly data: Uint8Array;
	readonly keyframe: boolean;
	readonly rtpTimestamp: number;
}

export interface RemoteVideoPlayoutDelay {
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly delay: Micros;
}

export interface RemoteVideoDecodingStats {
	remoteVideoDecodeDrops: number;
	remoteVideoPaintFailures: number;
	remoteVideoFramePortDrops: number;
	remoteVideoRenderDrops: number;
	remoteVideoKeyframeRequests: number;
}

export interface RemoteVideoDecoderFactory {
	createVideoDecoder(init: VideoDecoderInit): VideoDecoder;
	isVideoDecoderConfigSupported(config: VideoDecoderConfig): Promise<VideoDecoderSupport>;
	createEncodedVideoChunk(init: EncodedVideoChunkInit): EncodedVideoChunk;
	createHoldCanvas(width: number, height: number): OffscreenCanvas;
	createVideoFrame(source: CanvasImageSource, init: VideoFrameInit): VideoFrame;
}

export function browserRemoteVideoDecoderFactory(): RemoteVideoDecoderFactory {
	return {
		createVideoDecoder: (init) => new VideoDecoder(init),
		isVideoDecoderConfigSupported: (config) => VideoDecoder.isConfigSupported(config),
		createEncodedVideoChunk: (init) => new EncodedVideoChunk(init),
		createHoldCanvas: (width, height) => new OffscreenCanvas(width, height),
		createVideoFrame: (source, init) => new VideoFrame(source, init),
	};
}

export interface RemoteVideoDecodingEnvironment {
	readonly media: RemoteVideoDecoderFactory;
	readonly scheduler: TimeoutScheduler;
	readonly animationFrames?: AnimationFrameScheduler | null;
	readonly now: () => Micros;
	readonly epochOffsetMicros: Micros;
	readonly stats: RemoteVideoDecodingStats;
	readonly post: (event: PumpEvent) => void;
	readonly warn: MediaPumpWarn;
	readonly requestKeyframe: (key: ParticipantKey, track: VideoTrack) => void;
	readonly decoded: (
		key: ParticipantKey,
		track: VideoTrack,
		width: number,
		height: number,
		timing: DecodeTiming,
		verdictRequest: number | null,
	) => boolean | null;
	readonly dropped: (key: ParticipantKey, track: VideoTrack, frames: number) => void;
}

interface AwaitedVerdict {
	readonly request: number;
	readonly frame: VideoFrame;
	render: boolean | null;
}

interface DeferredCameraBatch {
	readonly units: Array<RemoteVideoUnit>;
	readonly deadline: Micros;
	readonly timer: number;
	bytes: number;
}

interface RemoteVideoStream {
	readonly targetId: string;
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly pacer: RemoteVideoRenderPacer;
	readonly meter: VideoRenderMeter;
	packets: ReadonlyMap<number, number>;
	packetsReadAt: Micros;
	decoder: VideoDecoder | null;
	codec: VoiceVideoCodecInternalName | null;
	hardwareAcceleration: HardwareAcceleration | null;
	decodeFailed: boolean;
	failureReported: boolean;
	awaitingKeyframe: boolean;
	decodedFrame: boolean;
	deferred: DeferredCameraBatch | null;
	cameraRefreshStarted: Micros | null;
	unconfirmed: Array<RemoteVideoUnit>;
	unconfirmedBytes: number;
	keyframeRequestedAt: Micros | null;
	keyframeRetries: number;
	keyframeWatchSince: Micros | null;
	keyframeWatchShown: boolean;
	unitsSinceWatch: number;
	blindKeyframeRequested: boolean;
	keyframeOnlyAnswers: number;
	decodeInputs: number;
	decodeOutputs: number;
	unconfirmedKeyframeInput: number | null;
	readonly decodeStarts: Map<number, {readonly started: Micros; counted: Micros}>;
	waitingSince: Micros | null;
	unitsSincePresent: number;
	frozen: boolean;
	awaitedVerdicts: Array<AwaitedVerdict>;
}

interface RemoteVideoRoute {
	readonly key: ParticipantKey;
	readonly track: VideoTrack;
	readonly ssrcs: ReadonlyArray<number>;
}

export function closeRemoteVideoSurface(surface: RemoteVideoSurface): void {
	if (surface.kind === RemoteVideoSurfaceKind.FRAME_PORT) {
		surface.port.close();
	}
}

function isBitstreamDecodeError(error: unknown): boolean {
	return error instanceof DOMException && error.name === 'EncodingError';
}

function remoteVideoTargetId(peerKey: string, source: MediaEngineVideoSource | VideoTrack): string {
	return `${peerKey}:${source}`;
}

export class RemoteVideoDecoding {
	private readonly streams = new Map<string, RemoteVideoStream>();
	private readonly decodeDrops = new StreamDecodeDrops();
	private readonly routes = new Map<string, RemoteVideoRoute>();
	private readonly decoderPreferences = new Map<VoiceVideoCodecInternalName, HardwareAcceleration>();
	private readonly decoderFallbacks = new Map<VoiceVideoCodecInternalName, HardwareAcceleration>();
	private readonly decoderProbes = new Set<VoiceVideoCodecInternalName>();
	private readonly minimumDelays = new Map<string, Micros>();
	private pausedTargets = new Set<string>();
	private readonly ungrantedTargets = new Set<string>();
	private readonly renderer: RemoteVideoSurfaceRenderer;
	private readonly displayClock: DisplayFrameClock;
	private freezeTimer: number | null = null;
	private freezeDueAt: Micros | null = null;
	private keyframeTimer: number | null = null;
	private keyframeDueAt: Micros | null = null;
	private readonly verdictStreams = new Map<number, RemoteVideoStream>();
	private nextVerdictRequest = 1;

	constructor(private readonly env: RemoteVideoDecodingEnvironment) {
		this.displayClock = new DisplayFrameClock({
			frames: env.animationFrames ?? null,
			scheduler: env.scheduler,
			now: () => env.now(),
			wantMainThreadFrames: (wanted) => env.post({kind: MediaPumpEventKind.DISPLAY_FRAMES_WANTED, wanted}),
			frame: (now, interval) => this.displayFrame(now, interval),
		});
		this.renderer = new RemoteVideoSurfaceRenderer(
			{
				surfacesMax: MEDIA_PUMP_REMOTE_VIDEO_SURFACES_MAX,
				surfacesPerTargetMax: MEDIA_PUMP_REMOTE_VIDEO_SURFACES_PER_TARGET_MAX,
				frameEdgeMax: REMOTE_VIDEO_EDGE_MAX,
				framePixelsMax: REMOTE_VIDEO_FRAME_PIXELS_MAX,
				surfacePixelsMax: REMOTE_VIDEO_FRAME_PIXELS_MAX * 16,
				heldTargetsMax: REMOTE_VIDEO_HELD_TARGETS_MAX,
				heldBytesMax: REMOTE_VIDEO_HELD_BYTES_MAX,
				heldFramePixelsMax: REMOTE_VIDEO_HELD_FRAME_PIXELS_MAX,
				heldFrameMs: REMOTE_VIDEO_HELD_FRAME_MS,
			},
			{
				scheduler: env.scheduler,
				nowMs: () => env.now() / 1_000,
				createHoldCanvas: (width, height) => env.media.createHoldCanvas(width, height),
				createVideoFrame: (source, init) => env.media.createVideoFrame(source, init),
			},
		);
	}

	attachSurface(
		surfaceId: number,
		key: ParticipantKey,
		source: MediaEngineVideoSource,
		surface: RemoteVideoSurface,
	): void {
		const targetId = remoteVideoTargetId(participantKeyId(key), source);
		const result = this.renderer.attach({surfaceId, targetId, surface});
		if (result.ok) {
			this.rearm(targetId);
			if (result.painted) {
				this.postSurfacePainted(surfaceId);
			}
		} else {
			closeRemoteVideoSurface(surface);
		}
		if (!result.ok || result.latestFramePaintFailed) {
			this.env.warn(
				MediaPumpWarningOperation.REMOTE_VIDEO_SURFACE_ATTACH,
				new Error(result.ok ? 'paint' : result.error),
			);
		}
	}

	mainThreadDisplayFrame(atEpochUs: Micros): void {
		this.displayClock.mainThreadFrame(atEpochUs - this.env.epochOffsetMicros);
	}

	setDisplayHidden(hidden: boolean): void {
		this.displayClock.setHidden(hidden);
	}

	detachSurface(surfaceId: number): void {
		const unwatched = this.renderer.detach(surfaceId);
		if (unwatched != null) {
			this.stopRendering(unwatched);
		}
	}

	setGranted(key: ParticipantKey, track: VideoTrack, granted: boolean): void {
		const targetId = remoteVideoTargetId(participantKeyId(key), track);
		if (!granted) {
			this.ungrant(targetId);
			this.stopRendering(targetId);
		} else if (this.ungrantedTargets.delete(targetId)) {
			this.watchFromNow(targetId);
		}
	}

	setSinks(sinks: ReadonlyArray<PumpRemoteVideoSink>): void {
		const forwarded = new Set<string>();
		const paused = new Set<string>();
		for (const sink of sinks) {
			const targetId = remoteVideoTargetId(participantKeyId(sink.key), sink.track);
			(sink.state === RemoteVideoSinkState.PAUSED ? paused : forwarded).add(targetId);
		}
		for (const targetId of forwarded) {
			paused.delete(targetId);
		}
		for (const targetId of paused) {
			if (!this.pausedTargets.has(targetId)) {
				this.stopRendering(targetId);
			}
		}
		const resumed = [...this.pausedTargets].filter((targetId) => !paused.has(targetId));
		this.pausedTargets = paused;
		for (const targetId of resumed) {
			this.watchFromNow(targetId);
		}
	}

	setParticipantSsrcs(key: ParticipantKey, ssrcs: ReadonlyArray<SsrcAssignment>): void {
		const peerKey = participantKeyId(key);
		for (const track of Object.values(VideoTrack)) {
			const targetId = remoteVideoTargetId(peerKey, track);
			const next = ssrcs
				.filter(({kind}) => kind.kind === 'video' && kind.track === track)
				.map(({ssrc}) => ssrc)
				.sort((left, right) => left - right);
			const previous = this.routes.get(targetId)?.ssrcs ?? [];
			if (next.length === previous.length && next.every((ssrc, index) => ssrc === previous[index])) {
				continue;
			}
			if (next.length === 0) {
				this.routes.delete(targetId);
			} else {
				this.routes.set(targetId, {key: {userId: key.userId, sessionId: key.sessionId}, track, ssrcs: next});
			}
			this.rearm(targetId);
		}
	}

	releaseParticipant(key: ParticipantKey): void {
		this.decodeDrops.forgetParticipant(key);
		const peerKey = participantKeyId(key);
		for (const track of Object.values(VideoTrack)) {
			const targetId = remoteVideoTargetId(peerKey, track);
			const stream = this.streams.get(targetId);
			if (stream != null) {
				this.thaw(stream);
				this.streams.delete(targetId);
				this.closeDecoder(stream);
			}
			this.routes.delete(targetId);
			this.minimumDelays.delete(targetId);
			this.pausedTargets.delete(targetId);
			this.renderer.forgetLatestFrame(targetId);
		}
	}

	closeStreams(): void {
		for (const stream of this.streams.values()) {
			this.thaw(stream);
			this.closeDecoder(stream);
		}
		this.cancelFreezeTimer();
		this.cancelKeyframeTimer();
		this.streams.clear();
		this.routes.clear();
		this.minimumDelays.clear();
		this.pausedTargets.clear();
		this.ungrantedTargets.clear();
		this.decodeDrops.clear();
	}

	clear(): void {
		this.closeStreams();
		this.renderer.clear();
		this.displayClock.dispose();
		this.cancelFreezeTimer();
		this.cancelKeyframeTimer();
	}

	decode(unit: RemoteVideoUnit): void {
		const codec = videoCodecForRtpCodec(unit.codec);
		const stream = codec == null ? null : this.ensureStream(unit.key, unit.track);
		if (stream == null || codec == null) {
			this.dropUnit(unit);
			return;
		}
		stream.meter.received(this.env.now());
		this.noteUnit(stream);
		this.noteWatchedUnit(stream, unit);
		if (stream.codec !== codec) {
			if (stream.decoder == null) {
				this.dropUnconfirmed(stream);
			}
			this.closeDecoder(stream);
			this.forgetUnconfirmed(stream);
			stream.codec = codec;
			stream.hardwareAcceleration = null;
			stream.decodeFailed = false;
		}
		if (stream.decoder == null && !stream.decodeFailed) {
			const hardwareAcceleration = stream.hardwareAcceleration ?? this.decoderPreference(codec);
			if (hardwareAcceleration == null) {
				this.hold(stream, unit);
				return;
			}
			stream.hardwareAcceleration = hardwareAcceleration;
			this.configureDecoder(stream, codec);
		}
		const decoder = stream.decoder;
		if (decoder == null || decoder.state !== 'configured') {
			this.dropUnit(unit);
			return;
		}
		if (stream.deferred != null) {
			this.drainDeferred(stream, decoder);
		}
		if (stream.awaitingKeyframe && !unit.keyframe) {
			this.requestKeyframe(stream);
			this.dropUnit(unit);
			return;
		}
		if (stream.deferred != null || this.decoderBacklogged(stream, decoder, unit)) {
			if (!this.deferCameraUnit(stream, decoder, unit)) {
				stream.awaitingKeyframe = true;
				this.dropUnit(unit);
			}
			return;
		}
		this.submitUnit(stream, decoder, unit);
	}

	private submitUnit(stream: RemoteVideoStream, decoder: VideoDecoder, unit: RemoteVideoUnit): void {
		stream.awaitingKeyframe = false;
		stream.keyframeRequestedAt = null;
		const timestamp = Math.round((unit.rtpTimestamp * 1_000) / VIDEO_RTP_TICKS_PER_MS);
		if (unit.keyframe) {
			stream.cameraRefreshStarted =
				unit.track === VideoTrack.CAMERA &&
				stream.decodeOutputs >= REMOTE_VIDEO_DECODE_STARTS_MAX &&
				stream.decodeStarts.size === 0 &&
				decoder.decodeQueueSize === 0
					? this.env.now()
					: null;
		}
		try {
			decoder.decode(
				this.env.media.createEncodedVideoChunk({
					type: unit.keyframe ? 'key' : 'delta',
					timestamp,
					data: unit.data,
				}),
			);
			this.noteDecodeStart(stream, timestamp);
			stream.decodeInputs += 1;
			stream.pacer.encoded(timestamp, unit.data.byteLength, unit.keyframe);
			this.retain(stream, unit);
		} catch {
			stream.cameraRefreshStarted = null;
			stream.awaitingKeyframe = true;
			this.dropUnit(unit);
		}
	}

	renderStats(inbound: ReadonlyArray<PumpStreamStats>): Array<PumpVideoRenderStats> {
		const now = this.env.now();
		this.notePackets(inbound, now);
		return [...this.streams.values()].map((stream) => {
			stream.meter.observe(now);
			return {key: stream.key, source: stream.track, ...stream.meter.stats()};
		});
	}

	private notePackets(inbound: ReadonlyArray<PumpStreamStats>, now: Micros): void {
		const counts = new Map<RemoteVideoStream, Map<number, number>>();
		for (const row of inbound) {
			if (row.source !== VideoTrack.CAMERA && row.source !== VideoTrack.SCREEN) {
				continue;
			}
			const stream = this.streams.get(remoteVideoTargetId(participantKeyId(row.key), row.source));
			if (stream == null) {
				continue;
			}
			const rows = counts.get(stream) ?? new Map<number, number>();
			rows.set(row.ssrc, row.packetsReceived);
			counts.set(stream, rows);
		}
		for (const [stream, rows] of counts) {
			for (const [ssrc, packets] of rows) {
				const previous = stream.packets.get(ssrc);
				if (previous !== undefined && packets !== previous && packets > 0) {
					stream.meter.received(stream.packetsReadAt);
					break;
				}
			}
			stream.packets = rows;
			stream.packetsReadAt = now;
		}
	}

	streamDecodeDrops(): Array<PumpStreamDecodeDrops> {
		return this.decodeDrops.snapshot();
	}

	setMinimumDelay(key: ParticipantKey, track: VideoTrack, delay: Micros): void {
		const targetId = remoteVideoTargetId(participantKeyId(key), track);
		if (delay > 0) {
			this.minimumDelays.set(targetId, delay);
		} else {
			this.minimumDelays.delete(targetId);
		}
		this.streams.get(targetId)?.pacer.setMinimumDelay(delay);
	}

	playoutDelays(): Array<RemoteVideoPlayoutDelay> {
		const delays: Array<RemoteVideoPlayoutDelay> = [];
		for (const stream of this.streams.values()) {
			const delay = stream.pacer.currentDelay();
			if (delay != null) {
				delays.push({key: stream.key, track: stream.track, delay});
			}
		}
		return delays;
	}

	private requestKeyframe(stream: RemoteVideoStream): void {
		const now = this.env.now();
		if (
			stream.keyframeRequestedAt != null &&
			now - stream.keyframeRequestedAt < REMOTE_VIDEO_KEYFRAME_REQUEST_INTERVAL_US
		) {
			return;
		}
		this.sendKeyframeRequest(stream, now);
	}

	private sendKeyframeRequest(stream: RemoteVideoStream, now: Micros): void {
		stream.keyframeRequestedAt = now;
		stream.keyframeRetries += 1;
		if (stream.unitsSinceWatch === 0) {
			if (stream.blindKeyframeRequested) {
				stream.keyframeOnlyAnswers = 0;
			}
			stream.blindKeyframeRequested = true;
		}
		this.env.stats.remoteVideoKeyframeRequests += 1;
		this.env.requestKeyframe(stream.key, stream.track);
		this.watchKeyframe(stream, now);
	}

	private keyframeWatched(stream: RemoteVideoStream): boolean {
		return !stream.decodeFailed && this.streams.get(stream.targetId) === stream && this.targetWatched(stream.targetId);
	}

	private targetWatched(targetId: string): boolean {
		return (
			this.routes.has(targetId) &&
			!this.pausedTargets.has(targetId) &&
			!this.ungrantedTargets.has(targetId) &&
			this.renderer.hasSurfaces(targetId)
		);
	}

	private ungrant(targetId: string): void {
		if (this.ungrantedTargets.has(targetId)) {
			return;
		}
		if (this.ungrantedTargets.size >= MEDIA_PUMP_REMOTE_VIDEO_STREAMS_MAX) {
			const oldest = this.ungrantedTargets.values().next();
			if (oldest.done !== true) {
				this.ungrantedTargets.delete(oldest.value);
			}
		}
		this.ungrantedTargets.add(targetId);
	}

	private noteWatchedUnit(stream: RemoteVideoStream, unit: RemoteVideoUnit): void {
		stream.unitsSinceWatch += 1;
		const settled = this.keyframeAnswersSettled(stream);
		if (!unit.keyframe) {
			stream.keyframeOnlyAnswers = 0;
		} else if (stream.blindKeyframeRequested) {
			stream.keyframeOnlyAnswers += 1;
		}
		stream.blindKeyframeRequested = false;
		if (stream.unitsSinceWatch === 1 || (settled && !this.keyframeAnswersSettled(stream))) {
			this.watchKeyframe(stream, this.env.now());
		}
	}

	private keyframeWatchAt(stream: RemoteVideoStream, now: Micros): Micros | null {
		const since = stream.keyframeWatchSince;
		if (since == null || !this.keyframeWatched(stream)) {
			return null;
		}
		const anchor = Math.max(since, stream.keyframeRequestedAt ?? since);
		if (stream.unitsSinceWatch === 0 && !stream.blindKeyframeRequested && this.keyframeAnswersSettled(stream)) {
			return Math.max(anchor + REMOTE_VIDEO_SETTLED_KEYFRAME_PROBE_US, this.decodingUntil(stream, since, now) ?? 0);
		}
		const backoff = Math.min(
			REMOTE_VIDEO_KEYFRAME_REQUEST_INTERVAL_US * 2 ** stream.keyframeRetries,
			REMOTE_VIDEO_KEYFRAME_RETRY_MAX_US,
		);
		const frameWait = stream.keyframeWatchShown && !stream.awaitingKeyframe ? REMOTE_VIDEO_FRAME_WAIT_US : 0;
		const dueAt = anchor + Math.max(backoff, frameWait, this.freezeCueMicros(stream));
		return Math.max(dueAt, this.decodingUntil(stream, since, now) ?? dueAt);
	}

	private keyframeAnswersSettled(stream: RemoteVideoStream): boolean {
		return stream.keyframeOnlyAnswers >= REMOTE_VIDEO_KEYFRAME_ONLY_ANSWERS_MAX;
	}

	private decodingUntil(stream: RemoteVideoStream, since: Micros, now: Micros): Micros | null {
		if (stream.awaitingKeyframe || stream.decoder == null) {
			return null;
		}
		let until: Micros | null = null;
		for (const {started} of stream.decodeStarts.values()) {
			const stalledAt = started + REMOTE_VIDEO_DECODE_STALL_US;
			if (started >= since && stalledAt > now) {
				until = until == null ? stalledAt : Math.max(until, stalledAt);
			}
		}
		return until;
	}

	private watchKeyframe(stream: RemoteVideoStream, now: Micros): void {
		const watchAt = this.keyframeWatchAt(stream, now);
		if (watchAt == null || (this.keyframeDueAt != null && this.keyframeDueAt <= watchAt)) {
			return;
		}
		this.armKeyframeTimer(watchAt, now);
	}

	private armKeyframeTimer(dueAt: Micros, now: Micros): void {
		this.cancelKeyframeTimer();
		this.keyframeDueAt = dueAt;
		this.keyframeTimer = this.env.scheduler.setTimeout(
			() => {
				this.keyframeTimer = null;
				this.keyframeDueAt = null;
				this.checkKeyframes();
			},
			Math.max(0, (dueAt - now) / 1_000),
		);
	}

	private checkKeyframes(): void {
		const now = this.env.now();
		let next: Micros | null = null;
		for (const stream of Array.from(this.streams.values())) {
			let watchAt = this.keyframeWatchAt(stream, now);
			if (watchAt != null && watchAt <= now) {
				this.sendKeyframeRequest(stream, now);
				watchAt = this.keyframeWatchAt(stream, now);
			}
			if (watchAt != null) {
				next = next == null ? watchAt : Math.min(next, watchAt);
			}
		}
		if (next != null && (this.keyframeDueAt == null || next < this.keyframeDueAt)) {
			this.armKeyframeTimer(next, now);
		}
	}

	private cancelKeyframeTimer(): void {
		if (this.keyframeTimer != null) {
			this.env.scheduler.clearTimeout(this.keyframeTimer);
		}
		this.keyframeTimer = null;
		this.keyframeDueAt = null;
	}

	private decoderBacklogged(stream: RemoteVideoStream, decoder: VideoDecoder, unit: RemoteVideoUnit): boolean {
		if (stream.decodedFrame) {
			const queued = decoder.decodeQueueSize;
			if (queued <= VIDEO_CODEC_QUEUE_MAX) {
				return false;
			}
			if (queued >= REMOTE_VIDEO_DECODE_STARTS_MAX || stream.decodeStarts.size < queued) {
				return true;
			}
			const oldest = stream.decodeStarts.values().next();
			return oldest.done === true || this.env.now() - oldest.value.started >= REMOTE_VIDEO_DECODE_BURST_US;
		}
		if (decoder.decodeQueueSize >= REMOTE_VIDEO_UNCONFIRMED_UNITS_MAX) {
			return true;
		}
		return !unit.keyframe && !this.unconfirmedFits(stream, unit);
	}

	private deferCameraUnit(stream: RemoteVideoStream, decoder: VideoDecoder, unit: RemoteVideoUnit): boolean {
		const now = this.env.now();
		const refresh = stream.cameraRefreshStarted;
		let batch = stream.deferred;
		if (batch == null) {
			const queued = decoder.decodeQueueSize;
			const oldest = stream.decodeStarts.values().next();
			if (
				unit.track !== VideoTrack.CAMERA ||
				this.pausedTargets.has(stream.targetId) ||
				this.ungrantedTargets.has(stream.targetId) ||
				stream.decodeOutputs < REMOTE_VIDEO_DECODE_STARTS_MAX ||
				queued <= VIDEO_CODEC_QUEUE_MAX ||
				queued > REMOTE_VIDEO_DECODE_STARTS_MAX ||
				stream.decodeStarts.size < queued ||
				oldest.done ||
				now < oldest.value.started ||
				unit.data.byteLength > CAMERA_DECODE_WAIT_BYTES
			) {
				return false;
			}
			const first = Math.min(oldest.value.started, refresh ?? oldest.value.started);
			let deadline = first + CAMERA_DECODE_WAIT_US;
			if (now >= deadline) {
				if (
					refresh != null ||
					unit.keyframe ||
					stream.decodeStarts.size - queued < 2 ||
					now - first >= 3 * CAMERA_DECODE_WAIT_US
				) {
					return false;
				}
				deadline = now + REMOTE_VIDEO_DECODE_BURST_US;
			}
			const timer = this.env.scheduler.setTimeout(
				() => {
					if (stream.deferred === batch) {
						this.discardDeferred(stream);
					}
				},
				Math.ceil((deadline - now) / 1_000),
			);
			batch = {units: [], deadline, timer, bytes: 0};
			stream.deferred = batch;
		}
		if (unit.keyframe) {
			stream.cameraRefreshStarted = null;
		}
		const limit =
			stream.cameraRefreshStarted == null ? REMOTE_VIDEO_DECODE_STARTS_MAX : 2 * REMOTE_VIDEO_DECODE_STARTS_MAX;
		if (
			now >= batch.deadline ||
			batch.units.length >= limit ||
			batch.bytes + unit.data.byteLength > CAMERA_DECODE_WAIT_BYTES
		) {
			this.discardDeferred(stream);
			return false;
		}
		batch.units.push({...unit, data: unit.data.slice()});
		batch.bytes += unit.data.byteLength;
		return true;
	}

	private drainDeferred(stream: RemoteVideoStream, decoder: VideoDecoder): void {
		const batch = stream.deferred;
		if (batch == null || stream.decoder !== decoder) {
			return;
		}
		while (batch.units.length > 0) {
			if (stream.awaitingKeyframe || this.env.now() >= batch.deadline) {
				this.discardDeferred(stream);
				return;
			}
			const unit = batch.units[0];
			if (this.decoderBacklogged(stream, decoder, unit)) {
				return;
			}
			batch.units.shift();
			batch.bytes -= unit.data.byteLength;
			this.submitUnit(stream, decoder, unit);
		}
		this.clearDeferred(stream);
	}

	private clearDeferred(stream: RemoteVideoStream): void {
		if (stream.deferred != null) {
			this.env.scheduler.clearTimeout(stream.deferred.timer);
			stream.deferred = null;
		}
	}

	private discardDeferred(stream: RemoteVideoStream): void {
		const batch = stream.deferred;
		if (batch == null) {
			return;
		}
		this.clearDeferred(stream);
		stream.awaitingKeyframe = true;
		for (const unit of batch.units) {
			this.dropUnit(unit);
		}
		this.requestKeyframe(stream);
	}

	private dropUnit(unit: RemoteVideoUnit): void {
		this.env.stats.remoteVideoDecodeDrops += 1;
		this.decodeDrops.add(unit.key, unit.track);
		this.env.dropped(unit.key, unit.track, 1);
	}

	private ensureStream(key: ParticipantKey, track: VideoTrack): RemoteVideoStream | null {
		const targetId = remoteVideoTargetId(participantKeyId(key), track);
		const existing = this.streams.get(targetId);
		if (existing != null) {
			return existing;
		}
		if (this.streams.size >= MEDIA_PUMP_REMOTE_VIDEO_STREAMS_MAX) {
			return null;
		}
		const stream: RemoteVideoStream = {
			targetId,
			key: {userId: key.userId, sessionId: key.sessionId},
			track,
			pacer: new RemoteVideoRenderPacer({
				now: () => this.env.now(),
				present: (frame) => this.present(targetId, frame),
				dropped: () => {
					this.env.stats.remoteVideoRenderDrops += 1;
				},
				requestDisplayFrame: () => this.displayClock.request(),
			}),
			meter: new VideoRenderMeter(),
			packets: new Map(),
			packetsReadAt: this.env.now(),
			decoder: null,
			codec: null,
			hardwareAcceleration: null,
			decodeFailed: false,
			failureReported: false,
			awaitingKeyframe: true,
			decodedFrame: false,
			deferred: null,
			cameraRefreshStarted: null,
			unconfirmed: [],
			unconfirmedBytes: 0,
			keyframeRequestedAt: null,
			keyframeRetries: 0,
			keyframeWatchSince: null,
			keyframeWatchShown: false,
			unitsSinceWatch: 0,
			blindKeyframeRequested: false,
			keyframeOnlyAnswers: 0,
			decodeInputs: 0,
			decodeOutputs: 0,
			unconfirmedKeyframeInput: null,
			decodeStarts: new Map(),
			waitingSince: null,
			unitsSincePresent: 0,
			frozen: false,
			awaitedVerdicts: [],
		};
		stream.pacer.setMinimumDelay(this.minimumDelays.get(targetId) ?? 0);
		this.streams.set(targetId, stream);
		return stream;
	}

	private configureDecoder(stream: RemoteVideoStream, codec: VoiceVideoCodecInternalName): void {
		this.closeDecoder(stream);
		const decoder = this.env.media.createVideoDecoder({
			output: (frame) => {
				if (this.streams.get(stream.targetId) !== stream || stream.decoder !== decoder) {
					frame.close();
					return;
				}
				stream.decodedFrame = true;
				stream.cameraRefreshStarted = null;
				stream.decodeOutputs += 1;
				if (stream.failureReported) {
					stream.failureReported = false;
					this.env.post({kind: MediaPumpEventKind.VIDEO_DECODE_RECOVERED, key: stream.key, track: stream.track});
				}
				if (stream.unconfirmedKeyframeInput != null && stream.decodeOutputs >= stream.unconfirmedKeyframeInput) {
					this.forgetUnconfirmed(stream);
				}
				const timing = this.decodeTiming(stream, frame.timestamp);
				this.judgeDecoded(stream, frame, timing);
				this.drainDeferred(stream, decoder);
			},
			error: (error) => this.decoderFailed(stream, decoder, codec, error),
		});
		stream.decoder = decoder;
		stream.awaitingKeyframe = true;
		stream.decodedFrame = false;
		stream.decodeInputs = 0;
		stream.decodeOutputs = 0;
		stream.decodeStarts.clear();
		try {
			decoder.configure(webVideoDecoderConfig(codec, stream.hardwareAcceleration ?? 'no-preference'));
		} catch (error) {
			this.decoderFailed(stream, decoder, codec, error);
		}
	}

	renderVerdict(request: number, render: boolean): void {
		const stream = this.verdictStreams.get(request);
		if (stream == null) {
			return;
		}
		this.verdictStreams.delete(request);
		const awaited = stream.awaitedVerdicts.find((entry) => entry.request === request);
		if (awaited == null) {
			return;
		}
		awaited.render = render;
		for (;;) {
			const head = stream.awaitedVerdicts[0];
			if (head?.render == null) {
				return;
			}
			stream.awaitedVerdicts.shift();
			this.renderJudged(stream, head.frame, head.render);
		}
	}

	private judgeDecoded(stream: RemoteVideoStream, frame: VideoFrame, timing: DecodeTiming): void {
		const width = frame.displayWidth;
		const height = frame.displayHeight;
		if (stream.awaitedVerdicts.length >= REMOTE_VIDEO_AWAITED_VERDICTS_MAX) {
			this.env.decoded(stream.key, stream.track, width, height, timing, null);
			this.renderJudged(stream, frame, false);
			return;
		}
		const request = this.nextVerdictRequest;
		this.nextVerdictRequest = request === REMOTE_VIDEO_VERDICT_REQUEST_MAX ? 1 : request + 1;
		stream.awaitedVerdicts.push({request, frame, render: null});
		this.verdictStreams.set(request, stream);
		const render = this.env.decoded(stream.key, stream.track, width, height, timing, request);
		if (render != null) {
			this.renderVerdict(request, render);
		}
	}

	private renderJudged(stream: RemoteVideoStream, frame: VideoFrame, render: boolean): void {
		if (!render) {
			frame.close();
			this.env.stats.remoteVideoRenderDrops += 1;
			return;
		}
		stream.pacer.push(frame);
	}

	private forgetAwaitedVerdicts(stream: RemoteVideoStream): void {
		for (const awaited of stream.awaitedVerdicts.splice(0)) {
			this.verdictStreams.delete(awaited.request);
			awaited.frame.close();
		}
	}

	private displayFrame(now: Micros, interval: Micros): void {
		for (const stream of Array.from(this.streams.values())) {
			stream.pacer.displayFrame(now, interval);
		}
	}

	private present(targetId: string, frame: VideoFrame): void {
		const stream = this.streams.get(targetId);
		const now = this.env.now();
		stream?.meter.rendered(now);
		if (stream != null) {
			this.thaw(stream);
			stream.waitingSince = now;
			stream.unitsSincePresent = 0;
			stream.keyframeWatchSince = now;
			stream.keyframeWatchShown = true;
			stream.unitsSinceWatch = 0;
			stream.keyframeRetries = 0;
			this.watchKeyframe(stream, now);
		}
		const rendered = this.renderer.render(targetId, frame);
		this.env.stats.remoteVideoPaintFailures += rendered.paintFailures;
		this.env.stats.remoteVideoFramePortDrops += rendered.framePortDrops;
		for (const surfaceId of rendered.firstPaintedSurfaceIds) {
			this.postSurfacePainted(surfaceId);
		}
	}

	private postSurfacePainted(surfaceId: number): void {
		this.env.post({kind: MediaPumpEventKind.REMOTE_VIDEO_SURFACE_PAINTED, surfaceId});
	}

	private decoderFailed(
		stream: RemoteVideoStream,
		decoder: VideoDecoder,
		codec: VoiceVideoCodecInternalName,
		error: unknown,
	): void {
		if (this.streams.get(stream.targetId) !== stream || stream.decoder !== decoder) {
			return;
		}
		this.closeDecoder(stream);
		const bitstream = isBitstreamDecodeError(error);
		const fallback = this.decoderFallbacks.get(codec) ?? 'no-preference';
		if (stream.hardwareAcceleration !== fallback && (!bitstream || stream.unconfirmed.length > 0)) {
			stream.hardwareAcceleration = fallback;
			this.configureDecoder(stream, codec);
			this.replayUnconfirmed(stream);
			return;
		}
		if (stream.decodedFrame && bitstream && stream.unconfirmed.length === 0) {
			this.configureDecoder(stream, codec);
			return;
		}
		this.forgetUnconfirmed(stream);
		if (bitstream) {
			this.configureDecoder(stream, codec);
			this.requestKeyframe(stream);
			return;
		}
		stream.decodeFailed = true;
		stream.failureReported = true;
		this.env.post({
			kind: MediaPumpEventKind.VIDEO_DECODE_FAILED,
			key: stream.key,
			track: stream.track,
			codec,
			errorType: getErrorDiagnosticType(error),
		});
	}

	private stopRendering(targetId: string): void {
		const stream = this.streams.get(targetId);
		if (stream == null) {
			return;
		}
		if (stream.deferred != null) {
			this.clearDeferred(stream);
			stream.awaitingKeyframe = true;
		}
		stream.meter.stopped();
		this.thaw(stream);
		stream.waitingSince = null;
		stream.keyframeWatchSince = null;
		stream.keyframeRetries = 0;
	}

	private rearm(targetId: string): void {
		const stream = this.streams.get(targetId);
		stream?.meter.stopped();
		if (stream != null) {
			this.thaw(stream);
			stream.waitingSince = null;
		}
		if (stream?.decodeFailed === true) {
			stream.decodeFailed = false;
			stream.hardwareAcceleration = null;
		}
		this.watchFromNow(targetId);
	}

	private watchFromNow(targetId: string): void {
		const stream = this.streams.get(targetId) ?? this.watchedRouteStream(targetId);
		if (stream == null) {
			return;
		}
		const now = this.env.now();
		stream.keyframeWatchSince = now;
		stream.keyframeWatchShown = false;
		stream.unitsSinceWatch = 0;
		stream.keyframeRetries = 0;
		stream.blindKeyframeRequested = false;
		stream.keyframeOnlyAnswers = 0;
		this.watchKeyframe(stream, now);
	}

	private watchedRouteStream(targetId: string): RemoteVideoStream | null {
		const route = this.routes.get(targetId);
		if (route == null || !this.targetWatched(targetId)) {
			return null;
		}
		return this.ensureStream(route.key, route.track);
	}

	private thaw(stream: RemoteVideoStream): void {
		if (!stream.frozen) {
			return;
		}
		stream.frozen = false;
		this.env.post({kind: MediaPumpEventKind.REMOTE_VIDEO_FROZEN, key: stream.key, track: stream.track, frozen: false});
	}

	private noteUnit(stream: RemoteVideoStream): void {
		stream.unitsSincePresent += 1;
		if (stream.waitingSince == null) {
			return;
		}
		const first = stream.unitsSincePresent === 1;
		if (!first && this.freezeTimer != null) {
			return;
		}
		const now = this.env.now();
		if (first && now - stream.waitingSince >= this.freezeCueMicros(stream)) {
			stream.waitingSince = now;
		}
		this.armFreezeTimer(now);
	}

	private freezeWatched(stream: RemoteVideoStream): boolean {
		return (
			!stream.frozen &&
			stream.waitingSince != null &&
			stream.unitsSincePresent > 0 &&
			!this.pausedTargets.has(stream.targetId) &&
			this.renderer.hasSurfaces(stream.targetId)
		);
	}

	private armFreezeTimer(now: Micros): void {
		let dueAt: Micros | null = null;
		for (const stream of this.streams.values()) {
			if (stream.waitingSince != null && this.freezeWatched(stream)) {
				const streamDueAt = stream.waitingSince + this.freezeCueMicros(stream);
				dueAt = dueAt == null ? streamDueAt : Math.min(dueAt, streamDueAt);
			}
		}
		if (dueAt == null || (this.freezeDueAt != null && this.freezeDueAt <= dueAt)) {
			return;
		}
		this.cancelFreezeTimer();
		this.freezeDueAt = dueAt;
		this.freezeTimer = this.env.scheduler.setTimeout(
			() => {
				this.freezeTimer = null;
				this.freezeDueAt = null;
				this.checkFreezes();
			},
			Math.max(0, (dueAt - now) / 1_000),
		);
	}

	private checkFreezes(): void {
		const now = this.env.now();
		for (const stream of Array.from(this.streams.values())) {
			if (
				stream.waitingSince == null ||
				!this.freezeWatched(stream) ||
				now - stream.waitingSince < this.freezeCueMicros(stream)
			) {
				continue;
			}
			stream.frozen = true;
			this.env.post({kind: MediaPumpEventKind.REMOTE_VIDEO_FROZEN, key: stream.key, track: stream.track, frozen: true});
			this.requestKeyframe(stream);
		}
		this.armFreezeTimer(now);
	}

	private freezeCueMicros(stream: RemoteVideoStream): Micros {
		return Math.max(REMOTE_VIDEO_FREEZE_CUE_US, stream.meter.freezeGapMicros());
	}

	private cancelFreezeTimer(): void {
		if (this.freezeTimer != null) {
			this.env.scheduler.clearTimeout(this.freezeTimer);
		}
		this.freezeTimer = null;
		this.freezeDueAt = null;
	}

	private noteDecodeStart(stream: RemoteVideoStream, timestamp: number): void {
		stream.decodeStarts.delete(timestamp);
		stream.decodeStarts.set(timestamp, {started: this.env.now(), counted: 0});
		if (stream.decodeStarts.size > REMOTE_VIDEO_DECODE_STARTS_MAX) {
			const oldest = stream.decodeStarts.keys().next();
			if (oldest.done !== true) {
				stream.decodeStarts.delete(oldest.value);
			}
		}
	}

	private decodeTiming(stream: RemoteVideoStream, timestamp: number): DecodeTiming {
		const frame = stream.decodeStarts.get(timestamp);
		stream.decodeStarts.delete(timestamp);
		const hardware = stream.hardwareAcceleration === 'prefer-hardware';
		const now = this.env.now();
		const elapsed = frame == null ? 0 : Math.max(0, now - frame.started);
		stream.meter.decoded(elapsed);
		if (hardware || frame == null || elapsed === 0) return {decodeUs: elapsed, hardware};
		const uncounted = Math.max(0, elapsed - frame.counted);
		for (const pending of stream.decodeStarts.values()) {
			if (pending.started <= frame.started) {
				pending.counted += uncounted;
			} else {
				pending.counted = Math.max(0, now - pending.started);
			}
		}
		return {decodeUs: Math.max(1, uncounted), hardware};
	}

	private decoderPreference(codec: VoiceVideoCodecInternalName): HardwareAcceleration | null {
		const known = this.decoderPreferences.get(codec);
		if (known != null) {
			return known;
		}
		if (!this.decoderProbes.has(codec)) {
			this.decoderProbes.add(codec);
			const probe = {
				isConfigSupported: (config: VideoDecoderConfig) => this.env.media.isVideoDecoderConfigSupported(config),
			};
			void Promise.all([
				supportedVideoDecoderPreference(probe, codec),
				videoDecoderDecodesInSoftware(probe, codec),
			]).then(([preference, software]) => {
				this.decoderProbes.delete(codec);
				this.decoderPreferences.set(codec, preference ?? 'no-preference');
				this.decoderFallbacks.set(codec, software ? 'prefer-software' : 'no-preference');
				for (const stream of Array.from(this.streams.values())) {
					if (stream.codec === codec && stream.decoder == null && this.streams.get(stream.targetId) === stream) {
						this.replayUnconfirmed(stream);
					}
				}
			});
		}
		return null;
	}

	private hold(stream: RemoteVideoStream, unit: RemoteVideoUnit): void {
		if (unit.keyframe) {
			this.dropUnconfirmed(stream);
		} else if (stream.unconfirmed.length === 0) {
			this.dropUnit(unit);
			this.requestKeyframe(stream);
			return;
		}
		if (!this.appendUnconfirmed(stream, unit)) {
			this.dropUnconfirmed(stream);
			this.dropUnit(unit);
			this.requestKeyframe(stream);
		}
	}

	private retain(stream: RemoteVideoStream, unit: RemoteVideoUnit): void {
		if (unit.keyframe) {
			this.forgetUnconfirmed(stream);
		} else if (stream.unconfirmed.length === 0) {
			return;
		}
		if (!this.appendUnconfirmed(stream, unit)) {
			this.forgetUnconfirmed(stream);
			return;
		}
		if (unit.keyframe) {
			stream.unconfirmedKeyframeInput = stream.decodeInputs;
		}
	}

	private unconfirmedFits(stream: RemoteVideoStream, unit: RemoteVideoUnit): boolean {
		return (
			stream.unconfirmed.length < REMOTE_VIDEO_UNCONFIRMED_UNITS_MAX &&
			stream.unconfirmedBytes + unit.data.byteLength <= REMOTE_VIDEO_UNCONFIRMED_BYTES_MAX
		);
	}

	private appendUnconfirmed(stream: RemoteVideoStream, unit: RemoteVideoUnit): boolean {
		if (!this.unconfirmedFits(stream, unit)) {
			return false;
		}
		stream.unconfirmed.push(unit);
		stream.unconfirmedBytes += unit.data.byteLength;
		return true;
	}

	private replayUnconfirmed(stream: RemoteVideoStream): void {
		const units = stream.unconfirmed;
		this.forgetUnconfirmed(stream);
		for (const unit of units) {
			this.decode(unit);
		}
	}

	private dropUnconfirmed(stream: RemoteVideoStream): void {
		for (const unit of stream.unconfirmed) {
			this.dropUnit(unit);
		}
		this.forgetUnconfirmed(stream);
	}

	private forgetUnconfirmed(stream: RemoteVideoStream): void {
		stream.unconfirmed = [];
		stream.unconfirmedBytes = 0;
		stream.unconfirmedKeyframeInput = null;
	}

	private closeDecoder(stream: RemoteVideoStream): void {
		this.clearDeferred(stream);
		const decoder = stream.decoder;
		stream.cameraRefreshStarted = null;
		stream.decoder = null;
		this.forgetAwaitedVerdicts(stream);
		stream.pacer.clear();
		if (decoder != null) {
			closeMediaResource(decoder, MediaPumpWarningOperation.VIDEO_DECODER_CLOSE, this.env.warn);
		}
	}
}
