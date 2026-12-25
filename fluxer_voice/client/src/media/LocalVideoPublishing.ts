// SPDX-License-Identifier: AGPL-3.0-or-later

import {getErrorDiagnosticType} from '../internal/ErrorDiagnostic';
import {type MediaEngineVideoScalabilityMode, MediaEngineVideoSource} from '../internal/MediaBridgeProtocolTypes';
import {fitWithinSizeLimit} from '../internal/VideoCaptureLimits';
import {VoiceVideoCodecInternalName} from '../protocol/VoiceCodecContract.generated';
import {type CpuPressure, type LayerGrant, type Micros, type VideoRtpCodec, VideoTrack} from './core/ClientCoreBinding';
import {LocalVideoPreview} from './LocalVideoPreview';
import {createWorkerVideoTrackGenerator, type WorkerVideoTrackGenerator} from './LocalVideoPreviewTrack';
import {
	MEDIA_PUMP_LOCAL_VIDEO_SPATIAL_LAYERS_MAX,
	MediaPumpEventKind,
	MediaPumpWarningOperation,
	PumpDegradation,
	type PumpEncodeLimits,
	type PumpEncoderSettings,
	type PumpEvent,
	type PumpLocalLayerGrant,
	type PumpMediaLimits,
	type PumpVideoCodecs,
	type PumpVideoEncoding,
	type PumpVideoSendStats,
} from './MediaPumpProtocol';
import type {TimeoutScheduler} from './PromiseTimeout';
import {VideoSendCounter} from './QoeCounters';
import {
	CAMERA_BACKUP_LAYER,
	cameraBackupRung,
	cameraSimulcastLadder,
	fitVideoToSourceLimits,
	screenSimulcastLadder,
} from './ScreenShareCodecNegotiationCore';
import {type PumpTrackFrames, trackFramesReadable, trackFrameVideoBuffer} from './TrackFramePort';
import type {VideoCodecLevelInput} from './VideoCodecLevels';
import {
	chunkBytes,
	closeMediaResource,
	type MediaPumpWarn,
	requirePublicationGeneration,
	VIDEO_CODEC_QUEUE_MAX,
	videoRtpCodec,
} from './VideoCodecSupport';
import {BandwidthStepDown, defaultDegradation} from './VideoEncodeFormat';
import {VideoEncoderBitrateAdjuster} from './VideoEncoderBitrateAdjuster';
import {VideoEncoderResolutionScaler} from './VideoEncoderResolutionScaler';
import {VideoFrameDropper, VideoInputFrameRate} from './VideoFrameDropper';
import {VideoFramePacer} from './VideoFramePacer';
import {
	pressureCameraScale,
	pressureScreenFramerate,
	pressureUnderLoad,
	VideoPressureStepDown,
} from './VideoPressureStepDown';
import {VideoRtpClock} from './VideoRtpClock';
import {
	type EncodedTemporalLayer,
	encodedTemporalLayer,
	supportedVideoEncoderSetup,
	type VideoEncoderHardwarePreference,
	type VideoEncoderRateMode,
	type VideoEncoderSetup,
	VideoEncoderSetupOrder,
	videoEncoderContentHint,
	videoEncoderHardwarePreferences,
	videoEncoderScalabilityModes,
	videoEncoderSetupOrder,
	type WebCodecsVideoEncoderConfig,
	webVideoEncoderConfig,
} from './WebCodecsVideoConfig';

const VIDEO_ENCODE_LOAD_WINDOW_US = 2_000_000;
const VIDEO_ENCODER_RATE_UPDATE_INTERVAL_US = 1_000_000;
const VIDEO_ENCODE_OUTPUT_ALLOWANCE_US = 500_000;
const VIDEO_ENCODE_JUDGED_SHARE_MIN = 0.5;
const VIDEO_ENCODE_DEFICIT_MAX = 0.05;
const VIDEO_ENCODE_STEADY_DEFICIT_MAX = VIDEO_ENCODE_DEFICIT_MAX / 2;
const VIDEO_ENCODE_OVERUSED_WINDOWS_MIN = 5;
const VIDEO_RATE_QUICK_RAISE_DELAY_US = 10_000_000;
const VIDEO_RATE_RAISE_DELAY_US = 40_000_000;
const VIDEO_RATE_RAISE_DELAY_MAX_US = 240_000_000;
const VIDEO_RATE_RAISE_BACKOFF_FACTOR = 2;
const VIDEO_RATE_LOWERINGS_BEFORE_BACKOFF = 4;
const VIDEO_ENCODE_PENDING_MAX = 512;
const VIDEO_STEP_DOWN_FRAME_RATES: ReadonlyArray<number> = [60, 30, 15];
const VIDEO_CAMERA_RESOLUTION_STEPS_MAX = 3;
const VIDEO_CODEC_SWITCH_OVERLAP_MAX_US = 1_000_000;
const VIDEO_READER_RETIRE_MAX_MS = 250;

export interface PublishVideoRequest {
	readonly generation: number;
	readonly source: MediaEngineVideoSource;
	readonly frames: PumpTrackFrames<VideoFrame>;
	readonly captureWidth: number;
	readonly captureHeight: number;
	readonly framerate: number;
	readonly encoding: PumpVideoEncoding;
	readonly preview: WritableStream<VideoFrame> | null;
	readonly previewInWorker: boolean;
}

export interface ReconfigureVideoRequest {
	readonly source: MediaEngineVideoSource;
	readonly generation: number;
	readonly encoding: PumpVideoEncoding;
}

export interface LocalVideoFrame extends EncodedTemporalLayer {
	readonly generation: number;
	readonly track: VideoTrack;
	readonly layer: number;
	readonly codec: VideoRtpCodec;
	readonly accessUnit: Uint8Array<ArrayBuffer>;
	readonly keyframe: boolean;
	readonly rtpTimestamp: number;
}

export interface LocalVideoOutput {
	grants(): ReadonlyArray<LayerGrant> | null;
	pushVideoFrame(frame: LocalVideoFrame): void;
	setCameraBackup(rung: number | null): void;
	videoPublished(track: VideoTrack, published: boolean): void;
	encoderConfigured(track: VideoTrack, layer: number, settings: PumpEncoderSettings | null): void;
}

export interface LocalVideoEncoderFactory {
	createVideoEncoder(init: VideoEncoderInit): VideoEncoder;
	isVideoEncoderConfigSupported(config: VideoEncoderConfig): Promise<VideoEncoderSupport>;
}

export interface LocalVideoPublishingStats {
	videoEncodeDrops: number;
	videoRateDrops: number;
}

export interface LocalVideoPublishingEnvironment {
	readonly media: LocalVideoEncoderFactory;
	readonly now: () => Micros;
	readonly stats: LocalVideoPublishingStats;
	readonly output: LocalVideoOutput;
	readonly post: (event: PumpEvent) => void;
	readonly warn: MediaPumpWarn;
	readonly scheduler: TimeoutScheduler;
	readonly createVideoTrackGenerator?: () => WorkerVideoTrackGenerator | null;
}

interface RetiringVideoEncoder {
	readonly encoder: VideoEncoder;
	readonly sinceUs: number;
	readonly scalabilityMode: MediaEngineVideoScalabilityMode | null;
}

interface LocalVideoLayer {
	readonly layer: number;
	grant: LayerGrant;
	limitActive: boolean;
	scale: number;
	copies: number | null;
	codec: VoiceVideoCodecInternalName;
	encoder: VideoEncoder;
	delivering: boolean;
	retiring: RetiringVideoEncoder | null;
	probing: boolean;
	hardwareAcceleration: VideoEncoderHardwarePreference;
	bitrateMode: VideoEncoderRateMode;
	scalabilityModes: ReadonlyArray<MediaEngineVideoScalabilityMode | null>;
	scalabilityMode: MediaEngineVideoScalabilityMode | null;
	config: WebCodecsVideoEncoderConfig;
	applied: WebCodecsVideoEncoderConfig | null;
	targetBitrateBps: number | null;
	forceKeyframe: boolean;
	dropper: VideoFrameDropper;
	adjuster: VideoEncoderBitrateAdjuster;
	resolution: VideoEncoderResolutionScaler;
	encoderBitrateBps: number | null;
	rateUpdatedUs: number | null;
}

interface CameraBackupTarget {
	readonly grant: LayerGrant;
	readonly scale: number;
	readonly copies: number;
}

interface VideoCapture {
	readonly captureWidth: number;
	readonly captureHeight: number;
	readonly framerate: number;
}

interface VideoEncodeSubmission {
	readonly layer: number;
	readonly timestampUs: number;
	readonly submittedUs: number;
	readonly bandwidthLimited: boolean;
	encoded: boolean;
}

interface VideoEncodeLoad {
	windowStartUs: number | null;
	readonly submissions: Array<VideoEncodeSubmission>;
	readonly pending: Map<number, VideoEncodeSubmission>;
}

interface VideoRateAdaptation {
	loweredFramerate: number | null;
	resolutionSteps: number;
	framerateNext: boolean;
	readonly bandwidth: BandwidthStepDown;
	lastLoweredUs: number | null;
	lastRaisedUs: number | null;
	raiseDelayUs: number;
	quickRaise: boolean;
	lowerings: number;
	overusedWindows: number;
	steadySinceUs: number | null;
}

interface VideoPublisher {
	readonly generation: number;
	readonly source: MediaEngineVideoSource;
	readonly track: VideoTrack;
	readonly reader: ReadableStreamDefaultReader<VideoFrame>;
	readonly preview: LocalVideoPreview | null;
	readonly layers: Array<LocalVideoLayer>;
	backup: LocalVideoLayer | null;
	readonly capture: VideoCapture;
	readonly load: VideoEncodeLoad;
	encoding: PumpVideoEncoding;
	adaptation: VideoRateAdaptation;
	degradation: PumpDegradation;
	readonly framePacer: VideoFramePacer;
	readonly inputFrameRate: VideoInputFrameRate;
	inputFramerate: number | null;
}

function resetRateControl(layer: LocalVideoLayer): void {
	layer.dropper = new VideoFrameDropper();
	layer.adjuster = new VideoEncoderBitrateAdjuster();
	layer.rateUpdatedUs = null;
}

export function grantsWithLayerLimits(
	grants: ReadonlyArray<LayerGrant> | null,
	track: VideoTrack,
	limits: ReadonlyArray<PumpLocalLayerGrant>,
): ReadonlyArray<LayerGrant> | null {
	return (
		grants?.map((grant) => {
			const limit = grant.track === track ? limits.find((candidate) => candidate.layer === grant.layer) : undefined;
			return limit == null ? grant : layerGrantOf(track, limit);
		}) ?? null
	);
}

export function localLayerGrants(limits: PumpMediaLimits, track: VideoTrack): ReadonlyArray<PumpLocalLayerGrant> {
	const source = limits.sources.find((candidate) => candidate.source === track);
	return limits.layers
		.filter((limit) => limit.track === track)
		.map((limit) => ({
			layer: limit.layer,
			maxBitrateBps: limit.maxBitrateBps,
			maxFramerate: limit.maxFramerate,
			maxPixels: limit.maxPixels,
			maxLongEdge: limit.maxLongEdge,
			active: limit.active && (source?.active ?? true),
		}));
}

function layerGrantOf(track: VideoTrack, limit: PumpLocalLayerGrant): LayerGrant {
	return {
		track,
		layer: limit.layer,
		maxBitrateBps: limit.maxBitrateBps,
		maxFramerate: limit.maxFramerate,
		maxPixels: limit.maxPixels,
		maxLongEdge: limit.maxLongEdge,
	};
}

export function videoTrackForSource(source: MediaEngineVideoSource): VideoTrack {
	return source === VideoTrack.SCREEN ? VideoTrack.SCREEN : VideoTrack.CAMERA;
}

function evenDimension(value: number): number {
	return Math.max(2, Math.round(value / 2) * 2);
}

function ladderScale(track: VideoTrack, layerIndex: number, layerCount: number): number {
	const ladder = track === VideoTrack.SCREEN ? screenSimulcastLadder() : cameraSimulcastLadder();
	const rung = ladder[layerCount - 1 - layerIndex];
	if (rung != null) {
		return rung.scaleResolutionDownBy;
	}
	return 2 ** (layerCount - 1 - layerIndex);
}

function publisherLayers(publisher: VideoPublisher): Array<LocalVideoLayer> {
	return publisher.backup == null ? publisher.layers : [...publisher.layers, publisher.backup];
}

function highestLiveLayer(publisher: VideoPublisher): LocalVideoLayer | null {
	for (let index = publisher.layers.length - 1; index >= 0; index -= 1) {
		const layer = publisher.layers[index];
		if (
			layer?.limitActive === true &&
			layer.targetBitrateBps !== 0 &&
			!layer.probing &&
			layer.encoder.state === 'configured'
		) {
			return layer;
		}
	}
	return null;
}

function newRateAdaptation(): VideoRateAdaptation {
	return {
		loweredFramerate: null,
		resolutionSteps: 0,
		framerateNext: true,
		bandwidth: new BandwidthStepDown(),
		lastLoweredUs: null,
		lastRaisedUs: null,
		raiseDelayUs: VIDEO_RATE_RAISE_DELAY_US,
		quickRaise: false,
		lowerings: 0,
		overusedWindows: 0,
		steadySinceUs: null,
	};
}

function resetEncodeLoad(load: VideoEncodeLoad): void {
	load.windowStartUs = null;
	load.submissions.length = 0;
	load.pending.clear();
}

function sameScalabilityModes(
	left: ReadonlyArray<MediaEngineVideoScalabilityMode | null>,
	right: ReadonlyArray<MediaEngineVideoScalabilityMode | null>,
): boolean {
	return left.length === right.length && left.every((mode, index) => mode === right[index]);
}

function sameEncoderFormat(applied: WebCodecsVideoEncoderConfig | null, next: WebCodecsVideoEncoderConfig): boolean {
	return (
		applied != null &&
		applied.codec === next.codec &&
		applied.width === next.width &&
		applied.height === next.height &&
		applied.bitrate === next.bitrate &&
		applied.framerate === next.framerate &&
		applied.hardwareAcceleration === next.hardwareAcceleration &&
		applied.bitrateMode === next.bitrateMode &&
		applied.scalabilityMode === next.scalabilityMode &&
		applied.contentHint === next.contentHint
	);
}

function raisesBitrateOnly(applied: WebCodecsVideoEncoderConfig, next: WebCodecsVideoEncoderConfig): boolean {
	return (
		(next.bitrate ?? 0) > (applied.bitrate ?? 0) && sameEncoderFormat(applied, {...next, bitrate: applied.bitrate})
	);
}

function pixelLimitRaised(previous: number | null, next: number | null): boolean {
	return previous != null && (next == null || next > previous);
}

function layerGrantsRaised(
	previous: ReadonlyArray<PumpLocalLayerGrant>,
	next: ReadonlyArray<PumpLocalLayerGrant>,
): boolean {
	return next.some((grant) => {
		const before = previous.find((candidate) => candidate.layer === grant.layer);
		return (
			before == null ||
			(grant.active && !before.active) ||
			grant.maxBitrateBps > before.maxBitrateBps ||
			grant.maxFramerate > before.maxFramerate ||
			pixelLimitRaised(before.maxPixels, grant.maxPixels) ||
			pixelLimitRaised(before.maxLongEdge, grant.maxLongEdge)
		);
	});
}

function bandwidthLimitsLayer(publisher: VideoPublisher, layer: LocalVideoLayer): boolean {
	const target = layer.targetBitrateBps;
	const ceiling = Math.min(layer.grant.maxBitrateBps, publisher.encoding.maxBitrateBps ?? layer.grant.maxBitrateBps);
	return target != null && target > 0 && target < ceiling;
}

export class LocalVideoPublishing {
	private readonly publishers = new Map<VideoTrack, VideoPublisher>();
	private readonly retiringReaders = new Set<Promise<void>>();
	private readonly sends = new Map<VideoTrack, VideoSendCounter>();
	private videoCodecs: PumpVideoCodecs = Object.freeze({
		generation: 0,
		camera: VoiceVideoCodecInternalName.VP8,
		screen: VoiceVideoCodecInternalName.VP8,
		backup: null,
		backupQuality: null,
	});
	private reportedBackupRung: number | null = null;
	private readonly layerLimits = new Map<VideoTrack, ReadonlyArray<PumpLocalLayerGrant>>();
	private readonly encodeLimits = new Map<VideoTrack, PumpEncodeLimits>();
	private readonly rtpClocks = new Map<VideoTrack, VideoRtpClock>();
	private readonly pressure = new VideoPressureStepDown();

	constructor(private readonly env: LocalVideoPublishingEnvironment) {}

	setCpuPressure(pressure: CpuPressure): void {
		const wasUnderLoad = pressureUnderLoad(this.pressure.pressure);
		if (this.pressure.observe(pressure, this.env.now())) {
			this.applyPressure();
		}
		if (!wasUnderLoad && pressureUnderLoad(pressure)) {
			for (const publisher of this.publishers.values()) {
				for (const layer of publisherLayers(publisher)) {
					this.reprobeUnderPressure(publisher, layer);
				}
			}
		}
	}

	private reprobeUnderPressure(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		const order = videoEncoderSetupOrder(this.layerCeiling(publisher, layer.scale).height, true);
		if (
			order !== VideoEncoderSetupOrder.HARDWARE_FIRST ||
			layer.probing ||
			layer.encoder.state !== 'configured' ||
			layer.hardwareAcceleration === 'prefer-hardware'
		) {
			return;
		}
		const encoder = layer.encoder;
		void supportedVideoEncoderSetup(
			{isConfigSupported: (config) => this.env.media.isVideoEncoderConfigSupported(config)},
			this.hardwarePreferences(publisher, layer),
			layer.scalabilityModes,
			(setup) => this.layerConfig(publisher, layer, layer.targetBitrateBps, setup),
			order,
		).then((setup) => {
			if (
				setup?.hardwareAcceleration !== 'prefer-hardware' ||
				layer.encoder !== encoder ||
				layer.probing ||
				encoder.state !== 'configured' ||
				!this.publishing(publisher) ||
				!pressureUnderLoad(this.pressure.pressure)
			) {
				return;
			}
			this.switchLayerCodec(publisher, layer, layer.codec);
		});
	}

	private applyPressure(): void {
		for (const publisher of this.publishers.values()) {
			for (const layer of publisherLayers(publisher)) {
				this.reconfigureLayer(publisher, layer);
			}
		}
	}

	setLayerLimits(track: VideoTrack, limits: ReadonlyArray<PumpLocalLayerGrant>): void {
		const previous = this.layerLimits.get(track);
		this.layerLimits.set(track, limits);
		const publisher = this.publishers.get(track);
		if (publisher != null) {
			if (previous != null && layerGrantsRaised(previous, limits)) {
				publisher.adaptation.bandwidth.reset();
			}
			this.applyPublisherLimits(publisher);
		}
		if (track === VideoTrack.CAMERA) {
			this.syncCameraBackup(false);
		}
	}

	setEncodeLimits(track: VideoTrack, limits: PumpEncodeLimits): void {
		this.encodeLimits.set(track, limits);
		const publisher = this.publishers.get(track);
		if (publisher != null) {
			this.applyPublisherLimits(publisher);
		}
	}

	setVideoCodecs(codecs: PumpVideoCodecs): void {
		this.videoCodecs = codecs;
		for (const publisher of this.publishers.values()) {
			const codec = this.trackCodec(publisher.track);
			for (const layer of publisher.layers) {
				if (layer.codec !== codec) {
					this.switchLayerCodec(publisher, layer, codec);
				}
			}
		}
		this.syncCameraBackup(true);
	}

	publishVideo(request: PublishVideoRequest): void {
		requirePublicationGeneration(request.generation);
		const track = videoTrackForSource(request.source);
		this.removePublisher(track);
		const reader = trackFramesReadable(request.frames, trackFrameVideoBuffer(request.framerate)).getReader();
		const localGrants = this.env.output.grants();
		if (localGrants == null) {
			this.retireReader(reader);
			request.preview?.abort().catch(() => {});
			this.reportCameraBackup(false);
			return;
		}
		const grants = localGrants
			.filter((grant) => grant.track === track && !(track === VideoTrack.CAMERA && grant.layer === CAMERA_BACKUP_LAYER))
			.sort((left, right) => left.layer - right.layer)
			.slice(0, MEDIA_PUMP_LOCAL_VIDEO_SPATIAL_LAYERS_MAX);
		const publisher: VideoPublisher = {
			generation: request.generation,
			source: request.source,
			track,
			reader,
			preview: this.previewFor(track, request),
			layers: [],
			backup: null,
			capture: {
				captureWidth: request.captureWidth,
				captureHeight: request.captureHeight,
				framerate: request.framerate,
			},
			load: {windowStartUs: null, submissions: [], pending: new Map()},
			encoding: request.encoding,
			adaptation: newRateAdaptation(),
			degradation: this.sourceDegradation(track),
			framePacer: new VideoFramePacer(),
			inputFrameRate: new VideoInputFrameRate(),
			inputFramerate: null,
		};
		const codec = this.trackCodec(track);
		try {
			for (let index = 0; index < grants.length; index += 1) {
				const grant = grants[index];
				if (grant != null) {
					publisher.layers.push(this.createLayer(publisher, grant, ladderScale(track, index, grants.length), codec));
				}
			}
		} catch (error) {
			this.releasePublisher(publisher);
			this.reportCameraBackup(false);
			throw error;
		}
		this.publishers.set(track, publisher);
		this.env.output.videoPublished(track, true);
		this.applyPublisherLimits(publisher);
		if (track === VideoTrack.CAMERA) {
			this.syncCameraBackup(false);
		}
		void this.readVideo(publisher);
	}

	reconfigureVideo(request: ReconfigureVideoRequest): void {
		const publisher = this.publishers.get(videoTrackForSource(request.source));
		if (publisher == null || publisher.generation !== request.generation) {
			return;
		}
		const previous = publisher.encoding;
		publisher.encoding = request.encoding;
		publisher.adaptation = newRateAdaptation();
		this.configureLayers(publisher, previous);
		this.env.post({
			kind: MediaPumpEventKind.LOCAL_VIDEO_RATE_RESET,
			source: publisher.source,
			generation: publisher.generation,
		});
	}

	unpublishVideo(source: MediaEngineVideoSource): void {
		const track = videoTrackForSource(source);
		this.removePublisher(track);
		if (track === VideoTrack.CAMERA) {
			this.reportCameraBackup(false);
		}
	}

	applyTargetBitrate(track: VideoTrack, layerIndex: number, bps: number): void {
		const publisher = this.publishers.get(track);
		const layer =
			publisher == null ? undefined : publisherLayers(publisher).find((candidate) => candidate.layer === layerIndex);
		if (publisher == null || layer == null || (layer.encoder.state !== 'configured' && !layer.probing)) {
			return;
		}
		const stopped = layer.targetBitrateBps === 0;
		layer.targetBitrateBps = Math.max(0, bps);
		if (layer.targetBitrateBps === 0 || layer.probing) {
			return;
		}
		if (stopped) {
			layer.forceKeyframe = true;
			resetRateControl(layer);
		}
		const bitrate = this.layerConfig(publisher, layer, layer.targetBitrateBps, layer).bitrate;
		if (layer.config.bitrate === bitrate) {
			return;
		}
		layer.config = {...layer.config, bitrate};
	}

	requestKeyframe(track: VideoTrack, layerIndex: number): void {
		const publisher = this.publishers.get(track);
		const layer =
			publisher == null ? undefined : publisherLayers(publisher).find((candidate) => candidate.layer === layerIndex);
		if (layer != null) {
			layer.forceKeyframe = true;
		}
	}

	publishedTracks(): Array<VideoTrack> {
		return [...this.publishers.keys()];
	}

	destroy(): void {
		for (const source of [VideoTrack.CAMERA, VideoTrack.SCREEN]) {
			this.unpublishVideo(source);
		}
	}

	discardVideo(request: PublishVideoRequest): void {
		this.retireReader(trackFramesReadable(request.frames, trackFrameVideoBuffer(request.framerate)).getReader());
		request.preview?.abort().catch(() => {});
	}

	readersRetired(): Promise<void> {
		return Promise.all(this.retiringReaders).then(() => {});
	}

	private sourceDegradation(track: VideoTrack): PumpDegradation {
		return this.encodeLimits.get(track)?.degradation ?? defaultDegradation(track === VideoTrack.SCREEN);
	}

	private applyPublisherLimits(publisher: VideoPublisher): void {
		const encode = this.encodeLimits.get(publisher.track);
		const limits = this.layerLimits.get(publisher.track) ?? [];
		publisher.degradation = this.sourceDegradation(publisher.track);
		for (const layer of publisher.layers) {
			const limit = limits.find((candidate) => candidate.layer === layer.layer);
			const active = (limit?.active ?? true) && (encode?.active ?? true);
			const resumed = active && !layer.limitActive;
			if (limit != null) {
				layer.grant = layerGrantOf(publisher.track, limit);
			}
			if (!active && layer.limitActive) {
				this.env.output.encoderConfigured(publisher.track, layer.layer, null);
			}
			layer.limitActive = active;
			if (resumed) {
				layer.forceKeyframe = true;
				resetRateControl(layer);
			}
			const pending = this.reconfigureLayer(publisher, layer);
			if (resumed && !pending && layer.encoder.state === 'configured' && !layer.probing) {
				this.reportEncoder(publisher, layer);
			}
		}
	}

	private reconfigureLayer(publisher: VideoPublisher, layer: LocalVideoLayer): boolean {
		layer.config = this.layerConfig(publisher, layer, layer.targetBitrateBps, layer);
		if (layer.encoder.state === 'closed' || layer.probing) {
			return false;
		}
		layer.dropper.setRates(
			(layer.config.bitrate ?? layer.grant.maxBitrateBps) / 1_000,
			layer.config.framerate ?? publisher.capture.framerate,
		);
		return !sameEncoderFormat(layer.applied, layer.config);
	}

	private previewFor(track: VideoTrack, request: PublishVideoRequest): LocalVideoPreview | null {
		if (request.preview != null) {
			return this.createPreview(track, request.generation, request.preview, null);
		}
		if (!request.previewInWorker) {
			return null;
		}
		const generator = (this.env.createVideoTrackGenerator ?? createWorkerVideoTrackGenerator)();
		return generator == null
			? null
			: this.createPreview(track, request.generation, generator.writable, generator.track);
	}

	private createPreview(
		track: VideoTrack,
		generation: number,
		writable: WritableStream<VideoFrame>,
		generated: MediaStreamTrack | null,
	): LocalVideoPreview {
		return new LocalVideoPreview(
			writable,
			() => {
				const publisher = this.publishers.get(track);
				if (publisher?.generation === generation) {
					this.env.post({
						kind: MediaPumpEventKind.LOCAL_VIDEO_PREVIEW_READY,
						source: publisher.source,
						generation,
						track: generated,
					});
				} else {
					generated?.stop();
				}
			},
			() => generated?.stop(),
		);
	}

	private trackCodec(track: VideoTrack): VoiceVideoCodecInternalName {
		return track === VideoTrack.SCREEN ? this.videoCodecs.screen : this.videoCodecs.camera;
	}

	private syncCameraBackup(report: boolean): void {
		const publisher = this.publishers.get(VideoTrack.CAMERA);
		const codecs = this.videoCodecs;
		const target = codecs.backup == null ? null : this.cameraBackupTarget(codecs.backupQuality);
		if (publisher != null && publisher.backup != null && (codecs.backup == null || target == null)) {
			this.closeLayer(publisher.backup);
			publisher.backup = null;
		} else if (publisher != null && publisher.backup != null && codecs.backup != null && target != null) {
			this.retargetCameraBackup(publisher, publisher.backup, codecs.backup, target);
		} else if (publisher != null && publisher.backup == null && codecs.backup != null && target != null) {
			publisher.backup = this.createCameraBackup(publisher, codecs.backup, target);
		}
		this.reportCameraBackup(report);
	}

	private cameraBackupTarget(quality: number): CameraBackupTarget | null {
		const grants = this.env.output.grants();
		const backup = grants?.find((grant) => grant.track === VideoTrack.CAMERA && grant.layer === CAMERA_BACKUP_LAYER);
		const {layer, rung} = cameraBackupRung(quality);
		const copied = grants?.find((grant) => grant.track === VideoTrack.CAMERA && grant.layer === layer);
		if (backup == null || copied == null) {
			return null;
		}
		return {
			grant: {
				...backup,
				maxBitrateBps: Math.min(backup.maxBitrateBps, copied.maxBitrateBps),
				maxFramerate: Math.min(backup.maxFramerate, copied.maxFramerate),
			},
			scale: rung.scaleResolutionDownBy,
			copies: layer,
		};
	}

	private retargetCameraBackup(
		publisher: VideoPublisher,
		backup: LocalVideoLayer,
		codec: VoiceVideoCodecInternalName,
		target: CameraBackupTarget,
	): void {
		const moved = backup.copies !== target.copies;
		const previousHeight = this.layerCeiling(publisher, backup.scale).height;
		backup.grant = target.grant;
		backup.scale = target.scale;
		backup.copies = target.copies;
		if (backup.codec !== codec) {
			this.switchLayerCodec(publisher, backup, codec);
			return;
		}
		if (!moved) {
			return;
		}
		if (backup.encoder.state !== 'closed' && this.changesEncoderKind(publisher, backup, previousHeight)) {
			this.switchLayerCodec(publisher, backup, codec);
			return;
		}
		backup.config = this.layerConfig(publisher, backup, backup.targetBitrateBps, backup);
		backup.forceKeyframe = true;
		resetRateControl(backup);
	}

	private reportCameraBackup(always: boolean): void {
		const rung = this.publishers.get(VideoTrack.CAMERA)?.backup?.copies ?? null;
		const active = rung != null;
		const changed = active !== (this.reportedBackupRung != null);
		if (rung !== this.reportedBackupRung) {
			this.reportedBackupRung = rung;
			this.env.output.setCameraBackup(rung);
		}
		if (changed || always) {
			this.env.post({
				kind: MediaPumpEventKind.LOCAL_CAMERA_BACKUP,
				codecGeneration: this.videoCodecs.generation,
				active,
			});
		}
	}

	private createCameraBackup(
		publisher: VideoPublisher,
		codec: VoiceVideoCodecInternalName,
		target: CameraBackupTarget,
	): LocalVideoLayer | null {
		try {
			const backup = this.createLayer(publisher, target.grant, target.scale, codec);
			backup.copies = target.copies;
			return backup;
		} catch (error) {
			this.env.warn(MediaPumpWarningOperation.VIDEO_ENCODER, error);
			return null;
		}
	}

	private switchLayerCodec(
		publisher: VideoPublisher,
		layer: LocalVideoLayer,
		codec: VoiceVideoCodecInternalName,
	): void {
		if (layer === publisher.layers.at(-1)) {
			resetEncodeLoad(publisher.load);
		}
		this.retireEncoder(layer);
		layer.codec = codec;
		layer.resolution = new VideoEncoderResolutionScaler();
		layer.scalabilityModes = this.scalabilityModes(publisher, codec);
		layer.scalabilityMode = layer.scalabilityModes[0] ?? null;
		layer.hardwareAcceleration = this.hardwarePreferences(publisher, layer)[0] ?? 'no-preference';
		layer.bitrateMode = 'constant';
		layer.config = this.layerConfig(publisher, layer, layer.targetBitrateBps, layer);
		this.installEncoder(publisher, layer);
		this.setUpEncoder(publisher, layer);
	}

	private installEncoder(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		layer.encoder = this.createEncoder(publisher, layer.layer, layer.codec);
		layer.applied = null;
		layer.delivering = false;
		layer.forceKeyframe = true;
		resetRateControl(layer);
	}

	private retireEncoder(layer: LocalVideoLayer): void {
		if (!layer.delivering || layer.encoder.state !== 'configured') {
			this.closeEncoder(layer.encoder);
			return;
		}
		if (layer.retiring != null) {
			this.closeEncoder(layer.retiring.encoder);
		}
		layer.retiring = {encoder: layer.encoder, sinceUs: this.env.now(), scalabilityMode: layer.scalabilityMode};
	}

	private endRetiring(layer: LocalVideoLayer): void {
		const retiring = layer.retiring;
		if (retiring == null) {
			return;
		}
		layer.retiring = null;
		this.closeEncoder(retiring.encoder);
	}

	private closeLayer(layer: LocalVideoLayer): void {
		this.endRetiring(layer);
		this.closeEncoder(layer.encoder);
	}

	private createLayer(
		publisher: VideoPublisher,
		grant: LayerGrant,
		scale: number,
		codec: VoiceVideoCodecInternalName,
	): LocalVideoLayer {
		const scalabilityModes = this.scalabilityModes(publisher, codec);
		const scalabilityMode = scalabilityModes[0] ?? null;
		const resolution = new VideoEncoderResolutionScaler();
		const setup: VideoEncoderSetup = {
			hardwareAcceleration:
				videoEncoderHardwarePreferences(codec, this.layerCeiling(publisher, scale).height)[0] ?? 'no-preference',
			bitrateMode: 'constant',
			scalabilityMode,
		};
		const layer: LocalVideoLayer = {
			layer: grant.layer,
			grant,
			limitActive: true,
			scale,
			copies: null,
			codec,
			encoder: this.createEncoder(publisher, grant.layer, codec),
			delivering: false,
			retiring: null,
			probing: false,
			hardwareAcceleration: setup.hardwareAcceleration,
			bitrateMode: setup.bitrateMode,
			scalabilityModes,
			scalabilityMode: setup.scalabilityMode,
			config: this.layerConfig(publisher, {grant, scale, codec, resolution}, null, setup),
			applied: null,
			targetBitrateBps: null,
			forceKeyframe: true,
			dropper: new VideoFrameDropper(),
			adjuster: new VideoEncoderBitrateAdjuster(),
			resolution,
			encoderBitrateBps: null,
			rateUpdatedUs: null,
		};
		this.setUpEncoder(publisher, layer);
		return layer;
	}

	private setUpEncoder(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		const encoder = layer.encoder;
		layer.probing = true;
		void supportedVideoEncoderSetup(
			{isConfigSupported: (config) => this.env.media.isVideoEncoderConfigSupported(config)},
			this.hardwarePreferences(publisher, layer),
			layer.scalabilityModes,
			(setup) => this.layerConfig(publisher, layer, layer.targetBitrateBps, setup),
			videoEncoderSetupOrder(
				this.layerCeiling(publisher, layer.scale).height,
				pressureUnderLoad(this.pressure.pressure),
			),
		).then((setup) => {
			if (layer.encoder !== encoder || encoder.state !== 'unconfigured' || !this.publishing(publisher)) {
				return;
			}
			layer.probing = false;
			layer.hardwareAcceleration = setup?.hardwareAcceleration ?? 'no-preference';
			layer.bitrateMode = setup?.bitrateMode ?? 'constant';
			layer.scalabilityMode = setup == null ? (layer.scalabilityModes.at(-1) ?? null) : setup.scalabilityMode;
			layer.config = this.layerConfig(publisher, layer, layer.targetBitrateBps, layer);
			layer.forceKeyframe = true;
			this.configureEncoder(publisher, layer);
		});
	}

	private createEncoder(
		publisher: VideoPublisher,
		layerIndex: number,
		codec: VoiceVideoCodecInternalName,
	): VideoEncoder {
		const encoder = this.env.media.createVideoEncoder({
			output: (chunk, metadata) => this.onChunk(publisher, layerIndex, codec, encoder, chunk, metadata),
			error: (error) => this.encoderFailed(publisher, encoder, error),
		});
		return encoder;
	}

	private encoderFailed(publisher: VideoPublisher, encoder: VideoEncoder, error: unknown): void {
		if (publisher.layers.at(-1)?.encoder === encoder) {
			resetEncodeLoad(publisher.load);
		}
		this.env.warn(MediaPumpWarningOperation.VIDEO_ENCODER, error);
		const retired = publisherLayers(publisher).find((candidate) => candidate.retiring?.encoder === encoder);
		if (retired != null) {
			this.endRetiring(retired);
			return;
		}
		const layer = publisherLayers(publisher).find((candidate) => candidate.encoder === encoder);
		if (layer == null || !this.publishing(publisher)) {
			return;
		}
		const preferences = this.encoderFallbacks(publisher, layer);
		const current = preferences.indexOf(layer.hardwareAcceleration);
		const fallback = current < 0 ? undefined : preferences[current + 1];
		if (fallback == null) {
			this.encoderExhausted(publisher, layer, error);
			return;
		}
		this.closeEncoder(encoder);
		layer.hardwareAcceleration = fallback;
		layer.resolution = new VideoEncoderResolutionScaler();
		layer.config = this.layerConfig(publisher, layer, layer.targetBitrateBps, layer);
		this.installEncoder(publisher, layer);
		this.configureEncoder(publisher, layer);
	}

	private encoderFallbacks(
		publisher: VideoPublisher,
		layer: LocalVideoLayer,
	): ReadonlyArray<VideoEncoderHardwarePreference> {
		const preferences = this.hardwarePreferences(publisher, layer);
		if (layer === publisher.backup || preferences.includes('prefer-software')) {
			return preferences;
		}
		return [...preferences, 'prefer-software'];
	}

	private encoderExhausted(publisher: VideoPublisher, layer: LocalVideoLayer, error: unknown): void {
		if (layer === publisher.backup) {
			this.dropCameraBackup(publisher);
			return;
		}
		this.unpublishVideo(publisher.source);
		this.env.post({
			kind: MediaPumpEventKind.LOCAL_VIDEO_ENCODE_FAILED,
			source: publisher.source,
			generation: publisher.generation,
			detail: getErrorDiagnosticType(error),
			codecs: [],
		});
	}

	private dropCameraBackup(publisher: VideoPublisher): void {
		const backup = publisher.backup;
		if (backup == null) {
			return;
		}
		publisher.backup = null;
		this.closeLayer(backup);
		this.reportCameraBackup(false);
	}

	private layerSize(
		publisher: VideoPublisher,
		{grant, scale, resolution}: Pick<LocalVideoLayer, 'grant' | 'scale' | 'resolution'>,
		resolutionSteps: number,
	): {readonly width: number; readonly height: number} {
		const {capture, encoding, adaptation} = publisher;
		const senderScale = Math.max(1, encoding.scaleResolutionDownBy ?? 1);
		const encode = this.encodeLimits.get(publisher.track) ?? null;
		const top = fitVideoToSourceLimits(
			publisher.source,
			evenDimension(capture.captureWidth / senderScale),
			evenDimension(capture.captureHeight / senderScale),
			encode,
		);
		const shortEdgeCap = adaptation.bandwidth.caps.shortEdge;
		const shortEdge = Math.min(top.width, top.height);
		const bandwidthScale =
			(shortEdgeCap == null || shortEdge <= shortEdgeCap ? 1 : shortEdgeCap / shortEdge) * resolution.scale();
		const pressureScale =
			publisher.track === VideoTrack.CAMERA
				? pressureCameraScale((shortEdge * bandwidthScale) / scale, resolutionSteps)
				: 1;
		return fitWithinSizeLimit(
			evenDimension((top.width * bandwidthScale * pressureScale) / scale),
			evenDimension((top.height * bandwidthScale * pressureScale) / scale),
			{maxPixels: grant.maxPixels ?? null, maxLongEdge: grant.maxLongEdge ?? null},
		);
	}

	private layerConfig(
		publisher: VideoPublisher,
		{grant, scale, codec, resolution}: Pick<LocalVideoLayer, 'grant' | 'scale' | 'codec' | 'resolution'>,
		targetBitrateBps: number | null,
		{hardwareAcceleration, bitrateMode, scalabilityMode}: VideoEncoderSetup,
	): WebCodecsVideoEncoderConfig {
		const {capture, encoding, adaptation} = publisher;
		const encode = this.encodeLimits.get(publisher.track) ?? null;
		const size = this.layerSize(publisher, {grant, scale, resolution}, adaptation.resolutionSteps);
		return webVideoEncoderConfig({
			codec,
			width: size.width,
			height: size.height,
			bitrateBps: Math.min(
				grant.maxBitrateBps,
				encoding.maxBitrateBps ?? grant.maxBitrateBps,
				targetBitrateBps == null || targetBitrateBps === 0 ? grant.maxBitrateBps : targetBitrateBps,
			),
			framerate: Math.min(
				grant.maxFramerate,
				encoding.maxFramerate ?? capture.framerate,
				capture.framerate,
				adaptation.loweredFramerate ?? capture.framerate,
				adaptation.bandwidth.caps.framerate ?? capture.framerate,
				encode?.maxFramerate || capture.framerate,
				publisher.track === VideoTrack.SCREEN
					? pressureScreenFramerate(capture.framerate, this.pressure.steps)
					: capture.framerate,
			),
			scalabilityMode,
			contentHint: videoEncoderContentHint(publisher.source, encoding.contentHint),
			hardwareAcceleration,
			bitrateMode,
			levelCeiling: this.layerCeiling(publisher, scale),
		});
	}

	private layerCeiling(
		publisher: VideoPublisher,
		scale: number,
		encoding: PumpVideoEncoding = publisher.encoding,
	): VideoCodecLevelInput {
		const {capture} = publisher;
		const senderScale = Math.max(1, encoding.scaleResolutionDownBy ?? 1);
		const full = fitVideoToSourceLimits(
			publisher.source,
			evenDimension(capture.captureWidth / senderScale),
			evenDimension(capture.captureHeight / senderScale),
		);
		return {
			width: evenDimension(full.width / scale),
			height: evenDimension(full.height / scale),
			framerate: capture.framerate,
		};
	}

	private hardwarePreferences(
		publisher: VideoPublisher,
		layer: LocalVideoLayer,
	): ReadonlyArray<VideoEncoderHardwarePreference> {
		return videoEncoderHardwarePreferences(layer.codec, this.layerCeiling(publisher, layer.scale).height);
	}

	private changesEncoderKind(publisher: VideoPublisher, layer: LocalVideoLayer, previousHeight: number): boolean {
		const next = this.hardwarePreferences(publisher, layer)[0];
		return (
			videoEncoderHardwarePreferences(layer.codec, previousHeight)[0] !== next && layer.hardwareAcceleration !== next
		);
	}

	private scalabilityModes(
		publisher: VideoPublisher,
		codec: VoiceVideoCodecInternalName,
	): ReadonlyArray<MediaEngineVideoScalabilityMode | null> {
		return videoEncoderScalabilityModes(codec, publisher.encoding.scalabilityMode);
	}

	private configureLayers(publisher: VideoPublisher, previous: PumpVideoEncoding): void {
		for (const layer of publisherLayers(publisher)) {
			const scalabilityModes = this.scalabilityModes(publisher, layer.codec);
			const previousHeight = this.layerCeiling(publisher, layer.scale, previous).height;
			if (
				!sameScalabilityModes(layer.scalabilityModes, scalabilityModes) ||
				(layer.encoder.state !== 'closed' && this.changesEncoderKind(publisher, layer, previousHeight))
			) {
				this.switchLayerCodec(publisher, layer, layer.codec);
				continue;
			}
			layer.config = this.layerConfig(publisher, layer, layer.targetBitrateBps, layer);
			resetRateControl(layer);
			layer.forceKeyframe = true;
		}
		resetEncodeLoad(publisher.load);
	}

	private removePublisher(track: VideoTrack): void {
		const publisher = this.publishers.get(track);
		if (publisher == null) {
			return;
		}
		this.publishers.delete(track);
		this.releasePublisher(publisher);
		this.env.output.videoPublished(track, false);
	}

	private releasePublisher(publisher: VideoPublisher): void {
		this.retireReader(publisher.reader);
		publisher.preview?.close();
		for (const layer of publisherLayers(publisher)) {
			this.closeLayer(layer);
		}
		publisher.layers.length = 0;
		publisher.backup = null;
	}

	private async readVideo(publisher: VideoPublisher): Promise<void> {
		try {
			for (;;) {
				const {value, done} = await publisher.reader.read();
				if (done) {
					break;
				}
				if (!this.publishing(publisher)) {
					value.close();
					return;
				}
				this.encodeFrame(publisher, value);
			}
		} catch (error) {
			if (this.publishing(publisher)) {
				this.env.warn(MediaPumpWarningOperation.VIDEO_ENCODER, error);
			}
		}
		if (this.publishing(publisher)) {
			this.unpublishVideo(publisher.source);
			this.env.post({
				kind: MediaPumpEventKind.LOCAL_VIDEO_READABLE_ENDED,
				source: publisher.source,
				generation: publisher.generation,
			});
		}
	}

	private encodeFrame(publisher: VideoPublisher, frame: VideoFrame): void {
		try {
			this.encodeLayers(publisher, frame);
		} finally {
			frame.close();
		}
	}

	private encodeLayers(publisher: VideoPublisher, frame: VideoFrame): void {
		if (this.pressure.update(this.env.now())) {
			this.applyPressure();
		}
		for (const layer of publisherLayers(publisher)) {
			this.applyPendingConfig(publisher, layer);
		}
		const top = publisher.layers.at(-1);
		if (top == null || !this.frameDue(publisher, top, frame.timestamp)) {
			return;
		}
		this.rtpClock(publisher.track).start(publisher, frame.timestamp, this.env.now());
		const shown = highestLiveLayer(publisher);
		let previewed = shown == null;
		publisher.inputFramerate = publisher.inputFrameRate.observe(frame.timestamp);
		for (const layer of publisherLayers(publisher)) {
			if (!layer.limitActive) {
				continue;
			}
			if (layer.targetBitrateBps !== 0) {
				this.updateEncoderRate(publisher, layer);
			}
			const drops = layer.targetBitrateBps !== 0 && this.dropsForRate(publisher, layer);
			if (!this.publishing(publisher)) {
				return;
			}
			if (drops) {
				this.env.stats.videoRateDrops += 1;
				if (layer === shown) {
					this.send(publisher.track).dropped();
				}
				previewed ||= layer === shown;
				continue;
			}
			this.encodeRetiring(layer, frame);
			if (layer.targetBitrateBps === 0 || layer.probing) {
				continue;
			}
			const accepted = layer.encoder.state === 'configured' && layer.encoder.encodeQueueSize <= VIDEO_CODEC_QUEUE_MAX;
			if (accepted && layer === shown) {
				previewed = true;
			}
			if (layer === shown) {
				this.markSubmitted(publisher.load, layer, frame.timestamp, accepted, bandwidthLimitsLayer(publisher, layer));
				this.recordBandwidth(publisher, layer);
				if (!this.publishing(publisher)) {
					return;
				}
			}
			if (!accepted) {
				this.env.stats.videoEncodeDrops += 1;
				if (layer === shown) {
					this.send(publisher.track).dropped();
				}
				continue;
			}
			const keyFrame = layer.forceKeyframe;
			layer.forceKeyframe = false;
			layer.encoder.encode(frame, {keyFrame});
		}
		if (previewed) {
			publisher.preview?.offer(frame);
		}
		this.checkEncodeLoad(publisher, top, shown ?? top);
	}

	private publishing(publisher: VideoPublisher): boolean {
		return this.publishers.get(publisher.track) === publisher;
	}

	private dropsForRate(publisher: VideoPublisher, layer: LocalVideoLayer): boolean {
		const framerate = layer.config.framerate ?? publisher.capture.framerate;
		layer.dropper.setRates((layer.config.bitrate ?? layer.grant.maxBitrateBps) / 1_000, framerate);
		layer.dropper.leak(this.rateFramerate(publisher, layer));
		const cameraDelta = publisher.source === MediaEngineVideoSource.CAMERA && !layer.forceKeyframe;
		const dropped = cameraDelta ? layer.dropper.dropCameraDelta(this.env.now()) : layer.dropper.dropFrame();
		if (dropped) {
			layer.adjuster.onFrameDropped(Math.floor(this.env.now() / 1_000));
		}
		if (
			this.scalesResolutionForRate(publisher, layer) &&
			layer.resolution.observe(this.env.now(), dropped, layer.config.bitrate ?? layer.grant.maxBitrateBps)
		) {
			resetRateControl(layer);
			this.reconfigureLayer(publisher, layer);
			return false;
		}
		return dropped;
	}

	private scalesResolutionForRate(publisher: VideoPublisher, layer: LocalVideoLayer): boolean {
		return (
			publisher.source === MediaEngineVideoSource.CAMERA &&
			layer.hardwareAcceleration === 'prefer-software' &&
			!layer.probing &&
			layer.encoder.state === 'configured'
		);
	}

	private rateFramerate(publisher: VideoPublisher, layer: LocalVideoLayer): number {
		return Math.round(publisher.inputFramerate ?? layer.config.framerate ?? publisher.capture.framerate);
	}

	private applyPendingConfig(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		const applied = layer.applied;
		if (layer.probing || layer.encoder.state !== 'configured' || sameEncoderFormat(applied, layer.config)) {
			return;
		}
		if (
			applied != null &&
			raisesBitrateOnly(applied, layer.config) &&
			layer.rateUpdatedUs != null &&
			this.env.now() - layer.rateUpdatedUs < VIDEO_ENCODER_RATE_UPDATE_INTERVAL_US
		) {
			return;
		}
		this.configureEncoder(publisher, layer);
	}

	private configureEncoder(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		const nowUs = this.env.now();
		const applied = layer.applied;
		if (applied != null && (applied.width !== layer.config.width || applied.height !== layer.config.height)) {
			layer.forceKeyframe = true;
		}
		layer.applied = layer.config;
		const target = layer.config.bitrate;
		const bitrate =
			target == null
				? null
				: layer.adjuster.encoderBitrate(target, this.rateFramerate(publisher, layer), Math.floor(nowUs / 1_000));
		layer.rateUpdatedUs = nowUs;
		layer.encoderBitrateBps = bitrate;
		if (this.applyEncoderConfig(publisher, layer, bitrate == null ? layer.config : {...layer.config, bitrate})) {
			this.reportEncoder(publisher, layer);
		}
	}

	private applyEncoderConfig(publisher: VideoPublisher, layer: LocalVideoLayer, config: VideoEncoderConfig): boolean {
		const encoder = layer.encoder;
		try {
			encoder.configure(config);
			return true;
		} catch (error) {
			this.encoderFailed(publisher, encoder, error);
			return false;
		}
	}

	private reportEncoder(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		if (layer === publisher.backup || !layer.limitActive || layer.targetBitrateBps === 0) {
			return;
		}
		this.env.output.encoderConfigured(publisher.track, layer.layer, {
			width: layer.config.width,
			height: layer.config.height,
			framerate: Math.round(layer.config.framerate ?? publisher.capture.framerate),
			bitrateBps: layer.config.bitrate ?? layer.grant.maxBitrateBps,
		});
	}

	private updateEncoderRate(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		const nowUs = this.env.now();
		const target = layer.config.bitrate;
		if (
			layer.probing ||
			layer.encoder.state !== 'configured' ||
			target == null ||
			(layer.rateUpdatedUs != null && nowUs - layer.rateUpdatedUs < VIDEO_ENCODER_RATE_UPDATE_INTERVAL_US)
		) {
			return;
		}
		layer.rateUpdatedUs = nowUs;
		const bitrate = layer.adjuster.encoderBitrate(
			target,
			this.rateFramerate(publisher, layer),
			Math.floor(nowUs / 1_000),
		);
		if (bitrate === layer.encoderBitrateBps) {
			return;
		}
		layer.encoderBitrateBps = bitrate;
		layer.applied = layer.config;
		this.applyEncoderConfig(publisher, layer, {...layer.config, bitrate});
	}

	private encodeRetiring(layer: LocalVideoLayer, frame: VideoFrame): void {
		const retiring = layer.retiring;
		if (retiring == null) {
			return;
		}
		if (
			this.env.now() - retiring.sinceUs >= VIDEO_CODEC_SWITCH_OVERLAP_MAX_US ||
			retiring.encoder.state !== 'configured'
		) {
			this.endRetiring(layer);
			return;
		}
		if (retiring.encoder.encodeQueueSize <= VIDEO_CODEC_QUEUE_MAX) {
			retiring.encoder.encode(frame, {keyFrame: false});
		}
	}

	private frameDue(publisher: VideoPublisher, top: LocalVideoLayer, timestampUs: number): boolean {
		const intervalUs = 1_000_000 / (top.config.framerate ?? publisher.capture.framerate);
		return publisher.framePacer.keep(timestampUs, intervalUs, 1_000_000 / publisher.capture.framerate);
	}

	sendStats(): Array<PumpVideoSendStats> {
		return [...this.sends].map(([source, send]) => ({source, ...send.stats()}));
	}

	private send(track: VideoTrack): VideoSendCounter {
		let send = this.sends.get(track);
		if (send === undefined) {
			send = new VideoSendCounter();
			this.sends.set(track, send);
		}
		return send;
	}

	private markSubmitted(
		load: VideoEncodeLoad,
		layer: LocalVideoLayer,
		timestampUs: number,
		accepted: boolean,
		bandwidthLimited: boolean,
	): void {
		if (load.submissions.length >= VIDEO_ENCODE_PENDING_MAX) {
			const oldest = load.submissions.shift();
			if (oldest != null && load.pending.get(oldest.timestampUs) === oldest) {
				load.pending.delete(oldest.timestampUs);
			}
		}
		const submission: VideoEncodeSubmission = {
			layer: layer.layer,
			timestampUs,
			submittedUs: this.env.now(),
			bandwidthLimited,
			encoded: false,
		};
		load.submissions.push(submission);
		if (accepted) {
			load.pending.set(timestampUs, submission);
		}
	}

	private checkEncodeLoad(publisher: VideoPublisher, top: LocalVideoLayer, shown: LocalVideoLayer): void {
		const {load} = publisher;
		const nowUs = this.env.now();
		const windowStartUs = load.windowStartUs;
		if (windowStartUs == null) {
			load.windowStartUs = nowUs;
			return;
		}
		if (nowUs - windowStartUs < VIDEO_ENCODE_LOAD_WINDOW_US) {
			return;
		}
		const judgedBeforeUs = nowUs - VIDEO_ENCODE_OUTPUT_ALLOWANCE_US;
		let judged = 0;
		let missing = 0;
		let bandwidthLimited = false;
		for (const submission of load.submissions) {
			if (submission.submittedUs > judgedBeforeUs) {
				break;
			}
			judged += 1;
			bandwidthLimited ||= submission.bandwidthLimited;
			if (!submission.encoded) {
				missing += 1;
				if (load.pending.get(submission.timestampUs) === submission) {
					load.pending.delete(submission.timestampUs);
				}
			}
		}
		load.submissions.splice(0, judged);
		load.windowStartUs = nowUs;
		const framerate = top.config.framerate ?? publisher.capture.framerate;
		const submittedFramerate = Math.min(framerate, shown.config.framerate ?? publisher.capture.framerate);
		const judgedMin = (submittedFramerate * VIDEO_ENCODE_LOAD_WINDOW_US * VIDEO_ENCODE_JUDGED_SHARE_MIN) / 1_000_000;
		if (judged < judgedMin) {
			return;
		}
		const {adaptation} = publisher;
		if (!bandwidthLimited) {
			adaptation.overusedWindows = missing > judged * VIDEO_ENCODE_DEFICIT_MAX ? adaptation.overusedWindows + 1 : 0;
		}
		if (adaptation.overusedWindows >= VIDEO_ENCODE_OVERUSED_WINDOWS_MIN) {
			this.lowerRate(publisher, top, shown, nowUs);
			return;
		}
		if (adaptation.loweredFramerate == null && adaptation.resolutionSteps === 0) {
			return;
		}
		if (missing > judged * VIDEO_ENCODE_STEADY_DEFICIT_MAX) {
			if (!bandwidthLimited) {
				adaptation.steadySinceUs = null;
			}
			return;
		}
		adaptation.steadySinceUs ??= windowStartUs;
		const raiseDelayUs =
			adaptation.quickRaise || adaptation.lastRaisedUs == null
				? VIDEO_RATE_QUICK_RAISE_DELAY_US
				: adaptation.raiseDelayUs;
		if (nowUs - adaptation.steadySinceUs >= raiseDelayUs) {
			this.raiseRate(publisher, top, shown, nowUs);
		}
	}

	private recordBandwidth(publisher: VideoPublisher, layer: LocalVideoLayer): void {
		const config = layer.config;
		const target = config.bitrate ?? layer.grant.maxBitrateBps;
		const framerate = Math.round(config.framerate ?? publisher.capture.framerate);
		const scale = layer.scale;
		if (
			target <= 0 ||
			!publisher.adaptation.bandwidth.record(
				this.env.now(),
				target * scale * scale,
				{width: config.width * scale, height: config.height * scale, framerate},
				publisher.degradation,
			)
		) {
			return;
		}
		this.reconfigureRate(publisher);
	}

	private reconfigureRate(publisher: VideoPublisher): void {
		for (const layer of publisherLayers(publisher)) {
			this.reconfigureLayer(publisher, layer);
		}
		resetEncodeLoad(publisher.load);
	}

	private lowerRate(publisher: VideoPublisher, top: LocalVideoLayer, shown: LocalVideoLayer, nowUs: number): void {
		const {adaptation} = publisher;
		const framerate = top.config.framerate ?? publisher.capture.framerate;
		const resolutionSteps = this.loweredResolutionSteps(publisher, shown);
		const lowered = VIDEO_STEP_DOWN_FRAME_RATES.find((rate) => rate < framerate) ?? null;
		const lowersFramerate = lowered != null && (resolutionSteps == null || this.framerateFirst(publisher));
		if (!lowersFramerate && resolutionSteps == null) {
			return;
		}
		const {lastRaisedUs, lastLoweredUs} = adaptation;
		if (lastRaisedUs != null && (lastLoweredUs == null || lastRaisedUs > lastLoweredUs)) {
			adaptation.raiseDelayUs =
				nowUs - lastRaisedUs < VIDEO_RATE_RAISE_DELAY_US || adaptation.lowerings > VIDEO_RATE_LOWERINGS_BEFORE_BACKOFF
					? Math.min(adaptation.raiseDelayUs * VIDEO_RATE_RAISE_BACKOFF_FACTOR, VIDEO_RATE_RAISE_DELAY_MAX_US)
					: VIDEO_RATE_RAISE_DELAY_US;
		}
		adaptation.lastLoweredUs = nowUs;
		adaptation.quickRaise = false;
		adaptation.lowerings += 1;
		adaptation.overusedWindows = 0;
		adaptation.steadySinceUs = null;
		if (lowersFramerate) {
			adaptation.loweredFramerate = lowered;
		} else if (resolutionSteps != null) {
			adaptation.resolutionSteps = resolutionSteps;
		}
		adaptation.framerateNext = !lowersFramerate;
		this.reconfigureRate(publisher);
		this.postAdaptation(publisher, top);
	}

	private framerateFirst(publisher: VideoPublisher): boolean {
		switch (publisher.degradation) {
			case PumpDegradation.MAINTAIN_RESOLUTION:
				return true;
			case PumpDegradation.MAINTAIN_FRAMERATE:
				return false;
			case PumpDegradation.BALANCED:
				return publisher.adaptation.framerateNext;
		}
	}

	private shownPixels(publisher: VideoPublisher, shown: LocalVideoLayer, resolutionSteps: number): number {
		const {width, height} = this.layerSize(publisher, shown, resolutionSteps);
		return width * height;
	}

	private loweredResolutionSteps(publisher: VideoPublisher, shown: LocalVideoLayer): number | null {
		if (publisher.track !== VideoTrack.CAMERA) {
			return null;
		}
		const current = publisher.adaptation.resolutionSteps;
		const pixels = this.shownPixels(publisher, shown, current);
		for (let steps = current + 1; steps <= VIDEO_CAMERA_RESOLUTION_STEPS_MAX; steps += 1) {
			if (this.shownPixels(publisher, shown, steps) < pixels) {
				return steps;
			}
		}
		return null;
	}

	private raisedResolutionSteps(publisher: VideoPublisher, shown: LocalVideoLayer): number {
		const current = publisher.adaptation.resolutionSteps;
		const pixels = this.shownPixels(publisher, shown, current);
		let raised = current - 1;
		while (raised > 0 && this.shownPixels(publisher, shown, raised) <= pixels) {
			raised -= 1;
		}
		return this.settledResolutionSteps(publisher, shown, raised);
	}

	private settledResolutionSteps(publisher: VideoPublisher, shown: LocalVideoLayer, resolutionSteps: number): number {
		let settled = resolutionSteps;
		const pixels = this.shownPixels(publisher, shown, settled);
		while (settled > 0 && this.shownPixels(publisher, shown, settled - 1) === pixels) {
			settled -= 1;
		}
		return settled;
	}

	private raiseRate(publisher: VideoPublisher, top: LocalVideoLayer, shown: LocalVideoLayer, nowUs: number): void {
		const {adaptation, capture, encoding} = publisher;
		adaptation.lastRaisedUs = nowUs;
		adaptation.quickRaise = true;
		adaptation.steadySinceUs = null;
		adaptation.framerateNext = adaptation.loweredFramerate != null;
		if (adaptation.loweredFramerate == null) {
			adaptation.resolutionSteps = this.raisedResolutionSteps(publisher, shown);
		} else {
			const framerate = top.config.framerate ?? capture.framerate;
			const ceiling = Math.min(top.grant.maxFramerate, encoding.maxFramerate ?? capture.framerate, capture.framerate);
			const raised = VIDEO_STEP_DOWN_FRAME_RATES.findLast((rate) => rate > framerate);
			adaptation.loweredFramerate = raised == null || raised >= ceiling ? null : raised;
		}
		this.reconfigureRate(publisher);
		this.postAdaptation(publisher, top);
	}

	private postAdaptation(publisher: VideoPublisher, top: LocalVideoLayer): void {
		const {adaptation} = publisher;
		if (adaptation.loweredFramerate == null && adaptation.resolutionSteps === 0) {
			this.env.post({
				kind: MediaPumpEventKind.LOCAL_VIDEO_RATE_RESET,
				source: publisher.source,
				generation: publisher.generation,
			});
			return;
		}
		this.env.post({
			kind: MediaPumpEventKind.LOCAL_VIDEO_RATE_LOWERED,
			source: publisher.source,
			generation: publisher.generation,
			framerate: adaptation.loweredFramerate ?? top.config.framerate ?? publisher.capture.framerate,
		});
	}

	private onChunk(
		publisher: VideoPublisher,
		layer: number,
		codec: VoiceVideoCodecInternalName,
		encoder: VideoEncoder,
		chunk: EncodedVideoChunk,
		metadata: EncodedVideoChunkMetadata | undefined,
	): void {
		const owner = publisherLayers(publisher).find((candidate) => candidate.layer === layer);
		if (owner == null || (owner.encoder !== encoder && owner.retiring?.encoder !== encoder)) {
			return;
		}
		if (owner.encoder === encoder) {
			const submission = publisher.load.pending.get(chunk.timestamp);
			if (submission != null && submission.layer === layer) {
				submission.encoded = true;
				publisher.load.pending.delete(chunk.timestamp);
				this.send(publisher.track).encoded(this.env.now() - submission.submittedUs);
			}
		}
		if (!this.publishing(publisher)) {
			return;
		}
		if (owner.encoder === encoder && !owner.delivering) {
			if (owner.retiring != null && chunk.type !== 'key') {
				return;
			}
			owner.delivering = true;
			this.endRetiring(owner);
		}
		owner.dropper.fill(chunk.byteLength, chunk.type !== 'key');
		if (owner.encoder === encoder) {
			owner.adjuster.onEncodedFrame(chunk.byteLength, Math.floor(this.env.now() / 1_000));
		}
		const scalabilityMode =
			owner.encoder === encoder ? owner.scalabilityMode : (owner.retiring?.scalabilityMode ?? null);
		this.env.output.pushVideoFrame({
			generation: publisher.generation,
			track: publisher.track,
			layer,
			codec: videoRtpCodec(codec),
			accessUnit: chunkBytes(chunk),
			keyframe: chunk.type === 'key',
			rtpTimestamp: this.rtpClock(publisher.track).timestamp(publisher, chunk.timestamp, this.env.now()),
			...encodedTemporalLayer(scalabilityMode, metadata),
		});
	}

	private rtpClock(track: VideoTrack): VideoRtpClock {
		let clock = this.rtpClocks.get(track);
		if (clock == null) {
			clock = new VideoRtpClock();
			this.rtpClocks.set(track, clock);
		}
		return clock;
	}

	private closeEncoder(encoder: VideoEncoder): void {
		closeMediaResource(encoder, MediaPumpWarningOperation.VIDEO_ENCODER_CLOSE, this.env.warn);
	}

	private retireReader(reader: ReadableStreamDefaultReader<VideoFrame>): void {
		const {scheduler} = this.env;
		const retired = new Promise<void>((resolve) => {
			const deadline = scheduler.setTimeout(resolve, VIDEO_READER_RETIRE_MAX_MS);
			const settle = (): void => {
				scheduler.clearTimeout(deadline);
				resolve();
			};
			reader.read().then((result) => {
				result.value?.close();
				settle();
			}, settle);
		}).then(() => this.cancelReader(reader));
		this.retiringReaders.add(retired);
		void retired.then(() => this.retiringReaders.delete(retired));
	}

	private cancelReader(reader: ReadableStreamDefaultReader<VideoFrame>): Promise<void> {
		return reader
			.cancel()
			.catch((error: unknown) => this.env.warn(MediaPumpWarningOperation.VIDEO_READER_CANCEL, error));
	}
}
