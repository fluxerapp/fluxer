// SPDX-License-Identifier: AGPL-3.0-or-later

import {collectSettledFailures, throwCollectedFailures} from '../internal/AggregateOperations';
import {VoiceMediaKind} from '../internal/MediaBridgeProtocolTypes';
import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {
	ensureTrackCaptureWorklet,
	isTrackCaptureErrorMessage,
	isTrackCaptureFrameMessage,
	TRACK_CAPTURE_PROCESSOR_NAME,
	type TrackCaptureFrameMessage,
	TrackCaptureMessageKind,
} from './TrackCaptureWorklet';
import {type PumpTrackFrames, type TrackFrame, TrackFramePortSender} from './TrackFramePort';
import {VoiceAudioSampleFormat} from './VoiceAudioContract';

declare global {
	interface Window {
		webkitAudioContext?: typeof AudioContext;
	}
}

export interface TrackProcessorReadable<T> {
	readonly readable: ReadableStream<T>;
}

export interface TrackProcessorSource<T extends TrackFrame> {
	readonly frames: PumpTrackFrames<T>;
	stop(): Promise<void>;
	abandon(): Promise<void>;
}

const TRACK_CAPTURE_PREFERRED_RATE_HZ = 48_000;

const TRACK_RATE_CANDIDATES_HZ: ReadonlyArray<number | null> = Object.freeze([
	TRACK_CAPTURE_PREFERRED_RATE_HZ,
	44_100,
	32_000,
	24_000,
	16_000,
	null,
]);

interface TrackProcessorInit {
	readonly track: MediaStreamTrack;
	readonly maxBufferSize?: number;
}

type TrackProcessorConstructor<T> = new (init: TrackProcessorInit) => TrackProcessorReadable<T>;

function collapseFailures(failures: ReadonlyArray<unknown>, aggregateMessage: string): unknown {
	if (failures.length === 0) {
		throw new Error('Failure collection must not be empty');
	}
	if (failures.length === 1) {
		return failures[0];
	}
	return new AggregateError(failures, aggregateMessage);
}

export function mediaStreamTrackProcessorSupported(): boolean {
	return 'MediaStreamTrackProcessor' in globalThis;
}

export function videoFrameCaptureSupported(): boolean {
	if (!('VideoFrame' in globalThis)) {
		return false;
	}
	if (!('HTMLVideoElement' in globalThis)) {
		return false;
	}
	return typeof HTMLVideoElement.prototype.requestVideoFrameCallback === 'function';
}

function getBrowserAudioContextConstructor(): typeof AudioContext | null {
	if (!('window' in globalThis)) {
		return null;
	}
	if (window.AudioContext != null) {
		return window.AudioContext;
	}
	if (window.webkitAudioContext != null) {
		return window.webkitAudioContext;
	}
	return null;
}

function audioFrameCaptureSupported(): boolean {
	if (!('AudioData' in globalThis)) {
		return false;
	}
	return getBrowserAudioContextConstructor() != null;
}

export function trackCaptureSupported(): boolean {
	if (mediaStreamTrackProcessorSupported()) {
		return true;
	}
	if (!videoFrameCaptureSupported()) {
		return false;
	}
	return audioFrameCaptureSupported();
}

function frameTimestampUs(totalFrames: number, sampleRate: number): number {
	if (!Number.isSafeInteger(totalFrames)) {
		throw new RangeError('Audio frame count must be a safe integer');
	}
	if (totalFrames < 0) {
		throw new RangeError('Audio frame count must not be negative');
	}
	if (!Number.isFinite(sampleRate)) {
		throw new RangeError('Audio sample rate must be finite');
	}
	if (sampleRate <= 0) {
		throw new RangeError('Audio sample rate must be positive');
	}
	const timestamp = Math.round((totalFrames / sampleRate) * 1_000_000);
	if (!Number.isSafeInteger(timestamp)) {
		throw new RangeError('Audio frame timestamp exceeds the safe integer range');
	}
	return timestamp;
}

export function createTrackProcessor<T extends VideoFrame | AudioData>(
	track: MediaStreamTrack,
	maxBufferSize: number | null,
	logger: VoiceClientLogger,
): TrackProcessorSource<T> {
	if (mediaStreamTrackProcessorSupported()) {
		const TrackProcessor = (globalThis as unknown as {MediaStreamTrackProcessor: TrackProcessorConstructor<T>})
			.MediaStreamTrackProcessor;
		const readable = new TrackProcessor(maxBufferSize == null ? {track} : {track, maxBufferSize}).readable;
		return {frames: readable, stop: () => Promise.resolve(), abandon: () => readable.cancel()};
	}
	if (track.kind === VoiceMediaKind.VIDEO) {
		const channel = new MessageChannel();
		const processor = new PolyfilledVideoTrackProcessor(track, channel.port1, logger);
		const stop = async (): Promise<void> => processor.stop();
		return {frames: channel.port2, stop, abandon: () => abandonPort(channel.port2, stop)};
	}
	if (track.kind === VoiceMediaKind.AUDIO) {
		const channel = new MessageChannel();
		const processor = new PolyfilledAudioTrackProcessor(
			track,
			createTrackAudioCaptureGraph(track, logger),
			channel.port1,
			logger,
		);
		const stop = (): Promise<void> => processor.stop();
		return {frames: channel.port2, stop, abandon: () => abandonPort(channel.port2, stop)};
	}
	throw new Error(`Unsupported media track kind: ${track.kind}`);
}

function abandonPort(port: MessagePort, stop: () => Promise<void>): Promise<void> {
	port.close();
	return stop();
}

class PolyfilledVideoTrackProcessor {
	private readonly video: HTMLVideoElement;
	private stopped = false;
	private callbackHandle: number | null = null;
	private readonly sender: TrackFramePortSender<VideoFrame>;

	constructor(
		private readonly track: MediaStreamTrack,
		port: MessagePort,
		private readonly logger: VoiceClientLogger,
	) {
		this.sender = new TrackFramePortSender<VideoFrame>(port, () => {
			try {
				this.stop();
			} catch (error) {
				this.logger.warn('voice.stop_cancelled_polyfilled_video_track_processor.failed', {error});
			}
		});
		this.video = document.createElement('video');
		this.video.muted = true;
		this.video.autoplay = true;
		this.video.playsInline = true;
		this.video.srcObject = new MediaStream([track]);
		this.start();
	}

	private readonly handleTrackEnded = (): void => {
		const failures: Array<unknown> = [];
		try {
			this.sender.end();
		} catch (error) {
			failures.push(error);
		}
		try {
			this.stop();
		} catch (error) {
			failures.push(error);
		}
		if (failures.length > 0) {
			this.logger.warn('voice.close_polyfilled_video_track_processor_after.failed', {
				error: collapseFailures(failures, 'Polyfilled video track processor close failed'),
			});
		}
	};

	stop(): void {
		if (this.stopped) {
			return;
		}
		this.stopped = true;
		const failures: Array<unknown> = [];
		try {
			this.sender.end();
		} catch (error) {
			failures.push(error);
		}
		if (this.callbackHandle != null) {
			try {
				this.video.cancelVideoFrameCallback(this.callbackHandle);
			} catch (error) {
				failures.push(error);
			}
			this.callbackHandle = null;
		}
		try {
			this.track.removeEventListener('ended', this.handleTrackEnded);
		} catch (error) {
			failures.push(error);
		}
		try {
			this.video.srcObject = null;
		} catch (error) {
			failures.push(error);
		}
		throwCollectedFailures({failures, message: 'Polyfilled video track processor teardown failed'});
	}

	private reportFailure(error: unknown): void {
		const failures: Array<unknown> = [error];
		try {
			this.sender.fail(error);
		} catch (senderError) {
			failures.push(senderError);
		}
		try {
			this.stop();
		} catch (cleanupError) {
			failures.push(cleanupError);
		}
		if (failures.length > 1) {
			this.logger.warn('voice.polyfilled_video_processor.failure_reporting_failed', {
				error: new AggregateError(failures, 'Polyfilled video track processor failure handling failed'),
			});
		}
	}

	private start(): void {
		this.track.addEventListener('ended', this.handleTrackEnded, {once: true});
		this.video
			.play()
			.then(() => {
				this.beginFrameCapture();
			})
			.catch((error) => {
				if (this.stopped) {
					return;
				}
				this.reportFailure(error);
			});
	}

	private beginFrameCapture(): void {
		if (this.stopped) {
			return;
		}
		this.scheduleNextFrame();
	}

	private scheduleNextFrame(): void {
		this.callbackHandle = this.video.requestVideoFrameCallback(this.handleFrame);
	}

	private readonly handleFrame: VideoFrameRequestCallback = (callbackTimeMs, metadata): void => {
		if (this.stopped) {
			return;
		}
		if (!Number.isFinite(callbackTimeMs)) {
			this.reportFailure(new Error('Polyfilled video capture received a non-finite callback timestamp'));
			return;
		}
		if (this.track.readyState === 'ended') {
			this.handleTrackEnded();
			return;
		}
		if (!this.sender.wantsFrame) {
			this.scheduleNextFrame();
			return;
		}
		this.captureFrame(metadata);
	};

	private captureFrame(metadata: VideoFrameCallbackMetadata): void {
		const timestamp = Math.round(metadata.mediaTime * 1_000_000);
		try {
			this.sender.offer(new VideoFrame(this.video, {timestamp}));
		} catch (error) {
			this.reportFailure(error);
			return;
		}
		this.scheduleNextFrame();
	}
}

export interface TrackAudioCaptureGraph {
	readonly context: AudioContext;
	readonly source: MediaStreamAudioSourceNode;
}

interface AudioContextSetupCleanupFailure {
	readonly operation: string;
}

function reportAudioContextSetupCleanupFailure(
	logger: VoiceClientLogger,
	context: AudioContext,
	operationFailure: unknown,
	failure: AudioContextSetupCleanupFailure,
): void {
	context.close().catch((cleanupFailure) => {
		logger.warn('voice.polyfilled_audio_context.cleanup_failed', {
			operation: failure.operation,
			error: new AggregateError([operationFailure, cleanupFailure]),
		});
	});
}

function readTrackSampleRate(track: MediaStreamTrack): number | null {
	const sampleRate = track.getSettings().sampleRate;
	if (typeof sampleRate !== 'number' || !Number.isFinite(sampleRate) || sampleRate <= 0) {
		return null;
	}
	return sampleRate;
}

function isUnsupportedRateError(error: unknown): boolean {
	return error instanceof DOMException && error.name === 'NotSupportedError';
}

export function createTrackAudioCaptureGraph(
	track: MediaStreamTrack,
	logger: VoiceClientLogger,
): TrackAudioCaptureGraph {
	const AudioContextConstructor = getBrowserAudioContextConstructor();
	if (AudioContextConstructor == null) {
		throw new Error('AudioContext is required for track audio capture');
	}
	const trackRate = readTrackSampleRate(track);
	const rates = trackRate == null ? TRACK_RATE_CANDIDATES_HZ : [trackRate];
	let lastFailure: unknown = null;
	for (const sampleRate of rates) {
		const context = sampleRate == null ? new AudioContextConstructor() : new AudioContextConstructor({sampleRate});
		try {
			const source = context.createMediaStreamSource(new MediaStream([track]));
			return Object.freeze({context, source});
		} catch (error) {
			reportAudioContextSetupCleanupFailure(logger, context, error, {
				operation: 'source_creation',
			});
			if (!isUnsupportedRateError(error)) {
				throw error;
			}
			lastFailure = error;
		}
	}
	throw lastFailure;
}

class PolyfilledAudioTrackProcessor {
	private node: AudioWorkletNode | null = null;
	private stopped = false;
	private totalFrames = 0;
	private captureDropObserved = false;
	private recycleFailureObserved = false;
	private readonly sender: TrackFramePortSender<AudioData>;
	private stopPromise: Promise<void> | null = null;

	constructor(
		private readonly track: MediaStreamTrack,
		private readonly graph: TrackAudioCaptureGraph,
		port: MessagePort,
		private readonly logger: VoiceClientLogger,
	) {
		this.sender = new TrackFramePortSender<AudioData>(port, () => {
			this.settleDetached(this.stop());
		});
		this.start();
	}

	private readonly handleTrackEnded = (): void => {
		const failures: Array<unknown> = [];
		try {
			this.sender.end();
		} catch (error) {
			failures.push(error);
		}
		this.settleDetached(
			collectSettledFailures([this.stop()]).then((cleanupFailures) => {
				const allFailures = [...failures, ...cleanupFailures];
				if (allFailures.length === 0) {
					return;
				}
				this.logger.warn('voice.close_polyfilled_audio_track_processor_after.failed', {
					error: collapseFailures(allFailures, 'Polyfilled audio track processor close failed'),
				});
			}),
		);
	};

	private settleDetached(work: Promise<void>): void {
		work.catch((error: unknown) => {
			this.logger.warn('voice.polyfilled_audio_track_processor.settle_failed', {error});
		});
	}

	stop(): Promise<void> {
		if (this.stopPromise != null) {
			return this.stopPromise;
		}
		this.stopped = true;
		const worklet = this.node;
		this.node = null;
		const cleanupOperations = [
			Promise.resolve().then(() => this.sender.end()),
			Promise.resolve().then(() => this.track.removeEventListener('ended', this.handleTrackEnded)),
			Promise.resolve().then(() => {
				if (worklet != null) {
					worklet.port.onmessage = null;
				}
			}),
			Promise.resolve().then(() => this.graph.source.disconnect()),
			Promise.resolve().then(() => {
				if (worklet != null) {
					worklet.disconnect();
				}
			}),
			Promise.resolve().then(() => {
				if (worklet != null) {
					worklet.port.close();
				}
			}),
			Promise.resolve().then(async () => {
				if (this.graph.context.state !== 'closed') {
					await this.graph.context.close();
				}
			}),
		];
		this.stopPromise = collectSettledFailures(cleanupOperations).then((failures) => {
			throwCollectedFailures({failures, message: 'Polyfilled audio track processor teardown failed'});
		});
		return this.stopPromise;
	}

	private reportFailure(error: unknown): void {
		this.settleDetached(this.finishFailure(error));
	}

	private async finishFailure(error: unknown): Promise<void> {
		if (!this.stopped) {
			try {
				this.sender.fail(error);
			} catch (senderError) {
				this.logger.warn('voice.report_polyfilled_audio_track_processor_error.failed', {
					error: new AggregateError([error, senderError], 'Polyfilled audio track processor reporting failed'),
				});
			}
		}
		const cleanupFailures = await collectSettledFailures([this.stop()]);
		if (cleanupFailures.length > 0) {
			this.logger.warn('voice.stop_failed_polyfilled_audio_track_processor.failed', {
				error: collapseFailures(cleanupFailures, 'Polyfilled audio track processor cleanup failed'),
			});
		}
	}

	private start(): void {
		this.track.addEventListener('ended', this.handleTrackEnded, {once: true});
		this.initialiseWorklet().catch((error) => {
			this.reportFailure(error);
		});
	}

	private async initialiseWorklet(): Promise<void> {
		await ensureTrackCaptureWorklet(this.graph.context);
		if (this.stopped) {
			return;
		}
		const worklet = new AudioWorkletNode(this.graph.context, TRACK_CAPTURE_PROCESSOR_NAME, {
			numberOfInputs: 1,
			numberOfOutputs: 1,
			outputChannelCount: [1],
		});
		this.node = worklet;
		worklet.port.onmessage = (event: MessageEvent<unknown>): void => {
			this.handleWorkletMessage(worklet, event.data);
		};
		this.graph.source.connect(worklet);
		worklet.connect(this.graph.context.destination);
		await this.graph.context.resume();
	}

	private handleWorkletMessage(worklet: AudioWorkletNode, message: unknown): void {
		if (isTrackCaptureErrorMessage(message)) {
			this.reportFailure(new Error(message.message));
			return;
		}
		if (!isTrackCaptureFrameMessage(message)) {
			this.reportFailure(new Error('Polyfilled audio capture emitted an invalid frame'));
			return;
		}
		this.handleCaptureFrame(worklet, message);
	}

	private handleCaptureFrame(worklet: AudioWorkletNode, message: TrackCaptureFrameMessage): void {
		if (this.stopped) {
			return;
		}
		if (this.track.readyState === 'ended') {
			return;
		}
		this.observeDroppedFrames(message.droppedFrames);
		try {
			this.enqueueCaptureFrame(message);
		} catch (error) {
			this.reportFailure(error);
		} finally {
			this.recycleBuffer(worklet, message.buffer);
		}
	}

	private observeDroppedFrames(droppedFrames: number): void {
		if (droppedFrames <= 0) {
			return;
		}
		if (this.captureDropObserved) {
			return;
		}
		this.captureDropObserved = true;
		this.logger.warn('voice.polyfilled_audio_capture.frames_dropped', {
			droppedFrames,
		});
	}

	private enqueueCaptureFrame(message: TrackCaptureFrameMessage): void {
		const frameStart = this.totalFrames + message.droppedFrames;
		this.totalFrames += message.numberOfFrames + message.droppedFrames;
		if (!this.sender.wantsFrame) {
			return;
		}
		this.sender.offer(
			new AudioData({
				format: VoiceAudioSampleFormat.F32_PLANAR,
				sampleRate: this.graph.context.sampleRate,
				numberOfFrames: message.numberOfFrames,
				numberOfChannels: message.numberOfChannels,
				timestamp: frameTimestampUs(frameStart, this.graph.context.sampleRate),
				data: message.buffer,
			}),
		);
	}

	private recycleBuffer(worklet: AudioWorkletNode, buffer: ArrayBuffer): void {
		try {
			worklet.port.postMessage({type: TrackCaptureMessageKind.RECYCLE, buffer}, [buffer]);
			this.recycleFailureObserved = false;
		} catch (error) {
			if (this.recycleFailureObserved) {
				return;
			}
			this.recycleFailureObserved = true;
			this.logger.warn('voice.recycle_polyfilled_audio_capture_buffer.failed', {error});
		}
	}
}
