// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type ApmConfig,
	type CaptureFrame,
	type ClientCoreCaptureChain,
	type ClientCoreDeepFilterModel,
	type NsMode,
	ReferenceSource,
	type VadThresholds,
} from './core/ClientCoreBinding';
import {MIC_TEST_PLAYOUT_DELIVERIES_IN_FLIGHT_MAX, MicTestPlayoutMessageKind} from './MicTestPlayoutWorklet';
import {
	isTrackCaptureErrorMessage,
	isTrackCaptureFrameMessage,
	type TrackCaptureFrameMessage,
	TrackCaptureMessageKind,
} from './TrackCaptureWorklet';
import {VOICE_AUDIO_SAMPLE_RATE_HZ} from './VoiceAudioContract';

export const MIC_TEST_LEVEL_FRAMES = 5;
export const MIC_TEST_MONITOR_DELAY_MS_MAX = 2_000;
export const MIC_TEST_MONITOR_GAIN_MAX = 4;
const CAPTURE_FRAME_MS = 10;

export interface MicTestStageRequest {
	readonly generation: number;
	readonly capture: MessagePort;
	readonly playout: MessagePort | null;
	readonly channels: number;
	readonly apm: ApmConfig;
	readonly noiseMode: NsMode;
	readonly vad: VadThresholds;
	readonly monitor: boolean;
	readonly monitorGain: number;
	readonly monitorDelayMs: number;
}

export interface MicTestStageHost {
	applyInputGain(pcm: Float32Array): void;
	level(generation: number, rms: number): void;
	failed(generation: number, error: unknown): void;
}

function monitorGainOf(gain: number): number {
	return Number.isFinite(gain) ? Math.min(MIC_TEST_MONITOR_GAIN_MAX, Math.max(0, gain)) : 1;
}

export class MicTestStage {
	readonly generation: number;
	private readonly capture: MessagePort;
	private readonly playout: MessagePort | null;
	private readonly chain: ClientCoreCaptureChain;
	private readonly host: MicTestStageHost;
	private readonly delayFrames: number;
	private readonly delayed: Array<Float32Array> = [];
	private monitor = false;
	private monitorGain = 1;
	private inFlight = 0;
	private interleaved = new Float32Array(0);
	private levelSumSquares = 0;
	private levelSamples = 0;
	private levelFrames = 0;
	private lastStamp48k = 0;
	private nextReferenceStamp = 0;
	private disposed = false;

	constructor(request: MicTestStageRequest, chain: ClientCoreCaptureChain, host: MicTestStageHost) {
		this.generation = request.generation;
		this.capture = request.capture;
		this.playout = request.playout;
		this.chain = chain;
		this.host = host;
		const delayMs = Number.isFinite(request.monitorDelayMs)
			? Math.min(MIC_TEST_MONITOR_DELAY_MS_MAX, Math.max(0, request.monitorDelayMs))
			: 0;
		this.delayFrames = Math.floor(delayMs / CAPTURE_FRAME_MS);
		this.setMonitor(request.monitor, request.monitorGain);
		chain.setNoiseMode(request.noiseMode);
		this.capture.onmessage = (event: MessageEvent<unknown>) => this.onCapture(event.data);
		this.capture.start();
		if (this.playout !== null) {
			this.playout.onmessage = (event: MessageEvent<unknown>) => this.onPlayout(event.data);
			this.playout.start();
		}
	}

	get monitoring(): boolean {
		return this.monitor;
	}

	setMonitor(monitor: boolean, gain: number): void {
		this.monitorGain = monitorGainOf(gain);
		this.monitor = monitor && this.monitorGain > 0 && this.playout !== null;
		if (!this.monitor) {
			this.delayed.length = 0;
		}
	}

	setApmConfig(apm: ApmConfig): void {
		this.chain.setApmConfig(apm);
	}

	setVadThresholds(vad: VadThresholds): void {
		this.chain.setVadThresholds(vad);
	}

	setNoiseMode(mode: NsMode): void {
		this.chain.setNoiseMode(mode);
	}

	installDeepFilter(model: ClientCoreDeepFilterModel): void {
		this.chain.installDeepFilter(model);
	}

	dispose(): void {
		if (this.abandon()) {
			this.chain.free();
		}
	}

	abandon(): boolean {
		if (this.disposed) {
			return false;
		}
		this.disposed = true;
		this.delayed.length = 0;
		this.capture.onmessage = null;
		this.capture.close();
		if (this.playout !== null) {
			this.playout.onmessage = null;
			this.playout.close();
		}
		return true;
	}

	private onPlayout(message: unknown): void {
		if (message == null || typeof message !== 'object') {
			return;
		}
		const data = message as {readonly type?: unknown; readonly deliveries?: unknown};
		if (data.type === MicTestPlayoutMessageKind.ACCEPTED && typeof data.deliveries === 'number') {
			this.inFlight = Math.max(0, this.inFlight - data.deliveries);
		}
	}

	private onCapture(message: unknown): void {
		if (this.disposed) {
			return;
		}
		if (isTrackCaptureErrorMessage(message)) {
			this.host.failed(this.generation, new Error(message.message));
			return;
		}
		if (!isTrackCaptureFrameMessage(message)) {
			return;
		}
		try {
			const pcm = this.interleave(message);
			this.host.applyInputGain(pcm);
			let frame = this.chain.process(pcm, message.sampleRate, message.numberOfChannels, message.stamp);
			while (frame != null) {
				this.onFrame(frame);
				frame = this.chain.nextFrame();
			}
			this.lastStamp48k = Math.round(
				((message.stamp + message.numberOfFrames) * VOICE_AUDIO_SAMPLE_RATE_HZ) / message.sampleRate,
			);
		} catch (error) {
			this.host.failed(this.generation, error);
		} finally {
			if (!this.disposed) {
				this.capture.postMessage({type: TrackCaptureMessageKind.RECYCLE, buffer: message.buffer}, [message.buffer]);
			}
		}
	}

	private interleave(message: TrackCaptureFrameMessage): Float32Array {
		const planes = new Float32Array(message.buffer);
		const channels = message.numberOfChannels;
		if (channels === 1) {
			return planes;
		}
		const length = message.numberOfFrames * channels;
		if (this.interleaved.length < length) {
			this.interleaved = new Float32Array(length);
		}
		const interleaved = this.interleaved.subarray(0, length);
		for (let channel = 0; channel < channels; channel += 1) {
			const offset = channel * message.numberOfFrames;
			for (let index = 0; index < message.numberOfFrames; index += 1) {
				interleaved[index * channels + channel] = planes[offset + index] ?? 0;
			}
		}
		return interleaved;
	}

	private onFrame(frame: CaptureFrame): void {
		for (const sample of frame.pcm) {
			this.levelSumSquares += Number.isNaN(sample) ? 0 : Math.min(1, sample * sample);
		}
		this.levelSamples += frame.pcm.length;
		this.levelFrames += 1;
		if (this.monitor) {
			this.delayed.push(Float32Array.from(frame.pcm));
			while (this.delayed.length > this.delayFrames) {
				const due = this.delayed.shift();
				if (due !== undefined) {
					this.play(due, frame.channels);
				}
			}
		}
		if (this.levelFrames < MIC_TEST_LEVEL_FRAMES) {
			return;
		}
		const rms = this.levelSamples === 0 ? 0 : Math.sqrt(this.levelSumSquares / this.levelSamples);
		this.levelSumSquares = 0;
		this.levelSamples = 0;
		this.levelFrames = 0;
		this.host.level(this.generation, rms);
	}

	private play(pcm: Float32Array, channels: number): void {
		const playout = this.playout;
		if (playout === null || channels <= 0 || this.inFlight >= MIC_TEST_PLAYOUT_DELIVERIES_IN_FLIGHT_MAX) {
			return;
		}
		const frames = Math.floor(pcm.length / channels);
		const planes: Array<Float32Array> = [];
		const mono = new Float32Array(frames);
		for (let channel = 0; channel < channels; channel += 1) {
			const plane = new Float32Array(frames);
			for (let index = 0; index < frames; index += 1) {
				const sample = (pcm[index * channels + channel] ?? 0) * this.monitorGain;
				plane[index] = sample;
				mono[index] = (mono[index] ?? 0) + sample / channels;
			}
			planes.push(plane);
		}
		this.pushReference(mono);
		this.inFlight += 1;
		playout.postMessage(
			{type: MicTestPlayoutMessageKind.PCM, channels: planes},
			planes.map((plane) => plane.buffer),
		);
	}

	private pushReference(mono: Float32Array): void {
		const stamp = Math.max(this.nextReferenceStamp, this.lastStamp48k);
		this.nextReferenceStamp = stamp + mono.length;
		try {
			this.chain.pushReference(ReferenceSource.PLAYOUT, mono, VOICE_AUDIO_SAMPLE_RATE_HZ, 1, stamp);
		} catch {}
	}
}
