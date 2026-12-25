// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceClientLogger} from '../signalling/VoiceClientLogger';
import {
	attachTrackCaptureDelivery,
	createTrackCaptureNode,
	isTrackCaptureErrorMessage,
	isTrackCaptureFrameMessage,
	TrackCaptureMessageKind,
} from './TrackCaptureWorklet';
import type {VoiceInputContexts} from './VoiceAudioContexts';

export const NATIVE_SCREEN_AUDIO_SAMPLE_RATE_HZ = 48_000;
export const NATIVE_SCREEN_AUDIO_CHANNELS = 2;
export const NATIVE_SCREEN_AUDIO_CHUNK_FRAMES = 960;
const NATIVE_SCREEN_AUDIO_GAP_FRAMES_MAX = NATIVE_SCREEN_AUDIO_SAMPLE_RATE_HZ;

export class NativeScreenAudioChunker {
	private chunk = new Float32Array(NATIVE_SCREEN_AUDIO_CHUNK_FRAMES * NATIVE_SCREEN_AUDIO_CHANNELS);
	private filled = 0;

	constructor(private readonly send: (samples: Float32Array) => void) {}

	pushPlanar(planes: Float32Array, frames: number, channels: number): void {
		const right = channels > 1 ? frames : 0;
		for (let frame = 0; frame < frames; frame += 1) {
			this.write(planes[frame] ?? 0, planes[right + frame] ?? 0);
		}
	}

	pushSilence(frames: number): void {
		for (let frame = 0; frame < Math.min(frames, NATIVE_SCREEN_AUDIO_GAP_FRAMES_MAX); frame += 1) {
			this.write(0, 0);
		}
	}

	private write(left: number, right: number): void {
		this.chunk[this.filled] = left;
		this.chunk[this.filled + 1] = right;
		this.filled += NATIVE_SCREEN_AUDIO_CHANNELS;
		if (this.filled === this.chunk.length) {
			const full = this.chunk;
			this.chunk = new Float32Array(full.length);
			this.filled = 0;
			this.send(full);
		}
	}
}

export interface NativeScreenAudioRelayOptions {
	readonly track: MediaStreamTrack;
	readonly inputContexts: VoiceInputContexts;
	readonly logger: VoiceClientLogger;
	readonly send: (samples: Float32Array) => void;
	readonly failed: (error: unknown) => void;
}

export interface NativeScreenAudioRelay {
	stop(): void;
}

export async function startNativeScreenAudioRelay(
	options: NativeScreenAudioRelayOptions,
): Promise<NativeScreenAudioRelay> {
	const input = options.inputContexts.acquireSource(options.track);
	if (input === null) {
		throw new Error('The shared voice input AudioContext cannot read the device screen audio track');
	}
	const {context} = input.lease;
	const {source} = input;
	let node: AudioWorkletNode | null = null;
	let delivery: MessagePort | null = null;
	let stopped = false;
	const stop = (): void => {
		if (stopped) {
			return;
		}
		stopped = true;
		const failures: Array<unknown> = [];
		for (const step of [
			() => source.disconnect(),
			() => node?.disconnect(),
			() => node?.port.close(),
			() => delivery?.close(),
		]) {
			try {
				step();
			} catch (error) {
				failures.push(error);
			}
		}
		input.lease.release();
		if (failures.length > 0) {
			options.logger.warn('voice.fluxer_voice_native_screen_audio_release.failed', {
				error: new AggregateError(failures, 'Device screen audio relay release failed'),
			});
		}
	};
	try {
		if (context.sampleRate !== NATIVE_SCREEN_AUDIO_SAMPLE_RATE_HZ) {
			throw new Error(`The native engine takes device screen audio at 48 kHz, not ${context.sampleRate} Hz`);
		}
		node = await createTrackCaptureNode({context, channelCount: NATIVE_SCREEN_AUDIO_CHANNELS, latencySeconds: 0});
		source.connect(node);
		node.connect(context.destination);
		const chunker = new NativeScreenAudioChunker(options.send);
		const port = attachTrackCaptureDelivery({port: node.port});
		delivery = port;
		port.onmessage = (event: MessageEvent<unknown>) => {
			const message = event.data;
			if (stopped) {
				return;
			}
			if (isTrackCaptureErrorMessage(message)) {
				options.failed(new Error(message.message));
				return;
			}
			if (!isTrackCaptureFrameMessage(message)) {
				return;
			}
			chunker.pushSilence(message.droppedFrames);
			chunker.pushPlanar(new Float32Array(message.buffer), message.numberOfFrames, message.numberOfChannels);
			port.postMessage({type: TrackCaptureMessageKind.RECYCLE, buffer: message.buffer}, [message.buffer]);
		};
		port.start();
		await context.resume();
	} catch (error) {
		stop();
		throw error;
	}
	return {stop};
}
