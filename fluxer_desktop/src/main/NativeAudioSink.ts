// SPDX-License-Identifier: AGPL-3.0-or-later

import type {NativeAudioFrameMessage, NativeAudioSinkKind} from '@electron/common/Types';

const NATIVE_AUDIO_FRAME_CHANNEL = 'native-audio:frame';
const VOICE_HOST_SCREEN_AUDIO_SAMPLE_RATE = 48_000;
const VOICE_HOST_SCREEN_AUDIO_CHANNELS_MAX = 2;

interface NativeAudioSinkFrame {
	readonly captureId: string;
	readonly sampleRate: number;
	readonly channels: number;
	readonly timestampUs: number;
	readonly samples: Float32Array;
}

export interface NativeAudioSink {
	readonly kind: NativeAudioSinkKind;
	post(frame: NativeAudioSinkFrame): boolean;
}

export interface NativeAudioRendererTarget {
	send(channel: typeof NATIVE_AUDIO_FRAME_CHANNEL, message: NativeAudioFrameMessage): void;
}

interface FluxerVoiceScreenAudioFrame {
	readonly sampleRate: number;
	readonly channels: number;
	readonly samples: Float32Array;
}

export interface FluxerVoiceScreenAudioTarget {
	postScreenAudio(frame: FluxerVoiceScreenAudioFrame): boolean;
	attachScreenAudioPort(port: unknown): boolean;
}

function copySamplesBuffer(samples: Float32Array): ArrayBuffer {
	const copy = new Float32Array(samples.length);
	copy.set(samples);
	return copy.buffer;
}

export function createRendererAudioSink(target: NativeAudioRendererTarget): NativeAudioSink {
	return {
		kind: 'renderer',
		post: (frame) => {
			target.send(NATIVE_AUDIO_FRAME_CHANNEL, {
				captureId: frame.captureId,
				sampleRate: frame.sampleRate,
				channels: frame.channels,
				timestampUs: frame.timestampUs,
				samples: copySamplesBuffer(frame.samples),
			});
			return true;
		},
	};
}

function isVoiceHostScreenAudioFormat(sampleRate: number, channels: number): boolean {
	return (
		sampleRate === VOICE_HOST_SCREEN_AUDIO_SAMPLE_RATE &&
		Number.isInteger(channels) &&
		channels >= 1 &&
		channels <= VOICE_HOST_SCREEN_AUDIO_CHANNELS_MAX
	);
}

export function createVoiceHostAudioSink(target: FluxerVoiceScreenAudioTarget): NativeAudioSink {
	return {
		kind: 'voice-host',
		post: (frame) =>
			isVoiceHostScreenAudioFormat(frame.sampleRate, frame.channels) &&
			target.postScreenAudio({sampleRate: frame.sampleRate, channels: frame.channels, samples: frame.samples}),
	};
}
