// SPDX-License-Identifier: AGPL-3.0-or-later

import {isPumpInputChannels, type PumpInputChannels} from './MediaPumpProtocol';
import {ensureWorkletModule} from './WorkletModules';
import TRACK_CAPTURE_WORKLET_SOURCE from './worklets/track-capture.worklet.js?raw';

export const TRACK_CAPTURE_PROCESSOR_NAME = 'fluxer-quic-audio-capture';
export const TRACK_CAPTURE_CHANNELS_MAX = 32;
const TRACK_CAPTURE_FRAMES_MAX = 8_192;
const TRACK_CAPTURE_SAMPLE_RATE_MAX = 384_000;

export const TrackCaptureMessageKind = Object.freeze({
	ATTACH_DELIVERY: 'attachDelivery',
	ERROR: 'error',
	FRAME: 'frame',
	RECYCLE: 'recycle',
} as const);

export type TrackCaptureMessageKind = (typeof TrackCaptureMessageKind)[keyof typeof TrackCaptureMessageKind];

export interface TrackCaptureFrameMessage {
	readonly type: typeof TrackCaptureMessageKind.FRAME;
	readonly buffer: ArrayBuffer;
	readonly numberOfFrames: number;
	readonly numberOfChannels: number;
	readonly droppedFrames: number;
	readonly sampleRate: number;
	readonly stamp: number;
}

export interface TrackCaptureErrorMessage {
	readonly type: typeof TrackCaptureMessageKind.ERROR;
	readonly message: string;
}

export interface TrackCaptureChannelSelection {
	readonly inputChannels: PumpInputChannels;
	readonly outputChannels: number;
}

export interface TrackCaptureNodeOptions {
	readonly context: AudioContext;
	readonly channelCount: number;
	readonly latencySeconds: number;
	readonly selection?: TrackCaptureChannelSelection;
}

export interface TrackCaptureDeliveryTarget {
	readonly port: MessagePort;
}

function isRecord(value: unknown): value is Record<string, unknown> {
	return value != null && typeof value === 'object';
}

function isNonNegativeSafeInteger(value: unknown): value is number {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= 0;
}

export function isTrackCaptureErrorMessage(message: unknown): message is TrackCaptureErrorMessage {
	return isRecord(message) && message.type === TrackCaptureMessageKind.ERROR && typeof message.message === 'string';
}

export function isTrackCaptureFrameMessage(message: unknown): message is TrackCaptureFrameMessage {
	if (!isRecord(message) || message.type !== TrackCaptureMessageKind.FRAME) {
		return false;
	}
	if (!(message.buffer instanceof ArrayBuffer)) {
		return false;
	}
	const {numberOfFrames, numberOfChannels, droppedFrames, sampleRate, stamp} = message;
	if (!isNonNegativeSafeInteger(numberOfFrames) || numberOfFrames === 0 || numberOfFrames > TRACK_CAPTURE_FRAMES_MAX) {
		return false;
	}
	if (
		!isNonNegativeSafeInteger(numberOfChannels) ||
		numberOfChannels === 0 ||
		numberOfChannels > TRACK_CAPTURE_CHANNELS_MAX
	) {
		return false;
	}
	if (!isNonNegativeSafeInteger(droppedFrames) || !isNonNegativeSafeInteger(stamp)) {
		return false;
	}
	if (typeof sampleRate !== 'number' || !Number.isFinite(sampleRate) || sampleRate <= 0) {
		return false;
	}
	if (sampleRate > TRACK_CAPTURE_SAMPLE_RATE_MAX) {
		return false;
	}
	return message.buffer.byteLength === numberOfFrames * numberOfChannels * Float32Array.BYTES_PER_ELEMENT;
}

export function ensureTrackCaptureWorklet(context: BaseAudioContext): Promise<void> {
	return ensureWorkletModule(context, TRACK_CAPTURE_WORKLET_SOURCE);
}

export async function createTrackCaptureNode(options: TrackCaptureNodeOptions): Promise<AudioWorkletNode> {
	const {context, channelCount, latencySeconds, selection} = options;
	if (!Number.isSafeInteger(channelCount) || channelCount <= 0 || channelCount > TRACK_CAPTURE_CHANNELS_MAX) {
		throw new RangeError('Track capture channel count is outside its supported bounds');
	}
	if (
		selection != null &&
		(!isPumpInputChannels(selection.inputChannels) ||
			(selection.outputChannels !== 1 && selection.outputChannels !== 2))
	) {
		throw new RangeError('Track capture channel selection is outside its supported values');
	}
	if (!Number.isFinite(latencySeconds) || latencySeconds < 0) {
		throw new RangeError('Track capture latency must be a finite non-negative number of seconds');
	}
	await ensureTrackCaptureWorklet(context);
	return new AudioWorkletNode(context, TRACK_CAPTURE_PROCESSOR_NAME, {
		numberOfInputs: 1,
		numberOfOutputs: 1,
		channelCount,
		channelCountMode: 'explicit',
		outputChannelCount: [1],
		processorOptions: {latencyFrames: Math.round(latencySeconds * context.sampleRate), selection: selection ?? null},
	});
}

export function attachTrackCaptureDelivery(target: TrackCaptureDeliveryTarget): MessagePort {
	const channel = new MessageChannel();
	try {
		target.port.postMessage({type: TrackCaptureMessageKind.ATTACH_DELIVERY, port: channel.port2}, [channel.port2]);
	} catch (error) {
		channel.port1.close();
		channel.port2.close();
		throw error;
	}
	return channel.port1;
}
