// SPDX-License-Identifier: AGPL-3.0-or-later

import {throwCollectedFailures} from '../internal/AggregateOperations';
import {VOICE_AUDIO_SAMPLE_RATE_HZ} from './VoiceAudioContract';
import {ensureWorkletModule} from './WorkletModules';
import MIC_TEST_PLAYOUT_WORKLET_SOURCE from './worklets/mic-test-playout.worklet.js?raw';

const MIC_TEST_PLAYOUT_PROCESSOR_NAME = 'fluxer-mic-test-playout';
const MIC_TEST_PLAYOUT_CHANNELS_MAX = 2;
const MIC_TEST_PLAYOUT_PRIME_SECONDS = 0.03;
export const MIC_TEST_PLAYOUT_DELIVERIES_IN_FLIGHT_MAX = 32;

export const MicTestPlayoutMessageKind = Object.freeze({
	ACCEPTED: 'accepted',
	ATTACH_DELIVERY: 'attachDelivery',
	DETACH_DELIVERY: 'detachDelivery',
	PCM: 'pcm',
} as const);

export type MicTestPlayoutMessageKind = (typeof MicTestPlayoutMessageKind)[keyof typeof MicTestPlayoutMessageKind];

export interface MicTestPlayoutHandle {
	readonly node: AudioWorkletNode;
	replaceDeliveryPort(): MessagePort;
	dispose(): void;
}

export interface MicTestPlayoutOptions {
	readonly context: AudioContext;
	readonly channelCount: number;
	readonly onProcessorError: (error: Error) => void;
}

export async function createMicTestPlayoutNode(options: MicTestPlayoutOptions): Promise<MicTestPlayoutHandle> {
	const {context, onProcessorError} = options;
	if (!Number.isFinite(context.sampleRate) || context.sampleRate <= 0) {
		throw new Error('Mic test playout needs a running audio context sample rate');
	}
	const channels = Math.min(MIC_TEST_PLAYOUT_CHANNELS_MAX, Math.max(1, Math.trunc(options.channelCount) || 1));
	await ensureWorkletModule(context, MIC_TEST_PLAYOUT_WORKLET_SOURCE);
	const node = new AudioWorkletNode(context, MIC_TEST_PLAYOUT_PROCESSOR_NAME, {
		numberOfInputs: 0,
		numberOfOutputs: 1,
		outputChannelCount: [channels],
		processorOptions: {
			channelCount: channels,
			capacity: VOICE_AUDIO_SAMPLE_RATE_HZ,
			primeFrames: Math.round(VOICE_AUDIO_SAMPLE_RATE_HZ * MIC_TEST_PLAYOUT_PRIME_SECONDS),
			sourceSampleRate: VOICE_AUDIO_SAMPLE_RATE_HZ,
		},
	});
	let deliveryAttached = false;
	let disposed = false;
	const handleProcessorError = (): void => {
		if (!disposed) {
			onProcessorError(new Error('Mic test playout audio processor failed'));
		}
	};
	node.addEventListener('processorerror', handleProcessorError);
	return {
		node,
		replaceDeliveryPort(): MessagePort {
			if (disposed) {
				throw new Error('Mic test playout is disposed');
			}
			const channel = new MessageChannel();
			try {
				node.port.postMessage({type: MicTestPlayoutMessageKind.ATTACH_DELIVERY, port: channel.port2}, [channel.port2]);
			} catch (error) {
				channel.port1.close();
				channel.port2.close();
				throw error;
			}
			deliveryAttached = true;
			return channel.port1;
		},
		dispose(): void {
			if (disposed) {
				return;
			}
			disposed = true;
			const failures: Array<unknown> = [];
			for (const release of [
				() => (deliveryAttached ? node.port.postMessage({type: MicTestPlayoutMessageKind.DETACH_DELIVERY}) : undefined),
				() => node.disconnect(),
				() => node.removeEventListener('processorerror', handleProcessorError),
				() => {
					node.port.onmessage = null;
				},
				() => node.port.close(),
			]) {
				try {
					release();
				} catch (error) {
					failures.push(error);
				}
			}
			deliveryAttached = false;
			throwCollectedFailures({failures, message: 'Mic test playout teardown failed'});
		},
	};
}
