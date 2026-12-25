// SPDX-License-Identifier: AGPL-3.0-or-later

import {throwCollectedFailures} from '../internal/AggregateOperations';
import {FrameBatch, type RequestFrame} from './FrameBatch';
import {
	performanceClock,
	readSpeakingEdges,
	VOICE_PLAYOUT_STREAMS_MAX,
	type VoicePlayoutClock,
	VoicePlayoutMessageKind,
	type VoicePlayoutSpeakingEdge,
} from './VoicePlayoutProtocol';
import {ensureWorkletModule} from './WorkletModules';
import VOICE_PLAYOUT_WORKLET_SOURCE from './worklets/voice-playout.worklet.js?raw';

const VOICE_PLAYOUT_PROCESSOR_NAME = 'fluxer-voice-playout';
const VOICE_PLAYOUT_CHANNELS = 2;
const VOICE_PLAYOUT_CLOCK_INTERVAL_MS = 2_000;

export interface VoicePlayoutHandle {
	readonly node: AudioWorkletNode;
	replaceDeliveryPort(): MessagePort;
	dispose(): void;
}

export interface VoicePlayoutOptions {
	readonly context: AudioContext;
	readonly module: WebAssembly.Module;
	readonly onSpeakingEdges: (edges: ReadonlyArray<VoicePlayoutSpeakingEdge>) => void;
	readonly onProcessorError: (error: Error) => void;
	readonly clock?: VoicePlayoutClock;
	readonly requestFrame?: RequestFrame;
}

export interface VoicePlayoutClockContext {
	readonly currentTime: number;
	readonly baseLatency?: number;
	readonly outputLatency?: number;
	getOutputTimestamp?(): AudioTimestamp;
}

function latencySeconds(value: number | undefined): number {
	return value !== undefined && Number.isFinite(value) && value > 0 ? value : 0;
}

export function playoutClockOffsetSeconds(context: VoicePlayoutClockContext, clock: VoicePlayoutClock): number {
	const stamp = context.getOutputTimestamp?.();
	const contextTime = stamp?.contextTime ?? 0;
	const performanceTime = stamp?.performanceTime ?? 0;
	if (contextTime > 0 && performanceTime > 0) {
		const latency = latencySeconds(context.baseLatency) + latencySeconds(context.outputLatency);
		return (clock.timeOrigin + performanceTime) / 1_000 - contextTime - latency;
	}
	return (clock.timeOrigin + clock.now()) / 1_000 - context.currentTime;
}

export async function createVoicePlayoutNode(options: VoicePlayoutOptions): Promise<VoicePlayoutHandle> {
	const {context, module, onSpeakingEdges, onProcessorError} = options;
	const clock = options.clock ?? performanceClock;
	await ensureWorkletModule(context, VOICE_PLAYOUT_WORKLET_SOURCE);
	const node = new AudioWorkletNode(context, VOICE_PLAYOUT_PROCESSOR_NAME, {
		numberOfInputs: 0,
		numberOfOutputs: 1,
		outputChannelCount: [VOICE_PLAYOUT_CHANNELS],
		processorOptions: {capacity: VOICE_PLAYOUT_STREAMS_MAX},
	});
	let disposed = false;
	let deliveryAttached = false;
	const edges = new FrameBatch<number, VoicePlayoutSpeakingEdge>(onSpeakingEdges, options.requestFrame);
	const syncClock = (): void => {
		if (!disposed) {
			node.port.postMessage({
				type: VoicePlayoutMessageKind.CLOCK,
				offsetSeconds: playoutClockOffsetSeconds(context, clock),
			});
		}
	};
	const handleProcessorError = (): void => {
		if (!disposed) {
			onProcessorError(new Error('Voice playout audio processor failed'));
		}
	};
	node.addEventListener('processorerror', handleProcessorError);
	node.port.onmessage = (event: MessageEvent<unknown>) => {
		for (const edge of readSpeakingEdges(event.data)) {
			edges.add(edge.stream, edge);
		}
	};
	node.port.postMessage({type: VoicePlayoutMessageKind.MODULE, module});
	syncClock();
	const clockTimer = setInterval(syncClock, VOICE_PLAYOUT_CLOCK_INTERVAL_MS);
	context.addEventListener('statechange', syncClock);
	return {
		node,
		replaceDeliveryPort(): MessagePort {
			if (disposed) {
				throw new Error('Voice playout is disposed');
			}
			const channel = new MessageChannel();
			try {
				node.port.postMessage({type: VoicePlayoutMessageKind.ATTACH_DELIVERY, port: channel.port2}, [channel.port2]);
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
				() => clearInterval(clockTimer),
				() => context.removeEventListener('statechange', syncClock),
				() => edges.dispose(),
				() => (deliveryAttached ? node.port.postMessage({type: VoicePlayoutMessageKind.DETACH_DELIVERY}) : undefined),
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
			throwCollectedFailures({failures, message: 'Voice playout teardown failed'});
		},
	};
}
