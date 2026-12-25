// SPDX-License-Identifier: AGPL-3.0-or-later

import {ensureWorkletModule} from './WorkletModules';
import REFERENCE_TAP_WORKLET_SOURCE from './worklets/reference-tap.worklet.js?raw';

export const REFERENCE_TAP_PROCESSOR_NAME = 'fluxer-voice-reference-tap';
const REFERENCE_TAP_DETACH_MESSAGE_KIND = 'detach';

export function releaseReferenceTapNode(node: AudioWorkletNode): void {
	try {
		node.port.postMessage({type: REFERENCE_TAP_DETACH_MESSAGE_KIND});
	} finally {
		node.port.close();
	}
}

export async function createReferenceTapNode(context: BaseAudioContext): Promise<AudioWorkletNode> {
	await ensureWorkletModule(context, REFERENCE_TAP_WORKLET_SOURCE);
	return new AudioWorkletNode(context, REFERENCE_TAP_PROCESSOR_NAME, {
		numberOfInputs: 1,
		numberOfOutputs: 0,
		channelCount: 1,
		channelCountMode: 'explicit',
		channelInterpretation: 'speakers',
	});
}
