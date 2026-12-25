// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/features/platform/utils/AppLogger';
import {createVoiceAudioContext} from '@app/features/voice/engine/VoiceSharedAudioContext';
import NoiseSuppressionAvailability from '@app/features/voice/utils/noise_suppression/NoiseSuppressionAvailability';
import {
	type VoiceAudioContextLease,
	VoiceInputAudioContextPool,
	type VoiceInputSourceLease,
} from '@fluxer/voice_client/media';

export type VoiceInputContextLease = VoiceAudioContextLease;
export type {VoiceInputSourceLease};

export const voiceInputContexts = new VoiceInputAudioContextPool({
	logger: new Logger('VoiceInputAudioContext'),
	create: createVoiceAudioContext,
	onSharedRate: (sampleRate) => NoiseSuppressionAvailability.setInputContextRate(sampleRate),
});

export function isVoiceInputSourceLive(): boolean {
	return voiceInputContexts.sourceLive();
}

export function acquireVoiceInputContext(): VoiceInputContextLease | null {
	return voiceInputContexts.acquire();
}

export function acquireIdleVoiceInputContext(): VoiceInputContextLease | null {
	return voiceInputContexts.acquireIdle();
}

export function acquireVoiceInputSource(track: MediaStreamTrack): VoiceInputSourceLease | null {
	return voiceInputContexts.acquireSource(track);
}

export function acquireIdleVoiceInputSource(track: MediaStreamTrack): VoiceInputSourceLease | null {
	return voiceInputContexts.acquireIdleSource(track);
}

export function discardVoiceInputContext(context: AudioContext): void {
	voiceInputContexts.discard(context);
}
