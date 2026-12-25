// SPDX-License-Identifier: AGPL-3.0-or-later

export type VoiceReceiveReadiness = 'keyed' | 'pending' | 'unavailable' | 'off';
export type VoiceMicrophoneReadiness = 'published' | 'pending' | 'denied';

export interface VoiceAudibleInput {
	readonly mediaSessionId: string | null;
	readonly latched: boolean;
	readonly transportUp: boolean;
	readonly mediaConnecting: boolean;
	readonly receive: VoiceReceiveReadiness;
	readonly rosterOnlySelf: boolean;
	readonly sending: boolean;
	readonly microphone: VoiceMicrophoneReadiness;
}

export const NOT_AUDIBLE_INPUT: VoiceAudibleInput = Object.freeze({
	mediaSessionId: null,
	latched: false,
	transportUp: false,
	mediaConnecting: false,
	receive: 'pending',
	rosterOnlySelf: false,
	sending: true,
	microphone: 'pending',
});

export function connectingAudibleInput(mediaConnecting: boolean): VoiceAudibleInput {
	return mediaConnecting ? {...NOT_AUDIBLE_INPUT, mediaConnecting: true} : NOT_AUDIBLE_INPUT;
}

function isReceiveReady(input: VoiceAudibleInput): boolean {
	if (input.receive !== 'pending') return true;
	return input.rosterOnlySelf;
}

function isSendReady(input: VoiceAudibleInput): boolean {
	if (!input.sending) return true;
	return input.microphone !== 'pending';
}

export function isAwaitingCallKeys(input: VoiceAudibleInput): boolean {
	return input.transportUp && input.receive === 'pending' && !input.rosterOnlySelf;
}

export function isAwaitingMediaConnect(input: VoiceAudibleInput): boolean {
	return input.mediaConnecting && !input.transportUp;
}

export function isTransportReady(input: VoiceAudibleInput): boolean {
	if (input.mediaSessionId === null) return false;
	if (input.latched) return true;
	return input.transportUp && isReceiveReady(input);
}

export function isAudible(input: VoiceAudibleInput): boolean {
	if (!isTransportReady(input)) return false;
	return input.latched || isSendReady(input);
}

export class VoiceAudibleLatch {
	private latchedSessionId: string | null = null;

	isLatched(mediaSessionId: string | null): boolean {
		return mediaSessionId !== null && this.latchedSessionId === mediaSessionId;
	}

	observe(input: VoiceAudibleInput): boolean {
		const audible = isAudible({...input, latched: this.isLatched(input.mediaSessionId)});
		if (audible) this.latchedSessionId = input.mediaSessionId;
		return audible;
	}

	reset(): void {
		this.latchedSessionId = null;
	}
}
