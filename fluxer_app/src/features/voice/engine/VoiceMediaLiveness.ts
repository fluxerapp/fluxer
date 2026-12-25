// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceCallSlot} from '@app/features/voice/engine/VoiceCallSlot';
import {MEDIA_LIVENESS_MS} from '@app/features/voice/presentation/VoicePresentationTimings';

export interface VoiceRemoteMicrophoneState {
	readonly speaking: boolean;
	readonly subscribed: boolean;
	readonly enabled: boolean;
	readonly muted: boolean;
}

export function isInboundAudioExpected(deafened: boolean, microphones: Iterable<VoiceRemoteMicrophoneState>): boolean {
	if (deafened) return false;
	for (const microphone of microphones) {
		if (microphone.speaking && microphone.subscribed && microphone.enabled && !microphone.muted) return true;
	}
	return false;
}

export function isMediaLivenessWatched(slot: VoiceCallSlot, mediaStalledSince: number | null): boolean {
	if (slot.phase === 'audible') return true;
	if (slot.phase !== 'reconnecting') return false;
	return mediaStalledSince !== null || (slot.reconnectKind === 'signal' && slot.everAudible);
}

export interface VoiceMediaLivenessObservation {
	readonly at: number;
	readonly inboundPackets: number | null;
	readonly inboundKbps: number | null;
	readonly remoteMicrophones: Iterable<VoiceRemoteMicrophoneState>;
}

export class VoiceMediaLiveness {
	private deafened = false;
	private lastActiveAt: number | null = null;
	private lastInboundPackets: number | null = null;
	private stalledSinceValue: number | null = null;

	get stalledSince(): number | null {
		return this.stalledSinceValue;
	}

	observe(observation: VoiceMediaLivenessObservation): number | null {
		if (this.isActive(observation)) {
			this.lastActiveAt = observation.at;
			this.stalledSinceValue = null;
			return null;
		}
		if (this.stalledSinceValue !== null) return this.stalledSinceValue;
		if (!isInboundAudioExpected(this.deafened, observation.remoteMicrophones)) {
			this.lastActiveAt = null;
			return null;
		}
		if (this.lastActiveAt === null) {
			this.lastActiveAt = observation.at;
			return null;
		}
		if (observation.at - this.lastActiveAt >= MEDIA_LIVENESS_MS) this.stalledSinceValue = this.lastActiveAt;
		return this.stalledSinceValue;
	}

	setDeafened(deafened: boolean): boolean {
		if (this.deafened === deafened) return false;
		this.deafened = deafened;
		this.reset();
		return true;
	}

	reset(): void {
		this.lastActiveAt = null;
		this.lastInboundPackets = null;
		this.stalledSinceValue = null;
	}

	private isActive(observation: VoiceMediaLivenessObservation): boolean {
		if (observation.inboundPackets !== null) {
			const previous = this.lastInboundPackets;
			this.lastInboundPackets = observation.inboundPackets;
			return previous !== null && observation.inboundPackets > previous;
		}
		return (observation.inboundKbps ?? 0) > 0;
	}
}
