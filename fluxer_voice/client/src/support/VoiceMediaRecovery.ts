// SPDX-License-Identifier: AGPL-3.0-or-later

export const VOICE_MEDIA_STALL_REJOIN_MS = 8_000;
export const VOICE_MEDIA_STALL_REJOIN_RESET_MS = 60_000;
export const VOICE_PLAYOUT_STALL_MS = 2_000;

export interface VoiceMediaStallObservation {
	readonly at: number;
	readonly target: string | null;
	readonly stalledSince: number | null;
	readonly audible: boolean;
}

interface MediaStall {
	readonly since: number;
	readonly seenAt: number;
}

interface RejoinSpent {
	readonly target: string;
	healthySince: number | null;
}

export class VoiceMediaStallRecovery {
	private stall: MediaStall | null = null;
	private spent: RejoinSpent | null = null;

	observe(observation: VoiceMediaStallObservation): boolean {
		const {at, target, stalledSince, audible} = observation;
		const spent = this.spent?.target === target ? this.spent : null;
		this.spent = spent;
		if (stalledSince === null) {
			this.stall = null;
			if (spent !== null) this.noteHealthy(spent, audible, at);
			return false;
		}
		if (spent !== null) spent.healthySince = null;
		let stall = this.stall;
		if (stall === null || stall.since !== stalledSince) {
			stall = {since: stalledSince, seenAt: at};
			this.stall = stall;
		}
		if (spent !== null || target === null || at - stall.seenAt < VOICE_MEDIA_STALL_REJOIN_MS) return false;
		this.spent = {target, healthySince: null};
		return true;
	}

	interrupt(): void {
		this.stall = null;
		if (this.spent !== null) this.spent.healthySince = null;
	}

	reset(): void {
		this.stall = null;
		this.spent = null;
	}

	private noteHealthy(spent: RejoinSpent, audible: boolean, at: number): void {
		if (!audible) {
			spent.healthySince = null;
			return;
		}
		spent.healthySince ??= at;
		if (at - spent.healthySince >= VOICE_MEDIA_STALL_REJOIN_RESET_MS) this.spent = null;
	}
}

export const VoicePlayoutStallCause = Object.freeze({
	CONTEXT_SUSPENDED: 'contextSuspended',
	SINK_REJECTED: 'sinkRejected',
	MIXER_STALLED: 'mixerStalled',
} as const);

export type VoicePlayoutStallCause = (typeof VoicePlayoutStallCause)[keyof typeof VoicePlayoutStallCause];

export interface VoicePlayoutObservation {
	readonly at: number;
	readonly deafened: boolean;
	readonly contextState: string | null;
	readonly inboundAudioPackets: number | null;
	readonly playoutSamples: number | null;
}

export class VoicePlayoutStall {
	private suspendedSince: number | null = null;
	private mixerStalledSince: number | null = null;
	private lastInbound: number | null = null;
	private lastPlayout: number | null = null;
	private reported: VoicePlayoutStallCause | null = null;
	private rejectedSink: string | null = null;

	observe(observation: VoicePlayoutObservation): VoicePlayoutStallCause | null {
		const cause = observation.deafened ? this.pause() : this.detect(observation);
		if (cause === null) {
			if (this.reported !== VoicePlayoutStallCause.SINK_REJECTED) this.reported = null;
			return null;
		}
		if (this.reported === cause) return null;
		this.reported = cause;
		return cause;
	}

	noteSinkRejected(deviceId: string): VoicePlayoutStallCause | null {
		if (this.rejectedSink === deviceId) return null;
		this.rejectedSink = deviceId;
		this.reported = VoicePlayoutStallCause.SINK_REJECTED;
		return VoicePlayoutStallCause.SINK_REJECTED;
	}

	noteSinkApplied(deviceId: string): void {
		if (this.rejectedSink !== deviceId) return;
		this.rejectedSink = null;
		if (this.reported === VoicePlayoutStallCause.SINK_REJECTED) this.reported = null;
	}

	reset(): void {
		this.pause();
		this.reported = null;
		this.rejectedSink = null;
	}

	private pause(): null {
		this.suspendedSince = null;
		this.mixerStalledSince = null;
		this.lastInbound = null;
		this.lastPlayout = null;
		return null;
	}

	private detect(observation: VoicePlayoutObservation): VoicePlayoutStallCause | null {
		const suspended = observation.contextState === 'suspended' || observation.contextState === 'interrupted';
		this.suspendedSince = suspended ? (this.suspendedSince ?? observation.at) : null;
		const mixerStalled = this.mixerStalled(observation);
		this.mixerStalledSince = mixerStalled ? (this.mixerStalledSince ?? observation.at) : null;
		if (this.suspendedSince !== null && observation.at - this.suspendedSince >= VOICE_PLAYOUT_STALL_MS) {
			return VoicePlayoutStallCause.CONTEXT_SUSPENDED;
		}
		if (this.mixerStalledSince !== null && observation.at - this.mixerStalledSince >= VOICE_PLAYOUT_STALL_MS) {
			return VoicePlayoutStallCause.MIXER_STALLED;
		}
		return null;
	}

	private mixerStalled(observation: VoicePlayoutObservation): boolean {
		const previousInbound = this.lastInbound;
		const previousPlayout = this.lastPlayout;
		this.lastInbound = observation.inboundAudioPackets;
		this.lastPlayout = observation.playoutSamples;
		if (
			observation.inboundAudioPackets === null ||
			observation.playoutSamples === null ||
			previousInbound === null ||
			previousPlayout === null
		) {
			return false;
		}
		return observation.inboundAudioPackets > previousInbound && observation.playoutSamples <= previousPlayout;
	}
}
