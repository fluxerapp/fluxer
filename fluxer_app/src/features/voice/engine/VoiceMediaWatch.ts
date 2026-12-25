// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceCallSlot, VoiceCallTarget} from '@app/features/voice/engine/VoiceCallSlot';
import {
	isMediaLivenessWatched,
	VoiceMediaLiveness,
	type VoiceRemoteMicrophoneState,
} from '@app/features/voice/engine/VoiceMediaLiveness';
import {VoiceMediaStallRecovery, VoicePlayoutStall, type VoicePlayoutStallCause} from '@fluxer/voice_client/support';

export interface VoiceMediaWatchSample {
	readonly key: object;
	readonly inboundAudioPackets: number | null;
	readonly inboundKbps: number | null;
	readonly playoutSamples: number | null;
	readonly playoutContextState: string | null;
}

export interface VoiceMediaWatchTick {
	readonly at: number;
	readonly slot: VoiceCallSlot;
	readonly transportReconnecting: boolean;
	readonly sample: VoiceMediaWatchSample | null;
	readonly remoteMicrophones: Iterable<VoiceRemoteMicrophoneState>;
}

export interface VoiceMediaWatchOutcome {
	readonly rejoin: boolean;
	readonly playout: VoicePlayoutStallCause | null;
	readonly stalledChanged: boolean;
}

const NOTHING: VoiceMediaWatchOutcome = Object.freeze({rejoin: false, playout: null, stalledChanged: false});

function targetKey(target: VoiceCallTarget | null): string | null {
	return target === null ? null : `${target.guildId ?? ''}:${target.channelId}`;
}

export class VoiceMediaWatch {
	private readonly liveness = new VoiceMediaLiveness();
	private readonly stallRecovery = new VoiceMediaStallRecovery();
	private readonly playoutStall = new VoicePlayoutStall();
	private stalledSinceValue: number | null = null;
	private sampleKey: object | null = null;
	private deafened = false;

	get stalledSince(): number | null {
		return this.stalledSinceValue;
	}

	isWatched(slot: VoiceCallSlot): boolean {
		return isMediaLivenessWatched(slot, this.stalledSinceValue);
	}

	setDeafened(deafened: boolean): boolean {
		this.deafened = deafened;
		if (!this.liveness.setDeafened(deafened)) return false;
		this.sampleKey = null;
		this.stalledSinceValue = null;
		return true;
	}

	tick({at, slot, transportReconnecting, sample, remoteMicrophones}: VoiceMediaWatchTick): VoiceMediaWatchOutcome {
		const mediaStall = slot.phase === 'reconnecting' && slot.reconnectKind === 'media' && !transportReconnecting;
		const rejoin = this.stallRecovery.observe({
			at,
			target: targetKey(slot.target),
			stalledSince: mediaStall ? this.stalledSinceValue : null,
			audible: slot.phase === 'audible',
		});
		if (sample === null || sample.key === this.sampleKey) return rejoin ? {...NOTHING, rejoin} : NOTHING;
		this.sampleKey = sample.key;
		const playout = this.playoutStall.observe({
			at,
			deafened: this.deafened,
			contextState: sample.playoutContextState,
			inboundAudioPackets: sample.inboundAudioPackets,
			playoutSamples: sample.playoutSamples,
		});
		const stalledSince = this.liveness.observe({
			at,
			inboundPackets: sample.inboundAudioPackets,
			inboundKbps: sample.inboundKbps,
			remoteMicrophones,
		});
		const stalledChanged = stalledSince !== this.stalledSinceValue;
		this.stalledSinceValue = stalledSince;
		return {rejoin, playout, stalledChanged};
	}

	noteSinkRejected(deviceId: string): VoicePlayoutStallCause | null {
		return this.playoutStall.noteSinkRejected(deviceId);
	}

	noteSinkApplied(deviceId: string): void {
		this.playoutStall.noteSinkApplied(deviceId);
	}

	stop(): void {
		this.sampleKey = null;
		this.liveness.reset();
		this.stallRecovery.interrupt();
		this.playoutStall.reset();
		this.stalledSinceValue = null;
	}

	dispose(): void {
		this.stop();
		this.stallRecovery.reset();
	}
}
