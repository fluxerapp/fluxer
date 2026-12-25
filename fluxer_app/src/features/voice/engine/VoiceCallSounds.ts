// SPDX-License-Identifier: AGPL-3.0-or-later

import {SoundType} from '@app/features/notification/utils/SoundUtils';
import * as SoundCommands from '@app/features/ui/commands/SoundCommands';
import {
	isSameVoiceCallTarget,
	type VoiceCallSlot,
	type VoiceCallTarget,
} from '@app/features/voice/engine/VoiceCallSlot';
import {
	discardVoiceJoinChimeSequence,
	playSelfJoinChimeOnce,
	startVoiceJoinChimeSequence,
} from '@app/features/voice/engine/VoiceSelfJoinChime';
import {
	markVoiceUiTimelineAfterPaint,
	VoiceUiTimelineMark,
} from '@app/features/voice/presentation/VoiceUiTimelineMarks';
import StageStartDraft from '@app/features/voice/state/StageStartDraft';

export type VoiceCallArrival = 'join' | 'move';

export interface VoiceCallSoundsHost {
	readonly arrive: (target: VoiceCallTarget, arrival: VoiceCallArrival, signal: AbortSignal) => void;
	readonly entrance: () => void;
	readonly disconnect: () => void;
	readonly audibleEdge: () => void;
	readonly withholdJoin: (target: VoiceCallTarget) => boolean;
}

export interface VoiceCallSoundsSource {
	readonly userId: () => string | null;
	readonly connectionId: () => string | null;
	readonly requestEntranceSound: () => void;
	readonly withholdJoinSound: (target: VoiceCallTarget) => boolean;
}

function playArrivalSound(
	arrival: VoiceCallArrival,
	connectionId: string | null,
	signal: AbortSignal,
): Promise<boolean> {
	if (arrival === 'join') return playSelfJoinChimeOnce(connectionId, signal);
	if (signal.aborted) return Promise.resolve(false);
	SoundCommands.playSound(SoundType.UserMove);
	return Promise.resolve(true);
}

export function voiceCallSoundsHost(source: VoiceCallSoundsSource): VoiceCallSoundsHost {
	return {
		arrive: (target, arrival, signal) => {
			const connectionId = source.connectionId();
			const userId = source.userId();
			if (userId === null) {
				void playArrivalSound(arrival, connectionId, signal);
				return;
			}
			void startVoiceJoinChimeSequence({userId, channelId: target.channelId}, connectionId, (sequenceSignal) =>
				playArrivalSound(arrival, connectionId, AbortSignal.any([signal, sequenceSignal])),
			);
		},
		entrance: () => source.requestEntranceSound(),
		disconnect: () => {
			if (!StageStartDraft.silencesVoice) SoundCommands.playSound(SoundType.VoiceDisconnect);
		},
		audibleEdge: () => markVoiceUiTimelineAfterPaint(VoiceUiTimelineMark.CHIME_PLAYED),
		withholdJoin: (target) => {
			if (!source.withholdJoinSound(target)) return false;
			const userId = source.userId();
			if (userId !== null) discardVoiceJoinChimeSequence({userId, channelId: target.channelId});
			return true;
		},
	};
}

export class VoiceCallSounds {
	private heard: VoiceCallTarget | null = null;
	private withheld: VoiceCallTarget | null = null;
	private chime: AbortController | null = null;
	private leftAttemptId = 0;
	private readonly host: VoiceCallSoundsHost;

	constructor(host: VoiceCallSoundsHost) {
		this.host = host;
	}

	observe(slot: VoiceCallSlot): void {
		if (slot.phase === 'idle' || slot.phase === 'failed') {
			this.end();
			return;
		}
		if (!slot.everAudible || slot.target === null || slot.attemptId <= this.leftAttemptId) return;
		const heard = this.heard;
		if (heard !== null && isSameVoiceCallTarget(heard, slot.target)) return;
		this.heard = slot.target;
		this.withheld = null;
		this.abortChime();
		const arrival: VoiceCallArrival = heard === null ? 'join' : 'move';
		if (arrival === 'join' && this.host.withholdJoin(slot.target)) this.withheld = slot.target;
		else this.chimeArrival(slot.target, arrival);
		this.host.entrance();
	}

	releaseWithheldJoin(target: VoiceCallTarget): void {
		const withheld = this.withheld;
		if (withheld === null || !isSameVoiceCallTarget(withheld, target)) return;
		this.withheld = null;
		this.chimeArrival(target, 'join');
	}

	leave(attemptId: number): void {
		this.leftAttemptId = Math.max(this.leftAttemptId, attemptId);
		this.heard = null;
		this.withheld = null;
		this.abortChime();
		this.host.disconnect();
	}

	dispose(): void {
		this.heard = null;
		this.withheld = null;
		this.abortChime();
	}

	private end(): void {
		if (this.heard === null) return;
		this.heard = null;
		this.withheld = null;
		this.abortChime();
		this.host.disconnect();
	}

	private chimeArrival(target: VoiceCallTarget, arrival: VoiceCallArrival): void {
		this.host.audibleEdge();
		const chime = new AbortController();
		this.chime = chime;
		this.host.arrive(target, arrival, chime.signal);
	}

	private abortChime(): void {
		this.chime?.abort();
		this.chime = null;
	}
}
