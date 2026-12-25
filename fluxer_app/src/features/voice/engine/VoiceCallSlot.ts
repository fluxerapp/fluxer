// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceConnectionFailureReason} from '@app/features/voice/engine/VoiceConnectionStateMachine';

export interface VoiceCallTarget {
	readonly guildId: string | null;
	readonly channelId: string;
}

export type VoiceCallPhase = 'idle' | 'connecting' | 'connected' | 'audible' | 'reconnecting' | 'moving' | 'failed';
export type VoiceReconnectKind = 'signal' | 'media' | 'rejoin';
export type VoiceCallFailureReason = VoiceConnectionFailureReason;

export interface VoiceCallFailure {
	readonly reason: VoiceCallFailureReason;
}

export interface VoiceCallSlot {
	readonly phase: VoiceCallPhase;
	readonly target: VoiceCallTarget | null;
	readonly attemptId: number;
	readonly attemptStartedAt: number;
	readonly phaseSince: number;
	readonly mediaSessionId: string | null;
	readonly reconnectKind: VoiceReconnectKind | null;
	readonly signalDownSince: number | null;
	readonly everAudible: boolean;
	readonly failure: VoiceCallFailure | null;
}

export interface VoiceCallSlotSignals {
	readonly guildId: string | null;
	readonly channelId: string | null;
	readonly connected: boolean;
	readonly reconnecting: boolean;
	readonly inChannelMove: boolean;
	readonly failedTarget: VoiceCallTarget | null;
	readonly userMoveTarget: VoiceCallTarget | null;
	readonly rejoinTarget: VoiceCallTarget | null;
	readonly attemptId: number;
	readonly attemptStartedAt: number;
	readonly mediaSessionId: string | null;
	readonly audible: boolean;
	readonly reconnectKind: 'signal' | 'media' | null;
	readonly signalDownSince: number | null;
	readonly mediaStalledSince: number | null;
	readonly failureReason: VoiceCallFailureReason;
}

export const IDLE_VOICE_CALL_SLOT: VoiceCallSlot = Object.freeze({
	phase: 'idle',
	target: null,
	attemptId: 0,
	attemptStartedAt: 0,
	phaseSince: 0,
	mediaSessionId: null,
	reconnectKind: null,
	signalDownSince: null,
	everAudible: false,
	failure: null,
});

interface PhaseChoice {
	readonly phase: VoiceCallPhase;
	readonly target: VoiceCallTarget | null;
	readonly reconnectKind: VoiceReconnectKind | null;
	readonly since: number | null;
}

function choosePhase(signals: VoiceCallSlotSignals): PhaseChoice {
	const channel: VoiceCallTarget | null =
		signals.channelId === null ? null : {guildId: signals.guildId, channelId: signals.channelId};
	if (signals.failedTarget !== null)
		return {phase: 'failed', target: signals.failedTarget, reconnectKind: null, since: null};
	if (signals.userMoveTarget !== null)
		return {phase: 'moving', target: signals.userMoveTarget, reconnectKind: null, since: null};
	if (signals.inChannelMove) return {phase: 'moving', target: channel, reconnectKind: null, since: null};
	if (signals.reconnecting && channel !== null) {
		const kind = signals.reconnectKind ?? 'media';
		if (kind === 'signal' && signals.mediaStalledSince !== null)
			return {phase: 'reconnecting', target: channel, reconnectKind: 'media', since: signals.mediaStalledSince};
		return {
			phase: 'reconnecting',
			target: channel,
			reconnectKind: kind,
			since: kind === 'signal' ? signals.signalDownSince : null,
		};
	}
	if (signals.rejoinTarget !== null && !(signals.audible && signals.connected))
		return {phase: 'reconnecting', target: signals.rejoinTarget, reconnectKind: 'rejoin', since: null};
	if (channel === null) return {phase: 'idle', target: null, reconnectKind: null, since: null};
	if (!signals.connected) return {phase: 'connecting', target: channel, reconnectKind: null, since: null};
	if (signals.mediaStalledSince !== null && signals.audible)
		return {phase: 'reconnecting', target: channel, reconnectKind: 'media', since: signals.mediaStalledSince};
	if (signals.reconnectKind === 'signal' && signals.signalDownSince !== null)
		return {phase: 'reconnecting', target: channel, reconnectKind: 'signal', since: signals.signalDownSince};
	return {phase: signals.audible ? 'audible' : 'connected', target: channel, reconnectKind: null, since: null};
}

export function selectVoiceCallSlot(
	signals: VoiceCallSlotSignals,
	previous: VoiceCallSlot = IDLE_VOICE_CALL_SLOT,
	now = 0,
): VoiceCallSlot {
	const choice = choosePhase(signals);
	if (choice.phase === 'idle') return IDLE_VOICE_CALL_SLOT;
	const sameAttempt = previous.phase !== 'idle' && previous.attemptId === signals.attemptId;
	const continuesRejoin =
		choice.reconnectKind === 'rejoin' || (previous.reconnectKind === 'rejoin' && sameAttempt === false);
	const sameCall = isSameVoiceCallTarget(previous.target, choice.target) && (sameAttempt || continuesRejoin);
	const samePhase = sameCall && previous.phase === choice.phase && previous.reconnectKind === choice.reconnectKind;
	const phaseSince = choice.since ?? (samePhase ? previous.phaseSince : now);
	return {
		phase: choice.phase,
		target: choice.target,
		attemptId: signals.attemptId,
		attemptStartedAt: signals.attemptStartedAt,
		phaseSince,
		mediaSessionId: signals.mediaSessionId,
		reconnectKind: choice.reconnectKind,
		signalDownSince: choice.reconnectKind === 'signal' ? (choice.since ?? phaseSince) : null,
		everAudible: choice.phase === 'audible' || (sameCall && previous.everAudible),
		failure: choice.phase === 'failed' ? {reason: signals.failureReason} : null,
	};
}

export function isSameVoiceCallTarget(a: VoiceCallTarget | null, b: VoiceCallTarget | null): boolean {
	if (a === null || b === null) return a === b;
	return a.channelId === b.channelId && a.guildId === b.guildId;
}
