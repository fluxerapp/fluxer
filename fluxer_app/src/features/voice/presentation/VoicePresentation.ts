// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	isSameVoiceCallTarget,
	type VoiceCallFailureReason,
	type VoiceCallPhase,
	type VoiceCallSlot,
	type VoiceCallTarget,
	type VoiceReconnectKind,
} from '@app/features/voice/engine/VoiceCallSlot';
import {
	ANNOUNCE_HOLD_MS,
	JOIN_QUIET_MS,
	MIN_SHOWN_MS,
	RECONNECT_GRACE_MS,
	SIGNAL_GRACE_MS,
} from '@app/features/voice/presentation/VoicePresentationTimings';

export type VoicePresentationMount = 'absent' | 'painted';
export type VoiceAnnouncement = 'connecting' | 'reconnecting' | 'connected' | 'failed';

export interface VoicePresentation {
	readonly phase: VoiceCallPhase;
	readonly failureReason: VoiceCallFailureReason;
	readonly target: VoiceCallTarget | null;
	readonly attemptId: number;
	readonly attemptStartedAt: number;
	readonly revealed: boolean;
	readonly showConnecting: boolean;
	readonly showReconnecting: boolean;
	readonly speakingLive: boolean;
	readonly connectingShownAt: number | null;
	readonly reconnectingShownAt: number | null;
	readonly announce: VoiceAnnouncement | null;
	readonly announceSeq: number;
	readonly nextChangeAt: number | null;
}

export const IDLE_VOICE_PRESENTATION: VoicePresentation = Object.freeze({
	phase: 'idle',
	failureReason: null,
	target: null,
	attemptId: 0,
	attemptStartedAt: 0,
	revealed: false,
	showConnecting: false,
	showReconnecting: false,
	speakingLive: false,
	connectingShownAt: null,
	reconnectingShownAt: null,
	announce: null,
	announceSeq: 0,
	nextChangeAt: null,
});

export function continuesVoiceAttempt(slot: VoiceCallSlot, prev: VoicePresentation): boolean {
	if (prev.phase === 'idle' || slot.phase === 'idle') return false;
	if (prev.attemptStartedAt === slot.attemptStartedAt) return true;
	return slot.reconnectKind === 'rejoin' && isSameVoiceCallTarget(prev.target, slot.target);
}

export function voicePresentationMountFor(prev: VoicePresentation): VoicePresentationMount {
	return prev.phase === 'idle' ? 'absent' : 'painted';
}

function reconnectGraceMs(kind: VoiceReconnectKind | null): number {
	switch (kind) {
		case 'signal':
			return SIGNAL_GRACE_MS;
		case 'rejoin':
			return 0;
		case 'media':
		case null:
			return RECONNECT_GRACE_MS;
	}
}

function isWaitingPhase(phase: VoiceCallPhase): boolean {
	return phase === 'connecting' || phase === 'connected' || phase === 'moving';
}

export function presentVoiceCall(
	slot: VoiceCallSlot,
	now: number,
	prev: VoicePresentation,
	mountedFrom: VoicePresentationMount,
): VoicePresentation {
	if (slot.phase === 'idle' || slot.target === null) {
		return prev.phase === 'idle' && prev.announce === null
			? prev
			: {...IDLE_VOICE_PRESENTATION, announceSeq: prev.announceSeq};
	}
	const continuing = continuesVoiceAttempt(slot, prev);
	const base: VoicePresentation = continuing
		? prev
		: {...IDLE_VOICE_PRESENTATION, announceSeq: prev.announceSeq, target: slot.target};
	const sameTarget = isSameVoiceCallTarget(base.target, slot.target);
	let nextChangeAt: number | null = null;
	const scheduleAt = (time: number): void => {
		if (nextChangeAt === null || time < nextChangeAt) nextChangeAt = time;
	};

	let revealed = (base.revealed && sameTarget) || slot.phase === 'audible';
	if (slot.phase === 'failed' && !slot.everAudible) revealed = false;

	let showConnecting = false;
	if (isWaitingPhase(slot.phase)) {
		if (slot.phase === 'moving' || mountedFrom === 'painted' || (base.showConnecting && sameTarget)) {
			showConnecting = true;
		} else {
			const quietEnds = slot.attemptStartedAt + JOIN_QUIET_MS;
			if (now >= quietEnds) showConnecting = true;
			else scheduleAt(quietEnds);
		}
	}
	const connectingShownAt = showConnecting ? (base.connectingShownAt ?? now) : null;

	let showReconnecting = false;
	let releasingReconnect = false;
	if (slot.phase === 'reconnecting') {
		const start = slot.reconnectKind === 'signal' ? (slot.signalDownSince ?? slot.phaseSince) : slot.phaseSince;
		const showAt = start + reconnectGraceMs(slot.reconnectKind);
		if (base.showReconnecting || now >= showAt) showReconnecting = true;
		else scheduleAt(showAt);
	} else if (base.showReconnecting && base.reconnectingShownAt !== null && slot.phase !== 'failed') {
		const holdEnds = base.reconnectingShownAt + MIN_SHOWN_MS;
		if (now < holdEnds) {
			showReconnecting = true;
			scheduleAt(holdEnds);
		} else {
			releasingReconnect = base.announce !== 'reconnecting' && now - base.reconnectingShownAt >= ANNOUNCE_HOLD_MS;
		}
	}
	if (releasingReconnect) showReconnecting = true;
	const reconnectingShownAt = showReconnecting ? (base.reconnectingShownAt ?? now) : null;

	let announce = base.announce;
	if (slot.phase === 'failed') {
		announce = 'failed';
	} else if (showReconnecting && reconnectingShownAt !== null) {
		if (announce !== 'reconnecting') {
			if (now - reconnectingShownAt >= ANNOUNCE_HOLD_MS) announce = 'reconnecting';
			else scheduleAt(reconnectingShownAt + ANNOUNCE_HOLD_MS);
		}
	} else if (showConnecting && connectingShownAt !== null) {
		if (announce !== 'connecting') {
			if (now - connectingShownAt >= ANNOUNCE_HOLD_MS) announce = 'connecting';
			else scheduleAt(connectingShownAt + ANNOUNCE_HOLD_MS);
		}
	} else if (slot.phase === 'audible') {
		announce = 'connected';
	}
	if (releasingReconnect) scheduleAt(now);

	const result: VoicePresentation = {
		phase: slot.phase,
		failureReason: slot.failure === null ? null : slot.failure.reason,
		target: slot.target,
		attemptId: slot.attemptId,
		attemptStartedAt: slot.attemptStartedAt,
		revealed,
		showConnecting,
		showReconnecting,
		speakingLive: revealed && slot.phase === 'audible',
		connectingShownAt,
		reconnectingShownAt,
		announce,
		announceSeq: announce !== null && announce !== base.announce ? base.announceSeq + 1 : base.announceSeq,
		nextChangeAt,
	};
	return isSamePresentation(result, prev) ? prev : result;
}

export function isSamePresentation(a: VoicePresentation, b: VoicePresentation): boolean {
	return (
		a.phase === b.phase &&
		a.failureReason === b.failureReason &&
		isSameVoiceCallTarget(a.target, b.target) &&
		a.attemptId === b.attemptId &&
		a.attemptStartedAt === b.attemptStartedAt &&
		a.revealed === b.revealed &&
		a.showConnecting === b.showConnecting &&
		a.showReconnecting === b.showReconnecting &&
		a.speakingLive === b.speakingLive &&
		a.connectingShownAt === b.connectingShownAt &&
		a.reconnectingShownAt === b.reconnectingShownAt &&
		a.announce === b.announce &&
		a.announceSeq === b.announceSeq &&
		a.nextChangeAt === b.nextChangeAt
	);
}
