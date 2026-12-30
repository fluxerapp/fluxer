// SPDX-License-Identifier: AGPL-3.0-or-later

import {isAudible, type VoiceAudibleInput} from '@app/features/voice/engine/VoiceAudible';
import type {VoiceCallFailureReason} from '@app/features/voice/engine/VoiceCallSlot';
import type {VoicePresentation} from '@app/features/voice/presentation/VoicePresentation';
import {getLatencySignalState, type LatencySignalSample} from '@app/features/voice/utils/VoiceLatencySignal';

export type VoiceConnectionPanelStatus = 'connecting' | 'securing' | 'moving' | 'connected' | 'reconnecting' | 'failed';
export type VoiceConnectionPanelFailure = Exclude<VoiceCallFailureReason, null>;
export type VoiceConnectionPanelSignal = 'idle' | 'live' | 'stale' | 'failed';
export type VoiceConnectionPanelLock = 'none' | 'pending' | 'encrypted' | 'unavailable';
export type VoiceConnectionPanelButtons = 'call' | 'failed';

export interface VoiceConnectionPanelInput {
	readonly presentation: Pick<VoicePresentation, 'phase' | 'failureReason' | 'showReconnecting'>;
	readonly targetIsCurrent: boolean;
	readonly audible: VoiceAudibleInput;
}

export interface VoiceConnectionPanelView {
	readonly status: VoiceConnectionPanelStatus;
	readonly failure: VoiceConnectionPanelFailure | null;
	readonly signal: VoiceConnectionPanelSignal;
	readonly lock: VoiceConnectionPanelLock;
	readonly buttons: VoiceConnectionPanelButtons;
}

export function selectVoiceConnectionFailure(failureReason: VoiceCallFailureReason): VoiceConnectionPanelFailure {
	return failureReason ?? 'transport';
}

const SWITCHING_VIEW: VoiceConnectionPanelView = Object.freeze({
	status: 'connecting',
	failure: null,
	signal: 'idle',
	lock: 'none',
	buttons: 'call',
});

function connectingView(audible: VoiceAudibleInput, status: 'connecting' | 'moving'): VoiceConnectionPanelView {
	return {status, failure: null, signal: 'idle', lock: pendingLock(audible), buttons: 'call'};
}

export function selectVoiceConnectionPanelView(input: VoiceConnectionPanelInput): VoiceConnectionPanelView {
	const {presentation, audible} = input;
	if (!input.targetIsCurrent) return SWITCHING_VIEW;
	switch (presentation.phase) {
		case 'failed':
			return {
				status: 'failed',
				failure: selectVoiceConnectionFailure(presentation.failureReason),
				signal: 'failed',
				lock: 'none',
				buttons: 'failed',
			};
		case 'idle':
		case 'connecting':
			return connectingView(audible, 'connecting');
		case 'moving':
			return connectingView(audible, 'moving');
		case 'reconnecting':
		case 'connected':
		case 'audible':
			if (presentation.showReconnecting) {
				return {status: 'reconnecting', failure: null, signal: 'stale', lock: selectLock(audible), buttons: 'call'};
			}
			return isAudible(audible) ? connectedView(audible) : waitingView(audible);
	}
}

function connectedView(audible: VoiceAudibleInput): VoiceConnectionPanelView {
	return {status: 'connected', failure: null, signal: 'live', lock: selectLock(audible), buttons: 'call'};
}

function waitingView(audible: VoiceAudibleInput): VoiceConnectionPanelView {
	if (!audible.transportUp) return connectingView(audible, 'connecting');
	const securing = audible.receive === 'pending';
	return {
		status: securing ? 'securing' : 'connecting',
		failure: null,
		signal: 'live',
		lock: securing ? 'pending' : selectLock(audible),
		buttons: 'call',
	};
}

function pendingLock(audible: VoiceAudibleInput): VoiceConnectionPanelLock {
	switch (audible.receive) {
		case 'pending':
		case 'keyed':
			return 'pending';
		case 'unavailable':
			return 'unavailable';
		case 'off':
			return 'none';
	}
}

function selectLock(audible: VoiceAudibleInput): VoiceConnectionPanelLock {
	switch (audible.receive) {
		case 'keyed':
			return 'encrypted';
		case 'unavailable':
			return 'unavailable';
		case 'pending':
			return 'pending';
		case 'off':
			return 'none';
	}
}

export type VoiceConnectionQualityLevel = 1 | 2 | 3 | 4;
export type VoiceConnectionQualityCause = 'latency' | 'loss';

export interface VoiceConnectionQuality {
	readonly level: VoiceConnectionQualityLevel;
	readonly cause: VoiceConnectionQualityCause | null;
	readonly pingMs: number | null;
	readonly lossPercent: number | null;
}

const SMOOTHED_PING_SAMPLES = 5;
const LOSS_LEVEL_FLOORS: ReadonlyArray<readonly [number, VoiceConnectionQualityLevel]> = [
	[10, 1],
	[5, 2],
	[2, 3],
];

function lossLevel(lossPercent: number | null): VoiceConnectionQualityLevel {
	if (lossPercent === null || !Number.isFinite(lossPercent)) return 4;
	for (const [floor, level] of LOSS_LEVEL_FLOORS) {
		if (lossPercent >= floor) return level;
	}
	return 4;
}

function smoothedPing(latency: number, history: ReadonlyArray<LatencySignalSample>): number {
	const recent = history
		.slice(-SMOOTHED_PING_SAMPLES)
		.map((sample) => sample.latency)
		.filter((value) => Number.isFinite(value) && value > 0)
		.sort((a, b) => a - b);
	if (recent.length === 0) return Math.round(latency);
	return Math.round(recent[Math.floor(recent.length / 2)] ?? latency);
}

export function selectVoiceConnectionQuality(
	latency: number | null,
	history: ReadonlyArray<LatencySignalSample>,
	lossPercent: number | null,
): VoiceConnectionQuality | null {
	const signal = getLatencySignalState(latency, history);
	if (signal.kind === 'loading' || latency === null) return null;
	const fromLoss = lossLevel(lossPercent);
	const level = Math.min(signal.filledCount, fromLoss) as VoiceConnectionQualityLevel;
	let cause: VoiceConnectionQualityCause | null = null;
	if (level < 4) cause = fromLoss <= signal.filledCount ? 'loss' : 'latency';
	const pingMs = cause === 'latency' ? Math.round(latency) : smoothedPing(latency, history);
	return {level, cause, pingMs, lossPercent};
}

export const QUALITY_RECOVERY_HOLD_MS = 3000;
