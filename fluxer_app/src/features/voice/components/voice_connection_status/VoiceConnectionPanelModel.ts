// SPDX-License-Identifier: AGPL-3.0-or-later

import {isAudible, type VoiceAudibleInput} from '@app/features/voice/engine/VoiceAudible';
import type {VoicePresentation} from '@app/features/voice/presentation/VoicePresentation';

export type VoiceConnectionPanelFailedStatus = 'failed' | 'noRoute' | 'unavailable' | 'stopped' | 'disconnected';
export type VoiceConnectionPanelStatus =
	| 'quiet'
	| 'connecting'
	| 'connected'
	| 'reconnecting'
	| VoiceConnectionPanelFailedStatus;
export type VoiceConnectionPanelSignal = 'idle' | 'live' | 'failed';
export type VoiceConnectionPanelLock = 'none' | 'encrypted' | 'unavailable';
export type VoiceConnectionPanelButtons = 'call' | 'failed';

export interface VoiceConnectionPanelInput {
	readonly presentation: Pick<VoicePresentation, 'phase' | 'failureReason' | 'showConnecting' | 'showReconnecting'>;
	readonly targetIsCurrent: boolean;
	readonly audible: VoiceAudibleInput;
}

export interface VoiceConnectionPanelView {
	readonly status: VoiceConnectionPanelStatus;
	readonly signal: VoiceConnectionPanelSignal;
	readonly lock: VoiceConnectionPanelLock;
	readonly buttons: VoiceConnectionPanelButtons;
}

export function selectVoiceConnectionFailedStatus(
	failureReason: VoicePresentation['failureReason'],
): VoiceConnectionPanelFailedStatus {
	switch (failureReason) {
		case 'mediaUnreachable':
			return 'noRoute';
		case 'engineUnavailable':
			return 'unavailable';
		case 'engineStopped':
			return 'stopped';
		case 'transportLost':
			return 'disconnected';
		case 'connectTimeout':
		case 'gatewayTimeout':
		case 'transport':
		case 'audibleTimeout':
		case 'engine':
		case 'refused':
		case null:
			return 'failed';
	}
}

function failedView(failureReason: VoicePresentation['failureReason']): VoiceConnectionPanelView {
	return {status: selectVoiceConnectionFailedStatus(failureReason), signal: 'failed', lock: 'none', buttons: 'failed'};
}

const RECONNECTING_VIEW: VoiceConnectionPanelView = Object.freeze({
	status: 'reconnecting',
	signal: 'idle',
	lock: 'none',
	buttons: 'call',
});

function waitingView(showConnecting: boolean, transportUp: boolean): VoiceConnectionPanelView {
	return {
		status: showConnecting ? 'connecting' : 'quiet',
		signal: transportUp ? 'live' : 'idle',
		lock: 'none',
		buttons: 'call',
	};
}

export function selectVoiceConnectionPanelView(input: VoiceConnectionPanelInput): VoiceConnectionPanelView {
	const {presentation, audible} = input;
	if (!input.targetIsCurrent) return waitingView(presentation.showConnecting, false);
	switch (presentation.phase) {
		case 'failed':
			return failedView(presentation.failureReason);
		case 'idle':
		case 'connecting':
		case 'moving':
			return waitingView(presentation.showConnecting, false);
		case 'reconnecting':
			if (presentation.showReconnecting) return RECONNECTING_VIEW;
			return selectConnectedView(audible) ?? waitingView(presentation.showConnecting, audible.transportUp);
		case 'connected':
		case 'audible':
			if (presentation.showReconnecting) return RECONNECTING_VIEW;
			return selectConnectedView(audible) ?? waitingView(presentation.showConnecting, audible.transportUp);
	}
}

function selectConnectedView(audible: VoiceAudibleInput): VoiceConnectionPanelView | null {
	if (!isAudible(audible)) return null;
	return {status: 'connected', signal: 'live', lock: selectLock(audible), buttons: 'call'};
}

function selectLock(audible: VoiceAudibleInput): VoiceConnectionPanelLock {
	switch (audible.receive) {
		case 'keyed':
			return 'encrypted';
		case 'unavailable':
			return 'unavailable';
		case 'pending':
		case 'off':
			return 'none';
	}
}
