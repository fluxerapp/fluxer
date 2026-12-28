// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	FluxerVoiceEndNotice,
	FluxerVoiceRefusal,
} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import type {
	VoiceConnectionFailureReason,
	VoiceConnectionInPlaceFailure,
} from '@app/features/voice/engine/VoiceConnectionStateMachine';

export type VoiceTeardownReason = 'user' | 'error' | 'server' | 'failInPlace';

export interface VoiceTeardownPlanInput {
	readonly reason: VoiceTeardownReason;
	readonly live: boolean;
	readonly connectionId: string | null;
}

export interface VoiceTeardownPlan {
	readonly runs: boolean;
	readonly leaveConnectionId: string | null;
	readonly endsEpisode: boolean;
	readonly clearsP2pConsent: boolean;
	readonly resetsLayout: boolean;
}

export function planVoiceTeardown(input: VoiceTeardownPlanInput): VoiceTeardownPlan {
	const failing = input.reason === 'failInPlace';
	const endedByUserOrServer = input.reason === 'user' || input.reason === 'server';
	return {
		runs: failing || input.live,
		leaveConnectionId: input.reason === 'server' ? null : input.connectionId,
		endsEpisode: input.reason !== 'error',
		clearsP2pConsent: endedByUserOrServer,
		resetsLayout: endedByUserOrServer,
	};
}

export function escalatesTeardown(inFlight: VoiceTeardownReason | null, next: VoiceTeardownReason): boolean {
	return inFlight === 'error' && (next === 'user' || next === 'server');
}

export type VoiceEndNoticeModal =
	| {readonly kind: 'channelFull'}
	| {readonly kind: 'engineUnavailable'}
	| {readonly kind: 'refusal'; readonly refusal: FluxerVoiceRefusal}
	| null;

export type VoiceEndNoticeToast = 'engineStopped' | 'transportLost' | null;

export interface VoiceEndNoticePlan {
	readonly failure: VoiceConnectionInPlaceFailure | null;
	readonly modal: VoiceEndNoticeModal;
	readonly toast: VoiceEndNoticeToast;
}

export function planFluxerVoiceEndNotice(notice: FluxerVoiceEndNotice): VoiceEndNoticePlan {
	switch (notice) {
		case 'channelFull':
			return {failure: 'refused', modal: {kind: 'channelFull'}, toast: null};
		case 'engineUnavailable':
			return {failure: 'engineUnavailable', modal: {kind: 'engineUnavailable'}, toast: null};
		case 'voiceEngineStopped':
			return {failure: 'engineStopped', modal: null, toast: 'engineStopped'};
		case 'transportLost':
			return {failure: 'transportLost', modal: null, toast: 'transportLost'};
		case 'mediaUnreachable':
			return {failure: 'mediaUnreachable', modal: {kind: 'refusal', refusal: notice}, toast: null};
		case 'cspBlocked':
		case 'daveControl':
		case 'directRequired':
			return {failure: 'refused', modal: {kind: 'refusal', refusal: notice}, toast: null};
		case 'overLimit':
		case 'directUnavailable':
			return {failure: null, modal: {kind: 'refusal', refusal: notice}, toast: null};
	}
}

export function showsGenericConnectFailureToast(reason: VoiceConnectionFailureReason): boolean {
	switch (reason) {
		case 'mediaUnreachable':
		case 'engineUnavailable':
		case 'engineStopped':
		case 'transportLost':
			return false;
		case 'connectTimeout':
		case 'gatewayTimeout':
		case 'transport':
		case 'audibleTimeout':
		case 'engine':
		case 'refused':
		case null:
			return true;
	}
}
