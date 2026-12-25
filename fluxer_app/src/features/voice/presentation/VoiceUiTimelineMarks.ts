// SPDX-License-Identifier: AGPL-3.0-or-later

import {voiceConnectTimeline} from '@fluxer/voice_client/support';

export const VoiceUiTimelineMark = Object.freeze({
	NAVIGATED: 'navigated',
	SELF_LISTED: 'selfListed',
	CONNECTING_SHOWN: 'connectingShown',
	AUDIBLE: 'audible',
	REVEALED: 'revealed',
	CHIME_PLAYED: 'chimePlayed',
	SELF_CONFIRMED: 'selfConfirmed',
	RING_SENT: 'ringSent',
	RINGBACK_STARTED: 'ringbackStarted',
	FIRST_OWN_FRAME: 'firstOwnFrame',
	FIRST_REMOTE_FRAME: 'firstRemoteFrame',
	PREWARM: 'prewarm',
} as const);

export type VoiceUiTimelineMark = (typeof VoiceUiTimelineMark)[keyof typeof VoiceUiTimelineMark];

export function markVoiceUiTimelineAfterPaint(mark: VoiceUiTimelineMark): void {
	if (typeof window.requestAnimationFrame !== 'function') {
		voiceConnectTimeline.mark(mark);
		return;
	}
	window.requestAnimationFrame(() => voiceConnectTimeline.mark(mark));
}
