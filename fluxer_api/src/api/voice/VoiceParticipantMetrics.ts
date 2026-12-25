// SPDX-License-Identifier: AGPL-3.0-or-later

import {DeferredCounter} from '@app/api/voice/DeferredMetrics';
import {registerCounter} from '@fluxer/hono/src/middleware/Metrics';

export const voiceParticipantsDisconnectedTotal = registerCounter(
	'fluxer_api_voice_participants_disconnected_total',
	'LiveKit participants removed because they had no matching voice state, by reason',
);
export const voiceParticipantConfirmUnavailableTotal = registerCounter(
	'fluxer_api_voice_participant_confirm_unavailable_total',
	'LiveKit participant joins left in place because the gateway confirm did not answer',
);
export const voiceParticipantSweepCandidatesTotal = registerCounter(
	'fluxer_api_voice_participant_sweep_candidates_total',
	'LiveKit participants seen without a matching voice state during a sweep',
);
export const fluxerVoiceEventsUnplacedTotal = new DeferredCounter(
	'fluxer_api_fluxer_voice_events_unplaced_total',
	'fluxer_voice node events dropped because the room has no affinity and was never placed on that node',
);
