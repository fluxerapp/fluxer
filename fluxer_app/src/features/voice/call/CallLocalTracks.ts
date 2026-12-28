// SPDX-License-Identifier: AGPL-3.0-or-later

import type {LocalParticipant, LocalTrackFactory, Room} from '@app/features/voice/call/CallModel';
import {isFluxerVoiceCallOwner} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceCallRoom';
import {fluxerVoiceLocalTracks} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceLocalTracks';
import {liveKitLocalTracks} from '@app/features/voice/engine/livekit/LiveKitLocalTracks';
import FluxerVoiceRollout from '@app/features/voice/state/FluxerVoiceRollout';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';

export function localTracksFor(owner: Room | LocalParticipant | null | undefined): LocalTrackFactory {
	return isFluxerVoiceCallOwner(owner) ? fluxerVoiceLocalTracks : liveKitLocalTracks;
}

export function localTracksForCall(): LocalTrackFactory {
	const room = globalThis.window?._mediaEngine?.room ?? null;
	if (room !== null) return localTracksFor(room);
	return isFluxerVoiceSwitchOn() && FluxerVoiceRollout.enabled ? fluxerVoiceLocalTracks : liveKitLocalTracks;
}
