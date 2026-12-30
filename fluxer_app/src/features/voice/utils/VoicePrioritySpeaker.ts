// SPDX-License-Identifier: AGPL-3.0-or-later

import InputKeybind from '@app/features/input/state/InputKeybind';
import {activeFluxerVoicePrioritySpeakers} from '@app/features/voice/engine/fluxer_voice/FluxerVoiceRoomRegistry';
import {getVoiceChannelPermissions} from '@app/features/voice/utils/VoicePermissionUtils';

export type VoicePrioritySpeakerState = 'none' | 'available' | 'active';

export function selectVoicePrioritySpeaker(channelId: string | null): VoicePrioritySpeakerState {
	if (getVoiceChannelPermissions(channelId)?.canPrioritySpeaker !== true) return 'none';
	return InputKeybind.prioritySpeakerHeld ? 'active' : 'available';
}

export function isVoiceParticipantPrioritySpeaker(
	identity: string | null,
	local: boolean,
	channelId: string | null,
): boolean {
	if (local) return selectVoicePrioritySpeaker(channelId) === 'active';
	return identity !== null && activeFluxerVoicePrioritySpeakers().includes(identity);
}
