// SPDX-License-Identifier: AGPL-3.0-or-later

import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {VOICE_CHANNEL_CAMERA_USER_LIMIT} from '@fluxer/constants/src/LimitConstants';
import {isCameraUserCapBlocked, type VoiceRoomCapacityVoiceState} from '@fluxer/voice_client/support';

export function isChannelCameraUserCapBlocked(input: {
	channelId: string | null;
	voiceStates: Readonly<Record<string, VoiceRoomCapacityVoiceState>>;
	currentUserId: string | null;
	isOwnCameraEnabled: boolean;
}): boolean {
	if (input.channelId === null || (isFluxerVoiceSwitchOn() && isStageChannelId(input.channelId))) return false;
	return isCameraUserCapBlocked({
		voiceStates: input.voiceStates,
		currentUserId: input.currentUserId,
		isOwnCameraEnabled: input.isOwnCameraEnabled,
		cameraUserLimit: VOICE_CHANNEL_CAMERA_USER_LIMIT,
	});
}
