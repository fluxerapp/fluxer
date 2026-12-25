// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceCameraControlSignals} from '@app/features/voice/components/VoiceControlBarStateMachine';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {useCameraUserCapBlocked} from '@app/features/voice/hooks/useCameraUserCapBlocked';
import {isStageChannelId} from '@app/features/voice/utils/StageUtils';
import {canStreamInVoiceChannel} from '@app/features/voice/utils/VoicePermissionUtils';
import {ME} from '@fluxer/constants/src/AppConstants';
import {VOICE_CHANNEL_CAMERA_USER_LIMIT} from '@fluxer/constants/src/LimitConstants';
import {isCameraParticipantLimitReached} from '@fluxer/voice_client/support';

export function useVoiceCameraControlSignals(isCameraEnabled: boolean): VoiceCameraControlSignals {
	const isCameraUserCapReached = useCameraUserCapBlocked(isCameraEnabled);
	const guildId = MediaEngine.guildId;
	const channelId = MediaEngine.channelId;
	const canStream = canStreamInVoiceChannel(guildId, channelId, MediaEngine.getCurrentUserVoiceState());
	const isCameraLimitReached =
		!isCameraEnabled &&
		!isStageChannelId(channelId) &&
		isCameraParticipantLimitReached({
			voiceStates: MediaEngine.getAllVoiceStatesInChannel(guildId ?? ME, channelId ?? ''),
			cameraUserLimit: VOICE_CHANNEL_CAMERA_USER_LIMIT,
		});
	return {canStream, isCameraEnabled, isCameraLimitReached, isCameraUserCapReached};
}
