// SPDX-License-Identifier: AGPL-3.0-or-later

import Users from '@app/features/user/state/Users';
import MediaEngine, {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import {isChannelCameraUserCapBlocked} from '@app/features/voice/utils/VoiceCameraUserCap';
import {ME} from '@fluxer/constants/src/AppConstants';

export function useCameraUserCapBlocked(isOwnCameraEnabled: boolean): boolean {
	useMediaEngineVersion();
	const channelId = MediaEngine.channelId;
	if (!channelId) return false;
	return isChannelCameraUserCapBlocked({
		channelId,
		voiceStates: MediaEngine.getAllVoiceStatesInChannel(MediaEngine.guildId ?? ME, channelId),
		currentUserId: Users.getCurrentUser()?.id ?? null,
		isOwnCameraEnabled,
	});
}
