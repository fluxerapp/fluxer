// SPDX-License-Identifier: AGPL-3.0-or-later

import Channels from '@app/features/channel/state/Channels';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';
import type {StageRole} from '@app/features/voice/utils/StageUtils';

export function selectVoiceStageRole(channelId: string): StageRole | null {
	const channel = Channels.getChannel(channelId);
	if (!channel?.isStage()) return null;
	const voiceState = VoiceRuntime.engine?.getCurrentUserVoiceState() ?? null;
	return StageOptimisticRoles.roleOf(voiceState?.channel_id === channel.id ? voiceState : null);
}
