// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import MobileLayout from '@app/features/ui/state/MobileLayout';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import StageChannels from '@app/features/voice/state/StageChannels';
import StageOptimisticRoles from '@app/features/voice/state/StageOptimisticRoles';

export function isStageHudPinned(channel: Channel): boolean {
	if (MobileLayout.isMobileLayout() || !StageChannels.getShownInstance(channel.id)) return true;
	const voiceState = VoiceRuntime.getCurrentUserVoiceState(channel.guildId);
	return StageOptimisticRoles.roleOf(voiceState?.channel_id === channel.id ? voiceState : null) === 'invited';
}
