// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import Users from '@app/features/user/state/Users';
import SoundboardPlaybackEngine from '@app/features/voice/engine/SoundboardPlaybackEngine';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import type {VoiceChannelEffectEmoji} from '@app/features/voice/state/SoundboardEffects';
import {isSoundboardCallActive} from '@app/features/voice/state/SoundboardSwitch';

interface VoiceChannelEffectSendPayload {
	channel_id: string;
	guild_id?: string | null;
	user_id: string;
	animation_type?: number | null;
	animation_id?: number | null;
	emoji?: VoiceChannelEffectEmoji | null;
	sound_id?: string | number | null;
	sound_volume?: number | null;
}

export function handleVoiceChannelEffectSend(
	data: VoiceChannelEffectSendPayload,
	_context: GatewayHandlerContext,
): void {
	if (data.sound_id == null) return;
	if (!VoiceRuntime.connected || VoiceRuntime.channelId !== data.channel_id) return;
	if (!isSoundboardCallActive()) return;
	const effect = {
		userId: data.user_id,
		channelId: data.channel_id,
		soundId: String(data.sound_id),
		soundVolume: data.sound_volume ?? 1,
		emoji: data.emoji ?? null,
		connectedToChannel: () => VoiceRuntime.connected && VoiceRuntime.channelId === data.channel_id,
		inChannel: () => VoiceRuntime.inCall && VoiceRuntime.channelId === data.channel_id,
	};
	if (data.animation_type == null) {
		void SoundboardPlaybackEngine.playSoundboardEffect(effect);
		return;
	}
	void SoundboardPlaybackEngine.playEntranceEffect({
		...effect,
		own: data.user_id === Users.currentUserId,
	});
}
