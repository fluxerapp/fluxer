// SPDX-License-Identifier: AGPL-3.0-or-later

import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {resolveVoiceChannelBitrate} from '@fluxer/constants/src/GuildConstants';
import {
	VOICE_CHANNEL_CONNECTION_LIMIT_DEFAULT,
	VOICE_CHANNEL_USER_LIMIT_MAX,
} from '@fluxer/constants/src/LimitConstants';
import {resolveStageChannelBitrate, STAGE_LIMITS} from '@fluxer/constants/src/StageConstants';

export function voiceLikeChannelBitrate(
	type: number,
	bitrate: number | null | undefined,
	features: Iterable<string> | null | undefined,
): number | null {
	if (type === ChannelTypes.GUILD_VOICE) return resolveVoiceChannelBitrate(bitrate, features);
	if (type === ChannelTypes.GUILD_STAGE_VOICE) return resolveStageChannelBitrate(bitrate);
	return null;
}

export function voiceLikeChannelUserLimit(type: number, userLimit: number | null | undefined): number | null {
	if (type === ChannelTypes.GUILD_VOICE) return Math.min(userLimit ?? 0, VOICE_CHANNEL_USER_LIMIT_MAX);
	if (type === ChannelTypes.GUILD_STAGE_VOICE) return Math.min(userLimit ?? 0, STAGE_LIMITS.MAX_USER_LIMIT);
	return null;
}

export function voiceLikeChannelConnectionLimit(type: number, requested: number | null | undefined): number | null {
	if (type === ChannelTypes.GUILD_VOICE) return requested ?? VOICE_CHANNEL_CONNECTION_LIMIT_DEFAULT;
	if (type === ChannelTypes.GUILD_STAGE_VOICE) return 1;
	return null;
}
