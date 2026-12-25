// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	projectVoiceMediaCaps,
	resolveVoiceQos,
	type VoiceMediaCapsProjection,
	type VoiceQosLimitResolver,
} from '@fluxer/limits/src/VoiceQos';

export type VoiceMediaCapsResolver = VoiceQosLimitResolver;

export type VoiceMediaCaps = VoiceMediaCapsProjection;

const MEDIA_CAPS_SESSION = {user_id: '0', guild_id: null, channel_id: '0'} as const;

export function resolveVoiceMediaCaps(resolve: VoiceMediaCapsResolver): VoiceMediaCaps {
	return projectVoiceMediaCaps(resolveVoiceQos({now: 0, session: MEDIA_CAPS_SESSION, entitlement: {resolve}}));
}
