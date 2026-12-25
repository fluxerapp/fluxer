// SPDX-License-Identifier: AGPL-3.0-or-later

import FluxerVoiceRollout from '@app/features/voice/state/FluxerVoiceRollout';
import {GatewayIdentifyFlags} from '@fluxer/constants/src/GatewayConstants';

export function mainGatewayIdentify(userId: string | null): number {
	let flags =
		GatewayIdentifyFlags.DEBOUNCE_MESSAGE_REACTIONS |
		GatewayIdentifyFlags.CHANNEL_THREADS |
		GatewayIdentifyFlags.GUILD_VISITS |
		GatewayIdentifyFlags.STAGE_CHANNELS |
		GatewayIdentifyFlags.FAVORITES;
	if (FluxerVoiceRollout.enabledFor(userId)) flags |= GatewayIdentifyFlags.STAGE_VOICE_STATES;
	return flags;
}
