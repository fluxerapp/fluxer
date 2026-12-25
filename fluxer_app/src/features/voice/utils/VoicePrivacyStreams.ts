// SPDX-License-Identifier: AGPL-3.0-or-later

import {getStreamKey} from '@app/features/voice/components/StreamKeys';
import MediaEngine from '@app/features/voice/engine/MediaEngineFacade';
import {type VoicePrivacyStreamCell, voicePrivacyStreamCell} from '@app/features/voice/utils/VoicePrivacyModel';
import {ME} from '@fluxer/constants/src/AppConstants';
import {
	type FluxerVoicePrivacyStream,
	fluxerVoiceStreamHasViewers,
	fluxerVoiceStreamRowState,
} from '@fluxer/voice_client/livekit';

function ownStreamHasViewers(publisherConnectionId: string): boolean {
	const channelId = MediaEngine.channelId;
	if (channelId === null) return false;
	const guildId = MediaEngine.guildId;
	return fluxerVoiceStreamHasViewers(
		Object.values(MediaEngine.getAllVoiceStatesInChannel(guildId ?? ME, channelId)),
		getStreamKey(guildId, channelId, publisherConnectionId),
		publisherConnectionId,
	);
}

export function voicePrivacyStreamCellOf(stream: FluxerVoicePrivacyStream): VoicePrivacyStreamCell {
	const rowState = fluxerVoiceStreamRowState(
		stream.state,
		stream.own,
		stream.own && ownStreamHasViewers(stream.key.sessionId),
	);
	return voicePrivacyStreamCell(rowState, stream.own, stream.privacyCode);
}
