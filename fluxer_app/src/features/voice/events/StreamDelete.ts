// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import FluxerVoiceGoLive from '@app/features/voice/engine/fluxer_voice/FluxerVoiceGoLive';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';
import GoLiveStreams, {type StreamDeletePayload} from '@app/features/voice/state/GoLiveStreams';

export function handleStreamDelete(data: StreamDeletePayload, _context: GatewayHandlerContext): void {
	GoLiveStreams.handleDelete(data);
	if (FluxerVoiceGoLive.deleted(data.stream_key)) {
		void VoiceRuntime.engine?.setScreenShareEnabled(false);
	}
}
