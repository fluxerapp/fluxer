// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import FluxerVoiceGoLive from '@app/features/voice/engine/fluxer_voice/FluxerVoiceGoLive';
import GoLiveStreams, {type StreamPayload} from '@app/features/voice/state/GoLiveStreams';

export function handleStreamCreate(data: StreamPayload, _context: GatewayHandlerContext): void {
	GoLiveStreams.handleCreate(data);
	FluxerVoiceGoLive.created(data.stream_key);
}
