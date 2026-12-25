// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import GoLiveStreams, {type StreamServerUpdatePayload} from '@app/features/voice/state/GoLiveStreams';

export function handleStreamServerUpdate(data: StreamServerUpdatePayload, _context: GatewayHandlerContext): void {
	GoLiveStreams.handleServerUpdate(data);
}
