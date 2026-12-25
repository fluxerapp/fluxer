// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import GoLiveStreams, {type StreamPayload} from '@app/features/voice/state/GoLiveStreams';

export function handleStreamUpdate(data: StreamPayload, _context: GatewayHandlerContext): void {
	GoLiveStreams.handleUpdate(data);
}
