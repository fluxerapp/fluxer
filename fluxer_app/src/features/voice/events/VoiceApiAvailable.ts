// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import VoiceRuntime from '@app/features/voice/engine/VoiceRuntime';

export function handleVoiceApiAvailable(_data: unknown, _context: GatewayHandlerContext): void {
	VoiceRuntime.engine?.handleVoiceApiAvailable();
}
