// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import SavedMessageState from '@app/features/messaging/state/SavedMessageState';
import SavedMessages from '@app/features/messaging/state/SavedMessages';

interface SavedMessageDeletePayload {
	message_id: string;
}

export function handleSavedMessageDelete(data: SavedMessageDeletePayload, _context: GatewayHandlerContext): void {
	SavedMessageState.handleEvent(data.message_id, null, false);
	SavedMessages.handleMessageDelete(data.message_id);
}
