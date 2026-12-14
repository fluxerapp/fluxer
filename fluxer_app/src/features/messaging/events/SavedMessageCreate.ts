// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GatewayHandlerContext} from '@app/features/gateway/events/EventRouter';
import MessageReferences from '@app/features/messaging/state/MessageReferences';
import SavedMessageState from '@app/features/messaging/state/SavedMessageState';
import SavedMessages from '@app/features/messaging/state/SavedMessages';
import type {Message} from '@fluxer/schema/src/domains/message/MessageResponseSchemas';

export function handleSavedMessageCreate(data: Message, _context: GatewayHandlerContext): void {
	MessageReferences.handleMessagesFetchSuccess([data]);
	SavedMessageState.handleEvent(data.id, data.channel_id, true);
	SavedMessages.handleMessageCreate(data);
}
