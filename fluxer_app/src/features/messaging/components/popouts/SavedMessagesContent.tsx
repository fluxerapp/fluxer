// SPDX-License-Identifier: AGPL-3.0-or-later

import {BookmarksList} from '@app/features/favorites/components/BookmarksList';
import type {BookmarkItem} from '@app/features/favorites/state/Bookmarks';
import * as InboxCommands from '@app/features/inbox/commands/InboxCommands';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import {observer} from 'mobx-react-lite';

const jumpFromPopout = (item: BookmarkItem) => {
	goToMessage(item.source.channel_id, item.source.message_id);
	InboxCommands.closeInboxAndFocusMessage(item.source.channel_id, item.source.message_id);
};

export const SavedMessagesContent = observer(() => (
	<BookmarksList mobile={false} onJump={jumpFromPopout} data-flx="messaging.saved-messages-content.bookmarks-list" />
));
