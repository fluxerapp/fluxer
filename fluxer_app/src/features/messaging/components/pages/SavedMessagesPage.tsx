// SPDX-License-Identifier: AGPL-3.0-or-later

import {Routes} from '@app/app/Routes';
import {ChannelHeader} from '@app/features/channel/components/ChannelHeader';
import {BookmarksList} from '@app/features/favorites/components/BookmarksList';
import type {BookmarkItem} from '@app/features/favorites/state/Bookmarks';
import listStyles from '@app/features/messaging/components/pages/MessageListPage.module.css';
import styles from '@app/features/messaging/components/pages/SavedMessagesPage.module.css';
import {focusMessageAfterJump} from '@app/features/messaging/utils/ChannelTextareaFocusUtils';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import * as RouterUtils from '@app/features/navigation/utils/RouterUtils';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {BookmarkSimpleIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';

const BOOKMARKS_DESCRIPTOR = msg({
	message: 'Bookmarks',
	comment: 'Short label in the saved messages page. Keep it concise.',
});
const jumpFromPage = (item: BookmarkItem) => {
	const {guild_id: guildId, channel_id: channelId, message_id: messageId} = item.source;
	RouterUtils.transitionTo(guildId ? Routes.guildChannel(guildId, channelId) : Routes.dmChannel(channelId));
	goToMessage(channelId, messageId);
	focusMessageAfterJump(channelId, messageId);
};

export const SavedMessagesPage = observer(() => {
	const {i18n} = useLingui();
	return (
		<div className={listStyles.container} data-flx="messaging.saved-messages-page.bookmarks">
			<ChannelHeader
				leftContent={
					<div className={listStyles.header} data-flx="messaging.saved-messages-page.bookmarks-header">
						<BookmarkSimpleIcon
							weight="fill"
							className={styles.icon}
							data-flx="messaging.saved-messages-page.bookmarks-icon"
						/>
						<span className={listStyles.title} data-flx="messaging.saved-messages-page.bookmarks-title">
							{i18n._(BOOKMARKS_DESCRIPTOR)}
						</span>
					</div>
				}
				showPins={false}
				data-flx="messaging.saved-messages-page.channel-header"
			/>
			<div className={listStyles.content} data-flx="messaging.saved-messages-page.bookmarks-content">
				<BookmarksList
					mobile={false}
					page
					onJump={jumpFromPage}
					data-flx="messaging.saved-messages-page.bookmarks-list"
				/>
			</div>
		</div>
	);
});
