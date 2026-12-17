// SPDX-License-Identifier: AGPL-3.0-or-later

import {BookmarksList} from '@app/features/favorites/components/BookmarksList';
import type {BookmarkItem} from '@app/features/favorites/state/Bookmarks';
import {focusChannelTextareaAfterNavigation} from '@app/features/messaging/utils/ChannelTextareaFocusUtils';
import {goToMessage} from '@app/features/messaging/utils/MessageNavigator';
import {BottomSheet} from '@app/features/ui/bottom_sheet/BottomSheet';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';

const BOOKMARKS_DESCRIPTOR = msg({
	message: 'Bookmarks',
	comment: 'Short label in the bookmarks bottom sheet. Keep it concise.',
});

interface BookmarksBottomSheetProps {
	isOpen: boolean;
	onClose: () => void;
}

export const BookmarksBottomSheet = observer(({isOpen, onClose}: BookmarksBottomSheetProps) => {
	const {i18n} = useLingui();
	const handleJump = (item: BookmarkItem) => {
		goToMessage(item.source.channel_id, item.source.message_id);
		onClose();
		focusChannelTextareaAfterNavigation(item.source.channel_id);
	};
	return (
		<BottomSheet
			isOpen={isOpen}
			onClose={onClose}
			snapPoints={[0, 1]}
			initialSnap={1}
			title={i18n._(BOOKMARKS_DESCRIPTOR)}
			data-flx="channel.bookmarks-bottom-sheet.favorites-bottom-sheet"
		>
			{isOpen && <BookmarksList mobile onJump={handleJump} data-flx="channel.bookmarks-bottom-sheet.bookmarks-list" />}
		</BottomSheet>
	);
});
