// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const SEARCH_BOOKMARKS_DESCRIPTOR = msg({
	message: 'Search bookmarks',
	comment: 'Placeholder and label of the search field above the list of bookmarked messages.',
});
export const ONLY_WITH_FILES_DESCRIPTOR = msg({
	message: 'Only with files',
	comment:
		'Tooltip and label of the toggle button next to the bookmark search field that hides bookmarks without attached files.',
});
export const NO_LONGER_AVAILABLE_DESCRIPTOR = msg({
	message: 'No longer available',
	comment:
		'Shown on a bookmarked message whose original can no longer be opened. The saved copy is still shown. Never give a reason.',
});
export const EDITED_AFTER_SAVE_DESCRIPTOR = msg({
	message: 'Edited after you bookmarked it',
	comment:
		'Shown on a bookmarked message when the original was edited after the bookmark was made. The bookmark keeps the old text.',
});
export const SAVED_ON_DESCRIPTOR = msg({
	message: 'Bookmarked {date}',
	comment: 'When a message was bookmarked. {date} is a date such as 9 Dec 2026.',
});
export const COPY_TAKEN_ON_DESCRIPTOR = msg({
	message: 'Copy taken {date}',
	comment:
		'For an older bookmark whose copy of the message was taken later than the bookmark itself. {date} is a date such as 9 Dec 2026.',
});
export const POLL_DESCRIPTOR = msg({
	message: 'Poll',
	comment:
		'Shown before the question of a poll on a bookmarked message. The bookmark keeps only the question, not the answers or votes.',
});
export const FROM_ADULT_CHANNEL_DESCRIPTOR = msg({
	message: 'From an 18+ channel',
	comment: 'Shown in place of the message text of a bookmark from an 18+ channel that the person cannot see.',
});
export const BOOKMARK_A_MESSAGE_TO_FIND_IT_DESCRIPTOR = msg({
	message: 'Bookmark a message to find it here later.',
	comment: 'Shown under "No bookmarks yet" on the empty Bookmarks page.',
});
export const EDIT_LABEL_DESCRIPTOR = msg({
	message: 'Edit label',
	comment: 'Action on a bookmarked message that lets the person give it a short label of their own.',
});
export const ADD_A_LABEL_DESCRIPTOR = msg({
	message: 'Add a label',
	comment: 'Placeholder of the text field for the label of a bookmarked message.',
});
export const NEWEST_BOOKMARKS_SEARCHED_DESCRIPTOR = msg({
	message: 'Only your newest bookmarks were searched.',
	comment: 'Footer under bookmark search results when search is limited to the newest bookmarks.',
});
export const COULD_NOT_LOAD_BOOKMARKS_DESCRIPTOR = msg({
	message: "Couldn't load bookmarks",
	comment: 'Shown when the list of bookmarked messages failed to load. A Try again button follows.',
});
export const COULD_NOT_CHANGE_BOOKMARK_DESCRIPTOR = msg({
	message: "Couldn't change the bookmark. Try again.",
	comment: 'Error toast when removing or relabelling a bookmarked message failed.',
});
export const NO_BOOKMARKS_YET_DESCRIPTOR = msg({
	message: 'No bookmarks yet',
	comment: 'Title of the empty state in the list of bookmarked messages.',
});
export const END_OF_BOOKMARKS_TITLE_DESCRIPTOR = msg({
	message: "You're at the end",
	comment: 'Label in the saved messages content popout.',
});
export const END_OF_BOOKMARKS_TEXT_DESCRIPTOR = msg({
	message: "That's all of them.",
	comment: 'End-of-list line in the saved messages popout after every bookmark has been shown.',
});
