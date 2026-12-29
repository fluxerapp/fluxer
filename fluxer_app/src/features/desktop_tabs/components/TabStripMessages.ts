// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const TABS_LABEL_DESCRIPTOR = msg({
	message: 'Tabs',
	comment: 'Desktop tabs. Accessible name of the tab strip in the window title bar.',
});
export const NEW_TAB_DESCRIPTOR = msg({
	message: 'New tab',
	comment: 'Desktop tabs. Button after the last tab that opens a new tab.',
});
export const BACK_DESCRIPTOR = msg({
	message: 'Back',
	comment: 'Desktop tabs. Button that goes back in the history of the current tab.',
});
export const FORWARD_DESCRIPTOR = msg({
	message: 'Forward',
	context: 'desktop-tab-history',
	comment: 'Desktop tabs. Button that goes forward in the history of the current tab.',
});
export const CLOSE_TAB_DESCRIPTOR = msg({
	message: 'Close tab',
	comment: 'Desktop tabs. Button on a tab that closes it.',
});
export const TAB_IN_CALL_DESCRIPTOR = msg({
	message: '{label}, in a call',
	comment:
		'Desktop tabs. Accessible name of a tab whose channel has your ongoing call. {label} is the tab name, possibly followed by its unread state.',
});
export const TAB_WITH_MENTIONS_DESCRIPTOR = msg({
	message: '{label}, {count, plural, one {# mention} other {# mentions}}',
	comment:
		'Desktop tabs. Accessible name of a tab with unread mentions. {label} is the tab name such as a channel name.',
});
export const TAB_WITH_UNREAD_DESCRIPTOR = msg({
	message: '{label}, unread messages',
	comment: 'Desktop tabs. Accessible name of a tab with unread messages. {label} is the tab name.',
});
export const PIN_TAB_DESCRIPTOR = msg({
	message: 'Pin tab',
	comment: 'Desktop tabs. Tab menu item that pins the tab so navigating away opens a new tab instead.',
});
export const UNPIN_TAB_DESCRIPTOR = msg({
	message: 'Unpin tab',
	comment: 'Desktop tabs. Tab menu item that unpins a pinned tab.',
});
export const CLOSE_OTHER_TABS_DESCRIPTOR = msg({
	message: 'Close other tabs',
	comment: 'Desktop tabs. Tab menu item that closes every other tab except pinned tabs.',
});
export const CLOSE_TABS_TO_THE_RIGHT_DESCRIPTOR = msg({
	message: 'Close tabs to the right',
	comment: 'Desktop tabs. Tab menu item that closes the tabs after this one except pinned tabs.',
});
export const ADD_TO_NEW_GROUP_DESCRIPTOR = msg({
	message: 'Add to new group',
	comment: 'Desktop tabs. Tab menu item that puts the tab in a new tab group.',
});
export const ADD_TO_GROUP_DESCRIPTOR = msg({
	message: 'Add to group',
	comment: 'Desktop tabs. Tab menu item that opens a list of existing tab groups to move the tab into.',
});
export const REMOVE_FROM_GROUP_DESCRIPTOR = msg({
	message: 'Remove from group',
	comment: 'Desktop tabs. Tab menu item that takes the tab out of its tab group.',
});
export const TAB_CAP_TOOLTIP_DESCRIPTOR = msg({
	message: 'You can have up to {count} tabs open',
	comment:
		'Desktop tabs. Tooltip on the disabled new tab button when the most tabs allowed are open. {count} is that number.',
});
export const TAB_CAP_TOAST_DESCRIPTOR = msg({
	message: 'You can have up to {count} tabs open. Close one to open another.',
	comment: 'Desktop tabs. Toast shown when opening a tab while the most tabs allowed are open. {count} is that number.',
});
export const OPEN_IN_SPLIT_VIEW_DESCRIPTOR = msg({
	message: 'Open in split view',
	comment:
		'Desktop tabs. Tab menu item that shows this conversation next to the current tab, with the current tab on the left and this one on the right.',
});
export const DROP_TO_SPLIT_DESCRIPTOR = msg({
	message: 'Open in split view',
	comment:
		'Desktop tabs. Label on the highlighted half of the window while a tab is dragged to its edge, showing where the tab will open in split view.',
});
export const REVERSE_VIEWS_DESCRIPTOR = msg({
	message: 'Reverse views',
	comment: 'Desktop tabs. Menu item that swaps the left and right panes of split view.',
});
export const EXIT_SPLIT_VIEW_DESCRIPTOR = msg({
	message: 'Exit split view',
	comment: 'Desktop tabs. Menu item that ends split view and keeps both tabs open.',
});
export const TAB_IN_SPLIT_VIEW_DESCRIPTOR = msg({
	message: '{name}, in split view',
	comment:
		'Desktop tabs. Accessible name of a tab that is one half of split view. {name} is the tab name, possibly followed by its unread or call state.',
});
