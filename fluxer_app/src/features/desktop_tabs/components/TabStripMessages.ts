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
