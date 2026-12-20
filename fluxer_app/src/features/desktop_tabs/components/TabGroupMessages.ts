// SPDX-License-Identifier: AGPL-3.0-or-later

import type {TabGroupColor} from '@app/features/desktop_tabs/model/TabStripModel';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const UNNAMED_GROUP_DESCRIPTOR = msg({
	message: 'Unnamed group',
	comment: 'Desktop tabs. Name shown for a tab group that has no name yet.',
});

export const GROUP_LABEL_DESCRIPTOR = msg({
	message: '{name}, {count, plural, one {# tab} other {# tabs}}',
	comment:
		'Desktop tabs. Accessible name of a tab group in the tab strip. {name} is the group name, or "Unnamed group". {count} is how many tabs the group holds.',
});
export const GROUP_WITH_MENTIONS_DESCRIPTOR = msg({
	message: '{label}, {count, plural, one {# mention} other {# mentions}}',
	comment:
		'Desktop tabs. Accessible name of a collapsed tab group whose hidden tabs have unread mentions. {label} is the group name and tab count.',
});
export const GROUP_WITH_UNREAD_DESCRIPTOR = msg({
	message: '{label}, unread messages',
	comment:
		'Desktop tabs. Accessible name of a collapsed tab group whose hidden tabs have unread messages. {label} is the group name and tab count.',
});
export const EDIT_GROUP_DESCRIPTOR = msg({
	message: 'Edit group',
	comment: 'Desktop tabs. Tab group menu item that opens the dialog to rename the group and change its colour.',
});
export const COLLAPSE_GROUP_DESCRIPTOR = msg({
	message: 'Collapse group',
	comment: 'Desktop tabs. Tab group menu item that folds the group so only its name shows.',
});
export const EXPAND_GROUP_DESCRIPTOR = msg({
	message: 'Expand group',
	comment: 'Desktop tabs. Tab group menu item that unfolds a collapsed group to show its tabs.',
});
export const UNGROUP_DESCRIPTOR = msg({
	message: 'Ungroup',
	comment: 'Desktop tabs. Tab group menu item that removes the group and keeps its tabs open.',
});
export const CLOSE_GROUP_DESCRIPTOR = msg({
	message: 'Close group',
	comment: 'Desktop tabs. Tab group menu item that closes every tab in the group.',
});
export const GROUP_NAME_DESCRIPTOR = msg({
	message: 'Group name',
	comment: 'Desktop tabs. Label of the name field in the tab group dialog.',
});
export const COLOR_DESCRIPTOR = msg({
	message: 'Color',
	comment: 'Desktop tabs. Label of the colour choices in the tab group dialog.',
});

export const TAB_GROUP_COLOR_DESCRIPTORS: Readonly<Record<TabGroupColor, MessageDescriptor>> = {
	grey: msg({message: 'Gray', comment: 'Desktop tabs. Name of a tab group colour.'}),
	blue: msg({message: 'Blue', comment: 'Desktop tabs. Name of a tab group colour.'}),
	teal: msg({message: 'Teal', comment: 'Desktop tabs. Name of a tab group colour.'}),
	green: msg({message: 'Green', comment: 'Desktop tabs. Name of a tab group colour.'}),
	yellow: msg({message: 'Yellow', comment: 'Desktop tabs. Name of a tab group colour.'}),
	orange: msg({message: 'Orange', comment: 'Desktop tabs. Name of a tab group colour.'}),
	red: msg({message: 'Red', comment: 'Desktop tabs. Name of a tab group colour.'}),
	pink: msg({message: 'Pink', comment: 'Desktop tabs. Name of a tab group colour.'}),
	purple: msg({message: 'Purple', comment: 'Desktop tabs. Name of a tab group colour.'}),
};
