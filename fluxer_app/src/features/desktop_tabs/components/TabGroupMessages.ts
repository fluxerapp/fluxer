// SPDX-License-Identifier: AGPL-3.0-or-later

import type {TabGroupColor} from '@app/features/desktop_tabs/model/TabStripModel';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const UNNAMED_GROUP_DESCRIPTOR = msg({
	message: 'Unnamed group',
	comment: 'Desktop tabs. Name shown for a tab group that has no name yet.',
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
