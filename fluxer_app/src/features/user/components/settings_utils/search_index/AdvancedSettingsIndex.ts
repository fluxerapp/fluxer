// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	canChooseAccountBarIcons,
	canToggleDesktopTabs,
	canToggleDesktopTabsFeature,
	canToggleGlobalTabs,
	canToggleTabGuildIcons,
	isLocationTabsActive,
} from '@app/features/desktop_tabs/state/DesktopTabsMode';
import type {SearchableSettingDescriptor} from '@app/features/user/components/settings_utils/search_index/SearchIndexTypes';
import {msg} from '@lingui/core/macro';

const MULTIPLE_ACCOUNTS_DESCRIPTOR = msg({
	message: 'Multiple accounts',
	comment: 'Settings entry label for the experimental desktop setting that keeps several accounts signed in at once.',
});
const MULTIPLE_ACCOUNTS_DESCRIPTION_DESCRIPTOR = msg({
	message:
		'Keep several accounts signed in at once, on Fluxer and on other instances, with an account bar, an account switcher and one inbox for all of them. Fluxer restarts to turn this on or off.',
	comment:
		'Settings entry description for the multiple accounts setting on desktop. "other instances" means self-hosted Fluxer instances.',
});
const ACCOUNT_BAR_SHOWS_DESCRIPTOR = msg({
	message: 'Account bar shows',
	comment:
		'Settings entry label for choosing whether the desktop account bar shows profile pictures or instance icons.',
});
const ACCOUNT_BAR_SHOWS_DESCRIPTION_DESCRIPTOR = msg({
	message:
		'Show the profile picture of each account in the account bar, or the icon of the instance it is on. Accounts on the same instance keep a small profile picture.',
	comment:
		'Settings entry description for choosing what the desktop account bar shows. "instance" means a Fluxer server, such as fluxer.app or a self-hosted one.',
});
const DESKTOP_TABS_DESCRIPTOR = msg({
	message: 'Tabs',
	comment: 'Settings entry label for the experimental desktop setting that shows tabs in the window title bar.',
});
const DESKTOP_TABS_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Open channels and DMs in tabs in the title bar.',
	comment: 'Settings entry description for the desktop tabs setting.',
});
const GLOBAL_TABS_DESCRIPTOR = msg({
	message: 'Show tabs from all accounts in one bar',
	comment:
		'Settings entry label for the experimental desktop setting that puts the tabs of every signed-in account in one shared tab bar.',
});
const GLOBAL_TABS_DESCRIPTION_DESCRIPTOR = msg({
	message:
		'Tabs from all your signed-in accounts share one bar, and clicking a tab switches to its account. Fluxer restarts to apply this.',
	comment: 'Settings entry description for the desktop setting that shows the tabs of every account in one bar.',
});
const NEW_TABS_OPEN_DESCRIPTOR = msg({
	message: 'New tabs open',
	comment: 'Settings entry label for choosing what a new desktop tab shows when it opens.',
});
const NEW_TABS_OPEN_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Choose what the new tab button and its shortcut open.',
	comment: 'Settings entry description for choosing what a new desktop tab shows when it opens.',
});
const SHOW_COMMUNITY_ICONS_DESCRIPTOR = msg({
	message: 'Show community icons',
	comment:
		'Settings entry label for the experimental desktop setting that shows the community icon on channel tabs instead of the channel type icon.',
});
const SHOW_COMMUNITY_ICONS_DESCRIPTION_DESCRIPTOR = msg({
	message: "Channel tabs show their community's icon, with a small channel type icon in the corner.",
	comment: 'Settings entry description for the desktop setting that shows community icons on channel tabs.',
});
const BACK_AND_FORWARD_BUTTONS_DESCRIPTOR = msg({
	message: 'Back and forward buttons',
	comment:
		'Settings entry label for the experimental desktop setting that shows back and forward buttons in the title bar.',
});
const BACK_AND_FORWARD_BUTTONS_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Show back and forward buttons in the title bar to move through the places you have visited.',
	comment: 'Settings entry description for the desktop back and forward buttons setting.',
});

const UNREAD_BADGE_CUSTOMIZATION_DESCRIPTOR = msg({
	message: 'Unread badge customization',
	comment: 'Settings search entry label for opting into experimental per-community unread badge controls.',
});
const UNREAD_BADGES_DESCRIPTOR = msg({
	message: 'Unread badges',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const COMMUNITY_BADGES_DESCRIPTOR = msg({
	message: 'Community badges',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const CHANNEL_BADGES_DESCRIPTOR = msg({
	message: 'Channel badges',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const EXPERIMENTAL_DESCRIPTOR = msg({
	message: 'Experimental',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const OPT_IN_TO_EXPERIMENTAL_UNREAD_BADGE_CONTROLS_DESCRIPTOR = msg({
	message: 'Opt into experimental per-community and per-channel unread badge controls',
	comment: 'Settings search entry description. One-line summary of what the setting controls.',
});

const EMOJI_AND_STICKER_CLONING_SHORTCUTS_DESCRIPTOR = msg({
	message: 'Emoji and sticker cloning shortcuts',
	comment: 'Settings search entry label for opting into the emoji and sticker cloning shortcuts.',
});
const CLONE_EMOJI_DESCRIPTOR = msg({
	message: 'Clone emoji',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const CLONE_STICKER_DESCRIPTOR = msg({
	message: 'Clone sticker',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const COPY_EMOJI_DESCRIPTOR = msg({
	message: 'Copy emoji',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const COPY_STICKER_DESCRIPTOR = msg({
	message: 'Copy sticker',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const SHOW_A_ONE_CLICK_SHORTCUT_FOR_COPYING_EXPRESSIONS_DESCRIPTOR = msg({
	message: 'Show a one-click shortcut for copying custom emojis and stickers from communities that allow it',
	comment: 'Settings search entry description. One-line summary of what the setting controls.',
});

const HIDE_MESSAGES_FROM_BLOCKED_USERS_DESCRIPTOR = msg({
	message: 'Hide messages from blocked users',
	comment: 'Settings search entry label for opting into hiding messages from blocked users completely.',
});
const BLOCKED_USERS_DESCRIPTOR = msg({
	message: 'Blocked users',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const BLOCKED_MESSAGES_DESCRIPTOR = msg({
	message: 'Blocked messages',
	comment: 'Settings search synonym. Used to match this term when the user types it in the settings search bar.',
});
const MESSAGES_FROM_BLOCKED_USERS_DONT_SHOW_DESCRIPTOR = msg({
	message: "Messages from people you've blocked don't show up in channels at all",
	comment: 'Settings search entry description. One-line summary of what the setting controls.',
});

export const advancedSettingsIndex: Array<SearchableSettingDescriptor> = [
	{
		id: 'advanced-unread-badge-customization',
		tabType: 'advanced_settings',
		label: UNREAD_BADGE_CUSTOMIZATION_DESCRIPTOR,
		keywords: [
			UNREAD_BADGES_DESCRIPTOR,
			COMMUNITY_BADGES_DESCRIPTOR,
			CHANNEL_BADGES_DESCRIPTOR,
			EXPERIMENTAL_DESCRIPTOR,
		],
		description: OPT_IN_TO_EXPERIMENTAL_UNREAD_BADGE_CONTROLS_DESCRIPTOR,
		audience: 'advanced',
		tags: ['notifications'],
		addedAt: '2026-06-04T00:00:00.000Z',
		badges: ['experimental'],
	},
	{
		id: 'advanced-expression-clone-shortcuts',
		tabType: 'advanced_settings',
		label: EMOJI_AND_STICKER_CLONING_SHORTCUTS_DESCRIPTOR,
		keywords: [
			CLONE_EMOJI_DESCRIPTOR,
			CLONE_STICKER_DESCRIPTOR,
			COPY_EMOJI_DESCRIPTOR,
			COPY_STICKER_DESCRIPTOR,
			EXPERIMENTAL_DESCRIPTOR,
		],
		description: SHOW_A_ONE_CLICK_SHORTCUT_FOR_COPYING_EXPRESSIONS_DESCRIPTOR,
		audience: 'advanced',
		tags: ['chat'],
		addedAt: '2026-09-11T00:00:00.000Z',
		badges: ['experimental'],
	},
	{
		id: 'advanced-desktop-tabs',
		tabType: 'advanced_settings',
		label: MULTIPLE_ACCOUNTS_DESCRIPTOR,
		keywords: [EXPERIMENTAL_DESCRIPTOR],
		description: MULTIPLE_ACCOUNTS_DESCRIPTION_DESCRIPTOR,
		audience: 'advanced',
		tags: ['desktop'],
		addedAt: '2026-12-17T00:00:00.000Z',
		badges: ['experimental'],
		isVisible: canToggleDesktopTabs,
	},
	{
		id: 'advanced-account-bar-icons',
		tabType: 'advanced_settings',
		label: ACCOUNT_BAR_SHOWS_DESCRIPTOR,
		keywords: [EXPERIMENTAL_DESCRIPTOR],
		description: ACCOUNT_BAR_SHOWS_DESCRIPTION_DESCRIPTOR,
		audience: 'advanced',
		tags: ['desktop'],
		addedAt: '2026-12-19T00:00:00.000Z',
		badges: ['experimental'],
		isVisible: canChooseAccountBarIcons,
	},
	{
		id: 'advanced-location-tabs',
		tabType: 'advanced_settings',
		label: DESKTOP_TABS_DESCRIPTOR,
		keywords: [EXPERIMENTAL_DESCRIPTOR],
		description: DESKTOP_TABS_DESCRIPTION_DESCRIPTOR,
		audience: 'advanced',
		tags: ['desktop'],
		addedAt: '2026-12-19T00:00:00.000Z',
		badges: ['experimental'],
		isVisible: () => canToggleDesktopTabsFeature('locationTabs'),
	},
	{
		id: 'advanced-global-tabs',
		tabType: 'advanced_settings',
		label: GLOBAL_TABS_DESCRIPTOR,
		keywords: [EXPERIMENTAL_DESCRIPTOR],
		description: GLOBAL_TABS_DESCRIPTION_DESCRIPTOR,
		audience: 'advanced',
		tags: ['desktop'],
		addedAt: '2026-12-20T00:00:00.000Z',
		badges: ['experimental'],
		isVisible: canToggleGlobalTabs,
	},
	{
		id: 'advanced-new-tab-target',
		tabType: 'advanced_settings',
		label: NEW_TABS_OPEN_DESCRIPTOR,
		keywords: [EXPERIMENTAL_DESCRIPTOR],
		description: NEW_TABS_OPEN_DESCRIPTION_DESCRIPTOR,
		audience: 'advanced',
		tags: ['desktop'],
		addedAt: '2026-12-19T00:00:00.000Z',
		badges: ['experimental'],
		isVisible: isLocationTabsActive,
	},
	{
		id: 'advanced-tab-guild-icons',
		tabType: 'advanced_settings',
		label: SHOW_COMMUNITY_ICONS_DESCRIPTOR,
		keywords: [EXPERIMENTAL_DESCRIPTOR],
		description: SHOW_COMMUNITY_ICONS_DESCRIPTION_DESCRIPTOR,
		audience: 'advanced',
		tags: ['desktop'],
		addedAt: '2026-12-22T00:00:00.000Z',
		badges: ['experimental'],
		isVisible: canToggleTabGuildIcons,
	},
	{
		id: 'advanced-navigation-bar',
		tabType: 'advanced_settings',
		label: BACK_AND_FORWARD_BUTTONS_DESCRIPTOR,
		keywords: [EXPERIMENTAL_DESCRIPTOR],
		description: BACK_AND_FORWARD_BUTTONS_DESCRIPTION_DESCRIPTOR,
		audience: 'advanced',
		tags: ['desktop'],
		addedAt: '2026-12-19T00:00:00.000Z',
		badges: ['experimental'],
		isVisible: () => canToggleDesktopTabsFeature('navigationBar'),
	},
	{
		id: 'advanced-hide-blocked-messages',
		tabType: 'advanced_settings',
		label: HIDE_MESSAGES_FROM_BLOCKED_USERS_DESCRIPTOR,
		keywords: [BLOCKED_USERS_DESCRIPTOR, BLOCKED_MESSAGES_DESCRIPTOR, EXPERIMENTAL_DESCRIPTOR],
		description: MESSAGES_FROM_BLOCKED_USERS_DONT_SHOW_DESCRIPTOR,
		audience: 'advanced',
		tags: ['chat'],
		addedAt: '2026-10-24T00:00:00.000Z',
		badges: ['experimental'],
	},
];
