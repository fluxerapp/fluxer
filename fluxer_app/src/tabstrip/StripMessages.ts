// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const CANCEL_SIGN_IN_DESCRIPTOR = msg({
	message: 'Cancel sign-in',
	comment: 'Desktop tabs. Button on the sign-in tab that stops adding an account and closes the tab.',
});
export const TAB_OF_ACCOUNT_DESCRIPTOR = msg({
	message: '{label}, {account}',
	comment:
		'Desktop tabs. Name of a tab when tabs of several accounts share the tab bar. {label} is the tab name, {account} says which account the tab belongs to, for example "alex on fluxer.app".',
});
export const TAB_ACCOUNT_NOT_LOADED_DESCRIPTOR = msg({
	message: '{label}, not loaded',
	comment:
		'Desktop tabs. Accessible name of a tab whose account is not loaded yet. {label} is the tab name with its account and unread state.',
});
export const TAB_ACCOUNT_CRASHED_DESCRIPTOR = msg({
	message: '{label}, stopped working',
	comment:
		'Desktop tabs. Accessible name of a tab whose account stopped working and needs a reload. {label} is the tab name with its account and unread state.',
});
export const UNNAMED_CHANNEL_DESCRIPTOR = msg({
	message: 'Channel',
	comment: 'Desktop tabs. Name of a tab showing a channel whose name is not loaded yet.',
});
export const UNNAMED_DM_DESCRIPTOR = msg({
	message: 'Direct message',
	comment: 'Desktop tabs. Name of a tab showing a direct message whose name is not loaded yet.',
});
export const NOT_LOADED_DESCRIPTOR = msg({
	message: 'Not loaded',
	comment: 'Desktop tabs. Tooltip line on a tab whose account is signed in but not loaded to save memory.',
});
export const STOPPED_WORKING_DESCRIPTOR = msg({
	message: 'Stopped working',
	comment: 'Desktop tabs. Tooltip line on a tab whose account stopped working and needs a reload.',
});
export const CANT_REACH_HOST_DESCRIPTOR = msg({
	message: "Can't connect to {host}",
	comment:
		'Desktop tabs. Tooltip line on a tab whose account cannot connect to its server. {host} is the server address, for example chat.example.com.',
});
export const TAB_ACCOUNT_OFFLINE_DESCRIPTOR = msg({
	message: "{label}, can't connect to {host}",
	comment:
		'Desktop tabs. Accessible name of a tab whose account cannot connect to its server. {label} is the tab name with its account and unread state. {host} is the server address.',
});
export const NEW_TAB_IN_ACCOUNT_DESCRIPTOR = msg({
	message: 'New tab in {account}',
	comment:
		'Desktop tabs. Item in the new tab menu that opens a tab for one signed-in account. {account} says which account, for example "alex on fluxer.app".',
});
export const NEW_TAB_ACCOUNTS_DESCRIPTOR = msg({
	message: 'Choose an account for a new tab',
	comment:
		'Desktop tabs. Small arrow button next to the new tab button, shown with two or more accounts. It opens a menu with a new tab item for each account.',
});
