// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const CANCEL_SIGN_IN_DESCRIPTOR = msg({
	message: 'Cancel sign-in',
	comment: 'Desktop tabs. Button on the sign-in tab that stops adding an account and closes the tab.',
});
export const TAB_CAP_TOOLTIP_DESCRIPTOR = msg({
	message: 'You can have up to {count} tabs open',
	comment:
		'Desktop tabs. Tooltip on the disabled new tab button when the most tabs allowed are open. {count} is that number.',
});
export const TAB_OF_ACCOUNT_DESCRIPTOR = msg({
	message: '{label}, {account}',
	comment:
		'Desktop tabs. Name of a tab when tabs of several accounts share the tab bar. {label} is the tab name, {account} says which account the tab belongs to, for example "alex on fluxer.app".',
});
export const GROUP_LABEL_DESCRIPTOR = msg({
	message: '{name}, {count, plural, one {# tab} other {# tabs}}',
	comment:
		'Desktop tabs. Accessible name of a tab group in the tab strip. {name} is the group name, or "Unnamed group". {count} is how many tabs the group holds.',
});
