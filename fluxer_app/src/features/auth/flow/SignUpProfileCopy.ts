// SPDX-License-Identifier: AGPL-3.0-or-later

import {isolateBidi} from '@app/features/i18n/utils/BidiIsolate';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const PROFILE_STEP_HEADING_DESCRIPTOR = msg({
	message: 'Choose your name',
	comment:
		'Heading of the sign-up step where a new person picks their display name and username, before their account is created.',
});
export const PROFILE_STEP_HINT_DESCRIPTOR = msg({
	message: 'This is how people see you in communities.',
	comment: 'Text under the heading of the sign-up step where a new person picks their display name and username.',
});
export const DISPLAY_NAME_HINT_DESCRIPTOR = msg({
	message: 'Shown to others. You can change it any time.',
	comment: 'Hint under the optional display name field at sign-up.',
});
const USERNAME_TAG_HINT_DESCRIPTOR = msg({
	message: 'We add a number, like {example}.',
	comment:
		'Hint under the username field at sign-up on instances where usernames get a number tag. example is the username the person typed followed by a sample tag, such as anna#1234.',
});
const USERNAME_UNIQUE_HINT_DESCRIPTOR = msg({
	message: 'Pick a username nobody else has. You can change it later.',
	comment: 'Hint under the username field at sign-up on instances where every username is unique.',
});
const SAMPLE_USERNAME_DESCRIPTOR = msg({
	message: 'name',
	comment: 'Placeholder username used in the tag example on the sign-up profile step before the person types one.',
});

const SAMPLE_TAG = '#1234';

export function describeUsernameHint(i18n: I18n, username: string, uniqueUsernames: boolean): string {
	if (uniqueUsernames) return i18n._(USERNAME_UNIQUE_HINT_DESCRIPTOR);
	const example = `${username.length > 0 ? username : i18n._(SAMPLE_USERNAME_DESCRIPTOR)}${SAMPLE_TAG}`;
	return i18n._(USERNAME_TAG_HINT_DESCRIPTOR, {example: isolateBidi(example)});
}
