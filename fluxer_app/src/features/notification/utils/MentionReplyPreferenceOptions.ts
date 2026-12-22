// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RadioOption} from '@app/features/ui/radio_group/RadioGroup';
import {type MentionReplyPreference, MentionReplyPreferences} from '@fluxer/constants/src/UserConstants';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

const PREFER_MENTION_DESCRIPTOR = msg({
	message: 'Prefer @mention',
	comment:
		'Reply mention preference option in the account and community notification settings. Replies @mention the user by default and people can turn it off without a warning. The @ is literal. Keep it concise.',
});
const PREFER_MENTION_DESC_DESCRIPTOR = msg({
	message: 'Replies @mention you by default. People can turn it off without a warning.',
	comment:
		'Description of the "Prefer @mention" option in the reply mention preference settings. The @ character is literal.',
});
const PREFER_MENTION_WITH_WARNING_DESCRIPTOR = msg({
	message: 'Prefer @mention, with a warning',
	comment:
		'Reply mention preference option in the account and community notification settings. Replies @mention the user by default and people are warned before turning it off. The @ is literal. Keep it concise.',
});
const PREFER_MENTION_WITH_WARNING_DESC_DESCRIPTOR = msg({
	message:
		'Replies @mention you by default. People see a lock on the @ button and are asked to confirm before turning it off.',
	comment:
		'Description of the "Prefer @mention, with a warning" option in the reply mention preference settings. The @ button is the mention toggle above the message box. The @ character is literal.',
});
const PREFER_NO_MENTION_DESCRIPTOR = msg({
	message: 'Prefer no @mention',
	comment:
		'Reply mention preference option in the account and community notification settings. Replies do not @mention the user by default and people can turn it on without a warning. The @ is literal. Keep it concise.',
});
const PREFER_NO_MENTION_DESC_DESCRIPTOR = msg({
	message: "Replies don't @mention you by default. People can turn it on without a warning.",
	comment:
		'Description of the "Prefer no @mention" option in the reply mention preference settings. The @ character is literal.',
});
const PREFER_NO_MENTION_WITH_WARNING_DESCRIPTOR = msg({
	message: 'Prefer no @mention, with a warning',
	comment:
		'Reply mention preference option in the account and community notification settings. Replies do not @mention the user by default and people are warned before turning it on. The @ is literal. Keep it concise.',
});
const PREFER_NO_MENTION_WITH_WARNING_DESC_DESCRIPTOR = msg({
	message:
		"Replies don't @mention you by default. People see a lock on the @ button and are asked to confirm before turning it on.",
	comment:
		'Description of the "Prefer no @mention, with a warning" option in the reply mention preference settings. The @ button is the mention toggle above the message box. The @ character is literal.',
});

export function getMentionReplyPreferenceOptions(i18n: I18n): Array<RadioOption<MentionReplyPreference>> {
	return [
		{
			value: MentionReplyPreferences.PREFER_MENTION_NO_WARNING,
			name: i18n._(PREFER_MENTION_DESCRIPTOR),
			desc: i18n._(PREFER_MENTION_DESC_DESCRIPTOR),
		},
		{
			value: MentionReplyPreferences.PREFER_MENTION,
			name: i18n._(PREFER_MENTION_WITH_WARNING_DESCRIPTOR),
			desc: i18n._(PREFER_MENTION_WITH_WARNING_DESC_DESCRIPTOR),
		},
		{
			value: MentionReplyPreferences.PREFER_NO_MENTION_NO_WARNING,
			name: i18n._(PREFER_NO_MENTION_DESCRIPTOR),
			desc: i18n._(PREFER_NO_MENTION_DESC_DESCRIPTOR),
		},
		{
			value: MentionReplyPreferences.PREFER_NO_MENTION,
			name: i18n._(PREFER_NO_MENTION_WITH_WARNING_DESCRIPTOR),
			desc: i18n._(PREFER_NO_MENTION_WITH_WARNING_DESC_DESCRIPTOR),
		},
	];
}
