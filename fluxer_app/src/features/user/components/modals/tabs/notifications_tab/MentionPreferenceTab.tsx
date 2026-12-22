// SPDX-License-Identifier: AGPL-3.0-or-later

import {getMentionReplyPreferenceOptions} from '@app/features/notification/utils/MentionReplyPreferenceOptions';
import {RadioGroup} from '@app/features/ui/radio_group/RadioGroup';
import * as UserCommands from '@app/features/user/commands/UserCommands';
import Users from '@app/features/user/state/Users';
import {type MentionReplyPreference, MentionReplyPreferences} from '@fluxer/constants/src/UserConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const REPLY_MENTION_PREFERENCE_DESCRIPTOR = msg({
	message: 'Reply mention preference',
	comment: 'Short label in the mention preference tab. Keep it concise.',
});
const NO_PREFERENCE_DESCRIPTOR = msg({
	message: 'No preference',
	comment: 'Empty-state text in the mention preference tab.',
});
const NO_PREFERENCE_DESC_DESCRIPTOR = msg({
	message: 'People choose whether to @mention you when they reply.',
	comment:
		'Description of the "No preference" option in the reply mention preference settings. The @ character is literal.',
});
export const MentionPreferenceTabContent: React.FC = observer(() => {
	const {i18n} = useLingui();
	const currentUser = Users.getCurrentUser();
	const current = currentUser?.mentionFlags ?? MentionReplyPreferences.NO_PREFERENCE;
	const handleChange = async (mentionFlags: MentionReplyPreference) => {
		const updatedUser = await UserCommands.update({mention_flags: mentionFlags});
		Users.handleUserUpdate({...updatedUser, mention_reply_flags: mentionFlags}, {clearMissingOptionalFields: true});
	};
	return (
		<RadioGroup
			value={current}
			onChange={handleChange}
			aria-label={i18n._(REPLY_MENTION_PREFERENCE_DESCRIPTOR)}
			options={[
				{
					value: MentionReplyPreferences.NO_PREFERENCE,
					name: i18n._(NO_PREFERENCE_DESCRIPTOR),
					desc: i18n._(NO_PREFERENCE_DESC_DESCRIPTOR),
				},
				...getMentionReplyPreferenceOptions(i18n),
			]}
			data-flx="user.notifications-tab.mention-preference-tab.mention-preference-tab-content.radio-group.change"
		/>
	);
});
