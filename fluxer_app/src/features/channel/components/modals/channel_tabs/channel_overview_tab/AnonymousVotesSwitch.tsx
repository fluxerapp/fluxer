// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FormInputs} from '@app/features/channel/components/modals/channel_tabs/channel_overview_tab/shared';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {Controller, type UseFormReturn} from 'react-hook-form';

const MODERATORS_SEE_ANONYMOUS_VOTES_DESCRIPTOR = msg({
	message: 'Moderators can see anonymous votes',
	comment:
		'Switch in channel settings. When on, members with the See votes on anonymous polls permission can see who voted on anonymous polls posted in this channel.',
});
const MODERATORS_SEE_ANONYMOUS_VOTES_DESCRIPTION_DESCRIPTOR = msg({
	message:
		'Members with the See votes on anonymous polls permission can see who voted on anonymous polls in this channel. Polls keep the setting they had when they were posted.',
	comment:
		'Description under the Moderators can see anonymous votes switch in channel settings. "See votes on anonymous polls" is the name of a permission and must match its translation.',
});

export const AnonymousVotesSwitch = observer(({form}: {form: UseFormReturn<FormInputs>}) => {
	const {i18n} = useLingui();
	return (
		<Controller
			name="moderators_see_anonymous_votes"
			control={form.control}
			render={({field}) => (
				<Switch
					label={i18n._(MODERATORS_SEE_ANONYMOUS_VOTES_DESCRIPTOR)}
					description={i18n._(MODERATORS_SEE_ANONYMOUS_VOTES_DESCRIPTION_DESCRIPTOR)}
					value={field.value}
					onChange={field.onChange}
					data-flx="channel.channel-tabs.anonymous-votes-switch.change"
				/>
			)}
			data-flx="channel.channel-tabs.anonymous-votes-switch.controller"
		/>
	);
});
