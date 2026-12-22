// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/modals/channel_tabs/channel_overview_tab/SafetySettings.module.css';
import type {FormInputs} from '@app/features/channel/components/modals/channel_tabs/channel_overview_tab/shared';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import type {Guild} from '@app/features/guild/models/Guild';
import {resolveEffectiveChannelMatureContent} from '@app/features/messaging/utils/ContentWarningUtils';
import {RadioGroup} from '@app/features/ui/radio_group/RadioGroup';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {Controller, type UseFormReturn} from 'react-hook-form';

const AGE_RESTRICTION_HEADING_DESCRIPTOR = msg({
	message: 'Age restriction',
	comment:
		'Heading of the 18+ section in channel and category settings, and in the community moderation settings tab. Separate from content warnings.',
});
const WHO_CAN_OPEN_CHANNEL_DESCRIPTOR = msg({
	message: 'Who can open this channel',
	comment: 'Label above the three 18+ choices in channel settings.',
});
const WHO_CAN_OPEN_CATEGORY_DESCRIPTOR = msg({
	message: 'Who can open channels in this category',
	comment: 'Label above the three 18+ choices in category settings.',
});
const SAME_AS_COMMUNITY_DESCRIPTOR = msg({
	message: 'Same as the community',
	comment:
		'18+ choice in channel or category settings. The channel follows the community 18+ setting and changes when it changes.',
});
const SAME_AS_CATEGORY_DESCRIPTOR = msg({
	message: 'Same as the {categoryName} category',
	comment:
		'18+ choice in channel settings. The channel follows its category and changes when the category changes. {categoryName} is the category name chosen by the community.',
});
const IS_18_NOW_FOLLOWS_CATEGORY_DESCRIPTOR = msg({
	message: '18+ right now. Changes when the category changes.',
	comment: 'Description of the "Same as the category" 18+ choice when the category is currently 18+.',
});
const NOT_18_NOW_FOLLOWS_CATEGORY_DESCRIPTOR = msg({
	message: 'Not 18+ right now. Changes when the category changes.',
	comment: 'Description of the "Same as the category" 18+ choice when the category is currently not 18+.',
});
const NOT_18_NOW_FOLLOWS_CATEGORY_IN_18_COMMUNITY_DESCRIPTOR = msg({
	message:
		"Not 18+ right now. Changes when the category changes. Members under 18 can't open any channel in an 18+ community.",
	comment:
		'Description of the "Same as the category" 18+ choice when the category is not 18+ but the whole community is 18+. Members under 18 are kept out of every channel of an 18+ community.',
});
const IS_18_NOW_FOLLOWS_COMMUNITY_DESCRIPTOR = msg({
	message: '18+ right now. Changes when the community setting changes.',
	comment: 'Description of the "Same as the community" 18+ choice when the community is currently 18+.',
});
const NOT_18_NOW_FOLLOWS_COMMUNITY_DESCRIPTOR = msg({
	message: 'Not 18+ right now. Changes when the community setting changes.',
	comment: 'Description of the "Same as the community" 18+ choice when the community is currently not 18+.',
});
const IS_18_DESCRIPTOR = msg({
	message: '18+',
	comment: '18+ choice in channel or category settings. The channel is only for adults.',
});
const NOT_18_DESCRIPTOR = msg({
	message: 'Not 18+',
	comment: '18+ choice in channel or category settings. The channel is not marked 18+.',
});
const CHANNEL_IS_18_DESCRIPTION_DESCRIPTOR = msg({
	message: "Members see an 18+ notice before they open it. Members under 18 can't open it.",
	comment: 'Description of the "18+" choice in channel settings.',
});
const CATEGORY_IS_18_DESCRIPTION_DESCRIPTOR = msg({
	message: "Members see an 18+ notice before they open its channels. Members under 18 can't open them.",
	comment: 'Description of the "18+" choice in category settings. "Its channels" are the channels in this category.',
});
const CHANNEL_NOT_18_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Members of any age can open it.',
	comment: 'Description of the "Not 18+" choice in channel settings when the community is not 18+.',
});
const CATEGORY_NOT_18_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Members of any age can open its channels.',
	comment: 'Description of the "Not 18+" choice in category settings when the community is not 18+.',
});
const CHANNEL_NOT_18_IN_18_COMMUNITY_DESCRIPTION_DESCRIPTOR = msg({
	message: "Adults open it without the 18+ notice. Members under 18 can't open any channel in an 18+ community.",
	comment:
		'Description of the "Not 18+" choice in channel settings when the whole community is 18+. Members under 18 are kept out of every channel of an 18+ community.',
});
const CATEGORY_NOT_18_IN_18_COMMUNITY_DESCRIPTION_DESCRIPTOR = msg({
	message:
		"Adults open its channels without the 18+ notice. Members under 18 can't open any channel in an 18+ community.",
	comment:
		'Description of the "Not 18+" choice in category settings when the whole community is 18+. Members under 18 are kept out of every channel of an 18+ community.',
});
const CATEGORY_FOLLOWERS_DESCRIPTOR = msg({
	message: 'Channels that follow this category: {channelNames}',
	comment:
		'Line under the 18+ choices in category settings. {channelNames} is a comma-separated list of channel names whose 18+ setting is "Same as the category".',
});
const CATEGORY_FOLLOWERS_MORE_DESCRIPTOR = msg({
	message: 'Channels that follow this category: {channelNames} and {count, plural, one {# more} other {# more}}',
	comment:
		'Line under the 18+ choices in category settings when many channels follow it. {channelNames} is a comma-separated list of the first few channel names, {count} is how many more follow.',
});
const CATEGORY_NO_FOLLOWERS_DESCRIPTOR = msg({
	message: 'Every channel in this category has its own 18+ setting.',
	comment: 'Line under the 18+ choices in category settings when no channel in it follows the category.',
});

const FOLLOWER_NAMES_SHOWN = 5;

type Choice = 'inherit' | 'on' | 'off';

function toChoice(value: boolean | null): Choice {
	if (value === null) return 'inherit';
	return value ? 'on' : 'off';
}

function fromChoice(choice: Choice): boolean | null {
	if (choice === 'inherit') return null;
	return choice === 'on';
}

function followerLabel(channel: Channel): string {
	const name = channel.name ?? '';
	if (channel.type === ChannelTypes.GUILD_VOICE || channel.type === ChannelTypes.GUILD_STAGE_VOICE) return name;
	return `#${name}`;
}

function inheritDescription(inherited: boolean, fromCategory: boolean, communityIs18: boolean): MessageDescriptor {
	if (fromCategory) {
		if (inherited) return IS_18_NOW_FOLLOWS_CATEGORY_DESCRIPTOR;
		return communityIs18
			? NOT_18_NOW_FOLLOWS_CATEGORY_IN_18_COMMUNITY_DESCRIPTOR
			: NOT_18_NOW_FOLLOWS_CATEGORY_DESCRIPTOR;
	}
	return inherited ? IS_18_NOW_FOLLOWS_COMMUNITY_DESCRIPTOR : NOT_18_NOW_FOLLOWS_COMMUNITY_DESCRIPTOR;
}

function notAdultDescription(isCategory: boolean, communityIs18: boolean): MessageDescriptor {
	if (isCategory) {
		return communityIs18
			? CATEGORY_NOT_18_IN_18_COMMUNITY_DESCRIPTION_DESCRIPTOR
			: CATEGORY_NOT_18_DESCRIPTION_DESCRIPTOR;
	}
	return communityIs18 ? CHANNEL_NOT_18_IN_18_COMMUNITY_DESCRIPTION_DESCRIPTOR : CHANNEL_NOT_18_DESCRIPTION_DESCRIPTOR;
}

const CategoryFollowers = observer(({category}: {category: Channel}) => {
	const {i18n} = useLingui();
	const children = Channels.getGuildChannels(category.guildId ?? '')
		.filter((channel) => channel.parentId === category.id)
		.sort((a, b) => (a.position ?? 0) - (b.position ?? 0));
	if (children.length === 0) return null;
	const followers = children.filter((channel) => channel.nsfwOverride === null);
	let text: string;
	if (followers.length === 0) {
		text = i18n._(CATEGORY_NO_FOLLOWERS_DESCRIPTOR);
	} else {
		const channelNames = followers.slice(0, FOLLOWER_NAMES_SHOWN).map(followerLabel).join(', ');
		const count = followers.length - FOLLOWER_NAMES_SHOWN;
		text =
			count > 0
				? i18n._(CATEGORY_FOLLOWERS_MORE_DESCRIPTOR, {channelNames, count})
				: i18n._(CATEGORY_FOLLOWERS_DESCRIPTOR, {channelNames});
	}
	return (
		<p className={styles.hint} data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section.followers">
			{text}
		</p>
	);
});

interface AgeRestrictionSectionProps {
	form: UseFormReturn<FormInputs>;
	channel: Channel;
	guild: Guild | null | undefined;
}

export const AgeRestrictionSection = observer(({form, channel, guild}: AgeRestrictionSectionProps) => {
	const {i18n} = useLingui();
	const isCategory = channel.type === ChannelTypes.GUILD_CATEGORY;
	const inherited = resolveEffectiveChannelMatureContent({...channel, nsfwOverride: null} as Channel, guild);
	const fromCategory = inherited.source === 'parent';
	const categoryName = fromCategory && channel.parentId ? (Channels.getChannel(channel.parentId)?.name ?? '') : '';
	const communityIs18 = guild?.nsfw ?? false;
	const label = i18n._(isCategory ? WHO_CAN_OPEN_CATEGORY_DESCRIPTOR : WHO_CAN_OPEN_CHANNEL_DESCRIPTOR);
	return (
		<section className={styles.section} data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section">
			<div
				className={styles.header}
				data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section.header"
			>
				<h3
					className={styles.heading}
					data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section.heading"
				>
					{i18n._(AGE_RESTRICTION_HEADING_DESCRIPTOR)}
				</h3>
				<div
					className={styles.label}
					data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section.label"
				>
					{label}
				</div>
			</div>
			<Controller
				name="nsfw_override"
				control={form.control}
				render={({field}) => (
					<RadioGroup<Choice>
						value={toChoice(field.value)}
						onChange={(choice) => field.onChange(fromChoice(choice))}
						aria-label={label}
						options={[
							{
								value: 'inherit',
								name: fromCategory
									? i18n._(SAME_AS_CATEGORY_DESCRIPTOR, {categoryName})
									: i18n._(SAME_AS_COMMUNITY_DESCRIPTOR),
								desc: i18n._(inheritDescription(inherited.value, fromCategory, communityIs18)),
							},
							{
								value: 'on',
								name: i18n._(IS_18_DESCRIPTOR),
								desc: i18n._(isCategory ? CATEGORY_IS_18_DESCRIPTION_DESCRIPTOR : CHANNEL_IS_18_DESCRIPTION_DESCRIPTOR),
							},
							{
								value: 'off',
								name: i18n._(NOT_18_DESCRIPTOR),
								desc: i18n._(notAdultDescription(isCategory, communityIs18)),
							},
						]}
						data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section.radio-group.change"
					/>
				)}
				data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section.controller"
			/>
			{isCategory && (
				<CategoryFollowers
					category={channel}
					data-flx="channel.channel-tabs.channel-overview-tab.age-restriction-section.category-followers"
				/>
			)}
		</section>
	);
});
