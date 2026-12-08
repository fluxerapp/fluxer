// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/modals/channel_tabs/channel_overview_tab/SafetySettings.module.css';
import type {FormInputs} from '@app/features/channel/components/modals/channel_tabs/channel_overview_tab/shared';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import type {Guild} from '@app/features/guild/models/Guild';
import {
	getDefaultContentWarningText,
	getEffectiveChannelContentWarning,
} from '@app/features/messaging/utils/ContentWarningUtils';
import {Textarea} from '@app/features/ui/components/form/FormInput';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';
import {CONTENT_WARNING_TEXT_MAX_LENGTH, ContentWarningLevel} from '@fluxer/constants/src/GuildConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {Controller, type UseFormReturn, useWatch} from 'react-hook-form';

const CONTENT_WARNING_HEADING_DESCRIPTOR = msg({
	message: 'Content warning',
	comment:
		'Heading of the content warning section in channel and category settings, and in the community moderation settings tab. Separate from the 18+ setting.',
});
const CONTENT_WARNING_EXPLAINER_DESCRIPTOR = msg({
	message: 'A notice members see once before they open a channel. Anyone can continue, including members under 18.',
	comment:
		'Description under the content warning heading in channel, category and community settings. A content warning is not an 18+ restriction.',
});
const SHOW_CONTENT_WARNING_DESCRIPTOR = msg({
	message: 'Show a content warning',
	comment: 'Switch label in channel, category and community settings that turns on a content warning.',
});
const INHERITED_FROM_CATEGORY_DESCRIPTOR = msg({
	message: "Members see the {categoryName} category's warning.",
	comment:
		'Shown in channel settings when the channel has no warning of its own but its category has one. {categoryName} is the category name chosen by the community. The warning text follows below.',
});
const INHERITED_FROM_COMMUNITY_DESCRIPTOR = msg({
	message: "Members see the community's warning.",
	comment:
		'Shown in channel or category settings when it has no warning of its own but the community has one. The warning text follows below.',
});
const REMOVE_IN_CATEGORY_DESCRIPTOR = msg({
	message: 'To remove it, turn it off in the {categoryName} category.',
	comment: 'Hint under an inherited content warning in channel settings. {categoryName} is the category name.',
});
const REMOVE_IN_COMMUNITY_DESCRIPTOR = msg({
	message: 'To remove it, turn it off in the community settings.',
	comment: 'Hint under an inherited content warning in channel or category settings.',
});
const USE_DIFFERENT_TEXT_CHANNEL_DESCRIPTOR = msg({
	message: 'Use different text in this channel',
	comment:
		'Switch label in channel settings when the category or community already shows a content warning. Turning it on gives this channel its own warning text.',
});
const USE_DIFFERENT_TEXT_CATEGORY_DESCRIPTOR = msg({
	message: 'Use different text in this category',
	comment:
		'Switch label in category settings when the community already shows a content warning. Turning it on gives this category its own warning text.',
});
const WARNING_TEXT_DESCRIPTOR = msg({
	message: 'Warning text',
	comment: 'Label of the content warning text field in channel, category and community settings.',
});

interface ContentWarningSectionProps {
	form: UseFormReturn<FormInputs>;
	channel: Channel;
	guild: Guild | null | undefined;
}

export const ContentWarningSection = observer(({form, channel, guild}: ContentWarningSectionProps) => {
	const {i18n} = useLingui();
	const isCategory = channel.type === ChannelTypes.GUILD_CATEGORY;
	const inherited = getEffectiveChannelContentWarning(
		{...channel, contentWarningLevel: ContentWarningLevel.INHERIT, contentWarningText: null} as Channel,
		guild,
	);
	const hasInherited = inherited.level === ContentWarningLevel.CONTENT_WARNING;
	const categoryName =
		inherited.source === 'parent' && channel.parentId ? (Channels.getChannel(channel.parentId)?.name ?? '') : '';
	const defaultText = getDefaultContentWarningText(i18n);
	const inheritedText = inherited.text ?? defaultText;
	const hasOwn =
		useWatch({control: form.control, name: 'content_warning_level'}) === ContentWarningLevel.CONTENT_WARNING;
	const ownLabel = isCategory ? USE_DIFFERENT_TEXT_CATEGORY_DESCRIPTOR : USE_DIFFERENT_TEXT_CHANNEL_DESCRIPTOR;
	return (
		<section className={styles.section} data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section">
			<div
				className={styles.header}
				data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.header"
			>
				<h3
					className={styles.heading}
					data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.heading"
				>
					{i18n._(CONTENT_WARNING_HEADING_DESCRIPTOR)}
				</h3>
				<p className={styles.hint} data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.hint">
					{i18n._(CONTENT_WARNING_EXPLAINER_DESCRIPTOR)}
				</p>
			</div>
			{hasInherited && !hasOwn && (
				<div
					className={styles.inherited}
					data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.inherited"
				>
					<div
						className={styles.label}
						data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.inherited-source"
					>
						{inherited.source === 'parent'
							? i18n._(INHERITED_FROM_CATEGORY_DESCRIPTOR, {categoryName})
							: i18n._(INHERITED_FROM_COMMUNITY_DESCRIPTOR)}
					</div>
					<p
						className={styles.quote}
						data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.inherited-text"
					>
						{inheritedText}
					</p>
					<p
						className={styles.hint}
						data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.inherited-remove"
					>
						{inherited.source === 'parent'
							? i18n._(REMOVE_IN_CATEGORY_DESCRIPTOR, {categoryName})
							: i18n._(REMOVE_IN_COMMUNITY_DESCRIPTOR)}
					</p>
				</div>
			)}
			<Controller
				name="content_warning_level"
				control={form.control}
				render={({field}) => (
					<Switch
						label={i18n._(hasInherited ? ownLabel : SHOW_CONTENT_WARNING_DESCRIPTOR)}
						value={field.value === ContentWarningLevel.CONTENT_WARNING}
						onChange={(value) =>
							field.onChange(value ? ContentWarningLevel.CONTENT_WARNING : ContentWarningLevel.INHERIT)
						}
						data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.switch.change"
					/>
				)}
				data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.controller"
			/>
			{hasOwn && (
				<Controller
					name="content_warning_text"
					control={form.control}
					render={({field}) => (
						<Textarea
							label={i18n._(WARNING_TEXT_DESCRIPTOR)}
							placeholder={defaultText}
							value={field.value ?? ''}
							onChange={(e) => field.onChange(e.target.value)}
							maxLength={CONTENT_WARNING_TEXT_MAX_LENGTH}
							minRows={2}
							maxRows={4}
							showCharacterCount={true}
							data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.textarea.change"
						/>
					)}
					data-flx="channel.channel-tabs.channel-overview-tab.content-warning-section.text-controller"
				/>
			)}
		</section>
	);
});
