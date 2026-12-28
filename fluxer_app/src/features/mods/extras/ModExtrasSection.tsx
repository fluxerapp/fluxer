// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import Extras, {type ExtraId} from '@app/features/mods/extras/Extras';
import styles from '@app/features/mods/extras/Extras.module.css';
import {
	MAX_FROM_LENGTH,
	MAX_REPLACEMENTS,
	MAX_TO_LENGTH,
	parseTextReplacements,
} from '@app/features/mods/extras/TextReplacements';
import rowStyles from '@app/features/theme_settings/ThemesTab.module.css';
import {Button} from '@app/features/ui/button/Button';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

interface ExtraInfo {
	id: ExtraId;
	label: string;
	description: string;
}

const EXTRAS: ReadonlyArray<ExtraInfo> = [
	{
		id: 'animateEverywhere',
		label: 'Animate everything, everywhere',
		description:
			'GIFs, emoji, stickers, avatars, banners and server icons keep moving without hovering. Pauses while Fluxer is in the background, and respects reduced motion.',
	},
	{
		id: 'friendsOnline',
		label: 'Show how many friends are online',
		description: 'Adds a counter above your server list.',
	},
	{
		id: 'serverCount',
		label: 'Show how many servers you are in',
		description: 'Adds a counter above your server list.',
	},
	{
		id: 'callTimer',
		label: 'Call timer',
		description: 'Shows how long you have been in the call, next to the connection status.',
	},
	{
		id: 'usernames',
		label: 'Show usernames next to nicknames',
		description: 'So you always know who is behind a nickname in chat.',
	},
	{
		id: 'nameColors',
		label: 'Color every name',
		description: 'People without a role color get a color of their own in chat.',
	},
	{
		id: 'silentTyping',
		label: 'Type without anyone seeing it',
		description: 'Others no longer see that you are typing. You still see them.',
	},
	{
		id: 'quietReplies',
		label: 'Reply without pinging',
		description: 'Replies start with the ping off. You can still turn it on for each reply.',
	},
	{
		id: 'oneSoundPerDm',
		label: 'One sound per conversation',
		description: 'A direct message only makes a sound when you had read everything before it.',
	},
	{
		id: 'plainFileNames',
		label: 'Hide file names',
		description: 'Files you upload get a random name. Only the name changes, not what is inside the file.',
	},
	{
		id: 'friendAlerts',
		label: 'Tell me when a friend removes me',
		description: 'Shows a message if someone takes you off their friends list while Fluxer is open.',
	},
];

const TextReplacementsEditor = observer(function TextReplacementsEditor() {
	const {replacements} = Extras;
	const [from, setFrom] = useState('');
	const [to, setTo] = useState('');
	const isFull = replacements.length >= MAX_REPLACEMENTS;
	const add = (event: React.FormEvent) => {
		event.preventDefault();
		const [added] = parseTextReplacements([{from, to}]);
		if (!added || isFull) return;
		const others = replacements.filter((other) => other.from.toLowerCase() !== added.from.toLowerCase());
		Extras.setReplacements([...others, added]);
		setFrom('');
		setTo('');
	};
	return (
		<div className={styles.replacements} data-flx="mods.extras.mod-extras-section.replacements">
			<p className={rowStyles.fieldLabel} data-flx="mods.extras.mod-extras-section.replacements-label">
				Text shortcuts
			</p>
			<p className={rowStyles.rowDescription} data-flx="mods.extras.mod-extras-section.replacements-description">
				Words that turn into something else when you send a message. Links and code are left alone.
			</p>
			{replacements.map((replacement) => (
				<div
					key={replacement.from}
					className={styles.replacement}
					data-flx="mods.extras.mod-extras-section.replacement"
				>
					<span data-flx="mods.extras.mod-extras-section.replacement-from">{replacement.from}</span>
					<span data-flx="mods.extras.mod-extras-section.replacement-to">{replacement.to || '(nothing)'}</span>
					<Button
						variant="secondary"
						small
						aria-label={`Remove the shortcut for ${replacement.from}`}
						onClick={() => Extras.setReplacements(replacements.filter((other) => other !== replacement))}
						data-flx="mods.extras.mod-extras-section.button.remove"
					>
						Remove
					</Button>
				</div>
			))}
			<form className={styles.replacement} onSubmit={add} data-flx="mods.extras.mod-extras-section.form.add">
				<Input
					label="When I type"
					placeholder="brb"
					value={from}
					maxLength={MAX_FROM_LENGTH}
					onChange={(event) => setFrom(event.target.value)}
					data-flx="mods.extras.mod-extras-section.input.from"
				/>
				<Input
					label="Send this"
					placeholder="be right back"
					value={to}
					maxLength={MAX_TO_LENGTH}
					onChange={(event) => setTo(event.target.value)}
					data-flx="mods.extras.mod-extras-section.input.to"
				/>
				<Button
					type="submit"
					variant="secondary"
					small
					disabled={from.trim() === '' || isFull}
					data-flx="mods.extras.mod-extras-section.button.add"
				>
					Add
				</Button>
			</form>
		</div>
	);
});

export const ModExtrasSection: React.FC = observer(() => (
	<SettingsSection
		id="mods-extras"
		title="Extras"
		description="Small additions to Fluxer. Turn on the ones you like. They only change your app."
		data-flx="mods.extras.mod-extras-section.settings-section"
	>
		<div className={rowStyles.stack} data-flx="mods.extras.mod-extras-section.stack">
			{EXTRAS.map(({id, label, description}) => (
				<Switch
					key={id}
					label={label}
					description={description}
					value={Extras.isOn(id)}
					onChange={(enabled) => Extras.set(id, enabled)}
					data-flx="mods.extras.mod-extras-section.switch.extra"
				/>
			))}
			<TextReplacementsEditor data-flx="mods.extras.mod-extras-section.text-replacements-editor" />
		</div>
	</SettingsSection>
));
