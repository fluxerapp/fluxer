// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {LimitResolver} from '@app/features/app/utils/LimitResolverAdapter';
import {isLimitToggleEnabled} from '@app/features/app/utils/LimitUtils';
import {hasGlobalExpressionsEnabled} from '@app/features/expressions/utils/ExpressionPermissionUtils';
import Guilds from '@app/features/guild/state/Guilds';
import {GET_PREMIUM_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as PremiumModalCommands from '@app/features/premium/commands/PremiumModalCommands';
import {getPremiumProductName, shouldShowPremiumFeatures} from '@app/features/premium/utils/PremiumUtils';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import type {ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import {CompactComboboxRow} from '@app/features/user/components/modals/tabs/components/CompactComboboxRow';
import styles from '@app/features/user/components/modals/tabs/components/JoinSoundSection.module.css';
import UserGuildSettings from '@app/features/user/state/UserGuildSettings';
import {setJoinSound} from '@app/features/voice/commands/SoundboardCommands';
import SoundboardPlaybackEngine from '@app/features/voice/engine/SoundboardPlaybackEngine';
import SoundboardPrefs from '@app/features/voice/state/SoundboardPrefs';
import SoundboardSounds, {
	SOUNDBOARD_DEFAULT_GUILD_ID,
	type SoundboardSound,
	soundboardSoundGuildKey,
} from '@app/features/voice/state/SoundboardSounds';
import {isSoundboardGuildActive} from '@app/features/voice/state/SoundboardSwitch';
import type {JoinSound} from '@fluxer/schema/src/domains/user/JoinSoundSchemas';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {AtomIcon, SpeakerHighIcon, TrashIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useMemo, useState} from 'react';

const logger = new Logger('JoinSoundSection');

const ALL_SCOPE_VALUE = '__all__';
const NONE_SOUND_VALUE = '__none__';

const PLAY_OTHERS_JOIN_SOUNDS_DESCRIPTOR = msg({
	message: "Play other people's entrance sounds",
	comment:
		'Switch label in the entrance sound settings. Turns custom entrance sounds of other people in your voice channel on or off.',
});
const PLAY_OTHERS_JOIN_SOUNDS_DESCRIPTION_DESCRIPTOR = msg({
	message: 'When this is off, you hear only the regular join sound.',
	comment: 'Description under the switch that turns custom entrance sounds of other people on or off.',
});
const ALL_COMMUNITIES_DESCRIPTOR = msg({
	message: 'All communities',
	comment: 'Entrance sound scope option. The entrance sound used in every community that has no sound of its own.',
});
const APPLIES_TO_DESCRIPTOR = msg({
	message: 'Applies to',
	comment: 'Label for the dropdown that picks where the entrance sound is used: all communities or one community.',
});
const JOIN_SOUND_LABEL_DESCRIPTOR = msg({
	message: 'Sound',
	comment: 'Label for the dropdown that picks the soundboard sound used as the entrance sound.',
});
const NONE_SOUND_DESCRIPTOR = msg({
	message: 'None',
	comment: 'Entrance sound dropdown option for no entrance sound.',
});
const MISSING_SOUND_DESCRIPTOR = msg({
	message: 'Sound not available',
	comment: 'Entrance sound dropdown option shown when the chosen sound was deleted or cannot be used any more.',
});
const DEFAULT_SOUND_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Default sound',
	comment: 'Secondary text in the entrance sound dropdown for a sound every user can pick.',
});
const EARLIER_SOUND_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Your earlier entrance sound',
	comment: 'Secondary text in the entrance sound dropdown for a sound uploaded with the old entrance sound feature.',
});
const ALL_SCOPE_HINT_DESCRIPTOR = msg({
	message: 'Plays when you join a voice channel in a community that has no entrance sound of its own.',
	comment: 'Hint under the entrance sound picker when "All communities" is selected.',
});
const GUILD_SCOPE_HINT_DESCRIPTOR = msg({
	message: 'Plays when you join a voice channel in this community.',
	comment: 'Hint under the entrance sound picker when one community is selected.',
});
const INHERITED_HINT_DESCRIPTOR = msg({
	message: 'This community uses your entrance sound for all communities.',
	comment:
		'Hint under the entrance sound picker when the selected community has no sound of its own and the all communities sound applies.',
});
const PREVIEW_SOUND_DESCRIPTOR = msg({
	message: 'Preview',
	comment: 'Button that plays the entrance sound only for you.',
});
const EARLIER_SOUNDS_DESCRIPTOR = msg({
	message: 'Your earlier entrance sounds',
	comment:
		'Heading of the list of entrance sounds the user uploaded before entrance sounds moved to the soundboard. They can still be used or deleted, but no new ones can be added.',
});
const EARLIER_SOUNDS_HINT_DESCRIPTOR = msg({
	message: 'Only you can use these, and only as your entrance sound.',
	comment: 'Hint under the heading of the earlier entrance sounds list.',
});
const USE_SOUND_DESCRIPTOR = msg({
	message: 'Use',
	comment:
		'Button in the earlier entrance sounds list that makes this sound the entrance sound for the selected scope.',
});
const DELETE_SOUND_DESCRIPTOR = msg({
	message: 'Delete',
	comment: 'Button in the earlier entrance sounds list that deletes this sound for good.',
});
const DELETE_EARLIER_CONFIRM_TITLE_DESCRIPTOR = msg({
	message: 'Delete sound',
	comment: 'Title of the confirm modal for deleting one of the earlier entrance sounds.',
});
const DELETE_EARLIER_CONFIRM_DESCRIPTION_DESCRIPTOR = msg({
	message: "Delete {name}? This can't be undone, and earlier entrance sounds can't be added again.",
	comment:
		'Body of the confirm modal for deleting an earlier entrance sound. {name} is the sound name. New earlier entrance sounds can no longer be uploaded.',
});
const JOIN_SOUND_SAVED_DESCRIPTOR = msg({
	message: 'Entrance sound saved',
	comment: 'Toast after the entrance sound was changed.',
});
const JOIN_SOUND_SAVE_FAILED_DESCRIPTOR = msg({
	message: "Couldn't save your entrance sound.",
	comment: 'Error toast when changing the entrance sound fails.',
});
const EARLIER_SOUND_DELETED_DESCRIPTOR = msg({
	message: 'Sound deleted',
	comment: 'Toast after an earlier entrance sound was deleted.',
});
const EARLIER_SOUND_DELETE_FAILED_DESCRIPTOR = msg({
	message: "Couldn't delete that sound.",
	comment: 'Error toast when deleting an earlier entrance sound fails.',
});
const CUSTOM_JOIN_SOUNDS_PREMIUM_DESCRIPTOR = msg({
	message: 'Entrance sounds with {premiumProductName}',
	comment:
		'Title of the card that explains entrance sounds need the premium plan. {premiumProductName} is the plan name.',
});

interface SoundOption extends ComboboxOption<string> {
	value: string;
	label: string;
	description: string;
}

function soundValue(guildId: string, soundId: string): string {
	return `${guildId}:${soundId}`;
}

function joinSoundValue(joinSound: JoinSound | null): string {
	return joinSound === null ? NONE_SOUND_VALUE : soundValue(joinSound.guild_id, joinSound.sound_id);
}

function parseSoundValue(value: string): JoinSound | null {
	if (value === NONE_SOUND_VALUE) return null;
	const separator = value.indexOf(':');
	if (separator <= 0) return null;
	return {guild_id: value.slice(0, separator), sound_id: value.slice(separator + 1)};
}

function hasEntranceSoundsPerk(): boolean {
	return isLimitToggleEnabled(
		{feature_voice_entrance_sounds: LimitResolver.resolve({key: 'feature_voice_entrance_sounds', fallback: 0})},
		'feature_voice_entrance_sounds',
	);
}

const EntranceSoundPicker = observer(function EntranceSoundPicker() {
	const {i18n} = useLingui();
	const [scopeValue, setScopeValue] = useState(ALL_SCOPE_VALUE);
	const [saving, setSaving] = useState(false);
	const hasGlobalExpressions = hasGlobalExpressionsEnabled();
	const guilds = Guilds.getGuilds()
		.filter((guild) => !guild.visiting && isSoundboardGuildActive(guild.id))
		.sort((a, b) => a.name.localeCompare(b.name));
	const scopeGuildId = scopeValue === ALL_SCOPE_VALUE ? null : scopeValue;
	const allGuildIds = guilds.map((guild) => guild.id);
	let candidates: Array<string> = hasGlobalExpressions ? allGuildIds : [];
	if (scopeGuildId !== null) {
		candidates = hasGlobalExpressions
			? [scopeGuildId, ...allGuildIds.filter((id) => id !== scopeGuildId)]
			: [scopeGuildId];
	}
	const candidateGuildKey = candidates.join(',');
	const candidateGuildIds = useMemo(() => (candidateGuildKey ? candidateGuildKey.split(',') : []), [candidateGuildKey]);
	useEffect(() => {
		void SoundboardSounds.loadDefaultSounds();
		void SoundboardSounds.loadLegacySounds();
	}, []);
	useEffect(() => {
		SoundboardSounds.requestGuildSounds(candidateGuildIds);
	}, [candidateGuildIds]);
	const ownJoinSound = UserGuildSettings.getJoinSound(scopeGuildId);
	const inherited = scopeGuildId !== null && ownJoinSound === null && UserGuildSettings.getJoinSound(null) !== null;
	const scopeOptions: Array<ComboboxOption<string>> = [
		{value: ALL_SCOPE_VALUE, label: i18n._(ALL_COMMUNITIES_DESCRIPTOR)},
		...guilds.map((guild) => ({value: guild.id, label: guild.name})),
	];
	const soundOptions: Array<SoundOption> = [
		{value: NONE_SOUND_VALUE, label: i18n._(NONE_SOUND_DESCRIPTOR), description: ''},
	];
	const soundsByValue = new Map<string, SoundboardSound>();
	const addSound = (sound: SoundboardSound, description: string) => {
		const value = soundValue(soundboardSoundGuildKey(sound), sound.soundId);
		if (soundsByValue.has(value)) return;
		soundsByValue.set(value, sound);
		soundOptions.push({value, label: sound.name, description});
	};
	for (const sound of SoundboardSounds.defaultSounds) addSound(sound, i18n._(DEFAULT_SOUND_DESCRIPTION_DESCRIPTOR));
	for (const guildId of candidateGuildIds) {
		const guildName = Guilds.getGuild(guildId)?.name ?? '';
		for (const sound of SoundboardSounds.getGuildSounds(guildId)) {
			if (sound.available) addSound(sound, guildName);
		}
	}
	for (const sound of SoundboardSounds.legacySounds) addSound(sound, i18n._(EARLIER_SOUND_DESCRIPTION_DESCRIPTOR));
	const currentValue = joinSoundValue(ownJoinSound);
	if (currentValue !== NONE_SOUND_VALUE && !soundsByValue.has(currentValue)) {
		soundOptions.push({value: currentValue, label: i18n._(MISSING_SOUND_DESCRIPTOR), description: ''});
	}
	const currentSound = soundsByValue.get(currentValue) ?? null;
	let scopeHint = scopeGuildId === null ? ALL_SCOPE_HINT_DESCRIPTOR : GUILD_SCOPE_HINT_DESCRIPTOR;
	if (inherited) scopeHint = INHERITED_HINT_DESCRIPTOR;
	const applyJoinSound = useCallback(
		async (joinSound: JoinSound | null) => {
			setSaving(true);
			try {
				await setJoinSound(scopeGuildId, joinSound);
				ToastCommands.createToast({type: 'success', children: i18n._(JOIN_SOUND_SAVED_DESCRIPTOR)});
			} catch (error) {
				logger.warn('Failed to save the entrance sound', {error});
				ToastCommands.createToast({type: 'error', children: i18n._(JOIN_SOUND_SAVE_FAILED_DESCRIPTOR)});
			} finally {
				setSaving(false);
			}
		},
		[scopeGuildId, i18n],
	);
	const deleteLegacySound = useCallback(
		async (sound: SoundboardSound) => {
			try {
				await SoundboardSounds.deleteLegacySound(sound.soundId);
				for (const guildId of [null, ...guilds.map((guild) => guild.id)]) {
					const joinSound = UserGuildSettings.getJoinSound(guildId);
					if (joinSound?.sound_id === sound.soundId && joinSound.guild_id === SOUNDBOARD_DEFAULT_GUILD_ID) {
						UserGuildSettings.updateGuildSettings(guildId, {join_sound: null});
					}
				}
				ToastCommands.createToast({type: 'success', children: i18n._(EARLIER_SOUND_DELETED_DESCRIPTOR)});
			} catch (error) {
				logger.warn('Failed to delete an earlier entrance sound', {error});
				ToastCommands.createToast({type: 'error', children: i18n._(EARLIER_SOUND_DELETE_FAILED_DESCRIPTOR)});
			}
		},
		[guilds, i18n],
	);
	const confirmDeleteLegacySound = useCallback(
		(sound: SoundboardSound) => {
			ModalCommands.push(
				ModalCommands.modal(() => (
					<ConfirmModal
						title={i18n._(DELETE_EARLIER_CONFIRM_TITLE_DESCRIPTOR)}
						description={i18n._(DELETE_EARLIER_CONFIRM_DESCRIPTION_DESCRIPTOR, {name: sound.name})}
						primaryText={i18n._(DELETE_SOUND_DESCRIPTOR)}
						primaryVariant="danger"
						onPrimary={() => deleteLegacySound(sound)}
						data-flx="user.entrance-sound-section.earlier-delete-confirm-modal"
					/>
				)),
			);
		},
		[deleteLegacySound, i18n],
	);
	const previewLabel = i18n._(PREVIEW_SOUND_DESCRIPTOR);
	return (
		<div className={styles.content} data-flx="user.entrance-sound-section.content">
			<div className={styles.controlPanel} data-flx="user.entrance-sound-section.control-panel">
				<CompactComboboxRow<string>
					label={i18n._(APPLIES_TO_DESCRIPTOR)}
					value={scopeValue}
					options={scopeOptions}
					onChange={setScopeValue}
					isSearchable={scopeOptions.length > 8}
					controlWidth="large"
					menuMinWidth={220}
					dataFlx="user.entrance-sound-section.select--scope"
					data-flx="user.entrance-sound-section.compact-combobox-row.scope"
				/>
				<CompactComboboxRow<string, SoundOption>
					label={i18n._(JOIN_SOUND_LABEL_DESCRIPTOR)}
					value={currentValue}
					options={soundOptions}
					onChange={(value) => void applyJoinSound(parseSoundValue(value))}
					disabled={saving}
					isSearchable={soundOptions.length > 8}
					controlWidth="large"
					menuMinWidth={220}
					dataFlx="user.entrance-sound-section.select--sound"
					data-flx="user.entrance-sound-section.compact-combobox-row.sound"
				/>
			</div>
			<p className={styles.scopeHint} data-flx="user.entrance-sound-section.scope-hint">
				{i18n._(scopeHint)}
			</p>
			{currentSound ? (
				<div className={styles.actions} data-flx="user.entrance-sound-section.actions">
					<Button
						variant="secondary"
						small
						onClick={() => void SoundboardPlaybackEngine.previewSound(currentSound.soundId, currentSound.volume)}
						data-flx="user.entrance-sound-section.button.preview"
					>
						{previewLabel}
					</Button>
				</div>
			) : null}
			{SoundboardSounds.legacySounds.length > 0 ? (
				<>
					<h4 className={styles.sectionHeading} data-flx="user.entrance-sound-section.earlier-heading">
						{i18n._(EARLIER_SOUNDS_DESCRIPTOR)}
					</h4>
					<p className={styles.scopeHint} data-flx="user.entrance-sound-section.earlier-hint">
						{i18n._(EARLIER_SOUNDS_HINT_DESCRIPTOR)}
					</p>
					<div className={styles.libraryList} data-flx="user.entrance-sound-section.earlier-list">
						{SoundboardSounds.legacySounds.map((sound) => {
							const value = soundValue(SOUNDBOARD_DEFAULT_GUILD_ID, sound.soundId);
							return (
								<div
									key={sound.soundId}
									className={styles.soundCard}
									data-flx="user.entrance-sound-section.earlier-row"
								>
									<div className={styles.soundCardContent} data-flx="user.entrance-sound-section.earlier-row-content">
										<div className={styles.soundCardMain} data-flx="user.entrance-sound-section.earlier-row-main">
											<Tooltip text={previewLabel} data-flx="user.entrance-sound-section.earlier-preview-tooltip">
												<button
													type="button"
													onClick={() => void SoundboardPlaybackEngine.previewSound(sound.soundId, sound.volume)}
													className={styles.previewButton}
													aria-label={`${previewLabel}: ${sound.name}`}
													data-flx="user.entrance-sound-section.earlier-preview"
												>
													<SpeakerHighIcon
														size={remFromPx(18)}
														weight="fill"
														className={styles.previewIcon}
														data-flx="user.entrance-sound-section.earlier-preview-icon"
													/>
												</button>
											</Tooltip>
											<div className={styles.soundInfo} data-flx="user.entrance-sound-section.earlier-info">
												<span className={styles.soundFileName} data-flx="user.entrance-sound-section.earlier-name">
													{sound.name}
												</span>
											</div>
										</div>
										<div className={styles.rowActions} data-flx="user.entrance-sound-section.earlier-actions">
											<Button
												variant="secondary"
												small
												disabled={saving || currentValue === value}
												onClick={() =>
													void applyJoinSound({sound_id: sound.soundId, guild_id: SOUNDBOARD_DEFAULT_GUILD_ID})
												}
												data-flx="user.entrance-sound-section.button.use-earlier"
											>
												{i18n._(USE_SOUND_DESCRIPTOR)}
											</Button>
											<Tooltip
												text={i18n._(DELETE_SOUND_DESCRIPTOR)}
												data-flx="user.entrance-sound-section.earlier-delete-tooltip"
											>
												<button
													type="button"
													onClick={() => confirmDeleteLegacySound(sound)}
													className={styles.deleteButton}
													aria-label={`${i18n._(DELETE_SOUND_DESCRIPTOR)}: ${sound.name}`}
													data-flx="user.entrance-sound-section.earlier-delete"
												>
													<TrashIcon
														size={remFromPx(16)}
														className={styles.deleteIcon}
														data-flx="user.entrance-sound-section.delete-icon"
													/>
												</button>
											</Tooltip>
										</div>
									</div>
								</div>
							);
						})}
					</div>
				</>
			) : null}
		</div>
	);
});

export const JoinSoundSection = observer(function JoinSoundSection() {
	const {i18n} = useLingui();
	let content: React.ReactNode;
	if (hasEntranceSoundsPerk()) {
		content = <EntranceSoundPicker data-flx="user.entrance-sound-section.picker" />;
	} else if (shouldShowPremiumFeatures()) {
		content = (
			<div className={styles.premiumCard} data-flx="user.entrance-sound-section.premium-card">
				<div className={styles.premiumCardHeader} data-flx="user.entrance-sound-section.premium-card-header">
					<AtomIcon
						weight="fill"
						size={remFromPx(18)}
						className={styles.premiumCardIcon}
						data-flx="user.entrance-sound-section.premium-card-icon"
					/>
					<span className={styles.premiumCardTitle} data-flx="user.entrance-sound-section.premium-card-title">
						{i18n._(CUSTOM_JOIN_SOUNDS_PREMIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
					</span>
				</div>
				<p className={styles.premiumCardDescription} data-flx="user.entrance-sound-section.premium-card-description">
					<Trans>Pick a soundboard sound that plays for everyone when you join a voice channel.</Trans>
				</p>
				<Button
					variant="secondary"
					small={true}
					onClick={() => PremiumModalCommands.open()}
					data-flx="user.entrance-sound-section.button.open"
				>
					{i18n._(GET_PREMIUM_DESCRIPTOR, {premiumProductName: getPremiumProductName()})}
				</Button>
			</div>
		);
	} else {
		content = (
			<p className={styles.premiumCardDescription} data-flx="user.entrance-sound-section.premium-card-description--2">
				<Trans>Entrance sounds are not enabled on this instance.</Trans>
			</p>
		);
	}
	return (
		<div className={styles.root} data-flx="user.entrance-sound-section.div">
			<Switch
				label={i18n._(PLAY_OTHERS_JOIN_SOUNDS_DESCRIPTOR)}
				description={i18n._(PLAY_OTHERS_JOIN_SOUNDS_DESCRIPTION_DESCRIPTOR)}
				value={SoundboardPrefs.playOthersEntranceSounds}
				onChange={SoundboardPrefs.setPlayOthersEntranceSounds}
				ariaLabel={i18n._(PLAY_OTHERS_JOIN_SOUNDS_DESCRIPTOR)}
				data-flx="user.entrance-sound-section.switch.play-others-entrance-sounds"
			/>
			{content}
		</div>
	);
});
