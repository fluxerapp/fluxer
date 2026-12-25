// SPDX-License-Identifier: AGPL-3.0-or-later

import {GenericErrorModal} from '@app/features/app/components/alerts/GenericErrorModal';
import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildSoundboardTab.module.css';
import {openSoundboardSoundEditModal} from '@app/features/guild/components/modals/guild_tabs/SoundboardSoundEditModal';
import {UploadSlotInfo} from '@app/features/guild/components/UploadSlotInfo';
import Guilds from '@app/features/guild/state/Guilds';
import {openFilePicker} from '@app/features/messaging/utils/FilePickerUtils';
import Permission from '@app/features/permissions/state/Permission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Spinner} from '@app/features/ui/components/Spinner';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import Users from '@app/features/user/state/Users';
import * as AvatarUtils from '@app/features/user/utils/AvatarUtils';
import {
	deleteGuildSound,
	type GuildSoundboardSoundWithUser,
	listGuildSounds,
} from '@app/features/voice/commands/SoundboardCommands';
import {openSoundboardSoundTrimmerModal} from '@app/features/voice/components/SoundboardSoundTrimmerModal';
import SoundboardPlaybackEngine from '@app/features/voice/engine/SoundboardPlaybackEngine';
import SoundboardSounds from '@app/features/voice/state/SoundboardSounds';
import * as FormUtils from '@app/lib/forms';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {MAX_GUILD_SOUNDBOARD_SOUNDS} from '@fluxer/constants/src/LimitConstants';
import {SOUNDBOARD_SOUND_NAME_MAX_LENGTH} from '@fluxer/constants/src/SoundboardConstants';
import {msg} from '@lingui/core/macro';
import {Trans, useLingui} from '@lingui/react/macro';
import {PencilSimpleIcon, SpeakerHighIcon, TrashIcon} from '@phosphor-icons/react';
import {reaction} from 'mobx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useCallback, useEffect, useState} from 'react';

const logger = new Logger('GuildSoundboardTab');

const AUDIO_FILE_ACCEPT = 'audio/*,.mp3,.ogg,.opus,.wav,.m4a,.flac';

const SOUNDBOARD_SLOTS_DESCRIPTOR = msg({
	message: 'Soundboard sounds',
	comment: 'Heading of the slot counter in the community soundboard settings.',
});
const UPLOAD_REQUIREMENTS_DESCRIPTOR = msg({
	message:
		'Sounds can be up to 5.2 seconds long. Longer files can be trimmed before upload, and every sound is saved as a small Ogg file.',
	comment: 'Description of the upload limits in the community soundboard settings.',
});
const NO_SLOTS_TITLE_DESCRIPTOR = msg({
	message: 'No sound slots available',
	comment: 'Title of the error modal when the community has no free soundboard slots.',
});
const NO_SLOTS_DESCRIPTION_DESCRIPTOR = msg({
	message: "You can't add more sounds. Delete a sound to make room.",
	comment: 'Body of the error modal when the community has no free soundboard slots. Do not suggest upgrades.',
});
const LOAD_FAILED_DESCRIPTOR = msg({
	message: "Couldn't load the sounds. Try again later.",
	comment: 'Error text in the community soundboard settings when the sound list fails to load.',
});
const EMPTY_DESCRIPTOR = msg({
	message: 'This community has no sounds yet.',
	comment: 'Empty state of the community soundboard settings.',
});
const UPLOADED_BY_DESCRIPTOR = msg({
	message: 'Added by {username}',
	comment: 'Secondary text under a soundboard sound name showing the person who uploaded it.',
});
const PREVIEW_DESCRIPTOR = msg({
	message: 'Preview',
	comment: 'Button in the community soundboard settings that plays a sound only for you.',
});
const EDIT_DESCRIPTOR = msg({
	message: 'Edit',
	comment: 'Button in the community soundboard settings that edits a sound.',
});
const DELETE_DESCRIPTOR = msg({
	message: 'Delete',
	comment: 'Button in the community soundboard settings that deletes a sound.',
});
const DELETE_CONFIRM_TITLE_DESCRIPTOR = msg({
	message: 'Delete sound',
	comment: 'Title of the confirm modal for deleting a community soundboard sound.',
});
const DELETE_CONFIRM_DESCRIPTION_DESCRIPTOR = msg({
	message: 'Delete {name}? It will stop playing for everyone and anyone using it as an entrance sound loses it.',
	comment: 'Body of the confirm modal for deleting a community soundboard sound. {name} is the sound name.',
});
const DELETE_FAILED_DESCRIPTOR = msg({
	message: "Couldn't delete the sound. {detail}",
	comment: 'Error toast when deleting a community soundboard sound fails. {detail} is the reason from the server.',
});
const UNAVAILABLE_DESCRIPTOR = msg({
	message: 'Not available with the current number of slots',
	comment: 'Secondary text for a soundboard sound past the slot limit of the community, so it cannot be played.',
});

function suggestedSoundName(file: File): string {
	const base = file.name.replace(/\.[^.]+$/, '').trim();
	return base.slice(0, SOUNDBOARD_SOUND_NAME_MAX_LENGTH);
}

const GuildSoundboardTab: React.FC<{guildId: string}> = observer(function GuildSoundboardTab({guildId}) {
	const {i18n} = useLingui();
	const [sounds, setSounds] = useState<ReadonlyArray<GuildSoundboardSoundWithUser>>([]);
	const [status, setStatus] = useState<'pending' | 'success' | 'error'>('pending');
	const guild = Guilds.getGuild(guildId);
	const canCreate = Permission.can(Permissions.CREATE_EXPRESSIONS, {guildId});
	const canManage = Permission.can(Permissions.MANAGE_EXPRESSIONS, {guildId});
	const currentUserId = Users.currentUserId;
	const maxSounds = guild?.maxSoundboardSounds ?? MAX_GUILD_SOUNDBOARD_SOUNDS;
	const refresh = useCallback(async () => {
		try {
			const next = await listGuildSounds(guildId);
			setSounds(next);
			setStatus('success');
		} catch (error) {
			logger.warn('Failed to list soundboard sounds', {guildId, error});
			setStatus('error');
		}
	}, [guildId]);
	useEffect(() => {
		void refresh();
		return reaction(
			() => SoundboardSounds.getGuildSounds(guildId),
			() => void refresh(),
		);
	}, [guildId, refresh]);
	const handleUpload = async () => {
		if (sounds.length >= maxSounds) {
			ModalCommands.push(
				modal(() => (
					<GenericErrorModal
						title={i18n._(NO_SLOTS_TITLE_DESCRIPTOR)}
						message={i18n._(NO_SLOTS_DESCRIPTION_DESCRIPTOR)}
						data-flx="guild.guild-tabs.guild-soundboard-tab.no-slots-modal"
					/>
				)),
			);
			return;
		}
		const [file] = await openFilePicker({accept: AUDIO_FILE_ACCEPT});
		if (!file) return;
		openSoundboardSoundTrimmerModal({
			sourceFile: file,
			onConfirm: ({blob}) => {
				openSoundboardSoundEditModal({
					guildId,
					target: {kind: 'create', blob, suggestedName: suggestedSoundName(file)},
					onSaved: () => void refresh(),
				});
			},
		});
	};
	const canModify = (sound: GuildSoundboardSoundWithUser) =>
		canManage || (canCreate && sound.userId !== null && sound.userId === currentUserId);
	const confirmDelete = (sound: GuildSoundboardSoundWithUser) => {
		ModalCommands.push(
			modal(() => (
				<ConfirmModal
					title={i18n._(DELETE_CONFIRM_TITLE_DESCRIPTOR)}
					description={i18n._(DELETE_CONFIRM_DESCRIPTION_DESCRIPTOR, {name: sound.name})}
					primaryText={i18n._(DELETE_DESCRIPTOR)}
					primaryVariant="danger"
					onPrimary={async () => {
						try {
							await deleteGuildSound(guildId, sound.soundId);
							await refresh();
						} catch (error) {
							ToastCommands.createToast({
								type: 'error',
								children: i18n._(DELETE_FAILED_DESCRIPTOR, {detail: FormUtils.extractErrorMessage(i18n, error)}),
							});
						}
					}}
					data-flx="guild.guild-tabs.guild-soundboard-tab.delete-confirm-modal"
				/>
			)),
		);
	};
	return (
		<div className={styles.root} data-flx="guild.guild-tabs.guild-soundboard-tab.root">
			{canCreate && (
				<UploadSlotInfo
					title={i18n._(SOUNDBOARD_SLOTS_DESCRIPTOR)}
					currentCount={sounds.length}
					maxCount={maxSounds}
					uploadButtonText={<Trans>Upload sound</Trans>}
					onUploadClick={() => void handleUpload()}
					description={i18n._(UPLOAD_REQUIREMENTS_DESCRIPTOR)}
					data-flx="guild.guild-tabs.guild-soundboard-tab.upload-slot-info"
				/>
			)}
			{status === 'pending' && (
				<div className={styles.spinner} data-flx="guild.guild-tabs.guild-soundboard-tab.spinner">
					<Spinner data-flx="guild.guild-tabs.guild-soundboard-tab.spinner-icon" />
				</div>
			)}
			{status === 'error' && (
				<p className={styles.hint} data-flx="guild.guild-tabs.guild-soundboard-tab.error">
					{i18n._(LOAD_FAILED_DESCRIPTOR)}
				</p>
			)}
			{status === 'success' && sounds.length === 0 && (
				<p className={styles.hint} data-flx="guild.guild-tabs.guild-soundboard-tab.empty">
					{i18n._(EMPTY_DESCRIPTOR)}
				</p>
			)}
			{status === 'success' && sounds.length > 0 && (
				<ul className={styles.list} data-flx="guild.guild-tabs.guild-soundboard-tab.list">
					{sounds.map((sound) => {
						const creatorName = sound.creator?.username ?? null;
						return (
							<li key={sound.soundId} className={styles.row} data-flx="guild.guild-tabs.guild-soundboard-tab.row">
								<Tooltip
									text={i18n._(PREVIEW_DESCRIPTOR)}
									data-flx="guild.guild-tabs.guild-soundboard-tab.preview-tooltip"
								>
									<button
										type="button"
										className={styles.iconButton}
										aria-label={`${i18n._(PREVIEW_DESCRIPTOR)}: ${sound.name}`}
										onClick={() => void SoundboardPlaybackEngine.previewSound(sound.soundId, sound.volume)}
										data-flx="guild.guild-tabs.guild-soundboard-tab.preview-button"
									>
										<SpeakerHighIcon
											size={remFromPx(18)}
											weight="fill"
											data-flx="guild.guild-tabs.guild-soundboard-tab.preview-icon"
										/>
									</button>
								</Tooltip>
								<span
									className={styles.emoji}
									aria-hidden="true"
									data-flx="guild.guild-tabs.guild-soundboard-tab.emoji"
								>
									{sound.emojiId ? (
										<img
											src={AvatarUtils.getEmojiURL({id: sound.emojiId, animated: false})}
											alt=""
											className={styles.emojiImage}
											data-flx="guild.guild-tabs.guild-soundboard-tab.emoji-image"
										/>
									) : (
										sound.emojiName
									)}
								</span>
								<div className={styles.info} data-flx="guild.guild-tabs.guild-soundboard-tab.info">
									<span className={styles.name} data-flx="guild.guild-tabs.guild-soundboard-tab.name">
										{sound.name}
									</span>
									{!sound.available && (
										<span className={styles.meta} data-flx="guild.guild-tabs.guild-soundboard-tab.unavailable">
											{i18n._(UNAVAILABLE_DESCRIPTOR)}
										</span>
									)}
									{sound.available && creatorName && (
										<span className={styles.meta} data-flx="guild.guild-tabs.guild-soundboard-tab.creator">
											{i18n._(UPLOADED_BY_DESCRIPTOR, {username: creatorName})}
										</span>
									)}
								</div>
								{canModify(sound) && (
									<div className={styles.rowActions} data-flx="guild.guild-tabs.guild-soundboard-tab.row-actions">
										<Tooltip
											text={i18n._(EDIT_DESCRIPTOR)}
											data-flx="guild.guild-tabs.guild-soundboard-tab.edit-tooltip"
										>
											<button
												type="button"
												className={styles.iconButton}
												aria-label={`${i18n._(EDIT_DESCRIPTOR)}: ${sound.name}`}
												onClick={() =>
													openSoundboardSoundEditModal({
														guildId,
														target: {kind: 'edit', sound},
														onSaved: () => void refresh(),
													})
												}
												data-flx="guild.guild-tabs.guild-soundboard-tab.edit-button"
											>
												<PencilSimpleIcon
													size={remFromPx(18)}
													data-flx="guild.guild-tabs.guild-soundboard-tab.edit-icon"
												/>
											</button>
										</Tooltip>
										<Tooltip
											text={i18n._(DELETE_DESCRIPTOR)}
											data-flx="guild.guild-tabs.guild-soundboard-tab.delete-tooltip"
										>
											<button
												type="button"
												className={styles.iconButton}
												aria-label={`${i18n._(DELETE_DESCRIPTOR)}: ${sound.name}`}
												onClick={() => confirmDelete(sound)}
												data-flx="guild.guild-tabs.guild-soundboard-tab.delete-button"
											>
												<TrashIcon size={remFromPx(18)} data-flx="guild.guild-tabs.guild-soundboard-tab.delete-icon" />
											</button>
										</Tooltip>
									</div>
								)}
							</li>
						);
					})}
				</ul>
			)}
		</div>
	);
});

export default GuildSoundboardTab;
