// SPDX-License-Identifier: AGPL-3.0-or-later

import * as Modal from '@app/features/app/components/dialogs/Modal';
import {EmojiPickerPopout} from '@app/features/emoji/components/popouts/EmojiPickerPopout';
import {ForumEmoji, forumEmojiFromPicker} from '@app/features/forum/components/ForumTagPill';
import type {ForumEmojiRef} from '@app/features/forum/utils/ForumChannelUtils';
import styles from '@app/features/guild/components/modals/guild_tabs/GuildSoundboardTab.module.css';
import {CANCEL_DESCRIPTOR, SAVE_DESCRIPTOR} from '@app/features/i18n/utils/CommonMessageDescriptors';
import {readBlobAsDataUrl} from '@app/features/platform/utils/BlobDataUrl';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Input} from '@app/features/ui/components/form/FormInput';
import {Slider} from '@app/features/ui/components/Slider';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {Popout} from '@app/features/ui/popover/PopoverPopout';
import {formatRoundedPercentage} from '@app/features/ui/utils/PercentageFormatting';
import {getFormattingLocale} from '@app/features/user/utils/LocaleUtils';
import {createGuildSound, updateGuildSound} from '@app/features/voice/commands/SoundboardCommands';
import SoundboardPlaybackEngine from '@app/features/voice/engine/SoundboardPlaybackEngine';
import type {SoundboardSound} from '@app/features/voice/state/SoundboardSounds';
import * as FormUtils from '@app/lib/forms';
import {
	SOUNDBOARD_SOUND_NAME_MAX_LENGTH,
	SOUNDBOARD_SOUND_NAME_MIN_LENGTH,
} from '@fluxer/constants/src/SoundboardConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {SmileyIcon} from '@phosphor-icons/react';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';

const ADD_SOUND_TITLE_DESCRIPTOR = msg({
	message: 'Add sound',
	comment: 'Title of the modal that uploads a new soundboard sound for a community and sets its name.',
});
const EDIT_SOUND_TITLE_DESCRIPTOR = msg({
	message: 'Edit sound',
	comment: 'Title of the modal that edits an existing soundboard sound of a community.',
});
const SOUND_NAME_DESCRIPTOR = msg({
	message: 'Name',
	comment: 'Label of the soundboard sound name field.',
});
const SOUND_EMOJI_DESCRIPTOR = msg({
	message: 'Emoji',
	comment: 'Label of the soundboard sound emoji picker.',
});
const PICK_EMOJI_DESCRIPTOR = msg({
	message: 'Pick an emoji',
	comment: 'Accessible label of the button that opens the emoji picker for a soundboard sound.',
});
const REMOVE_EMOJI_DESCRIPTOR = msg({
	message: 'Remove',
	comment: 'Button that clears the emoji of a soundboard sound.',
});
const SOUND_VOLUME_DESCRIPTOR = msg({
	message: 'Volume',
	comment: 'Label of the slider that sets how loud a soundboard sound plays for everyone.',
});
const PREVIEW_DESCRIPTOR = msg({
	message: 'Preview',
	comment: 'Button that plays the soundboard sound only for you.',
});
const UPLOAD_DESCRIPTOR = msg({
	message: 'Upload',
	comment: 'Primary button that uploads a new soundboard sound.',
});
const SAVE_FAILED_DESCRIPTOR = msg({
	message: "Couldn't save the sound. {detail}",
	comment: 'Error toast when creating or editing a soundboard sound fails. {detail} is the reason from the server.',
});

type SoundboardSoundEditTarget =
	| {kind: 'create'; blob: Blob; suggestedName: string}
	| {kind: 'edit'; sound: SoundboardSound};

interface SoundboardSoundEditModalProps {
	guildId: string;
	target: SoundboardSoundEditTarget;
	onSaved: () => void;
}

const SoundboardSoundEditModal = observer(function SoundboardSoundEditModal({
	guildId,
	target,
	onSaved,
}: SoundboardSoundEditModalProps) {
	const {i18n} = useLingui();
	const existing = target.kind === 'edit' ? target.sound : null;
	const [name, setName] = useState(existing?.name ?? (target.kind === 'create' ? target.suggestedName : ''));
	const [emoji, setEmoji] = useState<ForumEmojiRef>({
		emoji_id: existing?.emojiId ?? null,
		emoji_name: existing?.emojiName ?? null,
	});
	const [volumePercent, setVolumePercent] = useState(Math.round((existing?.volume ?? 1) * 100));
	const [saving, setSaving] = useState(false);
	const trimmedName = name.trim();
	const nameValid =
		trimmedName.length >= SOUNDBOARD_SOUND_NAME_MIN_LENGTH && trimmedName.length <= SOUNDBOARD_SOUND_NAME_MAX_LENGTH;
	const hasEmoji = emoji.emoji_id != null || emoji.emoji_name != null;
	const volume = volumePercent / 100;
	const handlePreview = () => {
		if (target.kind === 'create') void SoundboardPlaybackEngine.previewBlob(target.blob, volume);
		else void SoundboardPlaybackEngine.previewSound(target.sound.soundId, volume);
	};
	const handleSave = async () => {
		setSaving(true);
		try {
			const fields = {name: trimmedName, volume, emoji_id: emoji.emoji_id, emoji_name: emoji.emoji_name};
			if (target.kind === 'create') {
				await createGuildSound(guildId, {...fields, sound: await readBlobAsDataUrl(target.blob)});
			} else {
				await updateGuildSound(guildId, target.sound.soundId, fields);
			}
			onSaved();
			ModalCommands.pop();
		} catch (error) {
			ToastCommands.createToast({
				type: 'error',
				children: i18n._(SAVE_FAILED_DESCRIPTOR, {detail: FormUtils.extractErrorMessage(i18n, error)}),
			});
		} finally {
			setSaving(false);
		}
	};
	return (
		<Modal.Root size="small" centered data-flx="guild.soundboard-sound-edit-modal.modal-root">
			<Modal.Header
				title={i18n._(target.kind === 'create' ? ADD_SOUND_TITLE_DESCRIPTOR : EDIT_SOUND_TITLE_DESCRIPTOR)}
				data-flx="guild.soundboard-sound-edit-modal.modal-header"
			/>
			<Modal.Content data-flx="guild.soundboard-sound-edit-modal.modal-content">
				<div className={styles.editForm} data-flx="guild.soundboard-sound-edit-modal.form">
					<Input
						value={name}
						onChange={(event) => setName(event.target.value)}
						label={i18n._(SOUND_NAME_DESCRIPTOR)}
						minLength={SOUNDBOARD_SOUND_NAME_MIN_LENGTH}
						maxLength={SOUNDBOARD_SOUND_NAME_MAX_LENGTH}
						autoFocus
						autoComplete="off"
						data-flx="guild.soundboard-sound-edit-modal.input.name"
					/>
					<span className={styles.fieldLabel} data-flx="guild.soundboard-sound-edit-modal.emoji-label">
						{i18n._(SOUND_EMOJI_DESCRIPTOR)}
					</span>
					<div className={styles.fieldRow} data-flx="guild.soundboard-sound-edit-modal.emoji-row">
						<Popout
							position="right-start"
							render={({onClose}) => (
								<EmojiPickerPopout
									channelId={null}
									roleIconGuildId={guildId}
									handleSelect={(picked) => setEmoji(forumEmojiFromPicker(picked))}
									onClose={onClose}
									data-flx="guild.soundboard-sound-edit-modal.emoji-picker-popout"
								/>
							)}
							data-flx="guild.soundboard-sound-edit-modal.popout"
						>
							<FocusRing offset={-2} data-flx="guild.soundboard-sound-edit-modal.focus-ring">
								<button
									type="button"
									className={styles.emojiPickerButton}
									aria-label={i18n._(PICK_EMOJI_DESCRIPTOR)}
									data-flx="guild.soundboard-sound-edit-modal.emoji-picker-button"
								>
									{hasEmoji ? (
										<ForumEmoji emoji={emoji} data-flx="guild.soundboard-sound-edit-modal.emoji" />
									) : (
										<SmileyIcon size={remFromPx(20)} data-flx="guild.soundboard-sound-edit-modal.smiley-icon" />
									)}
								</button>
							</FocusRing>
						</Popout>
						{hasEmoji && (
							<Button
								small
								variant="secondary"
								onClick={() => setEmoji({emoji_id: null, emoji_name: null})}
								data-flx="guild.soundboard-sound-edit-modal.button.remove-emoji"
							>
								{i18n._(REMOVE_EMOJI_DESCRIPTOR)}
							</Button>
						)}
					</div>
					<span className={styles.fieldLabel} data-flx="guild.soundboard-sound-edit-modal.volume-label">
						{i18n._(SOUND_VOLUME_DESCRIPTOR)}
					</span>
					<Slider
						value={volumePercent}
						defaultValue={volumePercent}
						factoryDefaultValue={100}
						minValue={0}
						maxValue={100}
						step={1}
						onValueRender={(value) => formatRoundedPercentage(getFormattingLocale(), value)}
						onValueChange={setVolumePercent}
						data-flx="guild.soundboard-sound-edit-modal.slider.volume"
					/>
					<div className={styles.fieldRow} data-flx="guild.soundboard-sound-edit-modal.preview-row">
						<Button
							small
							variant="secondary"
							onClick={handlePreview}
							data-flx="guild.soundboard-sound-edit-modal.button.preview"
						>
							{i18n._(PREVIEW_DESCRIPTOR)}
						</Button>
					</div>
				</div>
			</Modal.Content>
			<Modal.Footer data-flx="guild.soundboard-sound-edit-modal.modal-footer">
				<Button
					onClick={ModalCommands.pop}
					variant="secondary"
					data-flx="guild.soundboard-sound-edit-modal.button.cancel"
				>
					{i18n._(CANCEL_DESCRIPTOR)}
				</Button>
				<Button
					onClick={() => void handleSave()}
					submitting={saving}
					disabled={saving || !nameValid}
					data-flx="guild.soundboard-sound-edit-modal.button.save"
				>
					{i18n._(target.kind === 'create' ? UPLOAD_DESCRIPTOR : SAVE_DESCRIPTOR)}
				</Button>
			</Modal.Footer>
		</Modal.Root>
	);
});

export function openSoundboardSoundEditModal(props: SoundboardSoundEditModalProps): void {
	ModalCommands.push(
		ModalCommands.modal(() => (
			<SoundboardSoundEditModal {...props} data-flx="guild.soundboard-sound-edit-modal.modal" />
		)),
	);
}
