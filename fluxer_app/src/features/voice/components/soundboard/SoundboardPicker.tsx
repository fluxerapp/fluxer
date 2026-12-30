// SPDX-License-Identifier: AGPL-3.0-or-later

import {PickerSearchInput} from '@app/features/channel/components/shared/PickerSearchInput';
import {usePickerGridKeyboard} from '@app/features/channel/components/shared/usePickerGridKeyboard';
import {hasGlobalExpressionsEnabled} from '@app/features/expressions/utils/ExpressionPermissionUtils';
import Guilds from '@app/features/guild/state/Guilds';
import Permission from '@app/features/permissions/state/Permission';
import {Logger} from '@app/features/platform/utils/AppLogger';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Tooltip} from '@app/features/ui/tooltip/Tooltip';
import * as AvatarUtils from '@app/features/user/utils/AvatarUtils';
import {SoundboardCallBusyError, sendSoundboardSound} from '@app/features/voice/commands/SoundboardCommands';
import styles from '@app/features/voice/components/soundboard/SoundboardPicker.module.css';
import {
	filterSoundboardPickerSections,
	layoutSoundboardPickerGrid,
	SOUNDBOARD_PICKER_COLUMNS,
	type SoundboardPickerCooldown,
	type SoundboardPickerEntry,
	selectSoundboardPickerModel,
} from '@app/features/voice/components/soundboard/SoundboardPickerModel';
import MediaEngine, {useMediaEngineVersion} from '@app/features/voice/engine/MediaEngineFacade';
import SoundboardPlaybackEngine from '@app/features/voice/engine/SoundboardPlaybackEngine';
import LocalVoiceState from '@app/features/voice/state/LocalVoiceState';
import SoundboardSendTokens from '@app/features/voice/state/SoundboardSendTokens';
import SoundboardSounds, {type SoundboardSound} from '@app/features/voice/state/SoundboardSounds';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {SpeakerHighIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import {type CSSProperties, useCallback, useEffect, useId, useMemo, useState} from 'react';

const logger = new Logger('SoundboardPicker');

export const SOUNDBOARD_TITLE_DESCRIPTOR = msg({
	message: 'Soundboard',
	comment: 'Title of the soundboard picker that plays short sounds in the voice channel.',
});
const DEFAULT_SOUNDS_DESCRIPTOR = msg({
	message: 'Default sounds',
	comment: 'Heading of the soundboard picker section with the sounds every user can play.',
});
const PREVIEW_SOUND_DESCRIPTOR = msg({
	message: 'Preview',
	comment: 'Button in the soundboard picker that plays a sound only for you, without sending it to the channel.',
});
const NO_PERMISSION_DESCRIPTOR = msg({
	message: "You don't have permission to use the soundboard here.",
	comment: 'Notice at the top of the soundboard picker when the user cannot play sounds in this voice channel.',
});
const VOICE_BLOCKED_DESCRIPTOR = msg({
	message: "You can't play sounds while you're deafened or muted by a moderator.",
	comment:
		'Notice at the top of the soundboard picker when the user is deafened, server muted or suppressed and so cannot play sounds.',
});
const NO_SOUNDS_DESCRIPTOR = msg({
	message: 'There are no sounds here yet.',
	comment: 'Empty state of the soundboard picker when no community or default sounds are available.',
});
const SEARCH_SOUNDS_DESCRIPTOR = msg({
	message: 'Search sounds',
	comment: 'Placeholder of the search field at the top of the soundboard picker.',
});
const NO_SEARCH_RESULTS_DESCRIPTOR = msg({
	message: 'No sounds match your search.',
	comment: 'Shown in the soundboard picker when no sound name matches the search text.',
});
const SEND_FAILED_DESCRIPTOR = msg({
	message: "Couldn't play that sound.",
	comment: 'Error toast when sending a soundboard sound to the voice channel fails.',
});
const CALL_BUSY_DESCRIPTOR = msg({
	message: 'Too many sounds in this call, try again in {seconds}s',
	comment:
		'Error toast when the voice call has played too many soundboard sounds recently. {seconds} is a whole number of seconds; the s after it is the abbreviation for seconds.',
});
const UNAVAILABLE_SOUND_DESCRIPTOR = msg({
	message: "This sound can't be played here.",
	comment: 'Tooltip on a greyed-out soundboard sound that the user cannot play in the current voice channel.',
});

function SoundGlyph({sound}: {sound: SoundboardSound}) {
	if (sound.emojiId) {
		return (
			<img
				src={AvatarUtils.getEmojiURL({id: sound.emojiId, animated: false})}
				alt=""
				className={styles.soundEmojiImage}
				data-flx="voice.soundboard-picker.sound-emoji-image"
			/>
		);
	}
	if (sound.emojiName) {
		return (
			<span className={styles.soundEmoji} aria-hidden="true" data-flx="voice.soundboard-picker.sound-emoji">
				{sound.emojiName}
			</span>
		);
	}
	return (
		<SpeakerHighIcon
			weight="fill"
			className={styles.soundGlyph}
			aria-hidden="true"
			data-flx="voice.soundboard-picker.sound-glyph"
		/>
	);
}

function CooldownSweep({cooldown}: {cooldown: SoundboardPickerCooldown}) {
	const [style] = useState(
		() =>
			({
				'--soundboard-cooldown-from': cooldown.remainingFraction,
				animationDuration: `${cooldown.remainingMs}ms`,
			}) as CSSProperties,
	);
	return (
		<span
			className={styles.cooldownSweep}
			style={style}
			aria-hidden="true"
			data-flx="voice.soundboard-picker.cooldown-sweep"
		/>
	);
}

interface SoundButtonProps {
	entry: SoundboardPickerEntry;
	cooldown: SoundboardPickerCooldown | null;
	cellId: string;
	selected: boolean;
	onHover: () => void;
	onSend: (sound: SoundboardSound) => void;
	previewLabel: string;
	unavailableLabel: string;
}

const SoundButton = ({
	entry,
	cooldown,
	cellId,
	selected,
	onHover,
	onSend,
	previewLabel,
	unavailableLabel,
}: SoundButtonProps) => {
	const {sound, sendable, coolingDown} = entry;
	const button = (
		<button
			type="button"
			className={clsx(styles.soundButton, selected && styles.soundButtonSelected)}
			disabled={!sendable}
			onClick={() => onSend(sound)}
			data-flx="voice.soundboard-picker.sound-button"
		>
			{coolingDown && cooldown !== null ? (
				<CooldownSweep
					key={cooldown.endsAt}
					cooldown={cooldown}
					data-flx="voice.soundboard.soundboard-picker.sound-button.cooldown-sweep"
				/>
			) : null}
			<SoundGlyph sound={sound} data-flx="voice.soundboard-picker.sound-glyph-wrapper" />
			<span className={styles.soundName} data-flx="voice.soundboard-picker.sound-name">
				{sound.name}
			</span>
		</button>
	);
	return (
		<div
			id={cellId}
			role="gridcell"
			tabIndex={-1}
			aria-selected={selected}
			aria-label={sound.name}
			aria-disabled={!sendable}
			className={styles.soundCell}
			onMouseEnter={onHover}
			data-flx="voice.soundboard-picker.sound-cell"
		>
			{sendable || coolingDown ? (
				button
			) : (
				<Tooltip text={unavailableLabel} data-flx="voice.soundboard-picker.unavailable-tooltip">
					<span className={styles.disabledWrapper} data-flx="voice.soundboard-picker.disabled-wrapper">
						{button}
					</span>
				</Tooltip>
			)}
			<Tooltip text={previewLabel} data-flx="voice.soundboard-picker.preview-tooltip">
				<button
					type="button"
					className={styles.previewButton}
					aria-label={`${previewLabel}: ${sound.name}`}
					onClick={() => void SoundboardPlaybackEngine.previewSound(sound.soundId, sound.volume)}
					data-flx="voice.soundboard-picker.preview-button"
				>
					<SpeakerHighIcon
						weight="fill"
						className={styles.previewIcon}
						data-flx="voice.soundboard-picker.preview-icon"
					/>
				</button>
			</Tooltip>
		</div>
	);
};

interface SoundboardPickerProps {
	embedded?: boolean;
}

export const SoundboardPicker = observer(function SoundboardPicker({embedded = false}: SoundboardPickerProps) {
	const {i18n} = useLingui();
	useMediaEngineVersion();
	const channelId = MediaEngine.channelId;
	const channelGuildId = MediaEngine.guildId;
	const voiceState = MediaEngine.getCurrentUserVoiceState();
	const hasGlobalExpressions = hasGlobalExpressionsEnabled();
	const memberGuildIds = Guilds.getGuilds()
		.filter((guild) => !guild.visiting)
		.sort((a, b) => a.name.localeCompare(b.name))
		.map((guild) => guild.id);
	const permissionContext = {channelId: channelId ?? undefined, guildId: channelGuildId ?? undefined};
	const canUseSoundboard =
		channelId !== null &&
		(channelGuildId === null ||
			(Permission.can(Permissions.SPEAK, permissionContext) &&
				Permission.can(Permissions.USE_SOUNDBOARD, permissionContext)));
	const canUseExternalSounds =
		channelGuildId === null || Permission.can(Permissions.USE_EXTERNAL_SOUNDS, permissionContext);
	const voiceBlocked =
		LocalVoiceState.getSelfDeaf() ||
		voiceState?.mute === true ||
		voiceState?.deaf === true ||
		voiceState?.suppress === true;
	const model = selectSoundboardPickerModel({
		channelGuildId,
		memberGuildIds,
		guildSounds: SoundboardSounds.getGuildSounds,
		defaultSounds: SoundboardSounds.defaultSounds,
		hasGlobalExpressions,
		canUseSoundboard,
		canUseExternalSounds,
		voiceBlocked,
		sendBucket: channelId === null ? null : SoundboardSendTokens.get(channelId),
		now: Date.now(),
	});
	const [query, setQuery] = useState('');
	const [selection, setSelection] = useState({row: -1, column: -1});
	const gridId = useId();
	const cellId = useCallback((row: number, column: number) => `${gridId}-${row}-${column}`, [gridId]);
	const grid = layoutSoundboardPickerGrid(
		filterSoundboardPickerSections(model.sections, query),
		SOUNDBOARD_PICKER_COLUMNS,
	);
	const handleQueryChange = useCallback((value: string) => {
		setQuery(value);
		setSelection({row: -1, column: -1});
	}, []);
	const visibleGuildKey = model.visibleGuildIds.join(',');
	const visibleGuildIds = useMemo(() => (visibleGuildKey ? visibleGuildKey.split(',') : []), [visibleGuildKey]);
	useEffect(() => {
		void SoundboardSounds.loadDefaultSounds();
	}, []);
	useEffect(() => {
		SoundboardSounds.requestGuildSounds(visibleGuildIds);
	}, [visibleGuildIds]);
	const handleSend = useCallback(
		(sound: SoundboardSound) => {
			if (!channelId) return;
			sendSoundboardSound(channelId, sound).catch((error: unknown) => {
				if (error instanceof SoundboardCallBusyError) {
					const seconds = Math.max(1, Math.ceil(error.retryAfterMs / 1000));
					ToastCommands.createToast({type: 'error', children: i18n._(CALL_BUSY_DESCRIPTOR, {seconds})});
					return;
				}
				logger.warn('Failed to send a soundboard sound', {soundId: sound.soundId, error});
				ToastCommands.createToast({type: 'error', children: i18n._(SEND_FAILED_DESCRIPTOR)});
			});
		},
		[channelId, i18n],
	);
	const handleSelectionChange = useCallback(
		(row: number, column: number, shouldScroll?: boolean) => {
			setSelection({row, column});
			if (shouldScroll) document.getElementById(cellId(row, column))?.scrollIntoView({block: 'nearest'});
		},
		[cellId],
	);
	const handleKeyboardSelect = useCallback(
		(row: number | null, column: number | null) => {
			if (row === null || column === null) return;
			const entry = grid.rows[row]?.entries[column];
			if (entry?.sendable) handleSend(entry.sound);
		},
		[grid, handleSend],
	);
	const handleKeyDown = usePickerGridKeyboard({
		selectedRow: selection.row,
		selectedColumn: selection.column,
		sections: grid.rowLengths,
		onSelect: handleKeyboardSelect,
		onSelectionChange: handleSelectionChange,
	});
	const activeCellId =
		selection.row >= 0 && selection.column >= 0 ? cellId(selection.row, selection.column) : undefined;
	const previewLabel = i18n._(PREVIEW_SOUND_DESCRIPTOR);
	const unavailableLabel = i18n._(UNAVAILABLE_SOUND_DESCRIPTOR);
	return (
		<section
			className={clsx(styles.picker, embedded && styles.embedded)}
			aria-label={i18n._(SOUNDBOARD_TITLE_DESCRIPTOR)}
			data-flx="voice.soundboard-picker.picker"
		>
			{embedded ? null : (
				<div className={styles.header} data-flx="voice.soundboard-picker.header">
					{i18n._(SOUNDBOARD_TITLE_DESCRIPTOR)}
				</div>
			)}
			{model.sendBlock === 'permission' || model.sendBlock === 'voice' ? (
				<p className={styles.notice} role="status" data-flx="voice.soundboard-picker.notice">
					{i18n._(model.sendBlock === 'permission' ? NO_PERMISSION_DESCRIPTOR : VOICE_BLOCKED_DESCRIPTOR)}
				</p>
			) : null}
			<div className={styles.search} data-flx="voice.soundboard-picker.search">
				<PickerSearchInput
					value={query}
					onChange={handleQueryChange}
					placeholder={i18n._(SEARCH_SOUNDS_DESCRIPTOR)}
					onKeyDown={handleKeyDown}
					controlsId={gridId}
					activeDescendantId={activeCellId}
					data-flx="voice.soundboard-picker.search-input"
				/>
			</div>
			<div
				id={gridId}
				role="grid"
				aria-label={i18n._(SOUNDBOARD_TITLE_DESCRIPTOR)}
				className={styles.sections}
				data-flx="voice.soundboard-picker.sections"
			>
				{grid.sections.length === 0 ? (
					<p className={styles.empty} data-flx="voice.soundboard-picker.empty">
						{i18n._(query.trim() === '' ? NO_SOUNDS_DESCRIPTOR : NO_SEARCH_RESULTS_DESCRIPTOR)}
					</p>
				) : (
					grid.sections.map(({section, rows}) => (
						<div key={section.key} className={styles.section} data-flx="voice.soundboard-picker.section">
							<h3 className={styles.sectionTitle} data-flx="voice.soundboard-picker.section-title">
								{section.guildId === null
									? i18n._(DEFAULT_SOUNDS_DESCRIPTOR)
									: (Guilds.getGuild(section.guildId)?.name ?? '')}
							</h3>
							<div className={styles.grid} data-flx="voice.soundboard-picker.grid">
								{rows.flatMap((row) =>
									row.entries.map((entry, column) => (
										<SoundButton
											key={entry.sound.soundId}
											entry={entry}
											cooldown={model.cooldown}
											cellId={cellId(row.index, column)}
											selected={selection.row === row.index && selection.column === column}
											onHover={() => setSelection({row: row.index, column})}
											onSend={handleSend}
											previewLabel={previewLabel}
											unavailableLabel={unavailableLabel}
											data-flx="voice.soundboard-picker.sound-button-entry"
										/>
									)),
								)}
							</div>
						</div>
					))
				)}
			</div>
		</section>
	);
});
