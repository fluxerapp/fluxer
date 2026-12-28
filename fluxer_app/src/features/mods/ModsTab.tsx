// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import {SettingsTabContainer, SettingsTabContent} from '@app/features/app/components/dialogs/shared/SettingsTabLayout';
import {openFilePicker} from '@app/features/messaging/utils/FilePickerUtils';
import {ModActivitySection} from '@app/features/mods/activity/ModActivitySection';
import {ModExtrasSection} from '@app/features/mods/extras/ModExtrasSection';
import {ModFeelSection, ModLookSection} from '@app/features/mods/ModCustomizeSections';
import {isSupportedAudioFile, ModPackageError} from '@app/features/mods/ModPackage';
import {AUDIO_ACCEPT, formatVolume, NOT_AUDIO_MESSAGE} from '@app/features/mods/ModSettingsShared';
import styles from '@app/features/mods/ModsTab.module.css';
import type {Mod, ModTrack} from '@app/features/mods/ModTypes';
import ModDraft from '@app/features/mods/maker/ModDraft';
import {ModMaker} from '@app/features/mods/maker/ModMaker';
import {ModLevelsSection} from '@app/features/mods/quest/ModLevelsSection';
import Mods from '@app/features/mods/state/Mods';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import rowStyles from '@app/features/theme_settings/ThemesTab.module.css';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {Slider} from '@app/features/ui/components/Slider';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import inlineStyles from '@app/features/user/components/modals/tabs/TabInline.module.css';
import {
	FileZipIcon,
	MusicNoteIcon,
	PauseIcon,
	PencilSimpleIcon,
	PlayIcon,
	PlusIcon,
	RepeatOnceIcon,
	SkipForwardIcon,
	SpeakerHighIcon,
	TrashIcon,
} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useState} from 'react';

const MANIFEST_EXAMPLE = `{
  "name": "Night Shift",
  "author": "You",
  "version": "1.0",
  "description": "Rain and neon",
  "theme": "theme.css",
  "music": [
    {"title": "Rooftop rain", "file": "music/rain.mp3"},
    {"title": "Last train", "file": "music/train.mp3"}
  ],
  "sounds": {
    "message": "sounds/ping.mp3",
    "direct-message": "sounds/dm.mp3",
    "incoming-ring": "sounds/ring.mp3"
  },
  "typing": {
    "key": ["keys/a.wav", "keys/b.wav"],
    "space": "keys/space.wav",
    "enter": "keys/enter.wav",
    "backspace": "keys/back.wav"
  },
  "clicks": {
    "select": "clicks/tap.wav",
    "on": "clicks/on.wav",
    "off": "clicks/off.wav",
    "hover": "clicks/hover.wav"
  },
  "wallpaper": "wallpaper.jpg"
}`;

function countLabel(count: number, one: string, many: string): string {
	if (count === 0) return '';
	return count === 1 ? `1 ${one}` : `${count} ${many}`;
}

function describeOrigin(mod: Mod): string {
	if (mod.builtIn) return 'Built in';
	return mod.author ? `By ${mod.author}` : 'Imported';
}

function describeContents(mod: Mod): string {
	const parts = [
		countLabel(mod.tracks.length, 'track', 'tracks'),
		mod.themeCss ? 'theme' : '',
		countLabel(Object.keys(mod.sounds).length, 'alert sound', 'alert sounds'),
		mod.typing ? 'typing sounds' : '',
		mod.clicks ? 'selection sounds' : '',
		mod.wallpaper ? 'wallpaper' : '',
	].filter(Boolean);
	return `${describeOrigin(mod)}. Includes ${parts.join(', ')}.`;
}

function describePlayback(hasTrack: boolean, playing: boolean, looping: boolean): string {
	if (!hasTrack) return 'Turn on a mod that has music, or add your own.';
	if (!playing) return 'Paused';
	return looping ? 'Playing on repeat' : 'Playing';
}

async function importMod(): Promise<void> {
	const [file] = await openFilePicker({accept: '.zip'});
	if (!file) return;
	try {
		const mod = await Mods.importMod(file);
		ToastCommands.success(`${mod.name} is on.`);
	} catch (error) {
		ToastCommands.error(
			error instanceof ModPackageError ? error.message : "Fluxer couldn't save this mod. Check your free disk space.",
		);
	}
}

async function addMusic(): Promise<void> {
	const files = await openFilePicker({multiple: true, accept: AUDIO_ACCEPT});
	const supported = files.filter((file) => isSupportedAudioFile(file.name));
	if (files.length === 0) return;
	if (supported.length === 0) {
		ToastCommands.error(NOT_AUDIO_MESSAGE);
		return;
	}
	try {
		await Mods.addTracks(supported);
		ToastCommands.success(supported.length === 1 ? 'Added 1 track.' : `Added ${supported.length} tracks.`);
	} catch {
		ToastCommands.error("Fluxer couldn't save this music. Check your free disk space.");
	}
}

function confirmDeleteMod(mod: Mod): void {
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title={`Delete ${mod.name}?`}
				description="This removes the mod and its music from this device. Your original zip file is not touched."
				primaryText="Delete mod"
				primaryVariant="danger"
				secondaryText="Cancel"
				onPrimary={() => {
					void Mods.deleteMod(mod.id);
				}}
				data-flx="mods.mods-tab.confirm-delete-mod.confirm-modal"
			/>
		)),
	);
}

const ModRow: React.FC<{mod: Mod}> = observer(({mod}) => (
	<div className={rowStyles.row} data-flx="mods.mods-tab.mod-row.row">
		<div className={rowStyles.rowText} data-flx="mods.mods-tab.mod-row.row-text">
			<span className={rowStyles.rowLabel} data-flx="mods.mods-tab.mod-row.row-label">
				{mod.name}
			</span>
			{mod.description ? (
				<span className={rowStyles.rowDescription} data-flx="mods.mods-tab.mod-row.row-description">
					{mod.description}
				</span>
			) : null}
			<span className={rowStyles.rowDescription} data-flx="mods.mods-tab.mod-row.row-contents">
				{describeContents(mod)}
			</span>
		</div>
		<div className={rowStyles.rowControls} data-flx="mods.mods-tab.mod-row.row-controls">
			<Switch
				compact
				ariaLabel={`Use ${mod.name}`}
				value={Mods.settings.activeModId === mod.id}
				onChange={(value) => Mods.setActiveMod(value ? mod.id : null)}
				data-flx="mods.mods-tab.mod-row.switch"
			/>
			{mod.builtIn ? null : (
				<FocusRing offset={-2} data-flx="mods.mods-tab.mod-row.focus-ring--2">
					<button
						type="button"
						className={rowStyles.iconButton}
						aria-label={`Edit ${mod.name}`}
						onClick={() => ModDraft.edit(mod)}
						data-flx="mods.mods-tab.mod-row.icon-button.edit"
					>
						<PencilSimpleIcon size={remFromPx(18)} data-flx="mods.mods-tab.mod-row.pencil-icon" />
					</button>
				</FocusRing>
			)}
			{mod.builtIn ? null : (
				<FocusRing offset={-2} data-flx="mods.mods-tab.mod-row.focus-ring">
					<button
						type="button"
						className={clsx(rowStyles.iconButton, rowStyles.iconButtonDanger)}
						aria-label={`Delete ${mod.name}`}
						onClick={() => confirmDeleteMod(mod)}
						data-flx="mods.mods-tab.mod-row.icon-button.delete"
					>
						<TrashIcon size={remFromPx(18)} data-flx="mods.mods-tab.mod-row.trash-icon" />
					</button>
				</FocusRing>
			)}
		</div>
	</div>
));

const TrackRow: React.FC<{track: ModTrack; own: boolean}> = observer(({track, own}) => {
	const current = Mods.currentTrack?.id === track.id;
	const playing = current && Mods.settings.musicPlaying;
	const Icon = playing ? SpeakerHighIcon : MusicNoteIcon;
	return (
		<div className={rowStyles.row} data-flx="mods.mods-tab.track-row.row">
			<FocusRing offset={-2} data-flx="mods.mods-tab.track-row.focus-ring">
				<button
					type="button"
					className={clsx(styles.trackButton, playing && styles.trackPlaying)}
					aria-label={`Play ${track.title}`}
					aria-current={playing ? 'true' : undefined}
					onClick={() => Mods.playTrack(track.id)}
					data-flx="mods.mods-tab.track-row.track-button.play"
				>
					<Icon size={remFromPx(18)} weight="fill" aria-hidden data-flx="mods.mods-tab.track-row.icon" />
					<span className={rowStyles.rowText} data-flx="mods.mods-tab.track-row.title">
						{track.title}
					</span>
				</button>
			</FocusRing>
			<span className={rowStyles.rowDescription} data-flx="mods.mods-tab.track-row.origin">
				{own ? 'Your music' : `From ${Mods.activeMod?.name ?? 'a mod'}`}
			</span>
			{own ? (
				<FocusRing offset={-2} data-flx="mods.mods-tab.track-row.focus-ring--2">
					<button
						type="button"
						className={clsx(rowStyles.iconButton, rowStyles.iconButtonDanger)}
						aria-label={`Remove ${track.title}`}
						onClick={() => void Mods.deleteTrack(track.id)}
						data-flx="mods.mods-tab.track-row.icon-button.remove"
					>
						<TrashIcon size={remFromPx(18)} data-flx="mods.mods-tab.track-row.trash-icon" />
					</button>
				</FocusRing>
			) : null}
		</div>
	);
});

const MusicSection: React.FC = observer(() => {
	const {settings, currentTrack, modTracks, ownTracks, tracks} = Mods;
	const playing = settings.musicPlaying && currentTrack !== null;
	const PlayPauseIcon = playing ? PauseIcon : PlayIcon;
	return (
		<SettingsSection
			id="mods-music"
			title="Music"
			description="Plays in the background while Fluxer is open. Only you hear it."
			actions={
				<Button
					variant="secondary"
					small
					leftIcon={<PlusIcon size={remFromPx(16)} data-flx="mods.mods-tab.music.plus-icon" />}
					onClick={() => void addMusic()}
					data-flx="mods.mods-tab.music.button.add-music"
				>
					Add music
				</Button>
			}
			data-flx="mods.mods-tab.music.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.mods-tab.music.stack">
				<div className={styles.player} data-flx="mods.mods-tab.music.player">
					<FocusRing offset={2} data-flx="mods.mods-tab.music.focus-ring">
						<button
							type="button"
							className={styles.playButton}
							disabled={!currentTrack}
							aria-label={playing ? 'Pause music' : 'Play music'}
							onClick={Mods.togglePlaying}
							data-flx="mods.mods-tab.music.play-button.toggle"
						>
							<PlayPauseIcon size={remFromPx(20)} weight="fill" data-flx="mods.mods-tab.music.play-pause-icon" />
						</button>
					</FocusRing>
					<div className={rowStyles.rowText} data-flx="mods.mods-tab.music.now-playing">
						<span className={rowStyles.rowLabel} data-flx="mods.mods-tab.music.now-playing-title">
							{currentTrack ? currentTrack.title : 'No music yet'}
						</span>
						<span className={rowStyles.rowDescription} data-flx="mods.mods-tab.music.now-playing-status">
							{describePlayback(currentTrack !== null, playing, settings.loopTrack)}
						</span>
					</div>
					<FocusRing offset={-2} data-flx="mods.mods-tab.music.focus-ring--3">
						<button
							type="button"
							className={clsx(rowStyles.iconButton, settings.loopTrack && styles.loopOn)}
							disabled={!currentTrack}
							aria-label="Loop this track"
							aria-pressed={settings.loopTrack}
							onClick={() => Mods.update({loopTrack: !settings.loopTrack})}
							data-flx="mods.mods-tab.music.icon-button.loop"
						>
							<RepeatOnceIcon
								size={remFromPx(20)}
								weight={settings.loopTrack ? 'fill' : 'regular'}
								data-flx="mods.mods-tab.music.repeat-once-icon"
							/>
						</button>
					</FocusRing>
					{tracks.length > 1 ? (
						<FocusRing offset={-2} data-flx="mods.mods-tab.music.focus-ring--2">
							<button
								type="button"
								className={rowStyles.iconButton}
								aria-label="Next track"
								onClick={Mods.skip}
								data-flx="mods.mods-tab.music.icon-button.next"
							>
								<SkipForwardIcon size={remFromPx(18)} weight="fill" data-flx="mods.mods-tab.music.skip-icon" />
							</button>
						</FocusRing>
					) : null}
				</div>
				<p className={rowStyles.fieldLabel} data-flx="mods.mods-tab.music.volume-label">
					Music volume
				</p>
				<Slider
					value={settings.volume}
					defaultValue={settings.volume}
					factoryDefaultValue={40}
					minValue={0}
					maxValue={100}
					step={1}
					markers={[0, 25, 50, 75, 100]}
					ariaLabel="Music volume"
					onMarkerRender={formatVolume}
					onValueRender={formatVolume}
					onValueChange={(volume) => Mods.update({volume})}
					data-flx="mods.mods-tab.music.slider.volume"
				/>
				{tracks.length > 0 ? (
					<div className={rowStyles.list} data-flx="mods.mods-tab.music.tracks">
						{modTracks.map((track) => (
							<TrackRow key={track.id} track={track} own={false} data-flx="mods.mods-tab.music.track-row" />
						))}
						{ownTracks.map((track) => (
							<TrackRow key={track.id} track={track} own data-flx="mods.mods-tab.music.track-row--2" />
						))}
					</div>
				) : null}
				<Switch
					label="React to what you do"
					description="Music is quiet and muffled while you read, and opens up as you type and click."
					value={settings.reactiveMusic}
					onChange={(reactiveMusic) => Mods.update({reactiveMusic})}
					data-flx="mods.mods-tab.music.switch.reactive-music"
				/>
				<Switch
					label="Pause during voice calls"
					description="Music fades out when you join a call and comes back when you leave."
					value={settings.pauseInCalls}
					onChange={(pauseInCalls) => Mods.update({pauseInCalls})}
					data-flx="mods.mods-tab.music.switch.pause-in-calls"
				/>
				<Switch
					label="Pause when Fluxer isn't in front"
					description="Stops the music when you switch to a game or another app."
					value={settings.pauseWhenUnfocused}
					onChange={(pauseWhenUnfocused) => Mods.update({pauseWhenUnfocused})}
					data-flx="mods.mods-tab.music.switch.pause-when-unfocused"
				/>
				<Switch
					label="Show a music button next to your name"
					description="Play or pause without opening settings."
					value={settings.showMusicButton}
					onChange={(showMusicButton) => Mods.update({showMusicButton})}
					data-flx="mods.mods-tab.music.switch.show-music-button"
				/>
			</div>
		</SettingsSection>
	);
});

const FileFormat: React.FC = () => {
	const [open, setOpen] = useState(false);
	return (
		<div className={rowStyles.stack} data-flx="mods.mods-tab.file-format.stack">
			<div className={styles.filePicker} data-flx="mods.mods-tab.file-format.buttons">
				<Button small onClick={ModDraft.openScreen} data-flx="mods.mods-tab.file-format.button.make">
					{ModDraft.isEmpty ? 'Make a mod' : 'Continue your mod'}
				</Button>
				<Button
					variant="secondary"
					small
					aria-expanded={open}
					onClick={() => setOpen(!open)}
					data-flx="mods.mods-tab.file-format.button.format"
				>
					{open ? 'Hide the file format' : 'Show the file format'}
				</Button>
			</div>
			{open ? (
				<pre className={styles.formatExample} data-flx="mods.mods-tab.create.format-example">
					{MANIFEST_EXAMPLE}
				</pre>
			) : null}
		</div>
	);
};

const ModsSections: React.FC = observer(() =>
	ModDraft.isOpen ? (
		<ModMaker data-flx="mods.mods-tab.mod-maker" />
	) : (
		<ModsOverview data-flx="mods.mods-tab.mods-overview" />
	),
);

const ModsOverview: React.FC = observer(() => (
	<>
		<SettingsSection
			id="mods-library"
			title="Your mods"
			description="A mod can bring its own music, theme, sounds and wallpaper. One mod can be on at a time."
			actions={
				<>
					<Button
						variant="secondary"
						small
						leftIcon={<PlusIcon size={remFromPx(16)} data-flx="mods.mods-tab.library.plus-icon" />}
						onClick={ModDraft.openScreen}
						data-flx="mods.mods-tab.library.button.make-mod"
					>
						Make a mod
					</Button>
					<Button
						variant="secondary"
						small
						leftIcon={<FileZipIcon size={remFromPx(16)} data-flx="mods.mods-tab.library.file-zip-icon" />}
						onClick={() => void importMod()}
						data-flx="mods.mods-tab.library.button.import-mod"
					>
						Import mod
					</Button>
				</>
			}
			data-flx="mods.mods-tab.library.settings-section"
		>
			{Mods.loadFailed ? (
				<p className={rowStyles.note} data-flx="mods.mods-tab.library.load-failed">
					Fluxer couldn't open your imported mods. Restart the app to try again.
				</p>
			) : null}
			<div className={rowStyles.list} data-flx="mods.mods-tab.library.list">
				{Mods.mods.map((mod) => (
					<ModRow key={mod.id} mod={mod} data-flx="mods.mods-tab.library.mod-row" />
				))}
			</div>
		</SettingsSection>
		<MusicSection data-flx="mods.mods-tab.music-section" />
		<ModFeelSection data-flx="mods.mods-tab.mod-feel-section" />
		<ModLookSection data-flx="mods.mods-tab.mod-look-section" />
		<ModLevelsSection data-flx="mods.mods-tab.mod-levels-section" />
		<ModExtrasSection data-flx="mods.mods-tab.mod-extras-section" />
		<ModActivitySection data-flx="mods.mods-tab.mod-activity-section" />
		<SettingsSection
			id="mods-parts"
			title="What mods can change"
			description="Turn off any part you don't want. This applies to every mod."
			data-flx="mods.mods-tab.parts.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.mods-tab.parts.stack">
				<Switch
					label="Music"
					value={Mods.settings.parts.music}
					onChange={(value) => Mods.setPart('music', value)}
					data-flx="mods.mods-tab.parts.switch.music"
				/>
				<Switch
					label="Theme"
					description="Themes and CSS you added yourself are applied on top."
					value={Mods.settings.parts.theme}
					onChange={(value) => Mods.setPart('theme', value)}
					data-flx="mods.mods-tab.parts.switch.theme"
				/>
				<Switch
					label="Notification sounds and ringtones"
					description="Sounds you uploaded under Notifications are always used first."
					value={Mods.settings.parts.sounds}
					onChange={(value) => Mods.setPart('sounds', value)}
					data-flx="mods.mods-tab.parts.switch.sounds"
				/>
				<Switch
					label="Typing and selection sounds"
					description="Only used where you picked “Match my mod”."
					value={Mods.settings.parts.interface}
					onChange={(value) => Mods.setPart('interface', value)}
					data-flx="mods.mods-tab.parts.switch.interface"
				/>
				<Switch
					label="Wallpaper"
					description="A wallpaper you chose yourself is always used first."
					value={Mods.settings.parts.wallpaper}
					onChange={(value) => Mods.setPart('wallpaper', value)}
					data-flx="mods.mods-tab.parts.switch.wallpaper"
				/>
			</div>
		</SettingsSection>
		<SettingsSection
			id="mods-create"
			title="Make a mod"
			description="Pack your own music, sounds, theme and wallpaper into one file that friends can add. You can also build the zip by hand."
			data-flx="mods.mods-tab.create.settings-section"
		>
			<FileFormat data-flx="mods.mods-tab.create.file-format" />
		</SettingsSection>
	</>
));

export const ModsTab: React.FC = observer(() => (
	<SettingsTabContainer data-flx="mods.mods-tab.settings-tab-container">
		<SettingsTabContent data-flx="mods.mods-tab.settings-tab-content">
			<ModsSections data-flx="mods.mods-tab.mods-sections" />
		</SettingsTabContent>
	</SettingsTabContainer>
));

export const ModsInlineContent: React.FC = observer(() => (
	<div className={inlineStyles.container} data-flx="mods.mods-tab.mods-inline-content.div">
		<ModsSections data-flx="mods.mods-tab.mods-inline-content.mods-sections" />
	</div>
));
