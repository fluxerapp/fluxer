// SPDX-License-Identifier: AGPL-3.0-or-later

import {ConfirmModal} from '@app/features/app/components/dialogs/ConfirmModal';
import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import {openFilePicker} from '@app/features/messaging/utils/FilePickerUtils';
import ModBuilds from '@app/features/mods/builds/ModBuilds';
import type {InterfaceSoundKind} from '@app/features/mods/engine/InterfaceSoundPresets';
import {interfaceKindOf, isSupportedAudioFile, ModPackageError, wallpaperTypeOf} from '@app/features/mods/ModPackage';
import {
	AUDIO_ACCEPT,
	NOT_AUDIO_MESSAGE,
	NOT_WALLPAPER_MESSAGE,
	WALLPAPER_ACCEPT,
} from '@app/features/mods/ModSettingsShared';
import modStyles from '@app/features/mods/ModsTab.module.css';
import ModDraft, {pickedFile} from '@app/features/mods/maker/ModDraft';
import styles from '@app/features/mods/maker/ModMaker.module.css';
import {type DraftTrack, type PickedFile, writeModPackage} from '@app/features/mods/maker/ModPackageWriter';
import Mods from '@app/features/mods/state/Mods';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import {ComponentBus} from '@app/features/platform/utils/ComponentBus';
import {downloadBlob} from '@app/features/platform/utils/DownloadFile';
import {remFromPx} from '@app/features/theme/layout/RemFromPx';
import ThemeLibrary from '@app/features/theme/state/ThemeLibrary';
import rowStyles from '@app/features/theme_settings/ThemesTab.module.css';
import {Button} from '@app/features/ui/button/Button';
import * as ModalCommands from '@app/features/ui/commands/ModalCommands';
import {modal} from '@app/features/ui/commands/ModalCommands';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {Combobox, type ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {Input, Textarea} from '@app/features/ui/components/form/FormInput';
import FocusRing from '@app/features/ui/focus_ring/FocusRing';
import {openExternalUrl} from '@app/features/ui/utils/NativeUtils';
import {SHARED_LIBRARY_FOLDER} from '@fluxer/desktop_ipc/src/ModBuildsContract';
import {ArrowLeftIcon, ArrowUpIcon, PlayIcon, StopIcon, TrashIcon} from '@phosphor-icons/react';
import {clsx} from 'clsx';
import {makeAutoObservable} from 'mobx';
import {observer} from 'mobx-react-lite';
import type React from 'react';
import {useEffect, useRef, useState} from 'react';

/** The sidebar entry this screen stands in for. */
const MAKER_SECTION = 'mods-create';
const NO_THEME = 'none';
const FILE_THEME = 'file';
const CURRENT_THEME = 'current';
const MEGABYTE = 1024 * 1024;
/** GitHub's upload page refuses larger files, and the shared library refuses anything over 60 MB. */
const GITHUB_UPLOAD_BYTES = 25 * MEGABYTE;
const SHARED_LIBRARY_BYTES = 60 * MEGABYTE;
const THEME_ASSET_PATTERN = /fluxer-theme-asset/;

const SOUND_LABELS: Record<SoundType, string> = {
	[SoundType.Message]: 'New message',
	[SoundType.DirectMessage]: 'New direct message',
	[SoundType.SameChannelMessage]: 'Message in the open channel',
	[SoundType.IncomingRing]: 'Ringtone for incoming calls',
	[SoundType.OutgoingRing]: 'Ringing while you call someone',
	[SoundType.UserJoin]: 'Someone joins your call',
	[SoundType.UserLeave]: 'Someone leaves your call',
	[SoundType.UserMove]: 'Someone is moved to another call',
	[SoundType.VoiceDisconnect]: 'You leave a call',
	[SoundType.Mute]: 'Mute',
	[SoundType.Unmute]: 'Unmute',
	[SoundType.Deaf]: 'Deafen',
	[SoundType.Undeaf]: 'Undeafen',
	[SoundType.CameraOn]: 'Camera on',
	[SoundType.CameraOff]: 'Camera off',
	[SoundType.ScreenShareStart]: 'Screen share starts',
	[SoundType.ScreenShareStop]: 'Screen share stops',
	[SoundType.ViewerJoin]: 'Someone starts watching your stream',
	[SoundType.ViewerLeave]: 'Someone stops watching your stream',
	[SoundType.PttActivate]: 'Push to talk on',
	[SoundType.PttDeactivate]: 'Push to talk off',
};
const KIND_LABELS: Record<InterfaceSoundKind, string> = {
	key: 'Keys',
	space: 'Space bar',
	enter: 'Enter',
	backspace: 'Backspace',
	select: 'Selecting',
	on: 'Switch on',
	off: 'Switch off',
	hover: 'Hovering',
};

function formatSize(bytes: number): string {
	return bytes < MEGABYTE / 10 ? `${Math.max(1, Math.round(bytes / 1024))}\u00a0KB` : `${(bytes / MEGABYTE).toFixed(1)}\u00a0MB`;
}

/** Plays one picked file at a time, so a sound can be checked before it goes into the mod. */
class Preview {
	playingId: string | null = null;
	private audio: HTMLAudioElement | null = null;
	private url: string | null = null;

	constructor() {
		makeAutoObservable<this, 'audio' | 'url'>(this, {audio: false, url: false}, {autoBind: true});
	}

	toggle(file: PickedFile): void {
		const wasPlaying = this.playingId === file.id;
		this.stop();
		if (wasPlaying) return;
		this.url = URL.createObjectURL(file.blob);
		this.audio = new Audio(this.url);
		this.audio.volume = 0.5;
		this.audio.addEventListener('ended', this.stop, {once: true});
		this.playingId = file.id;
		this.audio.play().catch(() => {
			if (this.playingId !== file.id) return;
			this.stop();
			ToastCommands.error(`Fluxer can't play ${file.name}. Try saving it as an MP3.`);
		});
	}

	stop(): void {
		this.audio?.removeEventListener('ended', this.stop);
		this.audio?.pause();
		if (this.url) URL.revokeObjectURL(this.url);
		this.audio = null;
		this.url = null;
		this.playingId = null;
	}
}

const preview = new Preview();

async function pickAudio(multiple: boolean): Promise<Array<File>> {
	const files = await openFilePicker({multiple, accept: AUDIO_ACCEPT});
	const supported = files.filter((file) => isSupportedAudioFile(file.name));
	if (files.length > 0 && supported.length === 0) ToastCommands.error(NOT_AUDIO_MESSAGE);
	return supported;
}

const PreviewButton: React.FC<{file: PickedFile; label: string}> = observer(({file, label}) => {
	const playing = preview.playingId === file.id;
	const Icon = playing ? StopIcon : PlayIcon;
	return (
		<FocusRing offset={-2} data-flx="mods.mod-maker.preview-button.focus-ring">
			<button
				type="button"
				className={rowStyles.iconButton}
				aria-label={playing ? `Stop ${label}` : `Play ${label}`}
				onClick={() => preview.toggle(file)}
				data-flx="mods.mod-maker.preview-button.icon-button.toggle"
			>
				<Icon size={remFromPx(18)} weight="fill" data-flx="mods.mod-maker.preview-button.icon" />
			</button>
		</FocusRing>
	);
});

const RemoveButton: React.FC<{label: string; onRemove: () => void}> = ({label, onRemove}) => (
	<FocusRing offset={-2} data-flx="mods.mod-maker.remove-button.focus-ring">
		<button
			type="button"
			className={clsx(rowStyles.iconButton, rowStyles.iconButtonDanger)}
			aria-label={`Remove ${label}`}
			onClick={() => {
				preview.stop();
				onRemove();
			}}
			data-flx="mods.mod-maker.remove-button.icon-button.remove"
		>
			<TrashIcon size={remFromPx(18)} data-flx="mods.mod-maker.remove-button.icon" />
		</button>
	</FocusRing>
);

const TrackRow: React.FC<{track: DraftTrack; isFirst: boolean}> = observer(({track, isFirst}) => (
	<div className={rowStyles.row} data-flx="mods.mod-maker.track-row">
		<PreviewButton file={track} label={track.title} data-flx="mods.mod-maker.track-row.preview-button" />
		<div className={styles.trackTitle} data-flx="mods.mod-maker.track-row.title">
			<Input
				aria-label={`Title of ${track.name}`}
				value={track.title}
				maxLength={100}
				onChange={(event) => ModDraft.renameTrack(track.id, event.target.value)}
				data-flx="mods.mod-maker.track-row.input"
			/>
		</div>
		<span className={rowStyles.rowDescription} data-flx="mods.mod-maker.track-row.size">
			{formatSize(track.blob.size)}
		</span>
		<div className={rowStyles.rowControls} data-flx="mods.mod-maker.track-row.controls">
			<FocusRing offset={-2} data-flx="mods.mod-maker.track-row.focus-ring">
				<button
					type="button"
					className={rowStyles.iconButton}
					aria-label={`Move ${track.title} up`}
					disabled={isFirst}
					onClick={() => ModDraft.moveTrackUp(track.id)}
					data-flx="mods.mod-maker.track-row.icon-button.move-up"
				>
					<ArrowUpIcon size={remFromPx(18)} data-flx="mods.mod-maker.track-row.arrow-up-icon" />
				</button>
			</FocusRing>
			<RemoveButton
				label={track.title}
				onRemove={() => ModDraft.removeTrack(track.id)}
				data-flx="mods.mod-maker.track-row.remove-button"
			/>
		</div>
	</div>
));

interface FileRowProps {
	file: PickedFile;
	label: string;
	playable?: boolean;
	onRemove: () => void;
}

const FileRow: React.FC<FileRowProps> = observer(({file, label, playable = true, onRemove}) => (
	<div className={rowStyles.row} data-flx="mods.mod-maker.file-row">
		{playable ? <PreviewButton file={file} label={label} data-flx="mods.mod-maker.file-row.preview-button" /> : null}
		<div className={rowStyles.rowText} data-flx="mods.mod-maker.file-row.text">
			<span className={rowStyles.rowLabel} data-flx="mods.mod-maker.file-row.label">
				{label}
			</span>
			<span className={rowStyles.rowDescription} data-flx="mods.mod-maker.file-row.name">
				{`${file.name}, ${formatSize(file.blob.size)}`}
			</span>
		</div>
		<RemoveButton label={label} onRemove={onRemove} data-flx="mods.mod-maker.file-row.remove-button" />
	</div>
));

const MusicPart: React.FC = observer(() => {
	const {tracks} = ModDraft.contents;
	return (
		<SettingsSection
			id="mod-maker-music"
			title="Music"
			description="Plays in this order. MP3 or OGG keeps the mod small."
			actions={
				<Button
					variant="secondary"
					small
					onClick={() => void pickAudio(true).then((files) => files.length > 0 && ModDraft.addTracks(files))}
					data-flx="mods.mod-maker.music.button.add"
				>
					Add tracks
				</Button>
			}
			data-flx="mods.mod-maker.music.settings-section"
		>
			{tracks.length === 0 ? (
				<p className={rowStyles.note} data-flx="mods.mod-maker.music.empty">
					No music added.
				</p>
			) : null}
			<div className={rowStyles.list} data-flx="mods.mod-maker.music.list">
				{tracks.map((track, index) => (
					<TrackRow key={track.id} track={track} isFirst={index === 0} data-flx="mods.mod-maker.music.track-row" />
				))}
			</div>
		</SettingsSection>
	);
});

async function chooseTheme(value: string): Promise<void> {
	if (value === NO_THEME) {
		ModDraft.update({theme: null});
		return;
	}
	if (value === FILE_THEME) {
		const [file] = await openFilePicker({accept: '.css'});
		if (file) ModDraft.update({theme: {name: file.name, css: await file.text()}});
		return;
	}
	const theme = ThemeLibrary.themes.find((candidate) => candidate.id === value);
	if (theme) ModDraft.update({theme: {name: theme.name, css: theme.css}});
}

async function chooseWallpaper(): Promise<void> {
	const [file] = await openFilePicker({accept: WALLPAPER_ACCEPT});
	if (!file) return;
	if (wallpaperTypeOf(file.name)) ModDraft.update({wallpaper: pickedFile(file)});
	else ToastCommands.error(NOT_WALLPAPER_MESSAGE);
}

const LookPart: React.FC = observer(() => {
	const {theme, wallpaper} = ModDraft.contents;
	const saved = theme ? ThemeLibrary.themes.find((candidate) => candidate.css === theme.css) : undefined;
	const options: Array<ComboboxOption<string>> = [
		{value: NO_THEME, label: 'No theme'},
		...(theme && !saved ? [{value: CURRENT_THEME, label: theme.name}] : []),
		...ThemeLibrary.themes.map((candidate) => ({value: candidate.id, label: candidate.name})),
		{value: FILE_THEME, label: 'Choose a CSS file…'},
	];
	return (
		<SettingsSection
			id="mod-maker-look"
			title="Theme and wallpaper"
			description="Use one of your themes, or a CSS file."
			data-flx="mods.mod-maker.look.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.mod-maker.look.stack">
				<Combobox<string>
					label="Theme"
					value={theme ? (saved?.id ?? CURRENT_THEME) : NO_THEME}
					options={options}
					onChange={(value) => void chooseTheme(value)}
					data-flx="mods.mod-maker.look.combobox"
				/>
				{theme && THEME_ASSET_PATTERN.test(theme.css) ? (
					<p className={rowStyles.rowWarning} data-flx="mods.mod-maker.look.asset-warning">
						This theme uses pictures stored on this device. They won't go with the mod, so friends will see it without
						them.
					</p>
				) : null}
				{wallpaper ? (
					<FileRow
						file={wallpaper}
						label="Wallpaper"
						playable={false}
						onRemove={() => ModDraft.update({wallpaper: null})}
						data-flx="mods.mod-maker.look.file-row"
					/>
				) : null}
				<div data-flx="mods.mod-maker.look.wallpaper">
					<Button
						variant="secondary"
						small
						onClick={() => void chooseWallpaper()}
						data-flx="mods.mod-maker.look.button.wallpaper"
					>
						{wallpaper ? 'Choose a different wallpaper' : 'Choose a wallpaper'}
					</Button>
				</div>
			</div>
		</SettingsSection>
	);
});

const AlertsPart: React.FC = observer(() => {
	const {sounds} = ModDraft.contents;
	const types = Object.keys(SOUND_LABELS) as Array<SoundType>;
	return (
		<SettingsSection
			id="mod-maker-alerts"
			title="Notification sounds and ringtones"
			description="Anything you leave out keeps its normal sound."
			data-flx="mods.mod-maker.alerts.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.mod-maker.alerts.stack">
				<Combobox<SoundType | ''>
					label="Add a sound for"
					value=""
					placeholder="Pick what it's for, then choose the file"
					options={types.filter((type) => !sounds[type]).map((type) => ({value: type, label: SOUND_LABELS[type]}))}
					onChange={(type) => {
						if (type === '') return;
						void pickAudio(false).then(([file]) => {
							if (file) ModDraft.setSound(type, pickedFile(file));
						});
					}}
					data-flx="mods.mod-maker.alerts.combobox"
				/>
				<div className={rowStyles.list} data-flx="mods.mod-maker.alerts.list">
					{types.map((type) => {
						const file = sounds[type];
						return file ? (
							<FileRow
								key={type}
								file={file}
								label={SOUND_LABELS[type]}
								onRemove={() => ModDraft.setSound(type, null)}
								data-flx="mods.mod-maker.alerts.file-row"
							/>
						) : null;
					})}
				</div>
			</div>
		</SettingsSection>
	);
});

interface InterfacePartProps {
	group: 'typing' | 'clicks';
	title: string;
	hint: string;
}

const InterfacePart: React.FC<InterfacePartProps> = observer(({group, title, hint}) => {
	const files = ModDraft.contents[group];
	const add = async () => {
		const picked = await pickAudio(true);
		if (picked.length > 0) ModDraft.update({[group]: [...ModDraft.contents[group], ...picked.map(pickedFile)]});
	};
	return (
		<SettingsSection
			id={`mod-maker-${group}`}
			title={title}
			description={hint}
			actions={
				<Button variant="secondary" small onClick={() => void add()} data-flx="mods.mod-maker.interface.button.add">
					Add sounds
				</Button>
			}
			data-flx="mods.mod-maker.interface.settings-section"
		>
			{files.length === 0 ? (
				<p className={rowStyles.note} data-flx="mods.mod-maker.interface.empty">
					No sounds added.
				</p>
			) : null}
			<div className={rowStyles.list} data-flx="mods.mod-maker.interface.list">
				{files.map((file) => (
					<FileRow
						key={file.id}
						file={file}
						label={KIND_LABELS[interfaceKindOf(file.name, group)]}
						onRemove={() =>
							ModDraft.update({[group]: ModDraft.contents[group].filter((other) => other.id !== file.id)})
						}
						data-flx="mods.mod-maker.interface.file-row"
					/>
				))}
			</div>
		</SettingsSection>
	);
});

function describeProblem(): string | null {
	const missing = [
		ModDraft.contents.name.trim() ? '' : 'a name',
		ModDraft.hasParts ? '' : 'at least one file or theme',
	];
	const list = missing.filter(Boolean).join(' and ');
	return list ? `Your mod still needs ${list}.` : null;
}

function describeSharing(bytes: number): string {
	if (bytes > SHARED_LIBRARY_BYTES) {
		return 'Too big for the shared library, which takes mods up to 60 MB. You can still send the file to a friend.';
	}
	if (bytes > GITHUB_UPLOAD_BYTES) {
		return "Too big for GitHub's upload page, which takes files up to 25 MB. Smaller MP3s usually fix that.";
	}
	return 'Small enough for the shared library.';
}

const FinishPart: React.FC = observer(() => {
	const [busy, setBusy] = useState<'save' | 'use' | null>(null);
	const [saved, setSaved] = useState<string | null>(null);
	const problem = describeProblem();
	const home = ModBuilds.state?.home;
	const run = async (kind: 'save' | 'use') => {
		setBusy(kind);
		try {
			const file = await writeModPackage(ModDraft.contents);
			if (kind === 'save') {
				downloadBlob(file, file.name);
				setSaved(file.name);
			} else {
				const mod = await Mods.importMod(file);
				ToastCommands.success(`${mod.name} is on. It's in your mods now.`);
			}
		} catch (error) {
			ToastCommands.error(
				error instanceof ModPackageError ? error.message : "Fluxer couldn't make this mod. Check your free disk space.",
			);
		} finally {
			setBusy(null);
		}
	};
	return (
		<SettingsSection id="mod-maker-finish" title="Finish" data-flx="mods.mod-maker.finish.settings-section">
			<div className={rowStyles.stack} data-flx="mods.mod-maker.finish.stack">
				<p className={rowStyles.note} role="status" data-flx="mods.mod-maker.finish.summary">
					{problem ?? `About ${formatSize(ModDraft.totalBytes)}. ${describeSharing(ModDraft.totalBytes)}`}
				</p>
				<div className={modStyles.filePicker} data-flx="mods.mod-maker.finish.buttons">
					<Button
						submitting={busy === 'save'}
						disabled={problem !== null || busy !== null}
						onClick={() => void run('save')}
						data-flx="mods.mod-maker.finish.button.save"
					>
						Save mod file
					</Button>
					<Button
						variant="secondary"
						submitting={busy === 'use'}
						disabled={problem !== null || busy !== null}
						onClick={() => void run('use')}
						data-flx="mods.mod-maker.finish.button.use"
					>
						Use it on this device
					</Button>
				</div>
				{saved ? (
					<div className={styles.saved} data-flx="mods.mod-maker.finish.saved">
						<p className={rowStyles.note} data-flx="mods.mod-maker.finish.saved-text">
							{`Your mod file is called ${saved}. To share it, upload that file to your shared library. Anyone can download what's in it, so only use music you made or have permission to share.`}
						</p>
						{home && ModDraft.totalBytes <= GITHUB_UPLOAD_BYTES ? (
							<Button
								variant="secondary"
								small
								onClick={() => void openExternalUrl(`https://github.com/${home}/upload/main/${SHARED_LIBRARY_FOLDER}`)}
								data-flx="mods.mod-maker.finish.button.share"
							>
								Open the upload page
							</Button>
						) : null}
					</div>
				) : null}
			</div>
		</SettingsSection>
	);
});

function confirmClear(): void {
	ModalCommands.push(
		modal(() => (
			<ConfirmModal
				title="Start over?"
				description="This empties the mod you're making. Your original files and any mods you already saved are not touched."
				primaryText="Start over"
				primaryVariant="danger"
				secondaryText="Cancel"
				onPrimary={() => ModDraft.clear()}
				data-flx="mods.mod-maker.confirm-clear.confirm-modal"
			/>
		)),
	);
}

/** Puts a mod together from picked files, in place of writing mod.json by hand. */
export const ModMaker: React.FC = observer(() => {
	const top = useRef<HTMLDivElement | null>(null);
	const {contents, editing, isEmpty} = ModDraft;
	useEffect(() => {
		const container = top.current?.closest('[data-settings-scroll-container]');
		container?.scrollTo({top: 0});
		// The other Mods sections aren't on the page while this is open, so going to one leaves this screen.
		const unsubscribe = ComponentBus.subscribe('USER_SETTINGS_TAB_SELECT', (args?: unknown) => {
			const {section} = (args ?? {}) as {section?: string};
			if (section && section !== MAKER_SECTION) ModDraft.closeScreen();
		});
		return () => {
			unsubscribe();
			preview.stop();
			container?.scrollTo({top: 0});
		};
	}, []);
	return (
		<>
			<div ref={top} className={styles.top} data-flx="mods.mod-maker.top">
				<Button
					variant="secondary"
					small
					leftIcon={<ArrowLeftIcon size={remFromPx(16)} data-flx="mods.mod-maker.arrow-left-icon" />}
					onClick={ModDraft.closeScreen}
					data-flx="mods.mod-maker.button.back"
				>
					Back to mods
				</Button>
				<Button
					variant="secondary"
					small
					disabled={isEmpty}
					onClick={confirmClear}
					data-flx="mods.mod-maker.button.clear"
				>
					Start over
				</Button>
			</div>
			<SettingsSection
				id={MAKER_SECTION}
				title={editing ? `Edit ${editing}` : 'Make a mod'}
				description="Add only the parts you want. What you pick stays here until you close Fluxer."
				data-flx="mods.mod-maker.about.settings-section"
			>
				<div className={rowStyles.stack} data-flx="mods.mod-maker.about.stack">
					<Input
						label="Name"
						value={contents.name}
						maxLength={60}
						onChange={(event) => ModDraft.update({name: event.target.value})}
						data-flx="mods.mod-maker.about.input.name"
					/>
					<div className={styles.pair} data-flx="mods.mod-maker.about.pair">
						<Input
							label="Made by"
							value={contents.author}
							maxLength={60}
							onChange={(event) => ModDraft.update({author: event.target.value})}
							data-flx="mods.mod-maker.about.input.author"
						/>
						<Input
							label="Version"
							value={contents.version}
							maxLength={20}
							onChange={(event) => ModDraft.update({version: event.target.value})}
							data-flx="mods.mod-maker.about.input.version"
						/>
					</div>
					<Textarea
						label="Description"
						value={contents.description}
						maxLength={200}
						onChange={(event) => ModDraft.update({description: event.target.value})}
						data-flx="mods.mod-maker.about.textarea.description"
					/>
				</div>
			</SettingsSection>
			<MusicPart data-flx="mods.mod-maker.music-part" />
			<LookPart data-flx="mods.mod-maker.look-part" />
			<AlertsPart data-flx="mods.mod-maker.alerts-part" />
			<InterfacePart
				group="typing"
				title="Typing sounds"
				hint="Files with space, enter or backspace in the name go to those keys. The rest are used for every other key."
				data-flx="mods.mod-maker.typing-part"
			/>
			<InterfacePart
				group="clicks"
				title="Selection sounds"
				hint="Files with on, off or hover in the name are used for those. The rest play when you select something."
				data-flx="mods.mod-maker.clicks-part"
			/>
			<FinishPart data-flx="mods.mod-maker.finish-part" />
		</>
	);
});
