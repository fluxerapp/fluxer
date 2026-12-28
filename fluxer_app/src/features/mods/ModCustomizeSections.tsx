// SPDX-License-Identifier: AGPL-3.0-or-later

import {SettingsSection} from '@app/features/app/components/dialogs/shared/SettingsSection';
import {openFilePicker} from '@app/features/messaging/utils/FilePickerUtils';
import type {InterfaceSoundKind} from '@app/features/mods/engine/InterfaceSoundPresets';
import InterfaceSounds from '@app/features/mods/engine/InterfaceSounds';
import {isSupportedAudioFile, wallpaperTypeOf} from '@app/features/mods/ModPackage';
import {
	AUDIO_ACCEPT,
	formatVolume,
	NOT_AUDIO_MESSAGE,
	NOT_WALLPAPER_MESSAGE,
	WALLPAPER_ACCEPT,
} from '@app/features/mods/ModSettingsShared';
import styles from '@app/features/mods/ModsTab.module.css';
import type {InterfaceSoundChoice, InterfaceSoundSet, ScreenEffect} from '@app/features/mods/ModTypes';
import Mods from '@app/features/mods/state/Mods';
import rowStyles from '@app/features/theme_settings/ThemesTab.module.css';
import {Button} from '@app/features/ui/button/Button';
import * as ToastCommands from '@app/features/ui/commands/ToastCommands';
import {ColorPickerField} from '@app/features/ui/components/form/ColorPickerField';
import {Combobox, type ComboboxOption} from '@app/features/ui/components/form/FormCombobox';
import {Switch} from '@app/features/ui/components/form/FormSwitch';
import {Slider} from '@app/features/ui/components/Slider';
import {observer} from 'mobx-react-lite';
import type React from 'react';

const DEFAULT_ACCENT = 0x4641d9;
const MAX_WALLPAPER_BYTES = 100 * 1024 * 1024;
const SAVE_FAILED_MESSAGE = "Fluxer couldn't save this file. Check your free disk space.";
const SOUND_OPTIONS: ReadonlyArray<ComboboxOption<InterfaceSoundChoice>> = [
	{value: 'mod', label: 'Match my mod'},
	{value: 'mechanical', label: 'Mechanical'},
	{value: 'soft', label: 'Soft'},
	{value: 'typewriter', label: 'Typewriter'},
	{value: 'terminal', label: 'Terminal'},
	{value: 'glass', label: 'Glass'},
	{value: 'bubbles', label: 'Bubbles'},
	{value: 'own', label: 'My own files'},
	{value: 'off', label: 'Off'},
];
const EFFECT_OPTIONS: ReadonlyArray<ComboboxOption<ScreenEffect>> = [
	{value: 'none', label: 'None'},
	{value: 'scanlines', label: 'Scan lines'},
	{value: 'grain', label: 'Film grain'},
	{value: 'vignette', label: 'Dark edges'},
];
const TYPING_PREVIEW: ReadonlyArray<InterfaceSoundKind> = ['key', 'key', 'key', 'space', 'key', 'key', 'enter'];
const CLICK_PREVIEW: ReadonlyArray<InterfaceSoundKind> = ['select', 'on', 'off'];
const formatPixels = (value: number): string => `${Math.round(value)}px`;

async function pickSounds(group: 'typing' | 'clicks'): Promise<void> {
	const files = await openFilePicker({multiple: true, accept: AUDIO_ACCEPT});
	if (files.length === 0) return;
	const supported = files.filter((file) => isSupportedAudioFile(file.name));
	if (supported.length === 0) {
		ToastCommands.error(NOT_AUDIO_MESSAGE);
		return;
	}
	try {
		await Mods.setAsset(group, supported);
	} catch {
		ToastCommands.error(SAVE_FAILED_MESSAGE);
	}
}

async function pickWallpaper(): Promise<void> {
	const [file] = await openFilePicker({accept: WALLPAPER_ACCEPT});
	if (!file) return;
	if (!wallpaperTypeOf(file.name)) {
		ToastCommands.error(NOT_WALLPAPER_MESSAGE);
		return;
	}
	if (file.size > MAX_WALLPAPER_BYTES) {
		ToastCommands.error('This wallpaper is too large. Use a file under 100 MB.');
		return;
	}
	try {
		await Mods.setAsset('wallpaper', [file]);
	} catch {
		ToastCommands.error(SAVE_FAILED_MESSAGE);
	}
}

interface SoundPickerProps {
	group: 'typing' | 'clicks';
	label: string;
	choice: InterfaceSoundChoice;
	set: InterfaceSoundSet | null;
	volume: number;
	preview: ReadonlyArray<InterfaceSoundKind>;
	uploadHint: string;
	onChoice: (choice: InterfaceSoundChoice) => void;
	onVolume: (volume: number) => void;
}

const SoundPicker: React.FC<SoundPickerProps> = observer(
	({group, label, choice, set, volume, preview, uploadHint, onChoice, onVolume}) => {
		const files = Mods.asset(group)?.files ?? [];
		return (
			<div className={rowStyles.stack} data-flx="mods.mod-customize-sections.sound-picker.stack">
				<Combobox<InterfaceSoundChoice>
					label={label}
					value={choice}
					options={SOUND_OPTIONS}
					onChange={onChoice}
					isSearchable={false}
					data-flx="mods.mod-customize-sections.sound-picker.combobox"
				/>
				{choice === 'mod' && !set ? (
					<p className={rowStyles.note} data-flx="mods.mod-customize-sections.sound-picker.no-mod-sounds">
						Your current mod doesn't have these sounds, so this stays silent.
					</p>
				) : null}
				{choice === 'own' ? (
					<div className={styles.filePicker} data-flx="mods.mod-customize-sections.sound-picker.file-picker">
						<Button
							variant="secondary"
							small
							onClick={() => void pickSounds(group)}
							data-flx="mods.mod-customize-sections.sound-picker.button.choose-files"
						>
							Choose files
						</Button>
						<span className={rowStyles.rowDescription} data-flx="mods.mod-customize-sections.sound-picker.file-summary">
							{files.length > 0 ? files.map((file) => file.name).join(', ') : uploadHint}
						</span>
					</div>
				) : null}
				<Slider
					value={volume}
					defaultValue={volume}
					factoryDefaultValue={50}
					minValue={0}
					maxValue={100}
					step={1}
					markers={[0, 25, 50, 75, 100]}
					disabled={!set}
					ariaLabel={`${label} volume`}
					onMarkerRender={formatVolume}
					onValueRender={formatVolume}
					onValueChange={onVolume}
					data-flx="mods.mod-customize-sections.sound-picker.slider"
				/>
				<div data-flx="mods.mod-customize-sections.sound-picker.preview">
					<Button
						variant="secondary"
						small
						disabled={!set}
						aria-label={`Preview ${label.toLowerCase()}`}
						onClick={() => InterfaceSounds.preview(set, volume, preview)}
						data-flx="mods.mod-customize-sections.sound-picker.button.preview"
					>
						Preview
					</Button>
				</div>
			</div>
		);
	},
);

export const ModFeelSection: React.FC = observer(() => {
	const {settings, typingSet, clickSet} = Mods;
	return (
		<SettingsSection
			id="mods-feel"
			title="Typing and selection sounds"
			description="Only you hear these, unless your speakers are loud enough for your mic."
			data-flx="mods.mod-customize-sections.mod-feel-section.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.mod-customize-sections.mod-feel-section.stack">
				<SoundPicker
					group="typing"
					label="Typing sound"
					choice={settings.typingSound}
					set={typingSet}
					volume={settings.typingVolume}
					preview={TYPING_PREVIEW}
					uploadHint="Pick several for variety. Files with “space”, “enter” or “backspace” in the name go to those keys."
					onChoice={(typingSound) => Mods.update({typingSound})}
					onVolume={(typingVolume) => Mods.update({typingVolume})}
					data-flx="mods.mod-customize-sections.mod-feel-section.sound-picker"
				/>
				<SoundPicker
					group="clicks"
					label="Selection sound"
					choice={settings.clickSound}
					set={clickSet}
					volume={settings.clickVolume}
					preview={CLICK_PREVIEW}
					uploadHint="Files with “on”, “off” or “hover” in the name go to switches and hovering."
					onChoice={(clickSound) => Mods.update({clickSound})}
					onVolume={(clickVolume) => Mods.update({clickVolume})}
					data-flx="mods.mod-customize-sections.mod-feel-section.sound-picker--2"
				/>
				<Switch
					label="Vary the sounds randomly"
					description="Every key press gets a slightly different pitch and tone. Turn this off to hear the same sound each time."
					value={settings.varySounds}
					onChange={(varySounds) => Mods.update({varySounds})}
					data-flx="mods.mod-customize-sections.mod-feel-section.switch.vary-sounds"
				/>
				{settings.varySounds ? (
					<>
						<p className={rowStyles.fieldLabel} data-flx="mods.mod-customize-sections.mod-feel-section.vary-label">
							How much typing sounds vary
						</p>
						<Slider
							value={settings.varyAmount}
							defaultValue={settings.varyAmount}
							factoryDefaultValue={50}
							minValue={10}
							maxValue={100}
							step={1}
							markers={[10, 50, 100]}
							disabled={!typingSet}
							ariaLabel="How much typing sounds vary"
							onMarkerRender={formatVolume}
							onValueRender={formatVolume}
							onValueChange={(varyAmount) => Mods.update({varyAmount})}
							data-flx="mods.mod-customize-sections.mod-feel-section.slider.vary-amount"
						/>
					</>
				) : null}
				<Switch
					label="Play a quiet sound when hovering"
					description="Uses your selection sound as the pointer moves over buttons and channels."
					value={settings.hoverSounds}
					onChange={(hoverSounds) => Mods.update({hoverSounds})}
					data-flx="mods.mod-customize-sections.mod-feel-section.switch.hover"
				/>
				<Switch
					label="Stay silent during voice calls"
					description="Keeps typing and selection sounds out of your mic."
					value={settings.quietInCalls}
					onChange={(quietInCalls) => Mods.update({quietInCalls})}
					data-flx="mods.mod-customize-sections.mod-feel-section.switch.quiet-in-calls"
				/>
			</div>
		</SettingsSection>
	);
});

export const ModLookSection: React.FC = observer(() => {
	const {settings, wallpaper} = Mods;
	const own = Mods.asset('wallpaper');
	return (
		<SettingsSection
			id="mods-look"
			title="Look"
			description="These sit on top of whichever mod or theme you use."
			data-flx="mods.mod-customize-sections.mod-look-section.settings-section"
		>
			<div className={rowStyles.stack} data-flx="mods.mod-customize-sections.mod-look-section.stack">
				<ColorPickerField
					label="Accent color"
					description={
						settings.accentColor === null
							? 'Pick a color for buttons, switches and highlights. Until then, your theme decides.'
							: 'Used for buttons, switches and highlights. Reset it to go back to your theme.'
					}
					value={settings.accentColor ?? DEFAULT_ACCENT}
					defaultValue={DEFAULT_ACCENT}
					isDefaultValue={settings.accentColor === null}
					onReset={() => Mods.update({accentColor: null})}
					onChange={(accentColor) => Mods.update({accentColor})}
					data-flx="mods.mod-customize-sections.mod-look-section.color-picker-field"
				/>
				<p className={rowStyles.fieldLabel} data-flx="mods.mod-customize-sections.mod-look-section.wallpaper-label">
					Chat wallpaper
				</p>
				<div className={styles.filePicker} data-flx="mods.mod-customize-sections.mod-look-section.file-picker">
					<Button
						variant="secondary"
						small
						onClick={() => void pickWallpaper()}
						data-flx="mods.mod-customize-sections.mod-look-section.button.choose-wallpaper"
					>
						{own ? 'Change wallpaper' : 'Choose wallpaper'}
					</Button>
					{own ? (
						<Button
							variant="secondary"
							small
							onClick={() => void Mods.deleteAsset('wallpaper')}
							data-flx="mods.mod-customize-sections.mod-look-section.button.remove-wallpaper"
						>
							Remove
						</Button>
					) : null}
					<span
						className={rowStyles.rowDescription}
						data-flx="mods.mod-customize-sections.mod-look-section.wallpaper-name"
					>
						{own?.files[0]?.name ?? 'A picture, GIF or silent video behind your messages.'}
					</span>
				</div>
				{wallpaper ? (
					<>
						<p className={rowStyles.fieldLabel} data-flx="mods.mod-customize-sections.mod-look-section.dim-label">
							Fade wallpaper
						</p>
						<Slider
							value={settings.wallpaperDim}
							defaultValue={settings.wallpaperDim}
							factoryDefaultValue={55}
							minValue={0}
							maxValue={90}
							step={1}
							markers={[0, 30, 60, 90]}
							ariaLabel="Fade wallpaper"
							onMarkerRender={formatVolume}
							onValueRender={formatVolume}
							onValueChange={(wallpaperDim) => Mods.update({wallpaperDim})}
							data-flx="mods.mod-customize-sections.mod-look-section.slider.dim"
						/>
						<p className={rowStyles.fieldLabel} data-flx="mods.mod-customize-sections.mod-look-section.blur-label">
							Blur wallpaper
						</p>
						<Slider
							value={settings.wallpaperBlur}
							defaultValue={settings.wallpaperBlur}
							factoryDefaultValue={0}
							minValue={0}
							maxValue={24}
							step={1}
							markers={[0, 8, 16, 24]}
							ariaLabel="Blur wallpaper"
							onMarkerRender={formatPixels}
							onValueRender={formatPixels}
							onValueChange={(wallpaperBlur) => Mods.update({wallpaperBlur})}
							data-flx="mods.mod-customize-sections.mod-look-section.slider.blur"
						/>
					</>
				) : null}
				{Mods.hasScene ? (
					<>
						<Switch
							label="Move the background with my mouse"
							description="Panels and the light behind them drift at different speeds. Always off when reduced motion is on."
							value={settings.parallax}
							onChange={(parallax) => Mods.update({parallax})}
							data-flx="mods.mod-customize-sections.mod-look-section.switch.parallax"
						/>
						<Switch
							label="Shine light where my mouse is"
							description="Panels, buttons and switches catch light as the mouse passes. Always off when reduced motion is on."
							value={settings.cursorLight}
							onChange={(cursorLight) => Mods.update({cursorLight})}
							data-flx="mods.mod-customize-sections.mod-look-section.switch.cursor-light"
						/>
					</>
				) : null}
				<Combobox<ScreenEffect>
					label="Screen effect"
					value={settings.screenEffect}
					options={EFFECT_OPTIONS}
					onChange={(screenEffect) => Mods.update({screenEffect})}
					isSearchable={false}
					data-flx="mods.mod-customize-sections.mod-look-section.combobox.screen-effect"
				/>
			</div>
		</SettingsSection>
	);
});
