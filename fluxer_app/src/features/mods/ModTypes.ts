// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AmbientPresetName} from '@app/features/mods/engine/AmbientEngine';
import type {InterfaceSoundKind, InterfaceSoundPreset} from '@app/features/mods/engine/InterfaceSoundPresets';
import type {SoundType} from '@app/features/notification/utils/SoundUtils';

export type ModTrackSource =
	| {kind: 'file'; blob: Blob}
	| {kind: 'url'; url: string}
	| {kind: 'generated'; preset: AmbientPresetName};

export interface ModTrack {
	id: string;
	title: string;
	source: ModTrackSource;
}

export type ModSound = {blob: Blob} | {url: string};

export type InterfaceSoundSet =
	| {kind: 'preset'; preset: InterfaceSoundPreset}
	| {kind: 'files'; id: string; files: Partial<Record<InterfaceSoundKind, Array<Blob>>>};

export type InterfaceSoundChoice = 'mod' | 'off' | 'own' | InterfaceSoundPreset;

export type ScreenEffect = 'none' | 'scanlines' | 'grain' | 'vignette';

export type ModAssetId = 'typing' | 'clicks' | 'wallpaper';

export interface ModAsset {
	id: ModAssetId;
	revision: string;
	files: Array<{name: string; blob: Blob}>;
}

export interface Mod {
	id: string;
	name: string;
	author: string;
	version: string;
	description: string;
	themeCss: string | null;
	tracks: Array<ModTrack>;
	sounds: Partial<Record<SoundType, ModSound>>;
	typing?: InterfaceSoundSet;
	clicks?: InterfaceSoundSet;
	wallpaper?: Blob;
	/** The theme draws layers behind the app that shift with the mouse. */
	hasScene?: boolean;
	builtIn: boolean;
}

export type ModPart = 'music' | 'theme' | 'sounds' | 'interface' | 'wallpaper';
