// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AmbientPresetName} from '@app/features/mods/engine/AmbientEngine';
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

export interface Mod {
	id: string;
	name: string;
	author: string;
	version: string;
	description: string;
	themeCss: string | null;
	tracks: Array<ModTrack>;
	sounds: Partial<Record<SoundType, ModSound>>;
	builtIn: boolean;
}

export type ModPart = 'music' | 'theme' | 'sounds';
