// SPDX-License-Identifier: AGPL-3.0-or-later

import {extensionForType, titleFromPath} from '@app/features/mods/ModPackage';
import type {InterfaceSoundSet, Mod} from '@app/features/mods/ModTypes';
import type {DraftTrack, ModDraftContents, PickedFile} from '@app/features/mods/maker/ModPackageWriter';
import type {SoundType} from '@app/features/notification/utils/SoundUtils';
import {randomUuid} from '@app/features/platform/utils/RandomUuid';
import {makeAutoObservable} from 'mobx';

const EMPTY: ModDraftContents = {
	name: '',
	author: '',
	version: '1.0',
	description: '',
	theme: null,
	tracks: [],
	sounds: {},
	typing: [],
	clicks: [],
	wallpaper: null,
};

export function pickedFile(file: File): PickedFile {
	return {id: randomUuid(), name: file.name, blob: file};
}

function fromBlob(base: string, blob: Blob): PickedFile {
	return {id: randomUuid(), name: `${base}.${extensionForType(blob.type) ?? 'bin'}`, blob};
}

function fromSoundSet(set: InterfaceSoundSet | undefined): Array<PickedFile> {
	if (set?.kind !== 'files') return [];
	return Object.entries(set.files).flatMap(([kind, blobs]) =>
		blobs.map((blob, index) => fromBlob(blobs.length > 1 ? `${kind}-${index + 1}` : kind, blob)),
	);
}

/** "1.4" becomes "1.5", so friends can tell a changed mod from the one they have. */
function nextVersion(version: string): string {
	return version.replace(/\d+(?=\D*$)/, (last) => String(Number(last) + 1)) || '1.0';
}

/** The mod being put together. It outlives the settings window, so closing settings doesn't lose anything. */
class ModDraft {
	contents: ModDraftContents = EMPTY;
	isOpen = false;
	/** The name of the mod this started from. */
	editing: string | null = null;

	constructor() {
		makeAutoObservable(this, {}, {autoBind: true});
	}

	get hasParts(): boolean {
		const {theme, tracks, sounds, typing, clicks, wallpaper} = this.contents;
		return Boolean(theme || tracks.length || Object.keys(sounds).length || typing.length || clicks.length || wallpaper);
	}

	get isEmpty(): boolean {
		return !this.hasParts && !this.contents.name.trim();
	}

	get totalBytes(): number {
		const {theme, tracks, sounds, typing, clicks, wallpaper} = this.contents;
		const files = [...tracks, ...Object.values(sounds), ...typing, ...clicks, ...(wallpaper ? [wallpaper] : [])];
		return files.reduce((total, file) => total + file.blob.size, theme?.css.length ?? 0);
	}

	openScreen(): void {
		this.isOpen = true;
	}

	closeScreen(): void {
		this.isOpen = false;
	}

	update(changes: Partial<ModDraftContents>): void {
		this.contents = {...this.contents, ...changes};
	}

	clear(): void {
		this.contents = EMPTY;
		this.editing = null;
	}

	edit(mod: Mod): void {
		const sounds: Partial<Record<SoundType, PickedFile>> = {};
		for (const [type, sound] of Object.entries(mod.sounds)) {
			if ('blob' in sound) sounds[type as SoundType] = fromBlob(type, sound.blob);
		}
		this.contents = {
			name: mod.name,
			author: mod.author,
			version: nextVersion(mod.version),
			description: mod.description,
			theme: mod.themeCss ? {name: `${mod.name} theme`, css: mod.themeCss} : null,
			tracks: mod.tracks.flatMap(
				(track): Array<DraftTrack> =>
					track.source.kind === 'file' ? [{...fromBlob(track.title, track.source.blob), title: track.title}] : [],
			),
			sounds,
			typing: fromSoundSet(mod.typing),
			clicks: fromSoundSet(mod.clicks),
			wallpaper: mod.wallpaper ? fromBlob('wallpaper', mod.wallpaper) : null,
		};
		this.editing = mod.name;
		this.isOpen = true;
	}

	addTracks(files: ReadonlyArray<File>): void {
		const added = files.map((file) => ({...pickedFile(file), title: titleFromPath(file.name)}));
		this.update({tracks: [...this.contents.tracks, ...added]});
	}

	renameTrack(id: string, title: string): void {
		this.update({tracks: this.contents.tracks.map((track) => (track.id === id ? {...track, title} : track))});
	}

	moveTrackUp(id: string): void {
		const tracks = [...this.contents.tracks];
		const index = tracks.findIndex((track) => track.id === id);
		const [track] = index > 0 ? tracks.splice(index, 1) : [];
		if (track) this.update({tracks: [...tracks.slice(0, index - 1), track, ...tracks.slice(index - 1)]});
	}

	removeTrack(id: string): void {
		this.update({tracks: this.contents.tracks.filter((track) => track.id !== id)});
	}

	setSound(type: SoundType, file: PickedFile | null): void {
		const {[type]: _previous, ...others} = this.contents.sounds;
		this.update({sounds: file ? {...others, [type]: file} : others});
	}
}

export default new ModDraft();
