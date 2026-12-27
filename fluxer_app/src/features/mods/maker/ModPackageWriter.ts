// SPDX-License-Identifier: AGPL-3.0-or-later

import type {InterfaceSoundKind} from '@app/features/mods/engine/InterfaceSoundPresets';
import {
	extensionForType,
	interfaceKindOf,
	MANIFEST_NAME,
	MAX_CSS_BYTES,
	MAX_ZIP_BYTES,
	ModPackageError,
} from '@app/features/mods/ModPackage';
import type {SoundType} from '@app/features/notification/utils/SoundUtils';
import {strToU8, type Zippable, zip} from 'fflate';

export interface PickedFile {
	id: string;
	name: string;
	blob: Blob;
}

export interface DraftTrack extends PickedFile {
	title: string;
}

export interface ModDraftContents {
	name: string;
	author: string;
	version: string;
	description: string;
	theme: {name: string; css: string} | null;
	tracks: ReadonlyArray<DraftTrack>;
	sounds: Partial<Record<SoundType, PickedFile>>;
	typing: ReadonlyArray<PickedFile>;
	clicks: ReadonlyArray<PickedFile>;
	wallpaper: PickedFile | null;
}

/** A plain file name that works on every system and in a web address. */
export function safeFileName(text: string, fallback: string): string {
	const name = text
		.normalize('NFKD')
		.replace(/[\u0300-\u036f]/g, '')
		.toLowerCase()
		.replace(/[^a-z0-9]+/g, '-')
		.replace(/^-+|-+$/g, '')
		.slice(0, 60);
	return name || fallback;
}

function extensionOf(file: PickedFile): string {
	const ending = /\.([a-z0-9]+)$/i.exec(file.name)?.[1]?.toLowerCase();
	return ending ?? extensionForType(file.blob.type) ?? 'bin';
}

export async function writeModPackage(draft: ModDraftContents): Promise<File> {
	const files: Zippable = {};
	const used = new Set<string>();
	const add = async (folder: string, base: string, file: PickedFile): Promise<string> => {
		const extension = extensionOf(file);
		let path = `${folder}${base}.${extension}`;
		for (let copy = 2; used.has(path); copy++) path = `${folder}${base}-${copy}.${extension}`;
		used.add(path);
		// Music and pictures are already compressed, so squeezing them again only wastes time.
		files[path] = [new Uint8Array(await file.blob.arrayBuffer()), {level: 0}];
		return path;
	};
	const addInterfaceSounds = async (group: 'typing' | 'clicks', folder: string) => {
		const paths: Partial<Record<InterfaceSoundKind, Array<string>>> = {};
		for (const file of draft[group]) {
			const kind = interfaceKindOf(file.name, group);
			paths[kind] = [...(paths[kind] ?? []), await add(folder, kind, file)];
		}
		return Object.keys(paths).length > 0 ? paths : undefined;
	};

	const music: Array<{title: string; file: string}> = [];
	for (const track of draft.tracks) {
		const title = track.title.trim() || 'Untitled';
		music.push({title, file: await add('music/', safeFileName(title, 'track'), track)});
	}
	const sounds: Record<string, string> = {};
	for (const [type, file] of Object.entries(draft.sounds)) sounds[type] = await add('sounds/', type, file);
	const typing = await addInterfaceSounds('typing', 'keys/');
	const clicks = await addInterfaceSounds('clicks', 'clicks/');
	const wallpaper = draft.wallpaper ? await add('', 'wallpaper', draft.wallpaper) : undefined;
	if (draft.theme) {
		const css = strToU8(draft.theme.css);
		if (css.length > MAX_CSS_BYTES)
			throw new ModPackageError('This theme is larger than 2 MB. Use smaller pictures in it.');
		files['theme.css'] = css;
	}
	const manifest = {
		name: draft.name.trim(),
		author: draft.author.trim() || undefined,
		version: draft.version.trim() || undefined,
		description: draft.description.trim() || undefined,
		theme: draft.theme ? 'theme.css' : undefined,
		music: music.length > 0 ? music : undefined,
		sounds: Object.keys(sounds).length > 0 ? sounds : undefined,
		typing,
		clicks,
		wallpaper,
	};
	files[MANIFEST_NAME] = strToU8(JSON.stringify(manifest, null, 2));
	const zipped = await new Promise<Uint8Array>((resolve, reject) => {
		zip(files, {level: 6}, (error, data) => (error ? reject(error) : resolve(data)));
	});
	if (zipped.length > MAX_ZIP_BYTES) throw new ModPackageError('This mod is too large. Mod files can be up to 200 MB.');
	return new File([zipped.slice()], `${safeFileName(draft.name, 'mod')}.zip`, {type: 'application/zip'});
}
