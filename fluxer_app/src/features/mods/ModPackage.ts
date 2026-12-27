// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ClickKind, InterfaceSoundKind, KeyKind} from '@app/features/mods/engine/InterfaceSoundPresets';
import type {InterfaceSoundSet, Mod, ModSound, ModTrack} from '@app/features/mods/ModTypes';
import {SoundType} from '@app/features/notification/utils/SoundUtils';
import {randomUuid} from '@app/features/platform/utils/RandomUuid';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {strFromU8, unzip} from 'fflate';

export const MANIFEST_NAME = 'mod.json';
export const MAX_ZIP_BYTES = 200 * 1024 * 1024;
const MAX_UNPACKED_BYTES = 300 * 1024 * 1024;
export const MAX_CSS_BYTES = 2 * 1024 * 1024;
const MAX_CSS_ASSET_BYTES = 8 * 1024 * 1024;
const AUDIO_TYPES: Readonly<Record<string, string>> = {
	mp3: 'audio/mpeg',
	ogg: 'audio/ogg',
	opus: 'audio/ogg',
	wav: 'audio/wav',
	m4a: 'audio/mp4',
	aac: 'audio/aac',
	flac: 'audio/flac',
	webm: 'audio/webm',
};
const CSS_ASSET_TYPES: Readonly<Record<string, string>> = {
	png: 'image/png',
	jpg: 'image/jpeg',
	jpeg: 'image/jpeg',
	gif: 'image/gif',
	webp: 'image/webp',
	avif: 'image/avif',
	svg: 'image/svg+xml',
	woff2: 'font/woff2',
	woff: 'font/woff',
	ttf: 'font/ttf',
	otf: 'font/otf',
};
const WALLPAPER_TYPES: Readonly<Record<string, string>> = {
	png: 'image/png',
	jpg: 'image/jpeg',
	jpeg: 'image/jpeg',
	gif: 'image/gif',
	webp: 'image/webp',
	avif: 'image/avif',
	mp4: 'video/mp4',
	webm: 'video/webm',
};
const KEY_KINDS: ReadonlyArray<KeyKind> = ['key', 'space', 'enter', 'backspace'];
const CLICK_KINDS: ReadonlyArray<ClickKind> = ['select', 'on', 'off', 'hover'];
const CSS_URL_PATTERN = /url\(\s*(['"]?)(?![a-z][a-z0-9+.-]*:|\/\/|#)([^'")]+)\1\s*\)/gi;
const SOUND_TYPES: ReadonlySet<string> = new Set(Object.values(SoundType));

export class ModPackageError extends Error {
	constructor(message: string) {
		super(message);
		this.name = 'ModPackageError';
	}
}

function extensionOf(path: string): string {
	return path.split('.').pop()?.toLowerCase() ?? '';
}

export function titleFromPath(path: string): string {
	const name = path.split('/').pop() ?? path;
	return (
		name
			.replace(/\.[^.]+$/, '')
			.replace(/[_-]+/g, ' ')
			.trim() || name
	);
}

export function isSupportedAudioFile(name: string): boolean {
	return extensionOf(name) in AUDIO_TYPES;
}

export function wallpaperTypeOf(name: string): string | null {
	return WALLPAPER_TYPES[extensionOf(name)] ?? null;
}

/** Finds a file ending for a sound or picture that only has a type, such as one read back out of an imported mod. */
export function extensionForType(type: string): string | null {
	const known = [...Object.entries(AUDIO_TYPES), ...Object.entries(WALLPAPER_TYPES)];
	return known.find(([, candidate]) => candidate === type)?.[0] ?? null;
}

/** Reads what a sound is for from its file name: "space.wav" is the space bar, and unmatched names are ordinary keys. */
export function interfaceKindOf(name: string, group: 'typing' | 'clicks'): InterfaceSoundKind {
	const kinds: ReadonlyArray<InterfaceSoundKind> = group === 'typing' ? KEY_KINDS : CLICK_KINDS;
	const words = name
		.toLowerCase()
		.replace(/\.[^.]+$/, '')
		.split(/[^a-z]+/);
	return kinds.find((candidate) => words.includes(candidate)) ?? (group === 'typing' ? 'key' : 'select');
}

export function groupInterfaceFiles(
	files: ReadonlyArray<{name: string; blob: Blob}>,
	group: 'typing' | 'clicks',
): Partial<Record<InterfaceSoundKind, Array<Blob>>> {
	const grouped: Partial<Record<InterfaceSoundKind, Array<Blob>>> = {};
	for (const file of files) {
		const kind = interfaceKindOf(file.name, group);
		grouped[kind] = [...(grouped[kind] ?? []), file.blob];
	}
	return grouped;
}

export function trackFromFile(file: File): ModTrack {
	return {id: randomUuid(), title: titleFromPath(file.name), source: {kind: 'file', blob: file}};
}

function unzipFiles(data: Uint8Array): Promise<Map<string, Uint8Array>> {
	let unpackedBytes = 0;
	let tooLarge = false;
	return new Promise((resolve, reject) => {
		unzip(
			data,
			{
				filter: (entry) => {
					if (entry.name.endsWith('/') || entry.name.startsWith('__MACOSX/')) return false;
					unpackedBytes += entry.originalSize;
					if (unpackedBytes > MAX_UNPACKED_BYTES) tooLarge = true;
					return !tooLarge;
				},
			},
			(error, files) => {
				if (tooLarge) reject(new ModPackageError('This mod is too large. Mods can hold up to 300 MB.'));
				else if (error) reject(new ModPackageError("This file isn't a zip that Fluxer can open."));
				else resolve(new Map(Object.entries(files).map(([name, bytes]) => [name.replace(/\\/g, '/'), bytes])));
			},
		);
	});
}

function toBase64(bytes: Uint8Array): string {
	let binary = '';
	for (let i = 0; i < bytes.length; i += 0x8000) {
		binary += String.fromCharCode(...bytes.subarray(i, i + 0x8000));
	}
	return btoa(binary);
}

function normalizePath(path: string): string {
	const parts: Array<string> = [];
	for (const part of path.split('/')) {
		if (part === '' || part === '.') continue;
		if (part === '..') parts.pop();
		else parts.push(part);
	}
	return parts.join('/');
}

function readText(value: unknown, maxLength: number): string {
	return typeof value === 'string' ? value.trim().slice(0, maxLength) : '';
}

export async function readModPackage(file: File): Promise<Mod> {
	if (file.size > MAX_ZIP_BYTES) {
		throw new ModPackageError('This mod is too large. Mod files can be up to 200 MB.');
	}
	const files = await unzipFiles(new Uint8Array(await file.arrayBuffer()));
	const manifestPath = [...files.keys()]
		.filter((name) => name === MANIFEST_NAME || name.endsWith(`/${MANIFEST_NAME}`))
		.sort((a, b) => a.length - b.length)[0];
	if (!manifestPath) {
		throw new ModPackageError('This zip has no mod.json, so Fluxer cannot tell what is in it.');
	}
	const root = manifestPath.slice(0, -MANIFEST_NAME.length);
	let manifest: unknown;
	try {
		manifest = JSON.parse(strFromU8(files.get(manifestPath) ?? new Uint8Array()).replace(/^\uFEFF/, ''));
	} catch {
		throw new ModPackageError('The mod.json in this zip has a typo and cannot be read. Check commas and quotes.');
	}
	if (!isRecord(manifest)) throw new ModPackageError('The mod.json in this zip must be a JSON object.');
	const name = readText(manifest.name, 60);
	if (!name) throw new ModPackageError('The mod.json in this zip needs a "name".');

	const open = (path: string): Uint8Array => {
		const bytes = files.get(root + normalizePath(path));
		if (!bytes) throw new ModPackageError(`mod.json lists "${path}", but that file isn't in the zip.`);
		return bytes;
	};
	const openAudio = (path: string): Blob => {
		const type = AUDIO_TYPES[extensionOf(path)];
		if (!type) throw new ModPackageError(`"${path}" isn't a supported audio file.`);
		return new Blob([open(path).slice()], {type});
	};

	let themeCss: string | null = null;
	if (typeof manifest.theme === 'string') {
		const themePath = manifest.theme;
		const cssBytes = open(themePath);
		if (cssBytes.length > MAX_CSS_BYTES) throw new ModPackageError('The theme in this mod is larger than 2 MB.');
		const folder = themePath.includes('/') ? themePath.slice(0, themePath.lastIndexOf('/') + 1) : '';
		themeCss = strFromU8(cssBytes).replace(CSS_URL_PATTERN, (original: string, _quote: string, path: string) => {
			const type = CSS_ASSET_TYPES[extensionOf(path)];
			const bytes = files.get(root + normalizePath(folder + path));
			if (!type || !bytes || bytes.length > MAX_CSS_ASSET_BYTES) return original;
			return `url("data:${type};base64,${toBase64(bytes)}")`;
		});
	}

	const tracks: Array<ModTrack> = [];
	for (const entry of Array.isArray(manifest.music) ? manifest.music : []) {
		const path = readText(isRecord(entry) ? entry.file : entry, 400);
		if (!path) throw new ModPackageError('Each "music" entry in mod.json must be a file name, or have a "file".');
		const title = (isRecord(entry) && readText(entry.title, 100)) || titleFromPath(path);
		tracks.push({id: randomUuid(), title, source: {kind: 'file', blob: openAudio(path)}});
	}

	const sounds: Partial<Record<SoundType, ModSound>> = {};
	if (isRecord(manifest.sounds)) {
		for (const [type, path] of Object.entries(manifest.sounds)) {
			if (!SOUND_TYPES.has(type)) {
				throw new ModPackageError(`mod.json has a sound called "${type}", which Fluxer doesn't have.`);
			}
			if (typeof path !== 'string') throw new ModPackageError(`The sound "${type}" in mod.json must be a file name.`);
			sounds[type as SoundType] = {blob: openAudio(path)};
		}
	}

	const id = randomUuid();
	const readInterfaceSounds = (
		value: unknown,
		kinds: ReadonlyArray<InterfaceSoundKind>,
		section: string,
	): InterfaceSoundSet | undefined => {
		if (!isRecord(value)) return undefined;
		const sets: Partial<Record<InterfaceSoundKind, Array<Blob>>> = {};
		for (const [kind, paths] of Object.entries(value)) {
			const known = kinds.find((candidate) => candidate === kind);
			if (!known) {
				throw new ModPackageError(`"${section}" in mod.json has "${kind}". It can only have ${kinds.join(', ')}.`);
			}
			sets[known] = (Array.isArray(paths) ? paths : [paths]).map((path) => openAudio(readText(path, 400)));
		}
		return Object.keys(sets).length > 0 ? {kind: 'files', id: `${id}:${section}`, files: sets} : undefined;
	};
	const typing = readInterfaceSounds(manifest.typing, KEY_KINDS, 'typing');
	const clicks = readInterfaceSounds(manifest.clicks, CLICK_KINDS, 'clicks');

	let wallpaper: Blob | undefined;
	if (typeof manifest.wallpaper === 'string') {
		const type = wallpaperTypeOf(manifest.wallpaper);
		if (!type) throw new ModPackageError(`"${manifest.wallpaper}" isn't a supported picture or video.`);
		wallpaper = new Blob([open(manifest.wallpaper).slice()], {type});
	}
	if (!themeCss && tracks.length === 0 && Object.keys(sounds).length === 0 && !typing && !clicks && !wallpaper) {
		throw new ModPackageError(
			'This mod is empty. Its mod.json has to list some music, a theme, sounds or a wallpaper.',
		);
	}
	return {
		id,
		name,
		author: readText(manifest.author, 60),
		version: readText(manifest.version, 20),
		description: readText(manifest.description, 200),
		themeCss,
		tracks,
		sounds,
		...(typing ? {typing} : {}),
		...(clicks ? {clicks} : {}),
		...(wallpaper ? {wallpaper} : {}),
		builtIn: false,
	};
}
