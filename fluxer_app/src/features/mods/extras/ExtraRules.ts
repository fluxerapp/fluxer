// SPDX-License-Identifier: AGPL-3.0-or-later

const NAME_HUES = 24;
const SPOILER_PREFIX = 'SPOILER_';
const FILE_EXTENSION = /\.(?:tar\.)?[a-z0-9]{1,10}$/i;
const NAME_CHARACTERS = 'abcdefghijklmnopqrstuvwxyz0123456789';
const NAME_LENGTH = 8;

/** A steady color for someone who has none from their roles, readable on light and dark themes. */
export function nameColorOf(userId: string): string {
	let hash = 7;
	for (const character of userId) hash = (Math.imul(hash, 31) + character.charCodeAt(0)) >>> 0;
	const hue = (hash % NAME_HUES) * (360 / NAME_HUES);
	return `light-dark(hsl(${hue} 65% 34%), hsl(${hue} 70% 72%))`;
}

/** Hides what a file was called, but keeps its type and whether it is a spoiler. */
export function plainFileName(name: string): string {
	const random = crypto.getRandomValues(new Uint8Array(NAME_LENGTH));
	const plain = [...random].map((byte) => NAME_CHARACTERS[byte % NAME_CHARACTERS.length]).join('');
	const extension = FILE_EXTENSION.exec(name)?.[0].toLowerCase() ?? '';
	return `${name.startsWith(SPOILER_PREFIX) ? SPOILER_PREFIX : ''}${plain}${extension}`;
}

export function formatElapsed(milliseconds: number): string {
	const seconds = Math.max(0, Math.floor(milliseconds / 1000));
	const parts = [Math.floor(seconds / 60) % 60, seconds % 60].map((part) => String(part).padStart(2, '0'));
	const hours = Math.floor(seconds / 3600);
	return hours > 0 ? `${hours}:${parts.join(':')}` : `${Number(parts[0])}:${parts[1]}`;
}

export function withPlainName(file: File): File {
	return new File([file], plainFileName(file.name), {type: file.type, lastModified: file.lastModified});
}
