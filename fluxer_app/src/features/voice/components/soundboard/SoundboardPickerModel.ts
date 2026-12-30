// SPDX-License-Identifier: AGPL-3.0-or-later

import type {SoundboardSendBucket} from '@app/features/voice/state/SoundboardSendTokens';
import type {SoundboardSound} from '@app/features/voice/state/SoundboardSounds';

type SoundboardSendBlock = 'permission' | 'voice' | 'cooldown' | null;

interface SoundboardPickerInput {
	readonly channelGuildId: string | null;
	readonly memberGuildIds: ReadonlyArray<string>;
	readonly guildSounds: (guildId: string) => ReadonlyArray<SoundboardSound>;
	readonly defaultSounds: ReadonlyArray<SoundboardSound>;
	readonly hasGlobalExpressions: boolean;
	readonly canUseSoundboard: boolean;
	readonly canUseExternalSounds: boolean;
	readonly voiceBlocked: boolean;
	readonly sendBucket: SoundboardSendBucket | null;
	readonly now: number;
}

export interface SoundboardPickerEntry {
	readonly sound: SoundboardSound;
	readonly sendable: boolean;
	readonly coolingDown: boolean;
}

export interface SoundboardPickerSection {
	readonly key: string;
	readonly guildId: string | null;
	readonly entries: ReadonlyArray<SoundboardPickerEntry>;
}

export interface SoundboardPickerCooldown {
	readonly endsAt: number;
	readonly remainingMs: number;
	readonly remainingFraction: number;
}

interface SoundboardPickerModel {
	readonly sections: ReadonlyArray<SoundboardPickerSection>;
	readonly sendBlock: SoundboardSendBlock;
	readonly cooldown: SoundboardPickerCooldown | null;
	readonly visibleGuildIds: ReadonlyArray<string>;
}

function activeCooldown(bucket: SoundboardSendBucket | null, now: number): SoundboardPickerCooldown | null {
	if (bucket === null || bucket.tokens > 0 || now >= bucket.nextTokenAt) return null;
	const remainingMs = bucket.nextTokenAt - now;
	const durationMs = bucket.nextTokenAt - bucket.refillStartedAt;
	return {
		endsAt: bucket.nextTokenAt,
		remainingMs,
		remainingFraction: durationMs > 0 ? Math.min(1, remainingMs / durationMs) : 1,
	};
}

export function selectSoundboardPickerModel(input: SoundboardPickerInput): SoundboardPickerModel {
	let sendBlock: SoundboardSendBlock = null;
	if (!input.canUseSoundboard) sendBlock = 'permission';
	else if (input.voiceBlocked) sendBlock = 'voice';
	const cooldown = sendBlock === null ? activeCooldown(input.sendBucket, input.now) : null;
	if (cooldown !== null) sendBlock = 'cooldown';
	const coolingDown = cooldown !== null;
	const canSend = sendBlock === null;
	const visibleGuildIds: Array<string> = [];
	if (input.channelGuildId !== null) visibleGuildIds.push(input.channelGuildId);
	if (input.hasGlobalExpressions) {
		for (const guildId of input.memberGuildIds) {
			if (guildId !== input.channelGuildId) visibleGuildIds.push(guildId);
		}
	}
	const sections: Array<SoundboardPickerSection> = [];
	for (const guildId of visibleGuildIds) {
		const external = guildId !== input.channelGuildId;
		const allowedHere = !external || input.channelGuildId === null || input.canUseExternalSounds;
		const entries = input.guildSounds(guildId).map((sound) => {
			const playableHere = sound.available && allowedHere;
			return {sound, sendable: canSend && playableHere, coolingDown: coolingDown && playableHere};
		});
		if (entries.length > 0) sections.push({key: `guild:${guildId}`, guildId, entries});
	}
	if (input.defaultSounds.length > 0) {
		sections.push({
			key: 'default',
			guildId: null,
			entries: input.defaultSounds.map((sound) => ({sound, sendable: canSend, coolingDown})),
		});
	}
	return {sections, sendBlock, cooldown, visibleGuildIds};
}

export const SOUNDBOARD_PICKER_COLUMNS = 3;

export interface SoundboardPickerGridRow {
	readonly index: number;
	readonly entries: ReadonlyArray<SoundboardPickerEntry>;
}

export interface SoundboardPickerGridSection {
	readonly section: SoundboardPickerSection;
	readonly rows: ReadonlyArray<SoundboardPickerGridRow>;
}

interface SoundboardPickerGrid {
	readonly sections: ReadonlyArray<SoundboardPickerGridSection>;
	readonly rowLengths: Array<number>;
	readonly rows: ReadonlyArray<SoundboardPickerGridRow>;
}

export function filterSoundboardPickerSections(
	sections: ReadonlyArray<SoundboardPickerSection>,
	query: string,
): ReadonlyArray<SoundboardPickerSection> {
	const trimmed = query.trim();
	if (trimmed === '') return sections;
	const needle = trimmed.toLocaleLowerCase();
	const filtered: Array<SoundboardPickerSection> = [];
	for (const section of sections) {
		const entries = section.entries.filter(
			(entry) => entry.sound.name.toLocaleLowerCase().includes(needle) || entry.sound.emojiName === trimmed,
		);
		if (entries.length > 0) filtered.push({...section, entries});
	}
	return filtered;
}

export function layoutSoundboardPickerGrid(
	sections: ReadonlyArray<SoundboardPickerSection>,
	columns: number,
): SoundboardPickerGrid {
	const rows: Array<SoundboardPickerGridRow> = [];
	const gridSections = sections.map((section) => {
		const sectionRows: Array<SoundboardPickerGridRow> = [];
		for (let start = 0; start < section.entries.length; start += columns) {
			const row = {index: rows.length, entries: section.entries.slice(start, start + columns)};
			rows.push(row);
			sectionRows.push(row);
		}
		return {section, rows: sectionRows};
	});
	return {sections: gridSections, rowLengths: rows.map((row) => row.entries.length), rows};
}
