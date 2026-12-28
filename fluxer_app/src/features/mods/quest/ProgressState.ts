// SPDX-License-Identifier: AGPL-3.0-or-later

import {ENEMY_TRAITS} from '@app/features/mods/quest/EnemyTraits';
import {DEEDS, type DeedCounts, NO_DEEDS} from '@app/features/mods/quest/LevelRules';
import {MASTER_PRESTIGE} from '@app/features/mods/quest/PrestigeRules';
import {
	type Fight,
	GEAR_SLOTS,
	type GearSlot,
	HERO_KINDS,
	type Hero,
	INTENTS,
	MAX_FLOOR,
	MAX_FOCUS,
	MAX_POTIONS,
	MAX_TIER,
} from '@app/features/mods/quest/QuestRules';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

export const MAX_ENERGY = 20;
const FIRST_ENERGY = 5;

export interface ProgressState {
	xp: number;
	/** How often you started over at the top. See PrestigeRules. */
	prestige: number;
	/** Fights cost one each. Messages and time in calls bring it back. */
	energy: number;
	callMinutes: number;
	lastMessageId: string;
	lastMessageAt: number;
	day: string;
	counts: DeedCounts;
	hero: Hero | null;
	fight: Fight | null;
	/** The call bosses you already got XP for. */
	bosses: ReadonlyArray<string>;
}

export function newProgress(): ProgressState {
	return {
		xp: 0,
		prestige: 0,
		energy: FIRST_ENERGY,
		callMinutes: 0,
		lastMessageId: '',
		lastMessageAt: 0,
		day: '',
		counts: NO_DEEDS,
		hero: null,
		fight: null,
		bosses: [],
	};
}

function whole(value: unknown, fallback: number, max = Number.MAX_SAFE_INTEGER, min = 0): number {
	if (typeof value !== 'number' || !Number.isFinite(value)) return fallback;
	return Math.min(max, Math.max(min, Math.floor(value)));
}

function parseHero(value: unknown): Hero | null {
	if (!isRecord(value)) return null;
	const kind = HERO_KINDS.find((candidate) => candidate === value.kind);
	if (!kind) return null;
	const gear = isRecord(value.gear) ? value.gear : {};
	return {
		kind,
		floor: whole(value.floor, 1, MAX_FLOOR, 1),
		potions: whole(value.potions, 0, MAX_POTIONS),
		gear: Object.fromEntries(GEAR_SLOTS.map((slot) => [slot, whole(gear[slot], 0, MAX_TIER)])) as Record<
			GearSlot,
			number
		>,
	};
}

function parseFight(value: unknown): Fight | null {
	if (!isRecord(value)) return null;
	const intent = INTENTS.find((candidate) => candidate === value.intent);
	if (!intent) return null;
	return {
		trait: ENEMY_TRAITS.find((candidate) => candidate === value.trait) ?? null,
		floor: whole(value.floor, 1, MAX_FLOOR, 1),
		seed: whole(value.seed, 1),
		turn: whole(value.turn, 0),
		heroHealth: whole(value.heroHealth, 1, undefined, 1),
		monsterHealth: whole(value.monsterHealth, 1, undefined, 1),
		focus: whole(value.focus, 0, MAX_FOCUS),
		intent,
		log: typeof value.log === 'string' ? value.log : '',
	};
}

export function parseProgress(value: unknown): ProgressState {
	const fresh = newProgress();
	if (!isRecord(value)) return fresh;
	const counts = isRecord(value.counts) ? value.counts : {};
	const hero = parseHero(value.hero);
	return {
		xp: whole(value.xp, 0),
		prestige: whole(value.prestige, 0, MASTER_PRESTIGE),
		energy: whole(value.energy, fresh.energy, MAX_ENERGY),
		callMinutes: whole(value.callMinutes, 0),
		lastMessageId: typeof value.lastMessageId === 'string' ? value.lastMessageId : '',
		lastMessageAt: whole(value.lastMessageAt, 0, Date.now()),
		day: typeof value.day === 'string' ? value.day : '',
		counts: Object.fromEntries(DEEDS.map((deed) => [deed, whole(counts[deed], 0)])) as DeedCounts,
		hero,
		fight: hero ? parseFight(value.fight) : null,
		bosses: Array.isArray(value.bosses) ? value.bosses.filter((key) => typeof key === 'string') : [],
	};
}
