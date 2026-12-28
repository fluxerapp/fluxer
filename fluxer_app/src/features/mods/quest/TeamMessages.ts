// SPDX-License-Identifier: AGPL-3.0-or-later

import {ENEMY_TRAITS} from '@app/features/mods/quest/EnemyTraits';
import {MASTER_PRESTIGE} from '@app/features/mods/quest/PrestigeRules';
import {GEAR_SLOTS, type GearSlot, HERO_KINDS, MAX_FOCUS, MAX_TIER} from '@app/features/mods/quest/QuestRules';
import {
	DIFFICULTIES,
	type Fighter,
	type FighterCard,
	MODE_INFO,
	maxHealthOf,
	TEAM_ACTIONS,
	TEAM_INTENTS,
	TEAM_MODES,
	type TeamEnemy,
	type TeamRun,
} from '@app/features/mods/quest/TeamRules';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

const USER_ID = /^\d{1,20}$/;
const RUN_ID = /^[a-z0-9]{4,24}$/;
const CLAN_ID = /^[a-z0-9]{0,24}$/;
const PHASES = ['lobby', 'fighting', 'won', 'lost'] as const;
const HIGHEST_STRENGTH = 2000;
const HIGHEST_HEALTH = 1e9;
const HIGHEST_COUNT = 1e6;
const LONGEST_LOG = 1500;

/** What someone's hero looks like to the others in the call. */
export interface PlayerCard extends FighterCard {
	level: number;
	prestige: number;
	floor: number;
}

export function isId(value: unknown): value is string {
	return typeof value === 'string' && USER_ID.test(value);
}

export function isRunId(value: unknown): value is string {
	return typeof value === 'string' && RUN_ID.test(value);
}

export function isCount(value: unknown, max: number, min = 0): value is number {
	return typeof value === 'number' && Number.isSafeInteger(value) && value >= min && value <= max;
}

function parseFighterCard(value: unknown): FighterCard | null {
	if (!isRecord(value) || !isRecord(value.gear)) return null;
	const {id, strength, clanId, gear} = value;
	const kind = HERO_KINDS.find((candidate) => candidate === value.kind);
	if (!kind || !isId(id) || !isCount(strength, HIGHEST_STRENGTH, 1)) return null;
	if (typeof clanId !== 'string' || !CLAN_ID.test(clanId)) return null;
	if (!GEAR_SLOTS.every((slot) => isCount(gear[slot], MAX_TIER))) return null;
	const tiers = Object.fromEntries(GEAR_SLOTS.map((slot) => [slot, gear[slot]])) as Record<GearSlot, number>;
	return {id, kind, strength, clanId, gear: tiers};
}

export function parsePlayerCard(value: unknown): PlayerCard | null {
	const card = parseFighterCard(value);
	if (!card || !isRecord(value)) return null;
	const {level, prestige, floor} = value;
	if (!isCount(level, HIGHEST_STRENGTH, 1) || !isCount(prestige, MASTER_PRESTIGE)) return null;
	if (!isCount(floor, HIGHEST_COUNT, 1)) return null;
	return {...card, level, prestige, floor};
}

function parseFighter(value: unknown): Fighter | null {
	const card = parseFighterCard(value);
	if (!card || !isRecord(value)) return null;
	const {health, focus} = value;
	if (!isCount(health, maxHealthOf(card)) || !isCount(focus, MAX_FOCUS)) return null;
	return {...card, health, focus, choice: TEAM_ACTIONS.find((action) => action === value.choice) ?? null};
}

function parseEnemy(value: unknown): TeamEnemy | null {
	if (!isRecord(value)) return null;
	const {look, health, maxHealth, helpers, calls, targetId} = value;
	const intent = TEAM_INTENTS.find((candidate) => candidate === value.intent);
	if (!intent || !isCount(look, HIGHEST_COUNT) || !isCount(maxHealth, HIGHEST_HEALTH, 1)) return null;
	if (!isCount(health, maxHealth) || !isCount(helpers, HIGHEST_HEALTH) || !isCount(calls, HIGHEST_COUNT)) return null;
	if (targetId !== '' && !isId(targetId)) return null;
	const trait = ENEMY_TRAITS.find((candidate) => candidate === value.trait) ?? null;
	return {look, trait, health, maxHealth, helpers, calls, intent, targetId};
}

export function parseRun(value: unknown): TeamRun | null {
	if (!isRecord(value) || !Array.isArray(value.fighters)) return null;
	const {id, hostId, term, stage, round, seed, log} = value;
	const mode = TEAM_MODES.find((candidate) => candidate === value.mode);
	const difficulty = DIFFICULTIES.find((candidate) => candidate === value.difficulty);
	const phase = PHASES.find((candidate) => candidate === value.phase);
	if (!mode || !difficulty || !phase || !isRunId(id) || !isId(hostId)) return null;
	const {most, stages} = MODE_INFO[mode];
	if (!isCount(term, HIGHEST_COUNT) || !isCount(stage, stages - 1) || !isCount(round, HIGHEST_COUNT)) return null;
	if (!isCount(seed, 2 ** 32) || typeof log !== 'string' || log.length > LONGEST_LOG) return null;
	if (value.fighters.length === 0 || value.fighters.length > most) return null;
	const fighters = value.fighters.map(parseFighter).filter((fighter) => fighter !== null);
	if (fighters.length !== value.fighters.length) return null;
	if (new Set(fighters.map((fighter) => fighter.id)).size !== fighters.length) return null;
	const enemy = value.enemy === null ? null : parseEnemy(value.enemy);
	if ((enemy === null) !== (phase === 'lobby')) return null;
	const foundGold = value.foundGold === true;
	return {id, mode, difficulty, hostId, term, phase, fighters, stage, round, seed, foundGold, enemy, log};
}
