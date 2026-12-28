// SPDX-License-Identifier: AGPL-3.0-or-later

import {seededRandom} from '@app/features/mods/garden/GardenGenes';
import {
	ARMORED_DAMAGE,
	BLOCKED_DAMAGE,
	type EnemyTrait,
	nameWithTrait,
	rollTrait,
	THORN_DAMAGE,
	TRAIT_INFO,
	VAMPIRE_HEALING,
} from '@app/features/mods/quest/EnemyTraits';
import {
	bossName,
	type GearSlot,
	HERO_INFO,
	type HeroKind,
	heroStats,
	MAX_FOCUS,
	monsterOn,
} from '@app/features/mods/quest/QuestRules';

export const TEAM_MODES = ['party', 'raid'] as const;
export type TeamMode = (typeof TEAM_MODES)[number];
export const DIFFICULTIES = ['normal', 'heroic', 'mythic'] as const;
export type Difficulty = (typeof DIFFICULTIES)[number];

interface ModeInfo {
	name: string;
	hint: string;
	least: number;
	most: number;
	stages: number;
	energy: number;
	xp: number;
}

export const MODE_INFO: Record<TeamMode, ModeInfo> = {
	party: {
		name: 'Party',
		hint: 'Four rooms, the last one with a boss.',
		least: 2,
		most: 4,
		stages: 4,
		energy: 1,
		xp: 90,
	},
	raid: {
		name: 'Raid',
		hint: 'One huge boss that calls for help twice.',
		least: 2,
		most: 10,
		stages: 1,
		energy: 3,
		xp: 260,
	},
};

export const DIFFICULTY_INFO: Record<Difficulty, {name: string; health: number; power: number; xp: number}> = {
	normal: {name: 'Normal', health: 1, power: 1, xp: 1},
	heroic: {name: 'Heroic', health: 1.3, power: 1.3, xp: 1.6},
	mythic: {name: 'Mythic', health: 1.6, power: 1.65, xp: 2.5},
};

export const CLAN_MATE_BONUS = 1.25;
export const TEAM_LOSS_XP = 15;

export const TEAM_ACTIONS = ['strike', 'guard', 'special', 'help'] as const;
export type TeamAction = (typeof TEAM_ACTIONS)[number];

export const TEAM_INTENTS = ['attack', 'sweep', 'charge', 'guard'] as const;
export type TeamIntent = (typeof TEAM_INTENTS)[number];

/** What others need to know about someone to fight beside them. */
export interface FighterCard {
	id: string;
	kind: HeroKind;
	strength: number;
	gear: Record<GearSlot, number>;
	clanId: string;
}

export interface Fighter extends FighterCard {
	health: number;
	focus: number;
	choice: TeamAction | null;
}

export interface TeamEnemy {
	look: number;
	trait: EnemyTrait | null;
	health: number;
	maxHealth: number;
	/** Helpers stand in front of a raid boss, and have to go first. */
	helpers: number;
	calls: number;
	intent: TeamIntent;
	targetId: string;
}

export interface TeamRun {
	id: string;
	mode: TeamMode;
	difficulty: Difficulty;
	hostId: string;
	/** Goes up whenever someone else takes over as host, so that everyone follows the newest one. */
	term: number;
	phase: 'lobby' | 'fighting' | 'won' | 'lost';
	fighters: ReadonlyArray<Fighter>;
	stage: number;
	round: number;
	seed: number;
	foundGold: boolean;
	enemy: TeamEnemy | null;
	log: string;
}

const PARTY_ROOM_ROUNDS = 3.6;
const PARTY_BOSS_ROUNDS = 6.5;
const RAID_ROUNDS = 13;
const HELPER_ROUNDS = 1.6;
const HELPER_CALLS = 2;
const HELPER_DAMAGE = 0.07;
const ATTACK_DAMAGE = 0.5;
const SWEEP_DAMAGE = 0.27;
const CHARGE_DAMAGE = 0.7;
const GUARDED_DAMAGE = 0.25;
const SHIELDED_DAMAGE = 0.5;
const BREAK_SHARE = 0.95;
const REST_HEALING = 0.45;
const HELP_HEALING = 0.16;
const REVIVED_HEALTH = 0.4;
const CRIT_DAMAGE = 1.8;
const TIRED_AFTER = 30;
const CROWD_POWER = 0.07;

/** What someone of this strength usually brings. Enemies are measured against it, so better gear is a real edge. */
function usualPower(strength: number): number {
	return 8 + strength * 1.6;
}

function usualHealth(strength: number): number {
	return 42 + strength * 6.5;
}

function sum(values: ReadonlyArray<number>): number {
	return values.reduce((total, value) => total + value, 0);
}

export function maxHealthOf(fighter: FighterCard): number {
	return heroStats(fighter, fighter.strength).maxHealth;
}

export function isBossStage(run: TeamRun): boolean {
	return run.stage === MODE_INFO[run.mode].stages - 1;
}

export function enemyName(run: TeamRun): string {
	const {enemy} = run;
	if (!enemy) return '';
	const name = isBossStage(run) ? bossName(enemy.look) : monsterOn(enemy.look).name;
	return nameWithTrait(name, enemy.trait);
}

/** How much damage the whole team has to do in one round to stop a charge. */
export function breakNeeded(run: TeamRun): number {
	const standing = run.fighters.filter(({health}) => health > 0);
	return Math.round(sum(standing.map(({strength}) => usualPower(strength))) * BREAK_SHARE);
}

export function newRun(id: string, mode: TeamMode, difficulty: Difficulty, host: FighterCard, seed: number): TeamRun {
	return {
		id,
		mode,
		difficulty,
		hostId: host.id,
		term: 0,
		phase: 'lobby',
		fighters: [newFighter(host)],
		stage: 0,
		round: 0,
		seed,
		foundGold: false,
		enemy: null,
		log: '',
	};
}

export function newFighter(card: FighterCard): Fighter {
	return {...card, health: maxHealthOf(card), focus: 0, choice: null};
}

function chooseIntent(
	run: TeamRun,
	random: () => number,
	previous: TeamIntent | null,
): Pick<TeamEnemy, 'intent' | 'targetId'> {
	const standing = run.fighters.filter(({health}) => health > 0);
	const targetId = standing[Math.floor(random() * standing.length)]?.id ?? '';
	const roll = random();
	let intent: TeamIntent = 'attack';
	if (roll < 0.28) intent = 'sweep';
	else if (roll < 0.48 && previous !== 'charge') intent = 'charge';
	else if (roll > 0.88 && previous !== 'guard') intent = 'guard';
	return {intent, targetId};
}

function meetEnemy(run: TeamRun): TeamRun {
	const random = seededRandom(run.seed + run.stage * 977);
	const isBoss = isBossStage(run);
	const trait = run.mode === 'raid' ? null : rollTrait(run.seed + run.stage * 31);
	const difficulty = DIFFICULTY_INFO[run.difficulty];
	let rounds = isBoss ? PARTY_BOSS_ROUNDS : PARTY_ROOM_ROUNDS;
	if (run.mode === 'raid') rounds = RAID_ROUNDS;
	const power = sum(run.fighters.map(({strength}) => usualPower(strength)));
	const maxHealth = Math.round(power * rounds * difficulty.health * (trait === null ? 1 : TRAIT_INFO[trait].health));
	const look = 1 + Math.floor(random() * 997);
	const enemy: TeamEnemy = {
		look,
		trait,
		health: maxHealth,
		maxHealth,
		helpers: 0,
		calls: 0,
		...chooseIntent(run, random, 'charge'),
	};
	const met = {...run, round: 0, enemy, foundGold: run.foundGold || trait === 'golden'};
	const warning = trait === null ? '' : ` ${TRAIT_INFO[trait].hint}`;
	return {...met, log: `${enemyName(met)} blocks the way.${warning}`};
}

export function startRun(run: TeamRun): TeamRun {
	return meetEnemy({...run, phase: 'fighting', fighters: run.fighters.map(newFighter)});
}

export function canChoose(action: TeamAction, fighter: Fighter): boolean {
	return fighter.health > 0 && (action !== 'special' || fighter.focus >= MAX_FOCUS);
}

export function choose(run: TeamRun, userId: string, action: TeamAction): TeamRun {
	return {
		...run,
		fighters: run.fighters.map((fighter) =>
			fighter.id === userId && canChoose(action, fighter) ? {...fighter, choice: action} : fighter,
		),
	};
}

function nextStage(run: TeamRun, said: ReadonlyArray<string>): TeamRun {
	const news = `${said.join(' ')} ${enemyName(run)} is beaten!`.trim();
	if (isBossStage(run)) return {...run, phase: 'won', log: news};
	const rested = run.fighters.map((fighter) => {
		const max = maxHealthOf(fighter);
		return {...fighter, health: Math.min(max, fighter.health + Math.round(max * REST_HEALING))};
	});
	const met = meetEnemy({...run, stage: run.stage + 1, fighters: rested});
	return {...met, log: `${news} You catch your breath. ${met.log}`};
}

/** Plays one round for the whole team. Anyone who chose nothing guards. */
export function playRound(run: TeamRun, nameOf: (userId: string) => string): TeamRun {
	const {enemy} = run;
	if (run.phase !== 'fighting' || !enemy) return run;
	const random = seededRandom(run.seed + run.stage * 7001 + (run.round + 1) * 131);
	const {trait, intent} = enemy;
	const fighters = run.fighters.map((fighter) => ({...fighter, choice: fighter.choice ?? 'guard'}));
	const standing = fighters.filter(({health}) => health > 0);
	const guarding = new Set(standing.filter(({choice}) => choice === 'guard').map(({id}) => id));
	const said: Array<string> = [];
	let isShielded = false;
	let dealt = 0;
	let {health, helpers, calls} = enemy;
	for (const fighter of standing) {
		const stats = heroStats(fighter, fighter.strength);
		const isSpecial = fighter.choice === 'special';
		if (fighter.choice === 'guard') {
			fighter.focus = Math.min(MAX_FOCUS, fighter.focus + 2);
		} else if (fighter.choice === 'help') {
			const fallen = fighters.find((other) => other.health === 0);
			if (fallen) {
				fallen.health = Math.round(maxHealthOf(fallen) * REVIVED_HEALTH);
				said.push(`${nameOf(fighter.id)} gets ${nameOf(fallen.id)} back up.`);
			} else {
				for (const other of standing) {
					const max = maxHealthOf(other);
					other.health = Math.min(max, other.health + Math.round(max * HELP_HEALING));
				}
				said.push(`${nameOf(fighter.id)} patches everyone up.`);
			}
		} else {
			const specialStrength = {knight: 1.8, mage: 3.6, ranger: 2.8}[fighter.kind];
			const isCrit = random() < stats.critChance;
			const blocked = intent === 'guard' && !isSpecial ? BLOCKED_DAMAGE : 1;
			const armor = trait === 'armored' && !isSpecial ? ARMORED_DAMAGE : 1;
			const strength = (isSpecial ? specialStrength : 1) * (isCrit ? CRIT_DAMAGE : 1) * blocked * armor;
			dealt += Math.max(1, Math.round(stats.power * strength * (0.9 + random() * 0.2)));
			fighter.focus = isSpecial ? 0 : Math.min(MAX_FOCUS, fighter.focus + 1);
			if (isSpecial) said.push(`${nameOf(fighter.id)} uses ${HERO_INFO[fighter.kind].special}!`);
			if (isSpecial && fighter.kind === 'knight') isShielded = true;
			if (trait === 'thorny') {
				fighter.health = Math.max(1, fighter.health - Math.round(stats.maxHealth * THORN_DAMAGE));
			}
		}
	}
	const toHelpers = Math.min(helpers, dealt);
	helpers -= toHelpers;
	health = Math.max(0, health - (dealt - toHelpers));
	if (dealt > 0) said.push(`Together you hit for ${dealt}.`);
	const base = {...run, fighters, enemy: {...enemy, health, helpers}};
	if (health === 0) return nextStage({...base, fighters: clearChoices(fighters)}, said);

	const tired = run.round >= TIRED_AFTER ? 2 : 1;
	const crowd = 1 + CROWD_POWER * (run.fighters.length - MODE_INFO[run.mode].least);
	const power = DIFFICULTY_INFO[run.difficulty].power * (trait === null ? 1 : TRAIT_INFO[trait].power) * tired * crowd;
	const isBroken = intent === 'charge' && dealt >= breakNeeded(run);
	const strengths: Record<TeamIntent, number> = {
		attack: ATTACK_DAMAGE,
		sweep: SWEEP_DAMAGE,
		charge: isBroken ? 0 : CHARGE_DAMAGE,
		guard: 0,
	};
	let taken = 0;
	for (const fighter of standing) {
		const isTarget = intent !== 'attack' || fighter.id === enemy.targetId;
		const share = (isTarget ? strengths[intent] * power : 0) + (helpers > 0 ? HELPER_DAMAGE : 0);
		if (share === 0) continue;
		const softened = (guarding.has(fighter.id) ? GUARDED_DAMAGE : 1) * (isShielded ? SHIELDED_DAMAGE : 1);
		const damage = Math.round(usualHealth(fighter.strength) * share * softened * (0.9 + random() * 0.2));
		taken += Math.min(damage, fighter.health);
		fighter.health = Math.max(0, fighter.health - damage);
		if (fighter.health === 0) said.push(`${nameOf(fighter.id)} goes down!`);
	}
	if (isBroken) said.push('You broke its charge!');
	else if (intent === 'charge') said.push('The charge crashes into everyone!');
	if (trait === 'vampiric') health = Math.min(enemy.maxHealth, health + Math.round(taken * VAMPIRE_HEALING));
	const left = health / enemy.maxHealth;
	if (run.mode === 'raid' && calls < HELPER_CALLS && left < 1 - (calls + 1) / (HELPER_CALLS + 1)) {
		calls += 1;
		helpers = Math.round(sum(fighters.map(({strength}) => usualPower(strength))) * HELPER_ROUNDS);
		said.push(`${enemyName(run)} calls for help!`);
	}
	const isLost = fighters.every((fighter) => fighter.health === 0);
	const after: TeamRun = {
		...base,
		phase: isLost ? 'lost' : 'fighting',
		fighters: clearChoices(fighters),
		round: run.round + 1,
		log: said.join(' '),
	};
	return {...after, enemy: {...enemy, health, helpers, calls, ...chooseIntent(after, random, intent)}};
}

function clearChoices(fighters: ReadonlyArray<Fighter>): Array<Fighter> {
	return fighters.map((fighter) => ({...fighter, choice: null}));
}

export interface TeamPrize {
	xp: number;
	loot: 'gear' | 'potion' | null;
	hasClanMate: boolean;
}

export function prizeFor(run: TeamRun, userId: string): TeamPrize {
	const me = run.fighters.find(({id}) => id === userId);
	const hasClanMate = Boolean(me?.clanId && run.fighters.some(({id, clanId}) => id !== userId && clanId === me.clanId));
	if (run.phase !== 'won') return {xp: TEAM_LOSS_XP, loot: null, hasClanMate};
	const base = MODE_INFO[run.mode].xp * DIFFICULTY_INFO[run.difficulty].xp;
	const xp = Math.round(base * (hasClanMate ? CLAN_MATE_BONUS : 1) * (run.foundGold ? 1.5 : 1));
	const isSure = run.mode === 'raid' || run.difficulty !== 'normal' || run.foundGold;
	return {xp, loot: isSure || run.seed % 2 === 0 ? 'gear' : 'potion', hasClanMate};
}
