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

export const HERO_KINDS = ['knight', 'mage', 'ranger'] as const;
export type HeroKind = (typeof HERO_KINDS)[number];

export const HERO_INFO: Record<HeroKind, {name: string; hint: string; special: string}> = {
	knight: {name: 'Knight', hint: 'Tough. Guarding also heals you.', special: 'Shield bash'},
	mage: {name: 'Mage', hint: 'Fragile, with a much stronger special move.', special: 'Star fall'},
	ranger: {name: 'Ranger', hint: 'Lands critical hits far more often.', special: 'Arrow storm'},
};

export const GEAR_SLOTS = ['weapon', 'armor', 'charm'] as const;
export type GearSlot = (typeof GEAR_SLOTS)[number];

const GEAR_INFO: Record<GearSlot, {name: string; effect: string}> = {
	weapon: {name: 'weapon', effect: 'hits harder'},
	armor: {name: 'armor', effect: 'more health'},
	charm: {name: 'charm', effect: 'more critical hits'},
};
const GEAR_MATERIALS = ['Worn', 'Copper', 'Iron', 'Silver', 'Golden', 'Moonlit', 'Starforged', 'Ancient'];

export interface Hero {
	kind: HeroKind;
	/** The floor the next fight is on. */
	floor: number;
	potions: number;
	gear: Record<GearSlot, number>;
}

export interface HeroStats {
	power: number;
	maxHealth: number;
	critChance: number;
}

export const INTENTS = ['attack', 'heavy', 'guard'] as const;
export type Intent = (typeof INTENTS)[number];

export const INTENT_INFO: Record<Intent, string> = {
	attack: 'is about to attack',
	heavy: 'is winding up a heavy blow. Guard!',
	guard: 'is hiding behind its guard',
};

export interface Fight {
	trait: EnemyTrait | null;
	floor: number;
	seed: number;
	turn: number;
	heroHealth: number;
	monsterHealth: number;
	focus: number;
	intent: Intent;
	log: string;
}

export const ACTIONS = ['strike', 'guard', 'special', 'potion'] as const;
export type Action = (typeof ACTIONS)[number];

export interface Monster {
	name: string;
	isBoss: boolean;
	look: number;
	maxHealth: number;
	power: number;
}

export interface Loot {
	slot: GearSlot | null;
	tier: number;
	xp: number;
}

export const MAX_FOCUS = 3;
export const MAX_POTIONS = 5;
export const MAX_FLOOR = 9999;
export const MAX_TIER = 500;
const BOSS_EVERY = 5;
const CRIT_DAMAGE = 1.8;
const BASE_CRIT = 0.08;
const HIGHEST_CRIT = 0.6;

const FIRST_NAMES = ['Grumpy', 'Mossy', 'Sleepy', 'Rusty', 'Soggy', 'Hollow', 'Gilded', 'Dusty', 'Howling', 'Tiny'];
const LAST_NAMES = ['slime', 'toadstool', 'lantern', 'gargoyle', 'bramble', 'kettle', 'moth', 'golem', 'shade', 'crab'];
const BOSS_NAMES = ['The Lag Wyrm', 'Queen Static', 'The Unread One', 'Lord Buffering', 'The Echo', 'Old Packet Loss'];

export function newHero(kind: HeroKind): Hero {
	return {kind, floor: 1, potions: 2, gear: {weapon: 0, armor: 0, charm: 0}};
}

export function gearName(slot: GearSlot, tier: number): string {
	const material = GEAR_MATERIALS[Math.min(tier, GEAR_MATERIALS.length - 1)];
	return `${material} ${GEAR_INFO[slot].name}${tier === 0 ? '' : ` +${tier}`}`;
}

export function gearEffect(slot: GearSlot): string {
	return GEAR_INFO[slot].effect;
}

export function heroStats(hero: Pick<Hero, 'kind' | 'gear'>, level: number): HeroStats {
	const health = 42 + level * 4 + hero.gear.armor * 9;
	const critChance = BASE_CRIT + hero.gear.charm * 0.02 + (hero.kind === 'ranger' ? 0.2 : 0);
	return {
		power: 8 + level + hero.gear.weapon * 2.2,
		maxHealth: Math.round(hero.kind === 'knight' ? health * 1.2 : health),
		critChance: Math.min(HIGHEST_CRIT, critChance),
	};
}

export function bossName(look: number): string {
	return BOSS_NAMES[look % BOSS_NAMES.length];
}

export function monsterOn(floor: number): Monster {
	const random = seededRandom(floor * 7919);
	const isBoss = floor % BOSS_EVERY === 0;
	const look = Math.floor(random() * 1000);
	const first = FIRST_NAMES[Math.floor(random() * FIRST_NAMES.length)];
	const last = LAST_NAMES[Math.floor(random() * LAST_NAMES.length)];
	return {
		name: isBoss ? bossName(floor / BOSS_EVERY - 1) : `${first} ${last}`,
		isBoss,
		look,
		maxHealth: Math.round((30 + floor * 7) * (isBoss ? 1.6 : 1)),
		power: (5 + floor * 1.35) * (isBoss ? 1.2 : 1),
	};
}

function nextIntent(random: () => number, previous: Intent | null): Intent {
	const roll = random();
	if (previous !== 'heavy' && roll < 0.28) return 'heavy';
	if (previous !== 'guard' && roll > 0.8) return 'guard';
	return 'attack';
}

/** The monster of a fight, with whatever makes this one special. */
export function monsterIn({floor, trait}: Pick<Fight, 'floor' | 'trait'>): Monster {
	const monster = monsterOn(floor);
	if (trait === null) return monster;
	const {health, power} = TRAIT_INFO[trait];
	return {
		...monster,
		name: nameWithTrait(monster.name, trait),
		maxHealth: Math.round(monster.maxHealth * health),
		power: monster.power * power,
	};
}

export function startFight(hero: Hero, level: number, seed: number): Fight {
	const trait = rollTrait(seed);
	const monster = monsterIn({floor: hero.floor, trait});
	const warning = trait === null ? '' : ` ${TRAIT_INFO[trait].hint}`;
	return {
		trait,
		floor: hero.floor,
		seed,
		turn: 0,
		heroHealth: heroStats(hero, level).maxHealth,
		monsterHealth: monster.maxHealth,
		focus: 0,
		intent: nextIntent(seededRandom(seed), 'heavy'),
		log: `${monster.name} blocks the way.${warning}`,
	};
}

export function canAct(action: Action, fight: Fight, hero: Hero): boolean {
	if (action === 'special') return fight.focus >= MAX_FOCUS;
	if (action === 'potion') return hero.potions > 0;
	return true;
}

export interface Turn {
	fight: Fight;
	potionUsed: boolean;
	outcome: 'going' | 'won' | 'lost';
}

function hitWith(stats: HeroStats, strength: number, random: () => number): {damage: number; isCrit: boolean} {
	const isCrit = random() < stats.critChance;
	const damage = stats.power * strength * (0.9 + random() * 0.2) * (isCrit ? CRIT_DAMAGE : 1);
	return {damage: Math.max(1, Math.round(damage)), isCrit};
}

/** Plays one round: what you chose, then what the monster had already shown it would do. */
export function playTurn(fight: Fight, action: Action, hero: Hero, level: number): Turn {
	const random = seededRandom(fight.seed + (fight.turn + 1) * 101);
	const stats = heroStats(hero, level);
	const monster = monsterIn(fight);
	const said: Array<string> = [];
	let {heroHealth, monsterHealth, focus} = fight;
	if (action === 'strike' || action === 'special') {
		const isSpecial = action === 'special';
		const specialStrength = hero.kind === 'mage' ? 3.6 : 2.6;
		const {damage, isCrit} = hitWith(stats, isSpecial ? specialStrength : 1, random);
		const isBlocked = fight.intent === 'guard' && !isSpecial;
		const armor = fight.trait === 'armored' && !isSpecial ? ARMORED_DAMAGE : 1;
		const dealt = Math.max(1, Math.round(damage * (isBlocked ? BLOCKED_DAMAGE : 1) * armor));
		monsterHealth = Math.max(0, monsterHealth - dealt);
		focus = isSpecial ? 0 : Math.min(MAX_FOCUS, focus + 1);
		const move = isSpecial ? HERO_INFO[hero.kind].special : 'You hit';
		said.push(`${move} for ${dealt}${isCrit ? ', a critical hit' : ''}${isBlocked ? ', mostly blocked' : ''}.`);
		if (fight.trait === 'thorny') {
			const pricked = Math.min(heroHealth - 1, Math.round(stats.maxHealth * THORN_DAMAGE));
			heroHealth -= pricked;
			if (pricked > 0) said.push(`Its thorns prick you for ${pricked}.`);
		}
	} else if (action === 'guard') {
		focus = Math.min(MAX_FOCUS, focus + 2);
		if (hero.kind === 'knight') {
			const healed = Math.min(stats.maxHealth - heroHealth, Math.round(stats.maxHealth * 0.07));
			heroHealth += healed;
			if (healed > 0) said.push(`You catch your breath and heal ${healed}.`);
		}
	} else {
		const healed = Math.min(stats.maxHealth - heroHealth, Math.round(stats.maxHealth * 0.5));
		heroHealth += healed;
		said.push(`The potion heals ${healed}.`);
	}
	if (monsterHealth > 0 && fight.intent !== 'guard') {
		const isHeavy = fight.intent === 'heavy';
		const strength = (isHeavy ? 2.2 : 1) * (action === 'guard' ? 0.25 : 1) * (0.85 + random() * 0.3);
		const taken = Math.max(1, Math.round(monster.power * strength));
		heroHealth = Math.max(0, heroHealth - taken);
		said.push(`${monster.name} ${isHeavy ? 'slams' : 'hits'} you for ${taken}.`);
		if (fight.trait === 'vampiric') {
			monsterHealth = Math.min(monster.maxHealth, monsterHealth + Math.round(taken * VAMPIRE_HEALING));
		}
	}
	let outcome: Turn['outcome'] = 'going';
	if (monsterHealth === 0) outcome = 'won';
	else if (heroHealth === 0) outcome = 'lost';
	return {
		fight: {
			...fight,
			turn: fight.turn + 1,
			heroHealth,
			monsterHealth,
			focus,
			intent: nextIntent(random, fight.intent),
			log: said.join(' '),
		},
		potionUsed: action === 'potion',
		outcome,
	};
}

export function lootFor(hero: Hero, {floor, seed, trait}: Pick<Fight, 'floor' | 'seed' | 'trait'>): Loot {
	const random = seededRandom(seed ^ 0x5bd1e995);
	const {isBoss} = monsterOn(floor);
	const xp = Math.round(Math.min(80, 15 + floor) * (isBoss ? 2 : 1) * (trait === null ? 1 : TRAIT_INFO[trait].xp));
	if (!isBoss && trait !== 'golden' && random() > 0.45) return {slot: null, tier: 0, xp};
	const lowest = [...GEAR_SLOTS].sort((a, b) => hero.gear[a] - hero.gear[b])[0];
	const slot = random() < 0.5 ? lowest : GEAR_SLOTS[Math.floor(random() * GEAR_SLOTS.length)];
	return {slot, tier: Math.min(MAX_TIER, hero.gear[slot] + 1), xp};
}

export const LOSS_XP = 5;

/** What the hero looks like after winning: a floor up, with the loot put on. */
export function takeLoot(hero: Hero, loot: Loot): Hero {
	return {
		...hero,
		floor: Math.min(MAX_FLOOR, hero.floor + 1),
		potions: loot.slot === null ? Math.min(MAX_POTIONS, hero.potions + 1) : hero.potions,
		gear: loot.slot === null ? hero.gear : {...hero.gear, [loot.slot]: loot.tier},
	};
}

/** Loot from fighting together. It makes the weakest piece of gear better, or refills a potion. */
export function takeTeamLoot(hero: Hero, hasGear: boolean): Hero {
	if (!hasGear) return {...hero, potions: Math.min(MAX_POTIONS, hero.potions + 1)};
	const slot = [...GEAR_SLOTS].sort((a, b) => hero.gear[a] - hero.gear[b])[0];
	return {...hero, gear: {...hero.gear, [slot]: Math.min(MAX_TIER, hero.gear[slot] + 1)}};
}
