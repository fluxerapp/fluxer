// SPDX-License-Identifier: AGPL-3.0-or-later

import {seededRandom} from '@app/features/mods/garden/GardenGenes';

export const ENEMY_TRAITS = ['golden', 'thorny', 'vampiric', 'armored', 'frenzied'] as const;
export type EnemyTrait = (typeof ENEMY_TRAITS)[number];

interface TraitInfo {
	name: string;
	hint: string;
	health: number;
	power: number;
	xp: number;
	color: string;
}

export const TRAIT_INFO: Record<EnemyTrait, TraitInfo> = {
	golden: {
		name: 'Golden',
		hint: 'Rare! It is worth three times the XP and always drops gear.',
		health: 1.15,
		power: 1,
		xp: 3,
		color: '#f2c14e',
	},
	thorny: {
		name: 'Thorny',
		hint: 'Hitting it hurts you a little.',
		health: 0.9,
		power: 0.9,
		xp: 1.5,
		color: '#7ec46b',
	},
	vampiric: {
		name: 'Vampiric',
		hint: 'It heals from the damage it does, so guard well.',
		health: 1,
		power: 1,
		xp: 1.5,
		color: '#d0485e',
	},
	armored: {
		name: 'Armored',
		hint: 'Its armor softens everything except special moves.',
		health: 0.8,
		power: 1,
		xp: 1.5,
		color: '#9fb2c8',
	},
	frenzied: {
		name: 'Frenzied',
		hint: 'It hits much harder, but does not last long.',
		health: 0.7,
		power: 1.35,
		xp: 1.5,
		color: '#f08a3c',
	},
};

/** "Thorny slime" for most, and "The thorny Lag Wyrm" for a boss. */
export function nameWithTrait(name: string, trait: EnemyTrait | null): string {
	if (trait === null) return name;
	const word = TRAIT_INFO[trait].name;
	return name.startsWith(ARTICLE)
		? `${ARTICLE}${word.toLowerCase()} ${name.slice(ARTICLE.length)}`
		: `${word} ${name.toLowerCase()}`;
}

export const BLOCKED_DAMAGE = 0.35;
export const ARMORED_DAMAGE = 0.6;
export const THORN_DAMAGE = 0.04;
export const VAMPIRE_HEALING = 0.6;

const ARTICLE = 'The ';
const SPECIAL_CHANCE = 0.28;
const GOLDEN_CHANCE = 0.04;

export function rollTrait(seed: number): EnemyTrait | null {
	const roll = seededRandom(seed ^ 0x2f6e2b1)();
	if (roll < GOLDEN_CHANCE) return 'golden';
	if (roll >= SPECIAL_CHANCE) return null;
	const others = ENEMY_TRAITS.filter((trait) => trait !== 'golden');
	const share = (roll - GOLDEN_CHANCE) / (SPECIAL_CHANCE - GOLDEN_CHANCE);
	return others[Math.floor(share * others.length)];
}
