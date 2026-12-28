// SPDX-License-Identifier: AGPL-3.0-or-later

import {seededRandom} from '@app/features/mods/garden/GardenGenes';

export const MESSAGE_XP = 10;
export const CALL_MINUTE_XP = 6;
/** Messages closer together than this count as one, so that flooding a chat is worth nothing. */
export const MESSAGE_COOLDOWN_MS = 20_000;

const RANKS: ReadonlyArray<readonly [level: number, name: string]> = [
	[1, 'Newcomer'],
	[3, 'Chatter'],
	[6, 'Regular'],
	[10, 'Local'],
	[15, 'Storyteller'],
	[20, 'Night owl'],
	[30, 'Veteran'],
	[40, 'Legend'],
	[60, 'Myth'],
	[100, 'Part of the furniture'],
];

/** The XP it takes in total to reach a level. Each level asks for 50 more than the one before. */
export function xpToReach(level: number): number {
	return 25 * (level - 1) * (level + 2);
}

export function levelOf(xp: number): number {
	return Math.floor((-1 + Math.sqrt(9 + (4 * Math.max(0, xp)) / 25)) / 2);
}

export function rankOf(level: number): string {
	return RANKS.findLast(([from]) => level >= from)?.[1] ?? RANKS[0][1];
}

export interface LevelProgress {
	level: number;
	gained: number;
	needed: number;
}

export function levelProgress(xp: number): LevelProgress {
	const level = levelOf(xp);
	const start = xpToReach(level);
	return {level, gained: Math.floor(xp - start), needed: xpToReach(level + 1) - start};
}

export const DEEDS = ['messages', 'callMinutes', 'wins', 'plants', 'bossHits', 'teamWins'] as const;
export type Deed = (typeof DEEDS)[number];
export type DeedCounts = Record<Deed, number>;

export const NO_DEEDS: DeedCounts = {messages: 0, callMinutes: 0, wins: 0, plants: 0, bossHits: 0, teamWins: 0};

export interface Challenge {
	deed: Deed;
	goal: number;
	xp: number;
	label: string;
}

const CHALLENGES_PER_DAY = 3;
const CHALLENGE_KINDS: Record<Deed, {goals: ReadonlyArray<number>; label: (goal: number) => string}> = {
	messages: {goals: [10, 15, 25], label: (goal) => `Send ${goal} messages`},
	callMinutes: {goals: [15, 30, 45], label: (goal) => `Spend ${goal} minutes in a call with someone`},
	wins: {goals: [2, 3, 5], label: (goal) => `Win ${goal} fights`},
	plants: {goals: [3, 5, 8], label: (goal) => `Plant ${goal} things in a call garden`},
	bossHits: {goals: [10, 20, 30], label: (goal) => `Hit a call boss ${goal} times`},
	teamWins: {goals: [1, 2, 3], label: (goal) => (goal === 1 ? 'Win a party or raid' : `Win ${goal} parties or raids`)},
};
const CHALLENGE_XP = [60, 90, 140];

export function dayOf(time: number): string {
	const date = new Date(time);
	const month = String(date.getMonth() + 1).padStart(2, '0');
	return `${date.getFullYear()}-${month}-${String(date.getDate()).padStart(2, '0')}`;
}

function hashText(text: string): number {
	let hash = 17;
	for (const character of text) hash = (Math.imul(hash, 31) + character.charCodeAt(0)) | 0;
	return hash;
}

/** Three different things to do, new every day. Sending messages is always one, since anyone can do that. */
export function challengesFor(userId: string, day: string): Array<Challenge> {
	const random = seededRandom(hashText(`${userId}:${day}`));
	const others: Array<Deed> = DEEDS.filter((deed) => deed !== 'messages');
	const deeds: Array<Deed> = ['messages'];
	while (deeds.length < CHALLENGES_PER_DAY) {
		deeds.push(...others.splice(Math.floor(random() * others.length), 1));
	}
	return deeds.map((deed) => {
		const size = Math.floor(random() * CHALLENGE_XP.length);
		const goal = CHALLENGE_KINDS[deed].goals[size];
		return {deed, goal, xp: CHALLENGE_XP[size], label: CHALLENGE_KINDS[deed].label(goal)};
	});
}
