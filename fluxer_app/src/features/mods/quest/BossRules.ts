// SPDX-License-Identifier: AGPL-3.0-or-later

import {clamp, seededRandom} from '@app/features/mods/garden/GardenGenes';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

export const BOSS_TIME_MS = 2 * 60 * 60 * 1000;
export const HIT_COOLDOWN_MS = 2500;
export const BOSS_XP = 120;
const LONGEST_MESSAGE = 8000;
const MOST_FIGHTERS = 100;
const HIGHEST_DAMAGE = 1_000_000;
const BOSS_HEALTH = [1200, 1800, 2600];
const USER_ID = /^\d{1,20}$/;

export type Damage = ReadonlyMap<string, number>;

export interface CallBoss {
	/** Tells one boss from the next. Everyone in a call works out the same one from the clock. */
	key: string;
	round: number;
	look: number;
	maxHealth: number;
	endsAt: number;
}

export function bossIn(channelId: string, now: number): CallBoss {
	const round = Math.floor(now / BOSS_TIME_MS);
	const random = seededRandom((Number(BigInt(channelId) % 1_000_003n) * 31 + round) | 0);
	return {
		key: `${channelId}:${round}`,
		round,
		look: Math.floor(random() * 1000),
		maxHealth: BOSS_HEALTH[Math.floor(random() * BOSS_HEALTH.length)],
		endsAt: (round + 1) * BOSS_TIME_MS,
	};
}

export function healthLeft(boss: CallBoss, damage: Damage): number {
	let total = 0;
	for (const dealt of damage.values()) total += dealt;
	return clamp(boss.maxHealth - total, 0, boss.maxHealth);
}

/** Everyone's damage only ever grows, so the higher number is always the newer one. */
export function mergeDamage(a: Damage, b: Damage): Damage {
	const merged = new Map(a);
	for (const [userId, dealt] of b) {
		if (merged.size >= MOST_FIGHTERS && !merged.has(userId)) continue;
		merged.set(userId, Math.max(merged.get(userId) ?? 0, dealt));
	}
	return merged;
}

export function covers(a: Damage, b: Damage): boolean {
	return [...b].every(([userId, dealt]) => (a.get(userId) ?? 0) >= dealt);
}

export interface BossMessage {
	asks: boolean;
	round: number;
	damage: Damage;
}

export function encodeBossMessage({asks, round, damage}: BossMessage): string {
	return JSON.stringify({q: asks ? 1 : 0, r: round, d: [...damage].slice(0, MOST_FIGHTERS)});
}

export function parseBossMessage(text: string): BossMessage | null {
	if (text.length > LONGEST_MESSAGE) return null;
	let message: unknown;
	try {
		message = JSON.parse(text);
	} catch {
		return null;
	}
	if (!isRecord(message) || !Array.isArray(message.d) || message.d.length > MOST_FIGHTERS) return null;
	if (typeof message.r !== 'number' || !Number.isSafeInteger(message.r)) return null;
	const damage = new Map<string, number>();
	for (const entry of message.d as Array<unknown>) {
		if (!Array.isArray(entry) || entry.length !== 2) return null;
		const [userId, dealt] = entry as Array<unknown>;
		if (typeof userId !== 'string' || !USER_ID.test(userId)) return null;
		if (typeof dealt !== 'number' || !Number.isSafeInteger(dealt) || dealt < 0 || dealt > HIGHEST_DAMAGE) return null;
		damage.set(userId, dealt);
	}
	return {asks: message.q === 1, round: message.r, damage};
}
