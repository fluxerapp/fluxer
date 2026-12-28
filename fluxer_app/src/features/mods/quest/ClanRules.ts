// SPDX-License-Identifier: AGPL-3.0-or-later

import {isCount, isId} from '@app/features/mods/quest/TeamMessages';
import {isRecord} from '@fluxer/record_utils/src/RecordGuards';

export const CLAN_COLORS = ['#e0605e', '#e8954a', '#e2c04b', '#6fbf73', '#4cb8b0', '#5b9be6', '#8f7ae6', '#d977b8'];
export const MAX_CLAN_NAME = 24;
export const MAX_CLAN_TAG = 4;
export const WEEKLY_GOAL_XP = 200;
const MAX_MEMBERS = 100;
const MAX_XP = 1e9;
const MAX_CODE_LENGTH = 400;
const XP_PER_LEVEL = 2000;
const HIGHEST_BONUS_LEVEL = 10;
const BONUS_PER_LEVEL = 0.01;
const WEEKLY_XP_PER_MEMBER = 1500;
const WEEK_MS = 7 * 24 * 60 * 60 * 1000;
/** 5 January 1970 was a Monday, so that weeks start on one. */
const FIRST_MONDAY_MS = 4 * 24 * 60 * 60 * 1000;
const CODE_PREFIX = 'fluxer-clan:';
const CLAN_ID = /^[a-z0-9]{6,24}$/;
const TAG = /^[\p{L}\p{N}]+$/u;
const CONTROL_CHARACTERS = /[\p{Cc}\p{Cf}]/gu;

export interface ClanMember {
	/** All XP earned since joining. */
	xp: number;
	week: number;
	weekXp: number;
	joinedAt: number;
	leftAt: number;
}

/** What makes a clan that clan. It never changes, so an invite is all it takes to join. */
export interface ClanBadge {
	id: string;
	name: string;
	tag: string;
	color: number;
	founderId: string;
}

export interface ClanState extends ClanBadge {
	members: ReadonlyMap<string, ClanMember>;
}

export function cleanName(name: string): string {
	return Array.from(name.replace(CONTROL_CHARACTERS, '').replace(/\s+/g, ' ').trim()).slice(0, MAX_CLAN_NAME).join('');
}

export function cleanTag(tag: string): string {
	const letters = Array.from(tag).filter((letter) => TAG.test(letter));
	return letters.slice(0, MAX_CLAN_TAG).join('').toUpperCase();
}

export function weekOf(now: number): number {
	return Math.floor((now - FIRST_MONDAY_MS) / WEEK_MS);
}

export function isActive(member: ClanMember): boolean {
	return member.joinedAt > member.leftAt;
}

export function activeMembers(clan: ClanState): Array<[userId: string, member: ClanMember]> {
	return [...clan.members].filter(([, member]) => isActive(member)).sort(([, a], [, b]) => b.xp - a.xp);
}

export function newMember(now: number): ClanMember {
	return {xp: 0, week: weekOf(now), weekXp: 0, joinedAt: now, leftAt: 0};
}

export function earn(member: ClanMember, xp: number, now: number): ClanMember {
	const week = weekOf(now);
	const weekXp = (member.week === week ? member.weekXp : 0) + xp;
	return {...member, xp: Math.min(MAX_XP, member.xp + xp), week, weekXp: Math.min(MAX_XP, weekXp)};
}

function mergeMember(a: ClanMember, b: ClanMember): ClanMember {
	let weekXp = Math.max(a.weekXp, b.weekXp);
	if (a.week !== b.week) weekXp = a.week > b.week ? a.weekXp : b.weekXp;
	return {
		xp: Math.max(a.xp, b.xp),
		week: Math.max(a.week, b.week),
		weekXp,
		joinedAt: Math.max(a.joinedAt, b.joinedAt),
		leftAt: Math.max(a.leftAt, b.leftAt),
	};
}

/** Gives the same clan in whichever order people meet, because every number only ever grows. */
export function mergeClan(mine: ClanState, theirs: ClanState): ClanState {
	const members = new Map(mine.members);
	for (const [userId, member] of theirs.members) {
		const known = members.get(userId);
		members.set(userId, known ? mergeMember(known, member) : member);
	}
	const kept = [...members].sort(([a], [b]) => (a < b ? -1 : 1)).slice(0, MAX_MEMBERS);
	return {...mine, members: new Map(kept)};
}

export function clanSummary({members}: ClanState): string {
	return JSON.stringify([...members].sort(([a], [b]) => (a < b ? -1 : 1)));
}

export interface ClanLevel {
	level: number;
	gained: number;
	needed: number;
	bonus: number;
}

export function clanLevel(clan: ClanState): ClanLevel {
	let left = [...clan.members.values()].reduce((total, {xp}) => total + xp, 0);
	let level = 1;
	while (left >= level * XP_PER_LEVEL) {
		left -= level * XP_PER_LEVEL;
		level += 1;
	}
	return {
		level,
		gained: left,
		needed: level * XP_PER_LEVEL,
		bonus: Math.min(level, HIGHEST_BONUS_LEVEL) * BONUS_PER_LEVEL,
	};
}

export function weeklyGoal(clan: ClanState, now: number): {gained: number; goal: number} {
	const week = weekOf(now);
	const active = activeMembers(clan);
	const gained = active.reduce((total, [, member]) => total + (member.week === week ? member.weekXp : 0), 0);
	return {gained, goal: Math.max(1, active.length) * WEEKLY_XP_PER_MEMBER};
}

export function parseBadge(value: unknown): ClanBadge | null {
	if (!isRecord(value)) return null;
	const {id, name, tag, color, founderId} = value;
	if (typeof id !== 'string' || !CLAN_ID.test(id) || !isId(founderId)) return null;
	if (typeof name !== 'string' || name === '' || cleanName(name) !== name) return null;
	if (typeof tag !== 'string' || tag === '' || cleanTag(tag) !== tag) return null;
	if (!isCount(color, CLAN_COLORS.length - 1)) return null;
	return {id, name, tag, color, founderId};
}

export function toWire(clan: ClanState): Record<string, unknown> {
	const {id, name, tag, color, founderId, members} = clan;
	const rows = [...members].map(([userId, m]) => [userId, m.xp, m.week, m.weekXp, m.joinedAt, m.leftAt]);
	return {id, name, tag, color, founderId, members: rows};
}

export function parseClan(value: unknown, now: number): ClanState | null {
	const badge = parseBadge(value);
	if (!badge || !isRecord(value) || !Array.isArray(value.members) || value.members.length > MAX_MEMBERS) return null;
	// Clocks differ a little, but a time far ahead would keep someone from ever leaving or joining again.
	const latest = now + WEEK_MS;
	const members = new Map<string, ClanMember>();
	for (const row of value.members as Array<unknown>) {
		if (!Array.isArray(row) || row.length !== 6) return null;
		const [userId, xp, week, weekXp, joinedAt, leftAt] = row as Array<unknown>;
		if (!isId(userId) || !isCount(xp, MAX_XP) || !isCount(week, weekOf(latest)) || !isCount(weekXp, MAX_XP))
			return null;
		if (!isCount(joinedAt, latest) || !isCount(leftAt, latest)) return null;
		members.set(userId, {xp, week, weekXp, joinedAt, leftAt});
	}
	return {...badge, members};
}

export function toInvite({id, name, tag, color, founderId}: ClanBadge): string {
	const bytes = new TextEncoder().encode(JSON.stringify({id, name, tag, color, founderId}));
	const text = btoa(String.fromCharCode(...bytes));
	return `${CODE_PREFIX}${text.replaceAll('+', '-').replaceAll('/', '_').replace(/=+$/, '')}`;
}

/** Finds an invite anywhere in what someone pasted. */
export function readInvite(text: string): ClanBadge | null {
	const start = text.indexOf(CODE_PREFIX);
	if (start < 0) return null;
	const code = /^[\w-]+/.exec(text.slice(start + CODE_PREFIX.length))?.[0] ?? '';
	if (code.length > MAX_CODE_LENGTH) return null;
	try {
		const bytes = atob(code.replaceAll('-', '+').replaceAll('_', '/'));
		return parseBadge(JSON.parse(new TextDecoder().decode(Uint8Array.from(bytes, (byte) => byte.charCodeAt(0)))));
	} catch {
		return null;
	}
}
