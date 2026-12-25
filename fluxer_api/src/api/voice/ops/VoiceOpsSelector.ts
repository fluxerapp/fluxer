// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {compareText} from '@app/api/utils/StringComparison';
import type {VoiceOpsGranularity} from '@fluxer/constants/src/VoiceOpsConstants';
import type {VoiceOpsSelector, VoiceOpsSelectorBase} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';

export interface VoiceOpsFleetParticipant {
	userId: string;
	conn: string;
	owner: string;
	class: number;
	camera: boolean;
	screen: boolean;
	legacy: boolean | null;
	talkBps: number;
}

export interface VoiceOpsFleetRoom {
	room: string;
	guildId: string | null;
	channelId: string;
	dm: boolean;
	home: string;
	homeRegion: string;
	nodes: ReadonlyArray<string>;
	spanned: boolean;
	split: boolean;
	sessions: number;
	seamless: number;
	legacy: number;
	egressBps: number;
	ingressBps: number;
	maxClass: number;
	screens: number;
	cameras: number;
	qosActive: boolean;
	ageMs: number;
	movedAtMs: number | null;
	movedFrom: string | null;
	locked: boolean;
	participants: ReadonlyArray<VoiceOpsFleetParticipant>;
}

export interface VoiceOpsSelectorNode {
	serverId: string;
	regionId: string;
	labels: ReadonlyArray<string>;
}

interface VoiceOpsResolvedRoom {
	room: VoiceOpsFleetRoom;
	participants: ReadonlyArray<VoiceOpsFleetParticipant> | null;
}

export interface VoiceOpsResolution {
	rooms: Array<VoiceOpsResolvedRoom>;
	leftOutDmRooms: number;
}

export interface VoiceOpsSelectorAccess {
	includeDm: boolean;
	nodeDrain: boolean;
}

function anyOf<T>(values: ReadonlyArray<T> | undefined, test: (value: T) => boolean): boolean {
	return values === undefined || values.some(test);
}

function nodeTerms(selector: VoiceOpsSelectorBase, room: VoiceOpsFleetRoom, nodes: Map<string, VoiceOpsSelectorNode>) {
	const hosts = room.nodes.map((serverId) => nodes.get(serverId)).filter((node) => node !== undefined);
	return (
		anyOf(selector.nodes, (id) => room.nodes.includes(id)) &&
		anyOf(selector.regions, (region) => hosts.some((node) => node.regionId === region)) &&
		anyOf(selector.pools, (pool) => hosts.some((node) => node.labels.includes(pool)))
	);
}

function roomTerms(selector: VoiceOpsSelectorBase, room: VoiceOpsFleetRoom): boolean {
	return (
		anyOf(selector.rooms, (name) => name === room.room) &&
		anyOf(selector.guilds, (guild) => guild === room.guildId) &&
		anyOf(selector.channels, (channel) => !room.dm && channel === room.channelId) &&
		anyOf(selector.dm_calls, (channel) => room.dm && channel === room.channelId) &&
		(selector.min_class === undefined || room.maxClass >= selector.min_class) &&
		(selector.max_class === undefined || room.maxClass <= selector.max_class) &&
		(selector.has_screen === undefined || room.screens > 0 === selector.has_screen) &&
		(selector.has_video === undefined || room.cameras > 0 === selector.has_video) &&
		(selector.client_mix !== 'seamless_only' || room.legacy === 0) &&
		(selector.max_participants === undefined || room.sessions <= selector.max_participants)
	);
}

function userMatches(selector: VoiceOpsSelectorBase, room: VoiceOpsFleetRoom): ReadonlyArray<VoiceOpsFleetParticipant> {
	if (selector.users === undefined) return room.participants;
	const wanted = new Set(selector.users);
	return room.participants.filter((participant) => wanted.has(participant.userId));
}

function matches(
	selector: VoiceOpsSelectorBase,
	room: VoiceOpsFleetRoom,
	nodes: Map<string, VoiceOpsSelectorNode>,
): ReadonlyArray<VoiceOpsFleetParticipant> | null {
	if (!nodeTerms(selector, room, nodes) || !roomTerms(selector, room)) return null;
	const matched = userMatches(selector, room);
	if (selector.users !== undefined && matched.length === 0) return null;
	return matched;
}

function voiceOpsFractionRank(jobId: string, room: string): string {
	return createHash('sha256').update(`${jobId}\u0000${room}`).digest('hex');
}

function onlyBase(selector: VoiceOpsSelectorBase): boolean {
	return (
		selector.users === undefined &&
		selector.guilds === undefined &&
		selector.channels === undefined &&
		selector.rooms === undefined &&
		selector.dm_calls === undefined
	);
}

export function resolveVoiceOpsSelector(input: {
	selector: VoiceOpsSelector;
	granularity: VoiceOpsGranularity;
	rooms: ReadonlyArray<VoiceOpsFleetRoom>;
	nodes: ReadonlyArray<VoiceOpsSelectorNode>;
	access: VoiceOpsSelectorAccess;
	jobId: string;
}): VoiceOpsResolution {
	const {selector, granularity, access, jobId} = input;
	const nodes = new Map(input.nodes.map((node) => [node.serverId, node]));
	const nodeDrainSelector = access.nodeDrain && onlyBase(selector);
	const resolved: Array<VoiceOpsResolvedRoom> = [];
	let leftOutDmRooms = 0;
	for (const room of input.rooms) {
		const matched = matches(selector, room, nodes);
		if (matched === null) continue;
		const excluded = selector.exclude === undefined ? null : matches(selector.exclude, room, nodes);
		const excludesParticipants = granularity === 'participants' && selector.exclude?.users !== undefined;
		if (excluded !== null && !excludesParticipants) continue;
		if (room.dm && !access.includeDm && !nodeDrainSelector) {
			leftOutDmRooms += 1;
			continue;
		}
		let participants: ReadonlyArray<VoiceOpsFleetParticipant> | null = null;
		if (granularity === 'participants') {
			const dropped = new Set((excluded ?? []).map((participant) => participant.conn));
			participants = matched.filter((participant) => !dropped.has(participant.conn));
			if (participants.length === 0) continue;
		}
		resolved.push({room, participants});
	}
	let ordered = resolved.sort((left, right) =>
		voiceOpsFractionRank(jobId, left.room.room).localeCompare(voiceOpsFractionRank(jobId, right.room.room)),
	);
	if (selector.fraction !== undefined) {
		ordered = ordered.slice(0, Math.ceil((ordered.length * selector.fraction) / 100));
	}
	if (selector.max_rooms !== undefined) ordered = ordered.slice(0, selector.max_rooms);
	if (selector.sessions_max !== undefined) {
		const capped: Array<VoiceOpsResolvedRoom> = [];
		let sessions = 0;
		for (const entry of ordered) {
			const count = entry.participants?.length ?? entry.room.sessions;
			if (sessions + count > selector.sessions_max && capped.length > 0) break;
			capped.push(entry);
			sessions += count;
		}
		ordered = capped;
	}
	return {
		rooms: ordered.sort((left, right) => compareText(left.room.room, right.room.room)),
		leftOutDmRooms: selector.users === undefined && selector.rooms === undefined ? leftOutDmRooms : 0,
	};
}
