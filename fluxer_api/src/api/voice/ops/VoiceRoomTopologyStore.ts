// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FluxerVoiceAffinityTarget, IFluxerVoiceRoomStore} from '@app/api/infrastructure/FluxerVoiceRoomStore';
import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {VOICE_ROOM_TOPOLOGY_PROTOCOL_LIMITS, type VoiceRoomTopologyLimits} from '@app/api/voice/ops/VoiceOpsSpanBudget';
import {VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE} from '@fluxer/constants/src/VoiceOpsConstants';
import {type VoiceRoomTopology, VoiceRoomTopologySchema} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export type {VoiceRoomTopology};

const TOPOLOGY_PREFIX = 'voice:fv:room_topology';
const VOICE_SPANNED_ROOMS_KEY = 'voice:fv:spanned_rooms';
const VOICE_TOPOLOGY_ROOMS_KEY = 'voice:fv:topology_rooms';
const VOICE_ROOM_TOPOLOGY_TTL_SECONDS = 24 * 60 * 60;

export interface StoredVoiceRoomTopology {
	record: VoiceRoomTopology;
	raw: string;
}

export interface VoiceRoomNode {
	serverId: string;
	regionId: string;
}

export function voiceRoomTopologyKey(room: string): string {
	return `${TOPOLOGY_PREFIX}:${room}`;
}

function serializeVoiceRoomTopology(record: VoiceRoomTopology): string {
	const hints = Object.keys(record.owners_hint)
		.sort()
		.map((key) => [key, record.owners_hint[key]!] as const);
	return JSON.stringify({
		home: record.home,
		home_region: record.home_region,
		home_epoch: record.home_epoch,
		topology_epoch: record.topology_epoch,
		satellites: record.satellites.map((satellite) => ({
			server_id: satellite.server_id,
			region_id: satellite.region_id,
			purpose: satellite.purpose,
			since: satellite.since,
		})),
		owners_hint: Object.fromEntries(hints),
		...(record.job_id !== undefined && {job_id: record.job_id}),
		...(record.span_until !== undefined && {span_until: record.span_until}),
	});
}

export function parseVoiceRoomTopology(raw: string): VoiceRoomTopology | null {
	const record = parseJsonRecord(raw);
	if (record === null) return null;
	const parsed = VoiceRoomTopologySchema.safeParse(record);
	return parsed.success ? parsed.data : null;
}

export function voiceRoomTopologyNodes(record: VoiceRoomTopology): Array<VoiceRoomNode> {
	return [
		{serverId: record.home, regionId: record.home_region},
		...record.satellites.map((satellite) => ({serverId: satellite.server_id, regionId: satellite.region_id})),
	];
}

export function voiceRoomSurvivors(record: VoiceRoomTopology): Array<VoiceRoomNode> {
	const hinted = new Map<string, number>();
	for (const serverId of Object.values(record.owners_hint)) hinted.set(serverId, (hinted.get(serverId) ?? 0) + 1);
	return record.satellites
		.map((satellite, index) => ({satellite, index, hints: hinted.get(satellite.server_id) ?? 0}))
		.sort((left, right) => right.hints - left.hints || left.index - right.index)
		.map(({satellite}) => ({serverId: satellite.server_id, regionId: satellite.region_id}));
}

export function isVoiceRoomTopologyMember(record: VoiceRoomTopology, serverId: string): boolean {
	return record.home === serverId || record.satellites.some((satellite) => satellite.server_id === serverId);
}

export function isVoiceRoomSpanned(record: VoiceRoomTopology): boolean {
	return record.satellites.length > 0;
}

export function voiceRoomOwnersHint(record: VoiceRoomTopology, userId: string, nowMs: number): string | null {
	if (record.span_until === undefined || record.span_until <= nowMs) return null;
	const hinted = record.owners_hint[`u:${userId}`];
	if (hinted === undefined) return null;
	return record.satellites.some((satellite) => satellite.server_id === hinted && satellite.purpose === 'span')
		? hinted
		: null;
}

export class VoiceRoomTopologyOverBudget extends Error {
	constructor(room: string) {
		super(`voice room topology of ${room} would exceed the link budget of its nodes`);
		this.name = 'VoiceRoomTopologyOverBudget';
	}
}

export class VoiceRoomTopologyConflict extends Error {
	constructor(room: string) {
		super(`voice room topology of ${room} changed underneath`);
		this.name = 'VoiceRoomTopologyConflict';
	}
}

export type VoiceRoomTopologyLimitsOf = (nodes: ReadonlyArray<VoiceRoomNode>) => Promise<VoiceRoomTopologyLimits>;

function spanSatellites(record: VoiceRoomTopology): number {
	return record.satellites.filter((satellite) => satellite.purpose === 'span').length;
}

function grows(current: VoiceRoomTopology | null, next: VoiceRoomTopology): {satellites: boolean; hints: boolean} {
	return {
		satellites: spanSatellites(next) > (current === null ? 0 : spanSatellites(current)),
		hints: Object.keys(next.owners_hint).length > Object.keys(current?.owners_hint ?? {}).length,
	};
}

function withinLimits(
	current: VoiceRoomTopology | null,
	next: VoiceRoomTopology,
	limits: VoiceRoomTopologyLimits,
): boolean {
	const grown = grows(current, next);
	if (grown.satellites && next.satellites.length > limits.satellites) return false;
	return !(grown.hints && Object.keys(next.owners_hint).length > limits.ownersHint);
}

function validNext(current: VoiceRoomTopology | null, next: VoiceRoomTopology): boolean {
	if (next.satellites.length > VOICE_MIGRATE_SPAN_SATELLITES_ENVELOPE) return false;
	if (next.satellites.some((satellite) => satellite.server_id === next.home)) return false;
	if (new Set(next.satellites.map((satellite) => satellite.server_id)).size !== next.satellites.length) return false;
	if (current === null) return next.topology_epoch >= 1 && next.home_epoch >= 1;
	if (next.topology_epoch !== current.topology_epoch + 1) return false;
	return next.home_epoch === current.home_epoch || next.home_epoch === current.home_epoch + 1;
}

function roomTarget(room: string) {
	const context = parseRoomName(room);
	if (context === null) return null;
	return {guildId: isDMRoom(context) ? undefined : context.guildId, channelId: context.channelId};
}

export class VoiceRoomTopologyStore {
	constructor(
		private readonly kvClient: Pick<
			IKVProvider,
			'get' | 'setnx' | 'compareAndSwap' | 'releaseLock' | 'expire' | 'sadd' | 'srem' | 'smembers'
		>,
		private readonly affinity: Pick<IFluxerVoiceRoomStore, 'get' | 'replace' | 'claim' | 'refresh'>,
		private readonly limits: VoiceRoomTopologyLimitsOf = async () => VOICE_ROOM_TOPOLOGY_PROTOCOL_LIMITS,
	) {}

	async read(room: string): Promise<StoredVoiceRoomTopology | null> {
		const raw = await this.kvClient.get(voiceRoomTopologyKey(room));
		if (raw === null) return null;
		const record = parseVoiceRoomTopology(raw);
		return record === null ? null : {record, raw};
	}

	async spannedRooms(): Promise<Array<string>> {
		return this.kvClient.smembers(VOICE_SPANNED_ROOMS_KEY);
	}

	async forgetSpanned(room: string): Promise<void> {
		await this.kvClient.srem(VOICE_SPANNED_ROOMS_KEY, room);
	}

	async topologyRooms(): Promise<Array<string>> {
		return this.kvClient.smembers(VOICE_TOPOLOGY_ROOMS_KEY);
	}

	async forgetRoom(room: string): Promise<void> {
		await this.kvClient.srem(VOICE_TOPOLOGY_ROOMS_KEY, room);
		await this.kvClient.srem(VOICE_SPANNED_ROOMS_KEY, room);
	}

	async commit(
		room: string,
		current: StoredVoiceRoomTopology | null,
		next: VoiceRoomTopology,
		home: FluxerVoiceAffinityTarget,
	): Promise<StoredVoiceRoomTopology> {
		if (!validNext(current?.record ?? null, next) || home.serverId !== next.home) {
			throw new Error(`invalid voice room topology step for ${room}`);
		}
		const grown = grows(current?.record ?? null, next);
		if (
			(grown.satellites || grown.hints) &&
			!withinLimits(current?.record ?? null, next, await this.limits(voiceRoomTopologyNodes(next)))
		) {
			throw new VoiceRoomTopologyOverBudget(room);
		}
		const raw = serializeVoiceRoomTopology(next);
		const key = voiceRoomTopologyKey(room);
		const written =
			current === null
				? await this.kvClient.setnx(key, raw, VOICE_ROOM_TOPOLOGY_TTL_SECONDS)
				: await this.kvClient.compareAndSwap(key, current.raw, raw, VOICE_ROOM_TOPOLOGY_TTL_SECONDS);
		if (!written) throw new VoiceRoomTopologyConflict(room);
		await this.kvClient.sadd(VOICE_TOPOLOGY_ROOMS_KEY, room);
		if (isVoiceRoomSpanned(next) || (current !== null && isVoiceRoomSpanned(current.record))) {
			await this.kvClient.sadd(VOICE_SPANNED_ROOMS_KEY, room);
		} else await this.kvClient.srem(VOICE_SPANNED_ROOMS_KEY, room);
		await this.pointAffinity(room, home);
		return {record: next, raw};
	}

	async remove(room: string, current: StoredVoiceRoomTopology): Promise<boolean> {
		const removed = await this.kvClient.releaseLock(voiceRoomTopologyKey(room), current.raw);
		if (removed) await this.forgetRoom(room);
		return removed;
	}

	async align(room: string, home: FluxerVoiceAffinityTarget): Promise<void> {
		await this.kvClient.expire(voiceRoomTopologyKey(room), VOICE_ROOM_TOPOLOGY_TTL_SECONDS);
		await this.pointAffinity(room, home);
	}

	async refresh(room: string, record: VoiceRoomTopology): Promise<void> {
		await this.kvClient.expire(voiceRoomTopologyKey(room), VOICE_ROOM_TOPOLOGY_TTL_SECONDS);
		const target = roomTarget(room);
		if (target === null) return;
		const stored = await this.affinity.get(target.guildId, target.channelId);
		if (stored?.serverId === record.home) await this.affinity.refresh(target.guildId, target.channelId);
	}

	async affinityServer(room: string): Promise<string | null> {
		const target = roomTarget(room);
		if (target === null) return null;
		return (await this.affinity.get(target.guildId, target.channelId))?.serverId ?? null;
	}

	private async pointAffinity(room: string, home: FluxerVoiceAffinityTarget): Promise<void> {
		const target = roomTarget(room);
		if (target === null) return;
		for (let attempt = 0; attempt < 3; attempt += 1) {
			const stored = await this.affinity.get(target.guildId, target.channelId);
			if (stored === null) {
				const claimed = await this.affinity.claim(target.guildId, target.channelId, home);
				if (claimed?.serverId === home.serverId && claimed.regionId === home.regionId) return;
				continue;
			}
			if (stored.serverId === home.serverId && stored.regionId === home.regionId) {
				await this.affinity.refresh(target.guildId, target.channelId);
				return;
			}
			if (await this.affinity.replace(target.guildId, target.channelId, stored, home)) return;
		}
		throw new VoiceRoomTopologyConflict(room);
	}
}

const MOVE_LOCK_PREFIX = 'voice:fv:room_move';

export interface VoiceRoomMoveLockHolder {
	job_id: string;
	origin: string;
	drain: boolean;
}

export function voiceRoomMoveLockKey(room: string): string {
	return `${MOVE_LOCK_PREFIX}:${room}`;
}

export function serializeVoiceRoomMoveLockHolder(holder: VoiceRoomMoveLockHolder): string {
	return JSON.stringify({job_id: holder.job_id, origin: holder.origin, drain: holder.drain});
}

function parseHolder(raw: string): VoiceRoomMoveLockHolder | null {
	const record = parseJsonRecord(raw);
	if (record === null) return null;
	const {job_id: jobId, origin, drain} = record;
	if (typeof jobId !== 'string' || typeof origin !== 'string' || typeof drain !== 'boolean') return null;
	return {job_id: jobId, origin, drain};
}

export type VoiceRoomMoveLockResult =
	| {acquired: true}
	| {acquired: false; holder: VoiceRoomMoveLockHolder | null; preempted: false}
	| {acquired: true; holder: VoiceRoomMoveLockHolder; preempted: true};

export class VoiceRoomMoveLock {
	constructor(
		private readonly kvClient: Pick<IKVProvider, 'get' | 'setnx' | 'extendLock' | 'releaseLock' | 'compareAndSwap'>,
		private readonly ttlSeconds: number,
	) {}

	async holder(room: string): Promise<VoiceRoomMoveLockHolder | null> {
		const raw = await this.kvClient.get(voiceRoomMoveLockKey(room));
		return raw === null ? null : parseHolder(raw);
	}

	async acquire(room: string, holder: VoiceRoomMoveLockHolder): Promise<VoiceRoomMoveLockResult> {
		const key = voiceRoomMoveLockKey(room);
		const value = serializeVoiceRoomMoveLockHolder(holder);
		for (let attempt = 0; attempt < 3; attempt += 1) {
			if (await this.kvClient.setnx(key, value, this.ttlSeconds)) return {acquired: true};
			const raw = await this.kvClient.get(key);
			if (raw === null) continue;
			if (raw === value) return {acquired: true};
			const current = parseHolder(raw);
			if (!holder.drain || current?.drain === true) return {acquired: false, holder: current, preempted: false};
			if (await this.kvClient.compareAndSwap(key, raw, value, this.ttlSeconds)) {
				return {
					acquired: true,
					holder: current ?? {job_id: 'unknown', origin: 'unknown', drain: false},
					preempted: true,
				};
			}
		}
		return {acquired: false, holder: await this.holder(room), preempted: false};
	}

	async handover(room: string, from: VoiceRoomMoveLockHolder, to: VoiceRoomMoveLockHolder): Promise<boolean> {
		return this.kvClient.compareAndSwap(
			voiceRoomMoveLockKey(room),
			serializeVoiceRoomMoveLockHolder(from),
			serializeVoiceRoomMoveLockHolder(to),
			this.ttlSeconds,
		);
	}

	async refresh(room: string, holder: VoiceRoomMoveLockHolder): Promise<boolean> {
		return this.kvClient.extendLock(
			voiceRoomMoveLockKey(room),
			serializeVoiceRoomMoveLockHolder(holder),
			this.ttlSeconds,
		);
	}

	async release(room: string, holder: VoiceRoomMoveLockHolder): Promise<boolean> {
		return this.kvClient.releaseLock(voiceRoomMoveLockKey(room), serializeVoiceRoomMoveLockHolder(holder));
	}
}
