// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import type {VoiceOpsNodeClient, VoiceOpsNodeRef} from '@app/api/voice/ops/VoiceOpsNodeClient';
import {
	isVoiceRoomSpanned,
	type VoiceRoomTopology,
	type VoiceRoomTopologyStore,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {VoiceServerHealthState} from '@app/api/voice/VoiceServerHealth';
import type {MigLinkHealth} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VOICE_MIG_LEASE_MS = 6_000;
export const VOICE_MIG_LEASE_RENEW_MS = 2_000;
const VOICE_MIG_LEASE_DRIFT_MS = 1_000;
const VOICE_MIG_LINK_LAPSE_MS = 3_000;
const VOICE_MIG_VOUCH_MAX_MS = 3_000;
export const VOICE_MIG_DEAD_HOME_POLL_MS = 500;
const VOICE_MIG_DEAD_LINK_SILENCE_MS = 1_000;
const VOICE_MIG_REFUSED_CODE = 'ECONNREFUSED';
const VOICE_MIG_LEASE_ROOMS_MAX = 4_096;
export const VOICE_MIG_LEASE_CALL_TIMEOUT_MS = 1_500;
const LEASE_RECORD_PREFIX = 'voice:fv:room_lease';
const LEASE_RECORD_TTL_SECONDS = Math.ceil((VOICE_MIG_LEASE_MS + VOICE_MIG_LEASE_DRIFT_MS) / 1000);

export interface VoiceOpsLeaseRecord {
	home: string;
	homeEpoch: number;
	ackedAtMs: number;
}

function voiceOpsLeaseKey(room: string): string {
	return `${LEASE_RECORD_PREFIX}:${room}`;
}

function parseVoiceOpsLease(raw: string | null): VoiceOpsLeaseRecord | null {
	if (raw === null) return null;
	const [home, epoch, acked] = raw.split('|');
	const homeEpoch = Number(epoch);
	const ackedAtMs = Number(acked);
	if (home === undefined || home === '' || !Number.isSafeInteger(homeEpoch) || !Number.isSafeInteger(ackedAtMs)) {
		return null;
	}
	return {home, homeEpoch, ackedAtMs};
}

export interface VoiceOpsHomeDeath {
	homeEpoch: number;
	refusedAtMs: number;
}

function refusedEntry(entry: string): boolean {
	const separator = entry.lastIndexOf(': ');
	return (separator === -1 ? entry : entry.slice(separator + 2)).trim() === VOICE_MIG_REFUSED_CODE;
}

export function voiceOpsHomeDeath(homeEpoch: number, health: VoiceServerHealthState): VoiceOpsHomeDeath | null {
	if (health.status !== 'down' || health.checkedAt === null || health.error === null) return null;
	if (!health.error.split(', ').every(refusedEntry)) return null;
	return {homeEpoch, refusedAtMs: health.checkedAt.getTime()};
}

interface VoiceOpsPromotionInput {
	nowMs: number;
	lease: VoiceOpsLeaseRecord | null;
	homeDeath: VoiceOpsHomeDeath | null;
	candidateLinkLapsedForMs: number | null;
	candidateLinkSilentForMs: number | null;
	candidateLastVouchAckAgeMs: number | null;
	vouchMs: number;
}

type VoiceOpsPromotionBlock = 'api_lease_live' | 'link_alive' | 'vouch_recent';

export interface VoiceOpsPromotionVerdict {
	allowed: boolean;
	blocked: Array<VoiceOpsPromotionBlock>;
	waitMs: number;
	leaseEndedEarly: boolean;
}

export function voiceOpsDeathCountsFromMs(lease: VoiceOpsLeaseRecord): number {
	return lease.ackedAtMs + VOICE_MIG_LEASE_DRIFT_MS;
}

function leaseEndedByDeath(lease: VoiceOpsLeaseRecord, death: VoiceOpsHomeDeath | null): boolean {
	return death !== null && death.homeEpoch === lease.homeEpoch && death.refusedAtMs >= voiceOpsDeathCountsFromMs(lease);
}

function linkLapseWaitMs(input: VoiceOpsPromotionInput, leaseEndedEarly: boolean): number {
	const lapsed = input.candidateLinkLapsedForMs;
	if (lapsed !== null && lapsed >= VOICE_MIG_LINK_LAPSE_MS) return 0;
	if (!leaseEndedEarly) return VOICE_MIG_LINK_LAPSE_MS - (lapsed ?? 0);
	const silent = input.candidateLinkSilentForMs ?? lapsed;
	if (silent === null) return VOICE_MIG_DEAD_HOME_POLL_MS;
	return Math.max(0, VOICE_MIG_DEAD_LINK_SILENCE_MS - silent);
}

function voiceOpsPromotionAllowed(input: VoiceOpsPromotionInput): VoiceOpsPromotionVerdict {
	const blocked: Array<VoiceOpsPromotionBlock> = [];
	let waitMs = 0;
	let leaseEndedEarly = false;
	if (input.lease !== null) {
		const expiresAt = input.lease.ackedAtMs + VOICE_MIG_LEASE_MS + VOICE_MIG_LEASE_DRIFT_MS;
		if (input.nowMs < expiresAt && leaseEndedByDeath(input.lease, input.homeDeath)) {
			leaseEndedEarly = true;
		} else if (input.nowMs < expiresAt) {
			blocked.push('api_lease_live');
			waitMs = Math.max(waitMs, expiresAt - input.nowMs);
		}
	}
	const lapseWait = linkLapseWaitMs(input, leaseEndedEarly);
	if (lapseWait > 0) {
		blocked.push('link_alive');
		waitMs = Math.max(waitMs, lapseWait);
	}
	const vouchWindow = Math.min(input.vouchMs, VOICE_MIG_VOUCH_MAX_MS) + VOICE_MIG_LEASE_DRIFT_MS;
	const vouchAge = input.candidateLastVouchAckAgeMs;
	if (vouchAge !== null && vouchAge <= vouchWindow) {
		blocked.push('vouch_recent');
		waitMs = Math.max(waitMs, vouchWindow - vouchAge + 1);
	}
	return {allowed: blocked.length === 0, blocked, waitMs, leaseEndedEarly};
}

export interface VoiceOpsPromotionProbe {
	lease: (room: string) => Promise<VoiceOpsLeaseRecord | null>;
	nodes: Pick<VoiceOpsNodeClient, 'status'>;
	now: () => number;
}

interface CandidateLinkView {
	lapsedForMs: number | null;
	silentForMs: number | null;
	vouchAgeMs: number | null;
}

function candidateLinkView(link: MigLinkHealth | undefined): CandidateLinkView {
	if (link === undefined) return {lapsedForMs: VOICE_MIG_LINK_LAPSE_MS, silentForMs: null, vouchAgeMs: null};
	if (link.state !== 'lapsed' && link.state !== 'closed') {
		return {lapsedForMs: null, silentForMs: link.silent_for_ms ?? null, vouchAgeMs: null};
	}
	const lapsedForMs = link.lapsed_for_ms ?? VOICE_MIG_LINK_LAPSE_MS;
	return {lapsedForMs, silentForMs: link.silent_for_ms ?? null, vouchAgeMs: link.vouch_ack_age_ms ?? lapsedForMs};
}

export async function voiceOpsMayPromote(
	probe: VoiceOpsPromotionProbe,
	room: string,
	oldHome: string,
	candidate: VoiceOpsNodeRef,
	homeDeath: VoiceOpsHomeDeath | null,
): Promise<VoiceOpsPromotionVerdict> {
	const lease = await probe.lease(room);
	const status = await probe.nodes.status(candidate, {peer: oldHome});
	const view =
		status.status === 'ok'
			? candidateLinkView(status.value.links.find((entry) => entry.peer === oldHome))
			: {lapsedForMs: null, silentForMs: null, vouchAgeMs: null};
	return voiceOpsPromotionAllowed({
		nowMs: probe.now(),
		lease: lease !== null && lease.home === oldHome ? lease : null,
		homeDeath,
		candidateLinkLapsedForMs: view.lapsedForMs,
		candidateLinkSilentForMs: view.silentForMs,
		candidateLastVouchAckAgeMs: view.vouchAgeMs,
		vouchMs: VOICE_MIG_VOUCH_MAX_MS,
	});
}

interface NodeRooms {
	serverId: string;
	regionId: string;
	rooms: Array<{room: string; record: VoiceRoomTopology; satellite: boolean}>;
}

export interface VoiceOpsLeaseTickResult {
	nodes: number;
	renewed: number;
	satellites: number;
	refused: number;
	failed: number;
	ended: number;
}

function emptyTickResult(): VoiceOpsLeaseTickResult {
	return {nodes: 0, renewed: 0, satellites: 0, refused: 0, failed: 0, ended: 0};
}

export class VoiceOpsLeaseRenewer {
	constructor(
		private readonly topology: Pick<VoiceRoomTopologyStore, 'spannedRooms' | 'read' | 'forgetSpanned'>,
		private readonly nodes: Pick<VoiceOpsNodeClient, 'lease'>,
		private readonly kvClient: Pick<IKVProvider, 'setex' | 'get'>,
		private readonly now: () => number = Date.now,
		private readonly homeUnanswered: (node: VoiceOpsNodeRef) => void = () => {},
	) {}

	async lease(room: string): Promise<VoiceOpsLeaseRecord | null> {
		return parseVoiceOpsLease(await this.kvClient.get(voiceOpsLeaseKey(room)));
	}

	async tick(): Promise<VoiceOpsLeaseTickResult> {
		const result = emptyTickResult();
		const byNode = new Map<string, NodeRooms>();
		const add = (serverId: string, regionId: string, room: string, record: VoiceRoomTopology, satellite: boolean) => {
			const entry = byNode.get(serverId) ?? {serverId, regionId, rooms: []};
			entry.rooms.push({room, record, satellite});
			byNode.set(serverId, entry);
		};
		for (const room of await this.topology.spannedRooms()) {
			const stored = await this.topology.read(room);
			if (stored === null) {
				await this.topology.forgetSpanned(room);
				continue;
			}
			add(stored.record.home, stored.record.home_region, room, stored.record, false);
			for (const satellite of stored.record.satellites) {
				if (satellite.server_id === stored.record.home) continue;
				add(satellite.server_id, satellite.region_id, room, stored.record, true);
			}
		}
		await Promise.all(
			[...byNode.values()].map(async (entry) => {
				result.nodes += 1;
				for (let offset = 0; offset < entry.rooms.length; offset += VOICE_MIG_LEASE_ROOMS_MAX) {
					await this.renew(entry, entry.rooms.slice(offset, offset + VOICE_MIG_LEASE_ROOMS_MAX), result);
				}
			}),
		);
		return result;
	}

	async depose(node: VoiceOpsNodeRef, room: string, homeEpoch: number): Promise<void> {
		await this.nodes.lease(node, [{room, home_epoch: homeEpoch}], VOICE_MIG_LEASE_MS);
	}

	async renewHome(room: string, record: VoiceRoomTopology): Promise<void> {
		await this.renew(
			{serverId: record.home, regionId: record.home_region, rooms: []},
			[{room, record, satellite: false}],
			emptyTickResult(),
		);
	}

	private async renew(
		entry: NodeRooms,
		rooms: Array<{room: string; record: VoiceRoomTopology; satellite: boolean}>,
		result: VoiceOpsLeaseTickResult,
	): Promise<void> {
		const node = {regionId: entry.regionId, serverId: entry.serverId};
		const answer = await this.nodes.lease(
			node,
			rooms.map(({room, record}) => ({room, home_epoch: record.home_epoch})),
			VOICE_MIG_LEASE_MS,
		);
		const receivedAtMs = this.now();
		if (answer.status !== 'ok') {
			result.failed += rooms.length;
			const errorCode = answer.status === 'refused' ? answer.refusal.error : answer.errorCode;
			Logger.warn({serverId: entry.serverId, errorCode}, 'fluxer_voice lease renewal failed');
			if (answer.status === 'error' && errorCode !== 'unsupported' && rooms.some((room) => !room.satellite)) {
				this.homeUnanswered(node);
			}
			return;
		}
		const asked = new Map(rooms.map((entry) => [entry.room, entry]));
		for (const row of answer.value.results) {
			const room = asked.get(row.room);
			if (room === undefined) continue;
			if (room.satellite) {
				if (row.outcome === 'not_home') result.satellites += 1;
				else result.refused += 1;
				continue;
			}
			if (row.outcome !== 'renewed' && !isVoiceRoomSpanned(room.record)) {
				await this.topology.forgetSpanned(row.room);
				result.ended += 1;
				continue;
			}
			if (row.outcome !== 'renewed') {
				result.refused += 1;
				continue;
			}
			result.renewed += 1;
			await this.kvClient.setex(
				voiceOpsLeaseKey(row.room),
				LEASE_RECORD_TTL_SECONDS,
				`${entry.serverId}|${room.record.home_epoch}|${receivedAtMs}`,
			);
		}
	}
}
