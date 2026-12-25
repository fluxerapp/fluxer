// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {
	compareVoiceQosVersion,
	type VoiceQosControlClient,
	type VoiceQosNodePolicy,
	type VoiceQosNodeRef,
	type VoiceQosSessionRow,
	voiceQosVersionOf,
} from '@app/api/voice/qos/VoiceQosControlClient';
import type {VoiceQosEventIngest} from '@app/api/voice/qos/VoiceQosEventIngest';
import {setVoiceQosDriftSessions} from '@app/api/voice/qos/VoiceQosMetrics';
import {
	parseVoiceQosRoomAcks,
	VOICE_QOS_FULL_SWEEP_INTERVAL_MS,
	type VoiceQosNodeDirectory,
	type VoiceQosPush,
	type VoiceQosPushOutcomeCounts,
	type VoiceQosRoomAcks,
	voiceQosAckMarker,
	voiceQosSessionId,
} from '@app/api/voice/qos/VoiceQosPush';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VERIFIED_PREFIX = 'voice:fv:qos:verified';
const VERIFIED_TTL_SECONDS = 24 * 60 * 60;
const FULL_SWEEP_KEY = 'voice:fv:qos:full_sweep_at';
const DRIFT_KEY = 'voice:fv:qos:drift';
const DRIFT_TTL_SECONDS = 24 * 60 * 60;
const NODE_CONCURRENCY = 4;

export interface VoiceQosEpochSource {
	currentEpoch(): Promise<number>;
}

export interface VoiceQosNodePolicySource {
	get(node: VoiceQosNodeRef): Promise<VoiceQosNodePolicy | null>;
	adopt(node: VoiceQosNodeRef): Promise<VoiceQosNodePolicy>;
}

export interface VoiceQosReconcileResult {
	nodes: number;
	unreachable: number;
	restarted: number;
	nodePolicies: number;
	rooms: number;
	drift: number;
	events: number;
}

export interface VoiceQosNodeDrift {
	sessions: number;
	at: number;
}

function parseVoiceQosNodeDrift(raw: string | null | undefined): VoiceQosNodeDrift | null {
	if (raw === null || raw === undefined) return null;
	const [sessions, at] = raw.split('|').map(Number);
	if (!Number.isSafeInteger(sessions) || !Number.isSafeInteger(at) || sessions! < 0 || at! < 0) return null;
	return {sessions: sessions!, at: at!};
}

export async function readVoiceQosNodeDrift(kvClient: IKVProvider): Promise<Map<string, VoiceQosNodeDrift>> {
	const drift = new Map<string, VoiceQosNodeDrift>();
	for (const [serverId, raw] of Object.entries(await kvClient.hgetall(DRIFT_KEY))) {
		const parsed = parseVoiceQosNodeDrift(raw);
		if (parsed !== null) drift.set(serverId, parsed);
	}
	return drift;
}

function emptyResult(): VoiceQosReconcileResult {
	return {nodes: 0, unreachable: 0, restarted: 0, nodePolicies: 0, rooms: 0, drift: 0, events: 0};
}

function voiceQosVerifiedKey(serverId: string): string {
	return `${VERIFIED_PREFIX}:${serverId}`;
}

function isZero(version: [number, number]): boolean {
	return version[0] === 0 && version[1] === 0;
}

export class VoiceQosReconciler {
	constructor(
		private readonly kvClient: IKVProvider,
		private readonly control: Pick<VoiceQosControlClient, 'summary'>,
		private readonly push: Pick<VoiceQosPush, 'pushNodePolicy' | 'pushRoomPolicies' | 'pushSessions' | 'listSessions'>,
		private readonly roomAcks: Pick<VoiceQosRoomAcks, 'markers' | 'forget'>,
		private readonly nodePolicies: VoiceQosNodePolicySource,
		private readonly directory: Pick<VoiceQosNodeDirectory, 'qosNodes'>,
		private readonly events: Pick<VoiceQosEventIngest, 'pull'>,
		private readonly epochs: VoiceQosEpochSource,
		private readonly now: () => number = () => Date.now(),
	) {}

	async reconcile(): Promise<VoiceQosReconcileResult> {
		const result = emptyResult();
		const nodes = await this.directory.qosNodes();
		const epoch = await this.epochs.currentEpoch();
		const fullSweep = await this.claimFullSweep();
		await mapWithConcurrency(nodes, NODE_CONCURRENCY, async (node) => {
			try {
				await this.reconcileNode(node, epoch, fullSweep, result);
			} catch (error) {
				result.unreachable += 1;
				Logger.warn({error, serverId: node.serverId}, 'fluxer_voice qos reconcile of a node failed');
			}
		});
		setVoiceQosDriftSessions(result.drift);
		return result;
	}

	async reconcileOne(node: VoiceQosNodeRef): Promise<VoiceQosReconcileResult> {
		const result = emptyResult();
		await this.reconcileNode(node, await this.epochs.currentEpoch(), true, result);
		return result;
	}

	private async reconcileNode(
		node: VoiceQosNodeRef,
		epoch: number,
		fullSweep: boolean,
		result: VoiceQosReconcileResult,
	): Promise<void> {
		const summary = await this.control.summary(node);
		if (summary.status === 'error') {
			result.unreachable += 1;
			return;
		}
		result.nodes += 1;
		const applied = voiceQosVersionOf(summary.value.node_policy.version);
		const known = await this.nodePolicies.get(node);
		const stored = known ?? (await this.nodePolicies.adopt(node));
		const restarted = known !== null && isZero(applied) && !isZero(known.nv);
		if (restarted) result.restarted += 1;
		if (compareVoiceQosVersion(applied, stored.nv) !== 0) {
			if ((await this.push.pushNodePolicy(node)) !== null) result.nodePolicies += 1;
		}
		if (restarted || fullSweep) await this.roomAcks.forget(node);
		const rows = await this.push.listSessions(node, {});
		if (rows !== null) {
			result.rooms += await this.reconcileRooms(node, rows, epoch);
			const drift = await this.reconcileSessions(node, rows, epoch, restarted || fullSweep);
			result.drift += drift;
			await this.kvClient.hset(DRIFT_KEY, node.serverId, `${drift}|${this.now()}`);
			await this.kvClient.expire(DRIFT_KEY, DRIFT_TTL_SECONDS);
		}
		result.events += await this.events.pull(node, summary.value.last_event_seq, restarted);
	}

	private async reconcileRooms(
		node: VoiceQosNodeRef,
		rows: ReadonlyArray<VoiceQosSessionRow>,
		epoch: number,
	): Promise<number> {
		const live = new Set(rows.map((row) => row.room));
		const seen = await this.roomAcks.markers(node);
		const acked = parseVoiceQosRoomAcks(seen);
		const gone = [...acked.keys()].filter((room) => !live.has(room));
		await this.roomAcks.forget(node, gone);
		const stale = [...live].filter((room) => acked.get(room)?.epoch !== epoch);
		return this.push.pushRoomPolicies(node, stale, epoch, seen, 'changed');
	}

	private async reconcileSessions(
		node: VoiceQosNodeRef,
		rows: ReadonlyArray<VoiceQosSessionRow>,
		epoch: number,
		everySession: boolean,
	): Promise<number> {
		const key = voiceQosVerifiedKey(node.serverId);
		const markers = everySession ? {} : await this.kvClient.hgetall(key);
		const grouped = new Map<string, Array<VoiceQosSessionRow>>();
		for (const row of rows) {
			const id = voiceQosSessionId(row.room, row.user_id);
			grouped.set(id, [...(grouped.get(id) ?? []), row]);
		}
		const suspect = [...grouped.entries()]
			.filter(([id, group]) => group.some((row) => markers[id] !== voiceQosAckMarker(row.digest, epoch)))
			.flatMap(([, group]) => group);
		const counts: VoiceQosPushOutcomeCounts = {pushed: 0, unchanged: 0, failed: 0};
		const {items, digests} = await this.push.pushSessions(node, suspect, epoch, counts, 'immediate');
		if (everySession) await this.kvClient.del(key);
		else {
			const gone = Object.keys(markers).filter((id) => !grouped.has(id));
			if (gone.length > 0) await this.kvClient.hdel(key, ...gone);
		}
		if (digests.size === 0) return items.length;
		const fields: Record<string, string> = {};
		for (const [id, digest] of digests) fields[id] = voiceQosAckMarker(digest, epoch);
		await this.kvClient.hset(key, fields);
		await this.kvClient.expire(key, VERIFIED_TTL_SECONDS);
		return items.length;
	}

	private async claimFullSweep(): Promise<boolean> {
		const last = Number(await this.kvClient.get(FULL_SWEEP_KEY));
		const nowMs = this.now();
		if (Number.isFinite(last) && last > 0 && nowMs - last < VOICE_QOS_FULL_SWEEP_INTERVAL_MS) return false;
		await this.kvClient.setex(FULL_SWEEP_KEY, Math.ceil(VOICE_QOS_FULL_SWEEP_INTERVAL_MS / 1000) * 2, String(nowMs));
		return true;
	}
}
