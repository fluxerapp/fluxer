// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {Logger} from '@app/api/Logger';
import type {VoiceOpsDirectory} from '@app/api/voice/ops/VoiceOpsDirectory';
import {VOICE_OPS_FENCE_KEY, voiceOpsMeshSatellite} from '@app/api/voice/ops/VoiceOpsExecutor';
import {
	VOICE_MIG_DEAD_HOME_POLL_MS,
	type VoiceOpsHomeDeath,
	type VoiceOpsPromotionProbe,
	voiceOpsDeathCountsFromMs,
	voiceOpsHomeDeath,
	voiceOpsMayPromote,
} from '@app/api/voice/ops/VoiceOpsLease';
import {voiceOpsTopologyCasConflictsTotal, voiceOpsTopologyRepairsTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import {type VoiceOpsNodeClient, type VoiceOpsNodeRef, voiceOpsHoldsRoom} from '@app/api/voice/ops/VoiceOpsNodeClient';
import type {VoiceOpsNodeRestart} from '@app/api/voice/ops/VoiceOpsNodeStates';
import {
	isVoiceRoomSpanned,
	isVoiceRoomTopologyMember,
	type StoredVoiceRoomTopology,
	type VoiceRoomMoveLock,
	type VoiceRoomMoveLockHolder,
	type VoiceRoomNode,
	type VoiceRoomTopology,
	VoiceRoomTopologyConflict,
	type VoiceRoomTopologyStore,
	voiceRoomTopologyNodes,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {VoiceServerHealthState} from '@app/api/voice/VoiceServerHealth';
import type {VoiceOpsMigrateMode} from '@fluxer/constants/src/VoiceOpsConstants';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

const VOICE_OPS_RESCUE_MESH_ATTEMPTS = 3;
const VOICE_OPS_UNPROMOTED_KEY = 'voice:ops:rescue_unpromoted';
const VOICE_OPS_RESTARTED_HOMES_KEY = 'voice:ops:rescue_restarted_homes';
const VOICE_OPS_RESTARTED_SATELLITES_KEY = 'voice:ops:rescue_restarted_satellites';
const NO_RESTARTS: ReadonlySet<string> = new Set();
const CONFIRMED_ROOMS_MAX = 4_096;

interface RescueMember {
	room: string;
	node: string;
	mark: number;
}

function unpromotedMember(room: string, record: VoiceRoomTopology): string {
	return JSON.stringify([room, record.home, record.home_epoch]);
}

function restartedSatelliteMember(room: string, satellite: VoiceRoomTopology['satellites'][number]): string {
	return JSON.stringify([room, satellite.server_id, satellite.since]);
}

function parseRescueMember(member: string): RescueMember | null {
	try {
		const parsed: unknown = JSON.parse(member);
		if (!Array.isArray(parsed) || parsed.length !== 3) return null;
		const [room, node, mark] = parsed as Array<unknown>;
		if (typeof room !== 'string' || typeof node !== 'string' || typeof mark !== 'number') return null;
		return {room, node, mark};
	} catch {
		return null;
	}
}

type VoiceOpsRestartVerdict = 'lost' | 'unsure' | 'kept';

function linkVerdict(since: number, restart: VoiceOpsNodeRestart): VoiceOpsRestartVerdict {
	if (since <= restart.after) return 'lost';
	return since >= restart.at ? 'kept' : 'unsure';
}

function voiceRoomRestartVerdict(
	record: VoiceRoomTopology,
	serverId: string,
	restart: VoiceOpsNodeRestart,
): VoiceOpsRestartVerdict {
	if (record.home === serverId) {
		const links = record.satellites.map((satellite) => linkVerdict(satellite.since, restart));
		if (links.every((verdict) => verdict === 'lost')) return 'lost';
		return links.includes('kept') ? 'kept' : 'unsure';
	}
	const links = record.satellites
		.filter((satellite) => satellite.server_id === serverId)
		.map((satellite) => linkVerdict(satellite.since, restart));
	if (links.includes('lost')) return 'lost';
	return links.includes('unsure') ? 'unsure' : 'kept';
}

export type VoiceOpsRepairOutcome =
	| 'kept'
	| 'locked'
	| 'retired'
	| 'forgotten'
	| 'collapsed'
	| 'promoted'
	| 'emptied'
	| 'waiting';

export type VoiceOpsHomeEvidence = 'down' | 'released' | 'restarted';

export function voiceOpsRepairCounts(outcome: VoiceOpsRepairOutcome): boolean {
	return outcome === 'forgotten' || outcome === 'collapsed' || outcome === 'promoted' || outcome === 'emptied';
}

export interface VoiceOpsTopologyRepairDeps {
	topology: Pick<VoiceRoomTopologyStore, 'read' | 'commit' | 'remove' | 'topologyRooms'>;
	locks: Pick<VoiceRoomMoveLock, 'holder'>;
	nodes: Pick<VoiceOpsNodeClient, 'status' | 'promote' | 'prepare' | 'link' | 'inventory' | 'unlink'>;
	directory: Pick<VoiceOpsDirectory, 'info'>;
	kvClient: Pick<IKVProvider, 'incr' | 'sadd' | 'srem' | 'smembers'>;
	lease: VoiceOpsPromotionProbe['lease'];
	leaseHome: (room: string, record: VoiceRoomTopology) => Promise<void>;
	deposeHome: (node: VoiceOpsNodeRef, room: string, homeEpoch: number) => Promise<void>;
	homeHealth: (node: VoiceOpsNodeRef) => VoiceServerHealthState;
	reprobeHome: (node: VoiceOpsNodeRef) => Promise<void>;
	migrateMode: (node: {serverId: string; regionId: string}) => Promise<VoiceOpsMigrateMode>;
	restart: (serverId: string) => Promise<VoiceOpsNodeRestart | null>;
	now: () => number;
}

function withoutLost(record: VoiceRoomTopology, lost: ReadonlySet<string>, home: string) {
	const satellites = record.satellites.filter(
		(satellite) => !lost.has(satellite.server_id) && satellite.server_id !== home,
	);
	const hints = Object.fromEntries(
		Object.entries(record.owners_hint).filter(
			([, serverId]) => satellites.some((satellite) => satellite.server_id === serverId) && serverId !== home,
		),
	);
	const next: VoiceRoomTopology = {
		...record,
		topology_epoch: record.topology_epoch + 1,
		satellites,
		owners_hint: satellites.length === 0 ? {} : hints,
	};
	delete next.job_id;
	if (satellites.length === 0) delete next.span_until;
	return next;
}

export class VoiceOpsTopologyRepair {
	private readonly healing = new Map<string, Promise<void>>();
	private readonly confirmed = new Map<string, string>();
	private promotableAtMs: number | null = null;

	constructor(private readonly deps: VoiceOpsTopologyRepairDeps) {}

	rescueDueInMs(): number | null {
		return this.promotableAtMs === null ? null : Math.max(0, this.promotableAtMs - this.deps.now());
	}

	async nodeRestarted(serverId: string): Promise<number> {
		const restart = await this.deps.restart(serverId);
		let repaired = 0;
		for (const room of await this.deps.topology.topologyRooms()) {
			const stored = await this.deps.topology.read(room);
			if (stored === null) continue;
			const verdict = restart === null ? 'lost' : voiceRoomRestartVerdict(stored.record, serverId, restart);
			if (verdict === 'kept') continue;
			const node = voiceRoomTopologyNodes(stored.record).filter((entry) => entry.serverId === serverId);
			const lost = verdict === 'lost' ? new Set([serverId]) : (await this.confirmLost(room, node)).lost;
			if (lost.size === 0) continue;
			if (voiceOpsRepairCounts(await this.repairRestarted(room, stored, lost, 'restarted'))) repaired += 1;
		}
		return repaired;
	}

	async healRestarts(room: string, stored: StoredVoiceRoomTopology): Promise<ReadonlySet<string>> {
		const {record} = stored;
		if (!isVoiceRoomSpanned(record)) return NO_RESTARTS;
		const nodes = voiceRoomTopologyNodes(record);
		const verdicts = await Promise.all(
			nodes.map(async ({serverId}) => {
				const restart = await this.deps.restart(serverId);
				return restart === null ? 'kept' : voiceRoomRestartVerdict(record, serverId, restart);
			}),
		);
		const lost = new Set(nodes.filter((_, index) => verdicts[index] === 'lost').map(({serverId}) => serverId));
		const unsure = nodes.filter((_, index) => verdicts[index] === 'unsure');
		if (lost.size === 0 && (unsure.length === 0 || this.confirmed.get(room) === stored.raw)) return NO_RESTARTS;
		if (!this.healing.has(room)) {
			const started = this.healOnce(room, stored, lost, unsure)
				.catch((error: unknown) => {
					Logger.warn(
						{room, error},
						'fluxer_voice repair of a restarted span failed, the next join or boot tick retries it',
					);
				})
				.finally(() => {
					if (this.healing.get(room) === started) this.healing.delete(room);
				});
			this.healing.set(room, started);
		}
		return lost.size === 0 ? NO_RESTARTS : lost;
	}

	private async healOnce(
		room: string,
		stored: StoredVoiceRoomTopology,
		lost: ReadonlySet<string>,
		unsure: ReadonlyArray<VoiceRoomNode>,
	): Promise<void> {
		const checked = await this.confirmLost(room, unsure);
		const confirmed = new Set([...lost, ...checked.lost]);
		if (confirmed.size === 0) {
			if (!checked.answered) return;
			if (this.confirmed.size >= CONFIRMED_ROOMS_MAX) this.confirmed.clear();
			this.confirmed.set(room, stored.raw);
			return;
		}
		const outcome = await this.repairRestarted(room, stored, confirmed, 'restarted');
		if (voiceOpsRepairCounts(outcome)) {
			Logger.info(
				{room, home: stored.record.home, lost: [...confirmed], outcome},
				'fluxer_voice room names restarted voice servers, its span is repaired beside the join',
			);
		}
	}

	private async confirmLost(
		room: string,
		nodes: ReadonlyArray<VoiceRoomNode>,
	): Promise<{lost: Set<string>; answered: boolean}> {
		const answers = await Promise.all(
			nodes.map(async (node) => ({serverId: node.serverId, status: await this.deps.nodes.status(node, {room})})),
		);
		return {
			lost: new Set(
				answers
					.filter(({status}) => status.status === 'ok' && !voiceOpsHoldsRoom(status.value.room))
					.map(({serverId}) => serverId),
			),
			answered: answers.every(({status}) => status.status === 'ok'),
		};
	}

	private async repairRestarted(
		room: string,
		stored: StoredVoiceRoomTopology,
		lost: ReadonlySet<string>,
		evidence: VoiceOpsHomeEvidence,
	): Promise<VoiceOpsRepairOutcome> {
		const outcome = await this.repair(room, lost, stored, null, evidence);
		if (outcome !== 'waiting' && outcome !== 'locked') return outcome;
		const {record} = stored;
		if (lost.has(record.home)) {
			await this.deps.kvClient.sadd(VOICE_OPS_RESTARTED_HOMES_KEY, unpromotedMember(room, record));
		}
		for (const satellite of record.satellites) {
			if (!lost.has(satellite.server_id)) continue;
			await this.deps.kvClient.sadd(VOICE_OPS_RESTARTED_SATELLITES_KEY, restartedSatelliteMember(room, satellite));
		}
		return outcome;
	}

	async rescueLostHomes(up: (serverId: string) => boolean): Promise<number> {
		this.promotableAtMs = null;
		let rescued = 0;
		for (const member of await this.deps.kvClient.smembers(VOICE_OPS_UNPROMOTED_KEY)) {
			const pending = parseRescueMember(member);
			const stored = pending === null ? null : await this.deps.topology.read(pending.room);
			if (
				pending === null ||
				stored === null ||
				stored.record.home !== pending.node ||
				stored.record.home_epoch !== pending.mark
			) {
				await this.deps.kvClient.srem(VOICE_OPS_UNPROMOTED_KEY, member);
				continue;
			}
			if (!up(pending.node)) continue;
			await this.promoteAndMesh(pending.room, stored.record);
		}
		for (const member of await this.deps.kvClient.smembers(VOICE_OPS_RESTARTED_HOMES_KEY)) {
			const pending = parseRescueMember(member);
			const stored = pending === null ? null : await this.deps.topology.read(pending.room);
			if (
				pending === null ||
				stored === null ||
				stored.record.home !== pending.node ||
				stored.record.home_epoch !== pending.mark
			) {
				await this.deps.kvClient.srem(VOICE_OPS_RESTARTED_HOMES_KEY, member);
				continue;
			}
			const restart = await this.deps.restart(pending.node);
			if (restart !== null && voiceRoomRestartVerdict(stored.record, pending.node, restart) === 'kept') {
				await this.deps.kvClient.srem(VOICE_OPS_RESTARTED_HOMES_KEY, member);
				continue;
			}
			const evidence = up(pending.node) ? 'restarted' : 'down';
			const outcome = await this.repair(pending.room, new Set([pending.node]), stored, null, evidence);
			if (outcome === 'waiting' || outcome === 'locked') continue;
			await this.deps.kvClient.srem(VOICE_OPS_RESTARTED_HOMES_KEY, member);
			if (voiceOpsRepairCounts(outcome)) rescued += 1;
		}
		for (const member of await this.deps.kvClient.smembers(VOICE_OPS_RESTARTED_SATELLITES_KEY)) {
			const pending = parseRescueMember(member);
			const stored = pending === null ? null : await this.deps.topology.read(pending.room);
			if (
				pending === null ||
				stored === null ||
				!stored.record.satellites.some(
					(satellite) => satellite.server_id === pending.node && satellite.since === pending.mark,
				)
			) {
				await this.deps.kvClient.srem(VOICE_OPS_RESTARTED_SATELLITES_KEY, member);
				continue;
			}
			const outcome = await this.repair(pending.room, new Set([pending.node]), stored);
			if (outcome === 'waiting' || outcome === 'locked') continue;
			await this.deps.kvClient.srem(VOICE_OPS_RESTARTED_SATELLITES_KEY, member);
			if (voiceOpsRepairCounts(outcome)) rescued += 1;
		}
		for (const room of await this.deps.topology.topologyRooms()) {
			const stored = await this.deps.topology.read(room);
			if (stored === null || up(stored.record.home)) continue;
			const outcome = await this.repair(room, new Set([stored.record.home]), stored, null, 'down');
			if (voiceOpsRepairCounts(outcome)) rescued += 1;
		}
		return rescued;
	}

	async repair(
		room: string,
		lost: ReadonlySet<string>,
		known: StoredVoiceRoomTopology | null = null,
		job: VoiceRoomMoveLockHolder | null = null,
		evidence: VoiceOpsHomeEvidence = 'down',
	): Promise<VoiceOpsRepairOutcome> {
		const stored = known ?? (await this.deps.topology.read(room));
		if (stored === null) return 'kept';
		const {record} = stored;
		if (![...lost].some((serverId) => isVoiceRoomTopologyMember(record, serverId))) return 'kept';
		const holder = await this.deps.locks.holder(room);
		if (holder !== null && holder.job_id !== job?.job_id) return 'locked';
		const outcome = lost.has(record.home)
			? await this.replaceHome(room, stored, lost, evidence)
			: await this.commit(room, stored, withoutLost(record, lost, record.home), 'collapsed');
		if (outcome !== 'waiting' && outcome !== 'retired') voiceOpsTopologyRepairsTotal.inc(`outcome="${outcome}"`);
		return outcome;
	}

	async endEmptySpan(room: string, stored: StoredVoiceRoomTopology): Promise<VoiceOpsRepairOutcome> {
		const {record} = stored;
		if (!isVoiceRoomSpanned(record)) return 'kept';
		if ((await this.deps.locks.holder(room)) !== null) return 'locked';
		const home = {serverId: record.home, regionId: record.home_region};
		const status = await this.deps.nodes.status(home, {room});
		if (status.status !== 'ok' || status.value.room === undefined || status.value.room.owners.length > 0) {
			return 'kept';
		}
		if (!(await this.deps.topology.remove(room, stored))) return 'waiting';
		const fence = await this.deps.kvClient.incr(VOICE_OPS_FENCE_KEY);
		const members = [
			home,
			...record.satellites.map((satellite) => ({serverId: satellite.server_id, regionId: satellite.region_id})),
		];
		await Promise.all(
			members.map((node) => this.deps.nodes.unlink(node, {room, topology_epoch: record.topology_epoch, fence})),
		);
		Logger.info(
			{room, home: record.home, satellites: record.satellites.map((satellite) => satellite.server_id)},
			'fluxer_voice span emptied, so the room and its span end on every node',
		);
		voiceOpsTopologyRepairsTotal.inc('outcome="emptied"');
		return 'emptied';
	}

	private async replaceHome(
		room: string,
		stored: StoredVoiceRoomTopology,
		lost: ReadonlySet<string>,
		evidence: VoiceOpsHomeEvidence,
	): Promise<VoiceOpsRepairOutcome> {
		const {record} = stored;
		if (!isVoiceRoomSpanned(record) && (await this.homeReleased(room, record, evidence))) {
			return (await this.deps.topology.remove(room, stored)) ? 'retired' : 'waiting';
		}
		const survivors = record.satellites.filter((satellite) => !lost.has(satellite.server_id));
		if (survivors.length === 0) {
			return (await this.deps.topology.remove(room, stored)) ? 'forgotten' : 'waiting';
		}
		const candidate = await this.candidate(room, survivors);
		if (candidate === 'unknown') return 'waiting';
		if (candidate === null) return this.endSpan(room, stored, 'no satellite holds the room any more');
		if ((await this.deps.migrateMode(candidate)) === 'off') {
			return this.endSpan(room, stored, `migrate_mode is off on ${candidate.serverId}`);
		}
		const oldHome = {serverId: record.home, regionId: record.home_region};
		const verdict = await voiceOpsMayPromote(
			{lease: this.deps.lease, nodes: this.deps.nodes, now: this.deps.now},
			room,
			record.home,
			candidate,
			await this.homeDeath(room, record, oldHome),
		);
		if (!verdict.allowed) {
			const waitMs = verdict.blocked.includes('api_lease_live')
				? Math.min(verdict.waitMs, VOICE_MIG_DEAD_HOME_POLL_MS)
				: verdict.waitMs;
			this.dueAt(this.deps.now() + waitMs);
			return 'waiting';
		}
		const next = {
			...withoutLost(record, lost, candidate.serverId),
			home: candidate.serverId,
			home_region: candidate.regionId,
			home_epoch: record.home_epoch + 1,
		};
		const outcome = await this.commit(room, stored, next, 'promoted');
		if (outcome !== 'promoted') return outcome;
		await this.deps.kvClient.sadd(VOICE_OPS_UNPROMOTED_KEY, unpromotedMember(room, next));
		if (!verdict.leaseEndedEarly) {
			await this.promoteAndMesh(room, next);
			return 'promoted';
		}
		Logger.info(
			{room, home: record.home, homeEpoch: record.home_epoch, promoted: next.home},
			'fluxer_voice span home refused the API probe after its last lease, so its lease ends early and a satellite is promoted',
		);
		const deposed = this.deps.deposeHome(oldHome, room, next.home_epoch).catch((error: unknown) => {
			Logger.warn({error, room, home: record.home}, 'fluxer_voice span home depose after an early lease end failed');
		});
		await this.promoteAndMesh(room, next);
		await deposed;
		return 'promoted';
	}

	private dueAt(atMs: number): void {
		this.promotableAtMs = this.promotableAtMs === null ? atMs : Math.min(this.promotableAtMs, atMs);
	}

	private async homeDeath(
		room: string,
		record: VoiceRoomTopology,
		home: VoiceOpsNodeRef,
	): Promise<VoiceOpsHomeDeath | null> {
		const death = voiceOpsHomeDeath(record.home_epoch, this.deps.homeHealth(home));
		if (death === null) return null;
		const lease = await this.deps.lease(room);
		if (lease === null || lease.home !== record.home || lease.homeEpoch !== record.home_epoch) return death;
		const countsFromMs = voiceOpsDeathCountsFromMs(lease);
		if (death.refusedAtMs >= countsFromMs) return death;
		if (this.deps.now() < countsFromMs) {
			this.dueAt(countsFromMs);
			return death;
		}
		await this.deps.reprobeHome(home);
		return voiceOpsHomeDeath(record.home_epoch, this.deps.homeHealth(home));
	}

	private async promoteAndMesh(room: string, record: VoiceRoomTopology): Promise<void> {
		if (!(await this.promoteHome(room, record, 'rescue'))) return;
		await this.deps.leaseHome(room, record);
		if (!(await this.meshSurvivors(room, record))) return;
		await this.deps.kvClient.srem(VOICE_OPS_UNPROMOTED_KEY, unpromotedMember(room, record));
	}

	private async homeReleased(
		room: string,
		record: VoiceRoomTopology,
		evidence: VoiceOpsHomeEvidence,
	): Promise<boolean> {
		if (evidence !== 'restarted') return evidence === 'released';
		const status = await this.deps.nodes.status({serverId: record.home, regionId: record.home_region}, {room});
		return status.status === 'ok' && !voiceOpsHoldsRoom(status.value.room);
	}

	private async meshSurvivors(room: string, record: VoiceRoomTopology): Promise<boolean> {
		if (record.satellites.length === 0) return true;
		const home = {serverId: record.home, regionId: record.home_region};
		const move = {
			moveId: randomUUID(),
			room,
			topologyEpoch: record.topology_epoch,
			homeEpoch: record.home_epoch,
			fence: await this.deps.kvClient.incr(VOICE_OPS_FENCE_KEY),
		};
		const meshedFrom = this.deps.now();
		const outcomes = await Promise.all(
			record.satellites.map(async (satellite) => {
				const node = {serverId: satellite.server_id, regionId: satellite.region_id};
				let meshed: 'ok' | 'retry' | 'unmeshable' = 'retry';
				for (let attempt = 0; attempt < VOICE_OPS_RESCUE_MESH_ATTEMPTS && meshed === 'retry'; attempt += 1) {
					meshed = await voiceOpsMeshSatellite(this.deps, move, home, node);
				}
				return {serverId: satellite.server_id, meshed};
			}),
		);
		const unmeshed = new Set(outcomes.filter(({meshed}) => meshed !== 'ok').map(({serverId}) => serverId));
		const linked = new Set(outcomes.filter(({meshed}) => meshed === 'ok').map(({serverId}) => serverId));
		if (unmeshed.size > 0) {
			Logger.warn(
				{room, home: record.home, unmeshed: [...unmeshed]},
				'fluxer_voice rescued home could not link every satellite, those satellites are shed',
			);
		}
		const stored = await this.deps.topology.read(room);
		if (stored === null || stored.record.home !== record.home || stored.record.home_epoch !== record.home_epoch) {
			return true;
		}
		const shed = stored.record.satellites.some((satellite) => unmeshed.has(satellite.server_id));
		const stale = (satellite: VoiceRoomTopology['satellites'][number]) =>
			linked.has(satellite.server_id) && satellite.since < meshedFrom;
		if (!shed && !stored.record.satellites.some(stale)) return true;
		const kept = shed
			? withoutLost(stored.record, unmeshed, record.home)
			: {...stored.record, topology_epoch: stored.record.topology_epoch + 1};
		const next = {
			...kept,
			satellites: kept.satellites.map((satellite) =>
				stale(satellite) ? {...satellite, since: meshedFrom} : satellite,
			),
		};
		const outcome = await this.commit(room, stored, next, 'collapsed');
		if (outcome === 'waiting') return false;
		if (shed) voiceOpsTopologyRepairsTotal.inc('outcome="collapsed"');
		return true;
	}

	private async endSpan(room: string, stored: StoredVoiceRoomTopology, why: string): Promise<VoiceOpsRepairOutcome> {
		Logger.warn(
			{room, home: stored.record.home, why, homeEpoch: stored.record.home_epoch},
			'fluxer_voice room home is down and no satellite can be rescued, so the span ends and everyone rejoins one node',
		);
		return (await this.deps.topology.remove(room, stored)) ? 'forgotten' : 'waiting';
	}

	async promoteHome(room: string, record: VoiceRoomTopology, cause: 'rescue' | 'settle'): Promise<boolean> {
		const promoted = await this.deps.nodes.promote(
			{serverId: record.home, regionId: record.home_region},
			{
				room,
				home_epoch: record.home_epoch,
				topology_epoch: record.topology_epoch,
				cause,
				fence: await this.deps.kvClient.incr(VOICE_OPS_FENCE_KEY),
			},
		);
		return promoted.status === 'ok';
	}

	private async candidate(
		room: string,
		survivors: VoiceRoomTopology['satellites'],
	): Promise<{serverId: string; regionId: string} | null | 'unknown'> {
		let best: {serverId: string; regionId: string; owned: number} | null = null;
		let unanswered = false;
		for (const satellite of survivors) {
			const node = {serverId: satellite.server_id, regionId: satellite.region_id};
			const status = await this.deps.nodes.status(node, {room});
			if (status.status !== 'ok') {
				unanswered = true;
				continue;
			}
			if (!voiceOpsHoldsRoom(status.value.room)) continue;
			const owned = status.value.room.owners.filter((entry) => entry.owner === satellite.server_id).length;
			if (best === null || owned > best.owned) best = {...node, owned};
		}
		if (best !== null) return {serverId: best.serverId, regionId: best.regionId};
		return unanswered ? 'unknown' : null;
	}

	private async commit(
		room: string,
		stored: StoredVoiceRoomTopology,
		next: VoiceRoomTopology,
		outcome: 'collapsed' | 'promoted',
	): Promise<VoiceOpsRepairOutcome> {
		try {
			await this.deps.topology.commit(room, stored, next, {
				regionId: next.home_region,
				serverId: next.home,
				endpoint: this.deps.directory.info(next.home)?.endpoint ?? '',
			});
			return outcome;
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return 'waiting';
			}
			throw error;
		}
	}
}
