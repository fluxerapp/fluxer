// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomBytes, randomUUID} from 'node:crypto';
import type {VoiceParticipantRemovalCause} from '@app/api/infrastructure/ILiveKitService';
import {Logger} from '@app/api/Logger';
import type {VoiceOpsStageSteps, VoiceStageSpeakerMove} from '@app/api/voice/FluxerVoiceStageTree';
import {type VoiceOpsRoomStepResult, voiceOpsBreakerVerdict} from '@app/api/voice/ops/VoiceOpsBreaker';
import type {VoiceOpsTokenMinter} from '@app/api/voice/ops/VoiceOpsConnGrants';
import type {VoiceOpsDirectory, VoiceOpsNodeInfo} from '@app/api/voice/ops/VoiceOpsDirectory';
import {VoiceOpsFollow} from '@app/api/voice/ops/VoiceOpsFollow';
import {
	VOICE_OPS_JOB_LEASE_RENEW_MS,
	VOICE_OPS_JOB_LEASE_TTL_SECONDS,
	type VoiceOpsJob,
	type VoiceOpsJobRoom,
	type VoiceOpsJobStore,
	VoiceOpsTablesMissingError,
	voiceOpsJobRoom,
} from '@app/api/voice/ops/VoiceOpsJobModel';
import {type VoiceOpsLeaseRecord, voiceOpsMayPromote} from '@app/api/voice/ops/VoiceOpsLease';
import type {VoiceOpsLegacyReplace} from '@app/api/voice/ops/VoiceOpsLegacyReplace';
import {
	voiceOpsBreakerTripsTotal,
	voiceOpsLockContentionTotal,
	voiceOpsParticipantsTotal,
	voiceOpsRoomMoveSeconds,
	voiceOpsRoomStepsTotal,
	voiceOpsTopologyCasConflictsTotal,
	voiceOpsTopologyRepairsTotal,
} from '@app/api/voice/ops/VoiceOpsMetrics';
import {
	type VoiceOpsCallResult,
	type VoiceOpsMoveReason,
	type VoiceOpsNodeClient,
	type VoiceOpsParticipantItem,
	voiceOpsFailureReason,
	voiceOpsHoldsRoom,
} from '@app/api/voice/ops/VoiceOpsNodeClient';
import type {VoiceOpsPacer, VoiceOpsSlot} from '@app/api/voice/ops/VoiceOpsPacer';
import {orderVoiceOpsParticipants, type VoiceOpsPlannedRoom} from '@app/api/voice/ops/VoiceOpsPlanner';
import {
	isTerminalVoiceOpsRoomStep,
	nextVoiceOpsRoomStep,
	VOICE_OPS_HAND_HOME_ATTEMPTS_MAX,
	VOICE_OPS_HANDING_HOME_MS,
	VOICE_OPS_RESERVE_TARGETS_MAX,
	type VoiceOpsRoomEvent,
	type VoiceOpsRoomJobKind,
	voiceOpsRoomStepDeadlineMs,
	voiceOpsRoomTimeoutEvent,
	voiceOpsStageDrainDeadlineMs,
} from '@app/api/voice/ops/VoiceOpsRoomSteps';
import type {VoiceOpsServerMoved} from '@app/api/voice/ops/VoiceOpsServerMoved';
import type {VoiceOpsRepairOutcome} from '@app/api/voice/ops/VoiceOpsTopologyRepair';
import {
	isVoiceRoomSpanned,
	type StoredVoiceRoomTopology,
	serializeVoiceRoomMoveLockHolder,
	type VoiceRoomMoveLock,
	type VoiceRoomMoveLockHolder,
	VoiceRoomTopologyConflict,
	VoiceRoomTopologyOverBudget,
	type VoiceRoomTopologyStore,
	voiceRoomTopologyNodes,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import {type StageParticipantRole, StageParticipantRoles} from '@fluxer/constants/src/StageConstants';
import {
	VOICE_MIGRATE_CROSS_LINK_MINOR,
	VOICE_OPS_NODE_BUSY_SHARE_PERMILLE,
	VOICE_OPS_SPAN_TTL_MAX_S,
	type VoiceOpsRoomOutcome,
	type VoiceOpsRoomStep,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {MigOwnerEntry, MigStatusReply} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export const VOICE_OPS_ROOM_LOCK_TTL_SECONDS = 3 * VOICE_OPS_JOB_LEASE_TTL_SECONDS;
const VOICE_OPS_PAUSED_LOCK_HOLD_MS = 10 * 60 * 1000;
const VOICE_OPS_PARTICIPANT_DEADLINE_MS = 10_000;
const VOICE_OPS_PREPARE_EXPIRES_MS = 60_000;
const VOICE_OPS_LINK_TTL_S = VOICE_OPS_SPAN_TTL_MAX_S;
export const VOICE_OPS_ACTIVE_JOBS_KEY = 'voice:ops:jobs:active';
export const VOICE_OPS_FENCE_KEY = 'voice:ops:fence';
export const VOICE_OPS_LINK_GENERATION_KEY = 'voice:ops:link_generation';
const JOB_LEASE_PREFIX = 'voice:ops:job_lease';
const RECENT_MOVE_PREFIX = 'voice:ops:room_moved';
const GUILD_MOVE_PREFIX = 'voice:ops:guild_moved';
const MOVED_IN_PREFIX = 'voice:ops:moved_in';
const RECENT_MOVE_TTL_SECONDS = 60 * 60;
const MOVED_IN_TTL_SECONDS = 15 * 60;
const PARTICIPANT_BATCH_MAX = 64;
const REVERT_MARK = 'revert:promote';
const RETURN_MARK = 'return:';
const RETURN_LEGACY_MARK = 'return_legacy:';
const RETURN_SENT_MARK = 'return_sent:';
const REPLACE_MARK = 'replace:';
const VOICE_OPS_LEGACY_ROOM_TRIES_MAX = 4;
const VOICE_OPS_LEGACY_RETRY_BACKOFF_MS = 1_000;
const VOICE_OPS_LEGACY_CLOSES_MAX = 3;
const LEGACY_REPLACE_EPOCH_PREFIX = 'voice:ops:legacy_replace_epoch';
const LEGACY_REPLACE_EPOCH_TTL_SECONDS = 900;
const MESH_MARK = 'mesh:';
const CROSS_MARK = 'cross:';
const SHED_MARK = 'shed:';
const VOICE_OPS_MESH_ATTEMPTS_MAX = 3;
const VOICE_OPS_REVERT_WAIT_MS = 30_000;
const VOICE_OPS_DRAIN_REPLAN_MS = 10_000;
const VOICE_OPS_DRAIN_IDLE_MS = 30_000;
const VOICE_OPS_DRAIN_ROUNDS_MAX = 3;
const NO_CAPACITY = 'no_capacity';
const STAGE_ROOM = 'stage_room';
const SPLIT_ROOM = 'split_room';
const CAPACITY_RESUME_LOGS = {
	retried: 'stage drain resumed, a node can take the stage',
	cleared: 'stage drain resumed, no stage on the node waits for capacity',
	deadline: 'stage drain stopped waiting for capacity, the job deadline passed',
} as const;

export interface VoiceOpsMeshDeps {
	nodes: Pick<VoiceOpsNodeClient, 'prepare' | 'link' | 'inventory'>;
	directory: Pick<VoiceOpsDirectory, 'info'>;
	kvClient: Pick<IKVProvider, 'incr'>;
}

async function voiceOpsRoomSsrcs(
	nodes: Pick<VoiceOpsNodeClient, 'inventory'>,
	node: {serverId: string; regionId: string},
	room: string,
): Promise<Array<number> | null> {
	const listed = await nodes.inventory(node, {room, limit: 1});
	if (listed.status !== 'ok') return null;
	return listed.value.rooms.find((entry) => entry.room === room)?.ssrcs ?? [];
}

export async function voiceOpsMeshSatellite(
	deps: VoiceOpsMeshDeps,
	move: {moveId: string; room: string; topologyEpoch: number; homeEpoch: number; fence: number},
	home: {serverId: string; regionId: string},
	satellite: {serverId: string; regionId: string},
): Promise<'ok' | 'retry' | 'unmeshable'> {
	const homeInfo = deps.directory.info(home.serverId);
	const satelliteInfo = deps.directory.info(satellite.serverId);
	if (satelliteInfo === null || satelliteInfo.linkAddress === null) return 'unmeshable';
	if (homeInfo === null || homeInfo.linkAddress === null || homeInfo.linkHashes.length === 0) return 'retry';
	const ssrcs = await voiceOpsRoomSsrcs(deps.nodes, home, move.room);
	if (ssrcs === null) return 'retry';
	const generation = await deps.kvClient.incr(VOICE_OPS_LINK_GENERATION_KEY);
	const secretBytes = randomBytes(32);
	const secret = secretBytes.toString('base64url');
	try {
		const prepared = await deps.nodes.prepare(satellite, {
			move_id: move.moveId,
			room: move.room,
			topology_epoch: move.topologyEpoch,
			source: home.serverId,
			link: {
				secret,
				generation,
				peer: {server_id: home.serverId, address: homeInfo.linkAddress, certificate_hashes: homeInfo.linkHashes},
				ttl_s: VOICE_OPS_LINK_TTL_S,
			},
			reservation: {sessions: 0, ingress_bps: 0, egress_bps: 0},
			expires_in_ms: VOICE_OPS_PREPARE_EXPIRES_MS,
			fence: move.fence,
			ssrcs,
		});
		if (prepared.status === 'error') return 'unmeshable';
		if (prepared.status !== 'ok') return 'retry';
		const linked = await deps.nodes.link(home, {
			move_id: move.moveId,
			room: move.room,
			topology_epoch: move.topologyEpoch,
			home_epoch: move.homeEpoch,
			link: {
				secret,
				generation,
				peer: {
					server_id: satellite.serverId,
					address: satelliteInfo.linkAddress,
					certificate_hashes: satelliteInfo.linkHashes,
				},
				ttl_s: VOICE_OPS_LINK_TTL_S,
			},
			target_hpke_pub: prepared.value.hpke_public_key,
			fence: move.fence,
		});
		return linked.status === 'ok' ? 'ok' : 'retry';
	} finally {
		secretBytes.fill(0);
	}
}

async function voiceOpsCrossLink(
	deps: VoiceOpsMeshDeps,
	move: {moveId: string; room: string; topologyEpoch: number; homeEpoch: number; fence: number},
	dialler: {serverId: string; regionId: string},
	acceptor: {serverId: string; regionId: string},
): Promise<'ok' | 'retry' | 'uncrossable'> {
	const diallerInfo = deps.directory.info(dialler.serverId);
	const acceptorInfo = deps.directory.info(acceptor.serverId);
	if (diallerInfo === null || acceptorInfo === null) return 'retry';
	const crosses = (info: VoiceOpsNodeInfo) =>
		info.linkMinor !== null && info.linkMinor >= VOICE_MIGRATE_CROSS_LINK_MINOR;
	if (!crosses(diallerInfo) || !crosses(acceptorInfo)) return 'uncrossable';
	if (diallerInfo.linkAddress === null || acceptorInfo.linkAddress === null) return 'uncrossable';
	if (diallerInfo.linkHashes.length === 0 || acceptorInfo.linkHashes.length === 0) return 'retry';
	const generation = await deps.kvClient.incr(VOICE_OPS_LINK_GENERATION_KEY);
	const secretBytes = randomBytes(32);
	const secret = secretBytes.toString('base64url');
	try {
		const prepared = await deps.nodes.prepare(acceptor, {
			move_id: move.moveId,
			room: move.room,
			topology_epoch: move.topologyEpoch,
			source: dialler.serverId,
			link: {
				secret,
				generation,
				peer: {
					server_id: dialler.serverId,
					address: diallerInfo.linkAddress,
					certificate_hashes: diallerInfo.linkHashes,
				},
				ttl_s: VOICE_OPS_LINK_TTL_S,
			},
			reservation: {sessions: 0, ingress_bps: 0, egress_bps: 0},
			expires_in_ms: VOICE_OPS_PREPARE_EXPIRES_MS,
			fence: move.fence,
			ssrcs: [],
			cross: true,
		});
		if (prepared.status !== 'ok') return 'retry';
		const linked = await deps.nodes.link(dialler, {
			move_id: move.moveId,
			room: move.room,
			topology_epoch: move.topologyEpoch,
			home_epoch: move.homeEpoch,
			link: {
				secret,
				generation,
				peer: {
					server_id: acceptor.serverId,
					address: acceptorInfo.linkAddress,
					certificate_hashes: acceptorInfo.linkHashes,
				},
				ttl_s: VOICE_OPS_LINK_TTL_S,
			},
			target_hpke_pub: prepared.value.hpke_public_key,
			fence: move.fence,
			cross: true,
		});
		return linked.status === 'ok' ? 'ok' : 'retry';
	} finally {
		secretBytes.fill(0);
	}
}

function voiceOpsJobLeaseKey(jobId: string): string {
	return `${JOB_LEASE_PREFIX}:${jobId}`;
}

export function voiceOpsRoomMovedKey(room: string): string {
	return `${RECENT_MOVE_PREFIX}:${room}`;
}

export function voiceOpsGuildMovedKey(guildId: string): string {
	return `${GUILD_MOVE_PREFIX}:${guildId}`;
}

export function voiceOpsMovedInKey(serverId: string): string {
	return `${MOVED_IN_PREFIX}:${serverId}`;
}

export interface VoiceOpsExecutorDeps {
	store: VoiceOpsJobStore;
	kvClient: Pick<
		IKVProvider,
		| 'acquireLock'
		| 'extendLock'
		| 'releaseLock'
		| 'smembers'
		| 'srem'
		| 'incr'
		| 'setex'
		| 'zadd'
		| 'expire'
		| 'hset'
		| 'hgetall'
		| 'hdel'
		| 'hdelIfEquals'
	>;
	nodes: Pick<
		VoiceOpsNodeClient,
		'prepare' | 'link' | 'handoff' | 'demote' | 'promote' | 'participants' | 'abort' | 'unlink' | 'status' | 'inventory'
	>;
	topology: Pick<VoiceRoomTopologyStore, 'read' | 'commit' | 'align' | 'remove'>;
	locks: Pick<VoiceRoomMoveLock, 'acquire' | 'refresh' | 'release'>;
	pacer: Pick<VoiceOpsPacer, 'acquire' | 'refresh' | 'release' | 'takeArrivals' | 'takeLegacy' | 'noteLegacy'>;
	directory: Pick<VoiceOpsDirectory, 'info' | 'up' | 'busyPermille' | 'participantsInfo'>;
	tokens: Pick<VoiceOpsTokenMinter, 'mint'>;
	lease: (room: string) => Promise<VoiceOpsLeaseRecord | null>;
	leaseHome: (room: string, record: StoredVoiceRoomTopology['record']) => Promise<void>;
	removeParticipant: (
		node: {regionId: string; serverId: string},
		room: string,
		conn: string,
		userId: string,
		cause: VoiceParticipantRemovalCause,
	) => Promise<void>;
	roomParticipants: (
		node: {regionId: string; serverId: string},
		room: string,
	) => Promise<Array<{userId: string; conn: string}> | null>;
	drainSettled: (job: VoiceOpsJob) => Promise<boolean>;
	replan: (job: VoiceOpsJob) => Promise<Array<VoiceOpsPlannedRoom>>;
	gather: (room: string, cause: string, from: VoiceRoomMoveLockHolder) => Promise<void>;
	rescue: (room: string, lost: ReadonlySet<string>, job: VoiceRoomMoveLockHolder) => Promise<VoiceOpsRepairOutcome>;
	replacer: Pick<VoiceOpsLegacyReplace, 'capable' | 'replace' | 'failed' | 'forget'> | null;
	moved?: Pick<VoiceOpsServerMoved, 'notify'> | null;
	stage?: VoiceOpsStageSteps | null;
	stageRole?: (conn: string) => Promise<StageParticipantRole | null>;
	now: () => number;
	executorId: string;
}

interface HeldJob {
	token: string;
	fence: number;
	renewedAt: number;
	pausedAt: number | null;
	rooms: Map<string, VoiceOpsJobRoom>;
	slots: Map<string, Array<VoiceOpsSlot>>;
	results: Array<VoiceOpsRoomStepResult>;
	freshGroupChecks: Map<string, {serverId: string; regionId: string}>;
	replanAt: number | null;
	idleSince: number | null;
	followedAt: number | null;
}

type Owners = Map<string, MigOwnerEntry>;

function landedOn(inFlight: Record<string, number>, owners: Owners, serverId: string): Array<MigOwnerEntry> {
	return Object.keys(inFlight)
		.map((conn) => owners.get(conn))
		.filter((entry): entry is MigOwnerEntry => entry !== undefined && entry.owner === serverId);
}

function moveReason(job: VoiceOpsJob): VoiceOpsMoveReason {
	if (job.kind === 'drain') return 'maintenance';
	if (job.origin === 'region_change') return 'region';
	if (job.kind === 'rebalance' || job.origin === 'autobalance') return 'balance';
	return 'operator';
}

const SOURCE_RESCUE_STEPS: ReadonlySet<VoiceOpsRoomStep> = new Set([
	'linking',
	'handing_home',
	'moving',
	'legacy',
	'releasing',
	'unlinking',
]);

const RESCUED_PATH: Record<VoiceOpsRoomJobKind, ReadonlyArray<VoiceOpsRoomEvent>> = {
	move: ['span_ready', 'promoted', 'participants_done', 'legacy_done', 'released', 'unlinked'],
	span: ['span_ready', 'promoted', 'span_kept', 'legacy_done'],
};

function roomKind(room: VoiceOpsJobRoom): VoiceOpsRoomJobKind {
	return room.detail.kind === 'span' ? 'span' : 'move';
}

const MOVED_OFF_SOURCE_STEPS: ReadonlySet<VoiceOpsRoomStep> = new Set(['releasing', 'unlinking']);

function refusedRoom(room: VoiceOpsJobRoom): boolean {
	if (room.step !== 'aborted') return false;
	if (room.outcome === 'locked') return true;
	return (
		room.detail.abortReason === STAGE_ROOM ||
		room.detail.abortReason === SPLIT_ROOM ||
		room.detail.abortReason === 'deadline'
	);
}

function movedOffSource(room: VoiceOpsJobRoom): boolean {
	return roomKind(room) === 'move' && MOVED_OFF_SOURCE_STEPS.has(room.step);
}

function terminalOutcome(room: VoiceOpsJobRoom): VoiceOpsRoomOutcome {
	if (room.step === 'done') return room.detail.kind === 'span' ? 'spanned' : 'moved';
	if (room.step === 'aborted') return room.outcome ?? 'aborted';
	return 'failed';
}

export class VoiceOpsExecutor {
	private readonly held = new Map<string, HeldJob>();
	private readonly linkSecrets = new Map<string, Buffer>();
	private readonly saturated = new Set<string>();
	private readonly stageSpeakers = new Map<string, number>();
	private readonly follow: VoiceOpsFollow;

	constructor(private readonly deps: VoiceOpsExecutorDeps) {
		this.follow = new VoiceOpsFollow(deps.kvClient, deps.now);
	}

	heldJobs(): Array<string> {
		return [...this.held.keys()];
	}

	async tick(): Promise<void> {
		this.saturated.clear();
		const active = await this.deps.kvClient.smembers(VOICE_OPS_ACTIVE_JOBS_KEY);
		for (const jobId of active) {
			if (!this.held.has(jobId)) await this.claim(jobId);
		}
		for (const [jobId, held] of [...this.held]) {
			try {
				await this.runJob(jobId, held);
			} catch (error) {
				if (error instanceof VoiceOpsTablesMissingError) {
					await this.drop(jobId, held);
					continue;
				}
				Logger.error({error, jobId}, 'voice operations job step failed');
			}
		}
		if (this.deps.stage) {
			try {
				await this.deps.stage.maintain();
			} catch (error) {
				Logger.error({error}, 'stage tree maintenance step failed');
			}
		}
	}

	async stop(): Promise<void> {
		for (const [jobId, held] of [...this.held]) await this.drop(jobId, held);
	}

	private async claim(jobId: string): Promise<void> {
		const {kvClient, store, now} = this.deps;
		const token = `${this.deps.executorId}:${randomUUID()}`;
		if (!(await kvClient.acquireLock(voiceOpsJobLeaseKey(jobId), token, VOICE_OPS_JOB_LEASE_TTL_SECONDS))) return;
		const job = await store.get(jobId);
		if (job === null || job.state === 'done' || job.state === 'cancelled' || job.state === 'failed') {
			if (job !== null) await this.follow.clear(job);
			await kvClient.srem(VOICE_OPS_ACTIVE_JOBS_KEY, jobId);
			await kvClient.releaseLock(voiceOpsJobLeaseKey(jobId), token);
			return;
		}
		const fence = await kvClient.incr(VOICE_OPS_FENCE_KEY);
		const updated: VoiceOpsJob = {...job, fence, updatedAt: now(), version: job.version + 1};
		if (!(await store.update(updated))) {
			await kvClient.releaseLock(voiceOpsJobLeaseKey(jobId), token);
			return;
		}
		const rooms = new Map((await store.rooms(jobId)).map((room) => [room.room, room]));
		this.held.set(jobId, {
			token,
			fence,
			renewedAt: now(),
			pausedAt: job.state === 'paused' ? now() : null,
			rooms,
			slots: new Map(),
			results: [],
			freshGroupChecks: new Map(),
			replanAt: null,
			idleSince: null,
			followedAt: null,
		});
	}

	private async drop(jobId: string, held: HeldJob): Promise<void> {
		for (const slots of held.slots.values()) await this.deps.pacer.release(slots);
		await this.deps.kvClient.releaseLock(voiceOpsJobLeaseKey(jobId), held.token);
		this.held.delete(jobId);
	}

	private async renew(jobId: string, held: HeldJob): Promise<boolean> {
		const {now, kvClient} = this.deps;
		if (now() - held.renewedAt < VOICE_OPS_JOB_LEASE_RENEW_MS) return true;
		if (!(await kvClient.extendLock(voiceOpsJobLeaseKey(jobId), held.token, VOICE_OPS_JOB_LEASE_TTL_SECONDS))) {
			await this.drop(jobId, held);
			return false;
		}
		held.renewedAt = now();
		for (const slots of held.slots.values()) await this.deps.pacer.refresh(slots);
		return true;
	}

	private async keepFollow(job: VoiceOpsJob, held: HeldJob): Promise<void> {
		if (!job.spec.options.follow || job.state === 'cancelling') return;
		const now = this.deps.now();
		if (held.followedAt !== null && now - held.followedAt < VOICE_OPS_JOB_LEASE_RENEW_MS) return;
		await this.follow.start(job, held.rooms.values());
		held.followedAt = now;
		const current = await this.deps.store.get(job.jobId);
		const following = current?.state === 'planned' || current?.state === 'running' || current?.state === 'paused';
		if (!following) await this.follow.clear(job);
	}

	private async keepLocks(job: VoiceOpsJob, held: HeldJob): Promise<void> {
		for (const room of [...held.rooms.values()]) {
			if (room.lockedBy === null || isTerminalVoiceOpsRoomStep(room.step)) continue;
			if (await this.deps.locks.refresh(room.room, this.holder(job, room))) continue;
			voiceOpsLockContentionTotal.inc();
			const lost = await this.saveRoom(held, {
				...room,
				lockedBy: null,
				detail: {...room.detail, abortReason: room.detail.abortReason ?? 'preempted'},
			});
			await this.finishRoom(job, held, lost, 'aborted', room.step === 'planned' ? 'locked' : 'aborted');
		}
	}

	private holder(
		job: Pick<VoiceOpsJob, 'jobId'> & Partial<Pick<VoiceOpsJob, 'kind' | 'origin'>>,
		room: VoiceOpsJobRoom,
	): VoiceRoomMoveLockHolder {
		const stored = room.lockedBy;
		if (stored?.startsWith('{')) {
			try {
				return JSON.parse(stored) as VoiceRoomMoveLockHolder;
			} catch {}
		}
		return {job_id: job.jobId, origin: job.origin ?? 'operator', drain: job.kind === 'drain'};
	}

	private async runJob(jobId: string, held: HeldJob): Promise<void> {
		if (!(await this.renew(jobId, held))) return;
		const job = await this.deps.store.get(jobId);
		if (job === null || job.fence !== held.fence) {
			await this.drop(jobId, held);
			return;
		}
		const {now} = this.deps;
		await this.keepFollow(job, held);
		await this.keepLocks(job, held);
		await this.checkFreshGroups(held);
		if (job.state === 'planned') {
			await this.mutateJob(jobId, held, (current) =>
				current.state === 'planned' ? {...current, state: 'running'} : null,
			);
			return;
		}
		if (job.state === 'paused' && job.breaker?.reason === NO_CAPACITY) {
			await this.resumeWithCapacity(job, held);
			return;
		}
		if (job.state === 'paused') {
			held.pausedAt ??= now();
			if (now() - held.pausedAt >= VOICE_OPS_PAUSED_LOCK_HOLD_MS) {
				for (const room of held.rooms.values()) {
					const holdsWork = room.step !== 'planned' || room.lockedBy !== null;
					if (
						holdsWork &&
						!isTerminalVoiceOpsRoomStep(room.step) &&
						room.step !== 'aborting' &&
						!movedOffSource(room)
					) {
						await this.event(job, held, room, 'abort', 'deadline');
					}
				}
			}
			for (const room of held.rooms.values()) {
				if (room.step !== 'planned' && !isTerminalVoiceOpsRoomStep(room.step))
					await this.advance(job, held, room, false);
			}
			return;
		}
		held.pausedAt = null;
		const cancelling = job.state === 'cancelling';
		const pastDeadline = job.deadlineAt !== null && now() >= job.deadlineAt;
		for (const room of held.rooms.values()) {
			if (isTerminalVoiceOpsRoomStep(room.step)) continue;
			if (cancelling && movedOffSource(room)) {
				await this.advance(job, held, room, false);
				continue;
			}
			if (cancelling) {
				await this.event(job, held, room, 'abort', 'cancelled');
				if (!isTerminalVoiceOpsRoomStep(room.step)) await this.advance(job, held, room, false);
				continue;
			}
			if (room.step === 'planned' && pastDeadline && job.kind !== 'drain') {
				await this.finishRoom(
					job,
					held,
					this.skipReason(room, 'deadline'),
					'aborted',
					'skipped',
					null,
					room.lockedBy !== null,
				);
				continue;
			}
			await this.advance(job, held, room, true);
		}
		await this.settle(job, held);
	}

	private async settle(job: VoiceOpsJob, held: HeldJob): Promise<void> {
		const rooms = [...held.rooms.values()];
		const tally = {
			rooms_total: rooms.length,
			rooms_done: rooms.filter((room) => room.step === 'done').length,
			rooms_failed: rooms.filter((room) => room.step === 'failed').length,
			rooms_skipped: rooms.filter((room) => room.step === 'aborted').length,
			participants_moved: rooms.reduce((sum, room) => sum + room.moved.length, 0),
			legacy_moved: rooms.reduce((sum, room) => sum + (room.detail.legacyRoom === true ? room.moved.length : 0), 0),
			fell_back: rooms.reduce((sum, room) => sum + room.detail.fellBack, 0),
			fresh_groups: rooms.filter((room) => room.detail.freshGroup).length,
		};
		const allTerminal = rooms.every((room) => isTerminalVoiceOpsRoomStep(room.step));
		const trip =
			allTerminal || (job.kind === 'drain' && job.deadlineAt !== null) ? null : voiceOpsBreakerVerdict(held.results);
		if (trip !== null) {
			voiceOpsBreakerTripsTotal.inc(`reason="${trip.reason}"`);
			held.results = [];
			await this.mutateJob(job.jobId, held, (current) => ({
				...current,
				counters: {...current.counters, ...tally},
				...(current.state === 'running' && {
					state: 'paused' as const,
					breaker: {
						reason: trip.reason,
						percent: trip.percent,
						at: this.deps.now(),
						...(trip.target !== undefined && {target: trip.target}),
					},
				}),
			}));
			return;
		}
		const ending = allTerminal && held.freshGroupChecks.size === 0 ? await this.ending(job, held) : 'running';
		const finished = ending !== 'running';
		const refused = job.kind === 'move' && job.origin === 'operator' && rooms.some(refusedRoom);
		const nothingMoved = tally.rooms_done === 0 && (tally.rooms_failed > 0 || refused);
		const written = await this.mutateJob(job.jobId, held, (current) => {
			const counters = {...current.counters, ...tally};
			if (!finished) {
				return JSON.stringify(counters) === JSON.stringify(current.counters) ? null : {...current, counters};
			}
			let state: VoiceOpsJob['state'] = 'done';
			if (current.state === 'cancelling') state = 'cancelled';
			else if (ending === 'stuck' || nothingMoved) state = 'failed';
			return {...current, counters, state, finishedAt: this.deps.now()};
		});
		if (!finished || written === null) return;
		await this.follow.clear(written);
		await this.deps.kvClient.srem(VOICE_OPS_ACTIVE_JOBS_KEY, job.jobId);
		await this.drop(job.jobId, held);
	}

	private async ending(job: VoiceOpsJob, held: HeldJob): Promise<'running' | 'settled' | 'stuck'> {
		if (job.state === 'cancelling') return 'settled';
		const movesDrain = job.kind === 'drain' && job.spec.drain?.mode === 'move';
		const waitsOnCapacity = movesDrain && this.capacityWaiters(held).length > 0;
		if (!waitsOnCapacity && (await this.deps.drainSettled(job))) return 'settled';
		if (!movesDrain) return 'running';
		const now = this.deps.now();
		if (held.replanAt !== null && now - held.replanAt < VOICE_OPS_DRAIN_REPLAN_MS) return 'running';
		held.replanAt = now;
		const waiting = await this.retryStageRooms(job, held);
		if (waiting === 'retried') {
			held.idleSince = null;
			return 'running';
		}
		if ((await this.replanDrain(job, held)) > 0) {
			held.idleSince = null;
			return 'running';
		}
		if (waiting === 'waiting') {
			held.idleSince = null;
			await this.pauseForCapacity(job, held);
			return 'running';
		}
		held.idleSince ??= now;
		return now - held.idleSince >= VOICE_OPS_DRAIN_IDLE_MS ? 'stuck' : 'running';
	}

	private capacityWaiters(held: HeldJob): Array<VoiceOpsJobRoom> {
		return [...held.rooms.values()].filter((room) => room.step === 'failed' && room.detail.abortReason === NO_CAPACITY);
	}

	private async retryStageRooms(
		job: VoiceOpsJob,
		held: HeldJob,
	): Promise<'retried' | 'waiting' | 'cleared' | 'deadline'> {
		const stage = this.deps.stage;
		const now = this.deps.now();
		if (job.deadlineAt !== null && now >= job.deadlineAt) return 'deadline';
		const waiting = this.capacityWaiters(held);
		if (!stage || waiting.length === 0) return 'cleared';
		let retried = false;
		let blocked = false;
		for (const room of waiting) {
			if (!(await stage.holds(room.room, room.source))) {
				await this.saveRoom(held, {...room, step: 'aborted', stepAt: now, outcome: 'gone'});
				continue;
			}
			if (!(await stage.canEvacuate(room.room, room.source))) {
				blocked = true;
				continue;
			}
			await this.saveRoom(held, {
				...room,
				step: 'planned',
				stepAt: now,
				outcome: null,
				lockedBy: null,
				detail: {...room.detail, abortReason: null, startedAt: null},
			});
			retried = true;
		}
		if (retried) return 'retried';
		return blocked ? 'waiting' : 'cleared';
	}

	private async pauseForCapacity(job: VoiceOpsJob, held: HeldJob): Promise<void> {
		const source = job.spec.drain?.serverId;
		const paused = await this.mutateJob(job.jobId, held, (current) =>
			current.state === 'running'
				? {
						...current,
						state: 'paused' as const,
						breaker: {
							reason: NO_CAPACITY,
							percent: 0,
							at: this.deps.now(),
							...(source !== undefined && {target: source}),
						},
					}
				: null,
		);
		if (paused?.state !== 'paused' || paused.breaker?.reason !== NO_CAPACITY) return;
		voiceOpsBreakerTripsTotal.inc(`reason="${NO_CAPACITY}"`);
		held.pausedAt = this.deps.now();
		held.replanAt = this.deps.now();
		Logger.warn({jobId: job.jobId, serverId: source}, 'stage drain paused, no node can take the stage off the node');
	}

	private async resumeWithCapacity(job: VoiceOpsJob, held: HeldJob): Promise<void> {
		const now = this.deps.now();
		if (held.replanAt !== null && now - held.replanAt < VOICE_OPS_DRAIN_REPLAN_MS) return;
		held.replanAt = now;
		const retry = await this.retryStageRooms(job, held);
		if (retry === 'waiting') return;
		const resumed = await this.mutateJob(job.jobId, held, (current) =>
			current.state === 'paused' && current.breaker?.reason === NO_CAPACITY
				? {...current, state: 'running' as const, breaker: null}
				: null,
		);
		if (resumed?.state === 'running') {
			held.pausedAt = null;
			held.idleSince = null;
			Logger.info({jobId: job.jobId}, CAPACITY_RESUME_LOGS[retry]);
		}
	}

	private async replanDrain(job: VoiceOpsJob, held: HeldJob): Promise<number> {
		const now = this.deps.now();
		let added = 0;
		for (const planned of await this.deps.replan(job)) {
			const fresh = voiceOpsJobRoom(job.jobId, planned, now);
			const existing = held.rooms.get(planned.room);
			if (existing === undefined) {
				if (!(await this.deps.store.addRoom(fresh))) continue;
				held.rooms.set(fresh.room, fresh);
				added += 1;
				continue;
			}
			const rounds = existing.detail.rounds + 1;
			if (!isTerminalVoiceOpsRoomStep(existing.step) || existing.step === 'done') continue;
			if (existing.detail.abortReason === NO_CAPACITY) continue;
			if (rounds >= VOICE_OPS_DRAIN_ROUNDS_MAX) continue;
			await this.saveRoom(held, {...fresh, version: existing.version, detail: {...fresh.detail, rounds}});
			added += 1;
		}
		return added;
	}

	private async mutateJob(
		jobId: string,
		held: HeldJob,
		update: (current: VoiceOpsJob) => VoiceOpsJob | null,
	): Promise<VoiceOpsJob | null> {
		for (let attempt = 0; attempt < 5; attempt += 1) {
			const current = await this.deps.store.get(jobId);
			if (current === null || current.fence !== held.fence) return null;
			const next = update(current);
			if (next === null) return current;
			const written = {...next, updatedAt: this.deps.now(), version: current.version + 1};
			if (await this.deps.store.update(written)) return written;
		}
		return null;
	}

	private async saveRoom(held: HeldJob, room: VoiceOpsJobRoom): Promise<VoiceOpsJobRoom> {
		const next = {...room, version: room.version + 1};
		if (!(await this.deps.store.updateRoom(next))) {
			const fresh = (await this.deps.store.rooms(room.jobId)).find((entry) => entry.room === room.room);
			if (fresh === undefined) throw new Error(`voice operations room ${room.room} vanished`);
			held.rooms.set(room.room, fresh);
			return fresh;
		}
		held.rooms.set(room.room, next);
		return next;
	}

	private async event(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		event: VoiceOpsRoomEvent,
		detail?: string,
	): Promise<VoiceOpsJobRoom> {
		const next = nextVoiceOpsRoomStep(roomKind(room), room.step, event);
		if (next === null) return room;
		voiceOpsRoomStepsTotal.inc(`step="${room.step}",outcome="${event}"`);
		const changed: VoiceOpsJobRoom = {
			...room,
			step: next,
			stepAt: this.deps.now(),
			detail: {
				...room.detail,
				...(next === 'aborting' && room.detail.abortReason === null && {abortReason: detail ?? event}),
				...(room.step === 'planned' && next === 'reserving' && {startedAt: this.deps.now()}),
			},
		};
		const saved = await this.saveRoom(held, changed);
		if (isTerminalVoiceOpsRoomStep(next)) await this.closeRoom(job, held, saved);
		return saved;
	}

	private async finishRoom(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		step: 'aborted' | 'failed',
		outcome: VoiceOpsRoomOutcome,
		lockedBy: string | null = null,
		release = false,
	): Promise<void> {
		const saved = await this.saveRoom(held, {
			...room,
			step,
			stepAt: this.deps.now(),
			outcome,
			lockedBy: lockedBy ?? room.lockedBy,
		});
		await this.closeRoom(job, held, saved, release);
	}

	private async closeRoom(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom, locked = true): Promise<void> {
		const outcome = terminalOutcome(room);
		if (room.outcome !== outcome) {
			room = await this.saveRoom(held, {...room, outcome});
		}
		const slots = held.slots.get(room.room);
		if (slots !== undefined) {
			await this.deps.pacer.release(slots);
			held.slots.delete(room.room);
		}
		if (locked) await this.deps.locks.release(room.room, this.holder(job, room));
		if (room.detail.startedAt !== null) {
			voiceOpsRoomMoveSeconds.observe((this.deps.now() - room.detail.startedAt) / 1000);
		}
		held.results.push({
			room: room.room,
			target: room.target ?? room.targets[0]?.serverId ?? 'none',
			seamless: room.detail.seamless,
			fellBack: room.detail.fellBack,
			freshGroup: room.detail.freshGroup,
			targetFailed:
				room.detail.abortReason !== NO_CAPACITY &&
				(room.step === 'failed' || (room.attempts > 0 && room.step !== 'done')),
		});
		if (
			!room.detail.freshGroup &&
			room.detail.legacyRoom !== true &&
			room.target !== null &&
			room.targetRegion !== null
		) {
			held.freshGroupChecks.set(room.room, {serverId: room.target, regionId: room.targetRegion});
		}
		if (room.step === 'done' && room.target !== null) {
			const {kvClient, now} = this.deps;
			await kvClient.setex(voiceOpsRoomMovedKey(room.room), RECENT_MOVE_TTL_SECONDS, `${room.source}|${now()}`);
			await kvClient.zadd(voiceOpsMovedInKey(room.target), now(), room.room);
			await kvClient.expire(voiceOpsMovedInKey(room.target), MOVED_IN_TTL_SECONDS);
			const guildId = /^guild_(\d+)_channel_\d+$/.exec(room.room)?.[1];
			if (guildId !== undefined)
				await kvClient.setex(voiceOpsGuildMovedKey(guildId), RECENT_MOVE_TTL_SECONDS, String(now()));
		}
	}

	private async advance(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom, mayStart: boolean): Promise<void> {
		if (room.step === 'planned' && this.deps.stage && (await this.deps.stage.holds(room.room, room.source))) {
			if (job.spec.granularity === 'participants') {
				await this.finishRoom(
					job,
					held,
					this.skipReason(room, STAGE_ROOM),
					'aborted',
					'skipped',
					null,
					room.lockedBy !== null,
				);
				return;
			}
			await this.advanceStage(job, held, room, mayStart, this.deps.stage);
			return;
		}
		const deadline = voiceOpsRoomStepDeadlineMs(room.step, room.stepAt, job.deadlineAt);
		const rescue = await this.rescueSource(job, held, room);
		if (rescue === 'ended' || (rescue === 'waiting' && (deadline === null || this.deps.now() < deadline))) return;
		if (deadline !== null && this.deps.now() >= deadline) {
			const timeout = voiceOpsRoomTimeoutEvent(room.step);
			if (timeout === 'hand_home_failed') {
				await this.onHandHomeTimeout(job, held, room);
				return;
			}
			if (timeout !== null) {
				room = await this.onTimeout(job, held, room, timeout);
				if (isTerminalVoiceOpsRoomStep(room.step)) return;
			}
		}
		switch (room.step) {
			case 'planned':
				if (mayStart) await this.start(job, held, room);
				return;
			case 'reserving':
				await this.reserve(job, held, room);
				return;
			case 'linking':
				await this.link(job, held, room);
				return;
			case 'handing_home':
				await this.handHome(job, held, room);
				return;
			case 'moving':
				await this.moveParticipants(job, held, room, mayStart);
				return;
			case 'legacy':
				await this.legacy(job, held, room);
				return;
			case 'releasing':
				await this.release(job, held, room);
				return;
			case 'unlinking':
				await this.unlink(job, held, room);
				return;
			case 'aborting':
				await this.abortRoom(job, held, room);
				return;
			default:
				return;
		}
	}

	private async rescueSource(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
	): Promise<'live' | 'waiting' | 'ended'> {
		if (!SOURCE_RESCUE_STEPS.has(room.step) || room.detail.legacyRoom || this.deps.directory.up(room.source)) {
			return 'live';
		}
		const topology = await this.deps.topology.read(room.room);
		if (topology === null || topology.record.home !== room.source || topology.record.satellites.length === 0) {
			return 'live';
		}
		const outcome = await this.deps.rescue(room.room, this.sourceLost(room, topology), this.holder(job, room));
		if (outcome === 'promoted') {
			const rescued = await this.deps.topology.read(room.room);
			const home = rescued?.record ?? null;
			Logger.warn(
				{jobId: job.jobId, room: room.room, source: room.source, home: home?.home},
				'voice operations source died mid move, the room is rescued on its target',
			);
			let next = await this.saveRoom(held, {
				...room,
				target: home?.home ?? room.target,
				targetRegion: home?.home_region ?? room.targetRegion,
			});
			for (const event of RESCUED_PATH[roomKind(next)]) {
				if (isTerminalVoiceOpsRoomStep(next.step)) break;
				next = await this.event(job, held, next, event);
			}
			return 'ended';
		}
		if (outcome === 'forgotten') {
			Logger.warn(
				{jobId: job.jobId, room: room.room, source: room.source},
				'voice operations source died mid move and no target could be rescued, everyone rejoins',
			);
			const rejoining = await this.markFreshGroup(held, room);
			const aborting = await this.event(job, held, rejoining, 'abort', 'source_lost');
			await this.event(job, held, aborting, 'abort_failed');
			return 'ended';
		}
		return outcome === 'waiting' || outcome === 'locked' ? 'waiting' : 'live';
	}

	private sourceLost(room: VoiceOpsJobRoom, topology: StoredVoiceRoomTopology): ReadonlySet<string> {
		return new Set(
			voiceRoomTopologyNodes(topology.record)
				.filter((node) => node.serverId === room.source || !this.deps.directory.up(node.serverId))
				.map((node) => node.serverId),
		);
	}

	private async advanceStage(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		mayStart: boolean,
		stage: VoiceOpsStageSteps,
	): Promise<void> {
		if (!mayStart) return;
		if (room.detail.startedAt === null) {
			room = await this.saveRoom(held, {...room, detail: {...room.detail, startedAt: this.deps.now()}});
		}
		const startedAt = room.detail.startedAt ?? this.deps.now();
		if (this.deps.now() >= voiceOpsStageDrainDeadlineMs(startedAt, job.deadlineAt)) {
			voiceOpsRoomStepsTotal.inc('step="stage",outcome="deadline"');
			this.forgetStageSpeakers(room.room);
			await this.finishRoom(job, held, room, 'failed', 'failed');
			return;
		}
		const result = await stage.evacuate(room.room, room.source, {
			pace: job.spec.options.pace,
			deadlineAt: job.deadlineAt,
			moveSpeakers: (from, to, treeEpoch) => this.moveStageSpeakers(job, held, room, from, to, treeEpoch),
		});
		if (result === 'running') return;
		this.forgetStageSpeakers(room.room);
		if (result === NO_CAPACITY) {
			voiceOpsRoomStepsTotal.inc('step="stage",outcome="no_capacity"');
			Logger.warn({jobId: job.jobId, room: room.room, serverId: room.source}, 'stage drain found no node with room');
			const waiting = await this.saveRoom(held, {...room, detail: {...room.detail, abortReason: NO_CAPACITY}});
			await this.finishRoom(job, held, waiting, 'failed', 'failed');
			return;
		}
		if (result === 'failed') {
			voiceOpsRoomStepsTotal.inc('step="stage",outcome="failed"');
			await this.finishRoom(job, held, room, 'failed', 'failed');
			return;
		}
		voiceOpsRoomStepsTotal.inc('step="stage",outcome="done"');
		const done = await this.saveRoom(held, {...room, step: 'done', stepAt: this.deps.now(), target: null});
		await this.closeRoom(job, held, done, false);
	}

	private forgetStageSpeakers(room: string): void {
		for (const key of [...this.stageSpeakers.keys()]) {
			if (key.startsWith(`${room}\u0000`)) this.stageSpeakers.delete(key);
		}
	}

	private async moveStageSpeakers(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		from: Parameters<VoiceStageSpeakerMove>[0],
		to: Parameters<VoiceStageSpeakerMove>[1],
		treeEpoch: number,
	): Promise<'moved' | 'running'> {
		const status = await this.deps.nodes.status(from, {room: room.room});
		if (status.status === 'error' && status.errorCode === 'unsupported')
			return this.replaceStageSpeakers(job, room, from, to);
		if (status.status !== 'ok' || status.value.room === undefined) return 'running';
		if (status.value.room.owners.length === 0) return this.replaceStageSpeakers(job, room, from, to);
		const owned = status.value.room.owners.filter((entry) => entry.owner === from.serverId);
		if (owned.length === 0) return 'moved';
		const targetInfo = this.deps.directory.info(to.serverId);
		if (targetInfo === null) return 'running';
		const now = this.deps.now();
		const items: Array<VoiceOpsParticipantItem> = [];
		const pending = owned.filter((entry) => {
			const sentAt = this.stageSpeakers.get(`${room.room}\u0000${entry.conn}`);
			return sentAt === undefined || now - sentAt >= VOICE_OPS_PARTICIPANT_DEADLINE_MS;
		});
		const allowed = await this.deps.pacer.takeArrivals(
			to.serverId,
			job.spec.options.pace,
			Math.min(pending.length, PARTICIPANT_BATCH_MAX),
		);
		for (const entry of pending.slice(0, allowed)) {
			const key = `${room.room}\u0000${entry.conn}`;
			const retry = this.stageSpeakers.has(key);
			const minted = retry
				? null
				: await this.deps.tokens.mint(entry.conn, to, {
						kind: 'move',
						moveId: room.moveId,
						ownerEpoch: entry.owner_epoch,
					});
			items.push(
				minted === null
					? {user_id: entry.user_id, conn: entry.conn, mode: 'legacy'}
					: {user_id: entry.user_id, conn: entry.conn, mode: 'seamless', token: minted.token},
			);
			this.stageSpeakers.set(key, now);
		}
		if (items.length === 0) return 'running';
		voiceOpsParticipantsTotal.inc('client_class="stage_speaker"', items.length);
		const result = await this.deps.nodes.participants(from, {
			move_id: room.moveId,
			room: room.room,
			topology_epoch: treeEpoch,
			target: {
				server_id: to.serverId,
				endpoint: targetInfo.endpoint,
				certificate_hashes: targetInfo.clientCertificateHashes,
				region_id: to.regionId,
			},
			reason: moveReason(job),
			items,
			deadline_ms: VOICE_OPS_PARTICIPANT_DEADLINE_MS,
			fence: held.fence,
		});
		if (result.status === 'error' && result.errorCode === 'unsupported')
			return this.replaceStageSpeakers(job, room, from, to);
		return 'running';
	}

	private async replaceStageSpeakers(
		job: VoiceOpsJob,
		room: VoiceOpsJobRoom,
		from: Parameters<VoiceStageSpeakerMove>[0],
		to: Parameters<VoiceStageSpeakerMove>[1],
	): Promise<'moved' | 'running'> {
		const listed = await this.deps.roomParticipants(from, room.room);
		const roleOf = this.deps.stageRole;
		if (listed === null || roleOf === undefined) return 'running';
		const speakers: Array<{userId: string; conn: string}> = [];
		for (const entry of listed) {
			if ((await roleOf(entry.conn)) === StageParticipantRoles.SPEAKER) speakers.push(entry);
		}
		if (speakers.length === 0) return 'moved';
		const replacer = this.deps.replacer;
		if (replacer === null || !(await replacer.capable())) return 'running';
		const now = this.deps.now();
		const pending = speakers.filter((entry) => {
			const sentAt = this.stageSpeakers.get(`${room.room}\u0000${entry.conn}`);
			return sentAt === undefined || now - sentAt >= VOICE_OPS_PARTICIPANT_DEADLINE_MS;
		});
		if (pending.length === 0) return 'running';
		const allowed = await this.deps.pacer.takeLegacy(
			from.serverId,
			to.serverId,
			job.spec.options.pace,
			Math.min(pending.length, PARTICIPANT_BATCH_MAX),
		);
		if (allowed === 0) return 'running';
		const epochKey = `${LEGACY_REPLACE_EPOCH_PREFIX}:${room.room}`;
		const epoch = await this.deps.kvClient.incr(epochKey);
		await this.deps.kvClient.expire(epochKey, LEGACY_REPLACE_EPOCH_TTL_SECONDS);
		for (const entry of pending.slice(0, allowed)) {
			await replacer.replace({
				room: room.room,
				userId: entry.userId,
				conn: entry.conn,
				moveId: room.moveId,
				epoch,
				from: from.serverId,
				target: {serverId: to.serverId, regionId: to.regionId},
			});
			this.stageSpeakers.set(`${room.room}\u0000${entry.conn}`, now);
		}
		voiceOpsParticipantsTotal.inc('client_class="stage_speaker"', allowed);
		return 'running';
	}

	private async onTimeout(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		event: VoiceOpsRoomEvent,
	): Promise<VoiceOpsJobRoom> {
		if (event === 'prepare_failed') {
			const attempts = room.attempts + 1;
			const bumped = await this.saveRoom(held, {
				...room,
				attempts,
				stepAt: this.deps.now(),
				detail: {...room.detail, prepared: null},
			});
			if (attempts >= Math.min(VOICE_OPS_RESERVE_TARGETS_MAX, bumped.targets.length)) {
				return this.event(job, held, bumped, 'targets_exhausted');
			}
			return bumped;
		}
		if (event === 'participants_done' && room.step === 'moving') {
			const unfinished = Object.keys(room.detail.inFlight);
			const legacyQueued = [...new Set([...room.detail.legacyQueued, ...unfinished])];
			const updated = await this.saveRoom(held, {
				...room,
				detail: {...room.detail, inFlight: {}, legacyQueued, fellBack: room.detail.fellBack + unfinished.length},
			});
			return this.event(job, held, updated, 'participants_done');
		}
		if (event === 'deadline' && room.step === 'legacy') {
			await this.onLegacyDeadline(job, held, room);
			return this.event(job, held, this.held.get(job.jobId)?.rooms.get(room.room) ?? room, 'deadline');
		}
		if (event === 'abort_failed') await this.handOverSpan(job, room);
		return this.event(job, held, room, event);
	}

	private async handOverSpan(job: VoiceOpsJob, room: VoiceOpsJobRoom): Promise<void> {
		const topology = await this.deps.topology.read(room.room);
		if (topology === null || topology.record.satellites.length === 0) return;
		try {
			await this.deps.gather(room.room, `abort_failed:${job.jobId}`, this.holder(job, room));
		} catch (error) {
			Logger.warn({error, jobId: job.jobId, room: room.room}, 'voice operations span not transferred to a gather job');
		}
	}

	private async onHandHomeTimeout(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		const outcome = await this.revertHandHome(held, room);
		const current = held.rooms.get(room.room) ?? room;
		if (outcome !== 'waiting') {
			await this.event(job, held, current, 'hand_home_failed');
			return;
		}
		if (this.deps.now() >= room.stepAt + VOICE_OPS_HANDING_HOME_MS + VOICE_OPS_REVERT_WAIT_MS) {
			await this.event(job, held, current, 'abort', 'target_failed');
		}
	}

	private async start(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		const target = room.targets[room.attempts] ?? room.targets[0];
		if (target === undefined) {
			await this.finishRoom(job, held, room, 'failed', 'failed');
			return;
		}
		if (this.deps.directory.busyPermille(target.serverId) > VOICE_OPS_NODE_BUSY_SHARE_PERMILLE) return;
		const pace = job.spec.options.pace;
		const guildId = /^guild_(\d+)_channel_\d+$/.exec(room.room)?.[1];
		const slots = await this.deps.pacer.acquire(
			[
				{scope: {kind: 'source', serverId: room.source}, limit: pace.source_room_moves},
				{scope: {kind: 'target', serverId: target.serverId}, limit: pace.target_room_moves},
				{scope: {kind: 'fleet'}, limit: pace.fleet_room_moves},
				...(guildId === undefined ? [] : [{scope: {kind: 'guild' as const, guildId}, limit: pace.guild_rooms}]),
			],
			`${job.jobId}:${room.room}`,
			this.saturated,
		);
		if (slots === null) return;
		const holder: VoiceRoomMoveLockHolder = {job_id: job.jobId, origin: job.origin, drain: job.kind === 'drain'};
		const locked = await this.deps.locks.acquire(room.room, holder);
		if (!locked.acquired) {
			await this.deps.pacer.release(slots);
			voiceOpsLockContentionTotal.inc();
			const holderJob = locked.holder?.job_id ?? 'unknown';
			const reason = `locked:${locked.holder?.origin ?? 'unknown'}:${holderJob}`;
			await this.finishRoom(job, held, this.skipReason(room, reason), 'aborted', 'locked', holderJob);
			return;
		}
		held.slots.set(room.room, slots);
		const withLock = await this.saveRoom(held, {...room, lockedBy: serializeVoiceRoomMoveLockHolder(holder)});
		const placed = await this.placement(job, withLock, target.serverId);
		if ('skip' in placed) {
			await this.finishRoom(job, held, this.skipReason(withLock, placed.skip), 'aborted', 'gone', null, true);
			return;
		}
		const current =
			placed.serverId === withLock.source
				? withLock
				: await this.saveRoom(held, {...withLock, source: placed.serverId, sourceRegion: placed.regionId});
		await this.event(job, held, current, 'start');
	}

	private skipReason(room: VoiceOpsJobRoom, reason: string): VoiceOpsJobRoom {
		return {...room, detail: {...room.detail, abortReason: room.detail.abortReason ?? reason}};
	}

	private async placement(
		job: VoiceOpsJob,
		room: VoiceOpsJobRoom,
		target: string,
	): Promise<{skip: string} | {serverId: string; regionId: string}> {
		const planned = {serverId: room.source, regionId: room.sourceRegion};
		const topology = await this.deps.topology.read(room.room);
		if (room.detail.kind === 'collapse') return this.collapsible(room, topology, target) ? planned : {skip: SPLIT_ROOM};
		if (topology === null) return this.onSource(room);
		const {record} = topology;
		const status = await this.deps.nodes.status(
			{regionId: record.home_region, serverId: record.home},
			{room: room.room},
		);
		if (status.status !== 'ok') return this.onSource(room);
		if (!voiceOpsHoldsRoom(status.value.room)) {
			if (isVoiceRoomSpanned(record)) return {skip: 'stale_span'};
			if (!(await this.deps.topology.remove(room.room, topology))) return {skip: 'stale_record_changed'};
			voiceOpsTopologyRepairsTotal.inc('outcome="forgotten"');
			return this.onSource(room);
		}
		const owners = status.value.room.owners;
		if (owners.length === 0) return this.onSource(room);
		const pinned = room.participants === null ? null : new Set(room.participants);
		const movers = owners.filter((entry) => entry.owner !== target && (pinned === null || pinned.has(entry.conn)));
		if (pinned === null ? record.home === room.source : movers.some((entry) => entry.owner === room.source))
			return planned;
		if (pinned === null ? record.home === target : movers.length === 0) return {skip: 'on_target'};
		if (job.origin === 'revert') return {skip: 'moved_on'};
		if (pinned === null) return {serverId: record.home, regionId: record.home_region};
		const owner = movers[0]!.owner;
		return voiceRoomTopologyNodes(record).find((node) => node.serverId === owner) ?? {skip: 'stale_owner'};
	}

	private collapsible(room: VoiceOpsJobRoom, topology: StoredVoiceRoomTopology | null, target: string): boolean {
		if (topology === null) return room.participants !== null;
		const linked = new Set(voiceRoomTopologyNodes(topology.record).map((node) => node.serverId));
		return linked.has(room.source) && linked.has(target);
	}

	private async onSource(room: VoiceOpsJobRoom): Promise<{skip: string} | {serverId: string; regionId: string}> {
		const planned = {serverId: room.source, regionId: room.sourceRegion};
		const listed = await this.deps.nodes.inventory(planned, {room: room.room});
		return listed.status === 'ok' && !listed.value.rooms.some((entry) => entry.room === room.room)
			? {skip: 'not_on_source'}
			: planned;
	}

	private source(room: VoiceOpsJobRoom): VoiceOpsNodeInfo | null {
		return this.deps.directory.info(room.source);
	}

	private dialler(
		room: VoiceOpsJobRoom,
		topology: StoredVoiceRoomTopology | null,
	): {serverId: string; regionId: string} {
		if (topology === null) return {serverId: room.source, regionId: room.sourceRegion};
		return {serverId: topology.record.home, regionId: topology.record.home_region};
	}

	private currentTarget(room: VoiceOpsJobRoom): {serverId: string; regionId: string} | null {
		if (room.target !== null && room.targetRegion !== null) return {serverId: room.target, regionId: room.targetRegion};
		const planned = room.targets[room.attempts];
		return planned === undefined ? null : {serverId: planned.serverId, regionId: planned.regionId};
	}

	private async reserve(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		const target = this.currentTarget(room);
		if (target === null || room.attempts >= Math.min(VOICE_OPS_RESERVE_TARGETS_MAX, room.targets.length)) {
			await this.event(job, held, room, 'targets_exhausted');
			return;
		}
		const topology = await this.deps.topology.read(room.room);
		if (topology === null && (room.detail.kind === 'collapse' || this.movesByRejoin(room, target))) {
			await this.enterLegacyRoom(job, held, room, target);
			return;
		}
		if (
			room.detail.kind === 'collapse' ||
			(topology !== null && voiceRoomTopologyNodes(topology.record).some((node) => node.serverId === target.serverId))
		) {
			const ready = await this.saveRoom(held, {...room, target: target.serverId, targetRegion: target.regionId});
			await this.event(job, held, ready, 'prepared');
			return;
		}
		const dialler = this.dialler(room, topology);
		const diallerInfo = this.deps.directory.info(dialler.serverId);
		const targetInfo = this.deps.directory.info(target.serverId);
		if (
			diallerInfo === null ||
			targetInfo === null ||
			diallerInfo.linkAddress === null ||
			diallerInfo.linkHashes.length === 0
		) {
			await this.onTimeout(job, held, room, 'prepare_failed');
			return;
		}
		const ssrcs = await voiceOpsRoomSsrcs(
			this.deps.nodes,
			{serverId: room.source, regionId: room.sourceRegion},
			room.room,
		);
		if (ssrcs === null) {
			await this.onTimeout(job, held, room, 'prepare_failed');
			return;
		}
		const generation = await this.deps.kvClient.incr(VOICE_OPS_LINK_GENERATION_KEY);
		const secretBytes = randomBytes(32);
		const secret = secretBytes.toString('base64url');
		const topologyEpoch = (topology?.record.topology_epoch ?? 0) + 1;
		const result = await this.deps.nodes.prepare(target, {
			move_id: room.moveId,
			room: room.room,
			topology_epoch: topologyEpoch,
			source: dialler.serverId,
			link: {
				secret,
				generation,
				peer: {
					server_id: dialler.serverId,
					address: diallerInfo.linkAddress,
					certificate_hashes: diallerInfo.linkHashes,
				},
				ttl_s: VOICE_OPS_LINK_TTL_S,
			},
			reservation: {
				sessions: room.detail.load.sessions,
				ingress_bps: room.detail.load.ingressBps,
				egress_bps: room.detail.load.egressBps,
			},
			expires_in_ms: VOICE_OPS_PREPARE_EXPIRES_MS,
			fence: held.fence,
			ssrcs,
		});
		if (result.status !== 'ok') {
			secretBytes.fill(0);
			await this.onTimeout(job, held, room, 'prepare_failed');
			return;
		}
		const prepared = await this.saveRoom(held, {
			...room,
			target: target.serverId,
			targetRegion: target.regionId,
			detail: {...room.detail, prepared: {hpkePublicKey: result.value.hpke_public_key, linkGeneration: generation}},
		});
		this.linkSecrets.set(`${room.moveId}:${generation}`, secretBytes);
		await this.event(job, held, prepared, 'prepared');
	}

	private movesByRejoin(room: VoiceOpsJobRoom, target: {serverId: string}): boolean {
		if (room.detail.kind === 'span') return false;
		const source = this.source(room);
		const targetInfo = this.deps.directory.info(target.serverId);
		return (source !== null && !source.migrateCapable) || (targetInfo !== null && !targetInfo.migrateCapable);
	}

	private legacyMovers(room: VoiceOpsJobRoom, owners: Owners): Array<MigOwnerEntry> {
		const pinned = room.participants === null ? null : new Set(room.participants);
		return [...owners.values()].filter(
			(entry) => entry.owner === room.source && (pinned === null || pinned.has(entry.conn)),
		);
	}

	private async enterLegacyRoom(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		target: {serverId: string; regionId: string},
	): Promise<void> {
		const epochKey = `${LEGACY_REPLACE_EPOCH_PREFIX}:${room.room}`;
		const replaceEpoch = await this.deps.kvClient.incr(epochKey);
		await this.deps.kvClient.expire(epochKey, LEGACY_REPLACE_EPOCH_TTL_SECONDS);
		let next = await this.saveRoom(held, {
			...room,
			target: target.serverId,
			targetRegion: target.regionId,
			detail: {...room.detail, legacyRoom: true, replaceEpoch},
		});
		for (const event of ['prepared', 'span_ready', 'hand_home_skipped', 'participants_done'] as const) {
			next = await this.event(job, held, next, event);
		}
	}

	private async link(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		const target = this.currentTarget(room)!;
		let topology = await this.deps.topology.read(room.room);
		const sourceInfo = this.source(room);
		if (sourceInfo === null) {
			await this.event(job, held, room, 'link_failed');
			return;
		}
		const member =
			topology !== null && voiceRoomTopologyNodes(topology.record).some((node) => node.serverId === target.serverId);
		if (!member) {
			const nowMs = this.deps.now();
			const base = topology?.record ?? {
				home: room.source,
				home_region: room.sourceRegion,
				home_epoch: 1,
				topology_epoch: 0,
				satellites: [],
				owners_hint: {},
			};
			const next = {
				...base,
				topology_epoch: base.topology_epoch + 1,
				satellites: [
					...base.satellites,
					{server_id: target.serverId, region_id: target.regionId, purpose: roomKind(room), since: nowMs},
				],
				job_id: job.jobId,
			};
			try {
				topology = await this.deps.topology.commit(room.room, topology, next, {
					regionId: base.home_region,
					serverId: base.home,
					endpoint: this.deps.directory.info(base.home)?.endpoint ?? '',
				});
			} catch (error) {
				if (error instanceof VoiceRoomTopologyConflict) {
					voiceOpsTopologyCasConflictsTotal.inc();
					return;
				}
				if (error instanceof VoiceRoomTopologyOverBudget) {
					await this.event(job, held, room, 'link_failed');
					return;
				}
				throw error;
			}
			room = await this.saveRoom(held, {...room, topologyEpoch: topology.record.topology_epoch});
		}
		if (room.detail.kind === 'collapse' || member) {
			await this.event(job, held, room, 'span_ready');
			return;
		}
		const targetInfo = this.deps.directory.info(target.serverId);
		const prepared = room.detail.prepared;
		const secretKey = prepared === null ? null : `${room.moveId}:${prepared.linkGeneration}`;
		const secretBytes = secretKey === null ? undefined : this.linkSecrets.get(secretKey);
		if (targetInfo === null || targetInfo.linkAddress === null || prepared === null || secretBytes === undefined) {
			await this.event(job, held, room, 'link_failed');
			return;
		}
		const secret = secretBytes.toString('base64url');
		const result = await this.deps.nodes.link(
			{regionId: topology!.record.home_region, serverId: topology!.record.home},
			{
				move_id: room.moveId,
				room: room.room,
				topology_epoch: topology!.record.topology_epoch,
				home_epoch: topology!.record.home_epoch,
				link: {
					secret,
					generation: prepared.linkGeneration,
					peer: {
						server_id: target.serverId,
						address: targetInfo.linkAddress,
						certificate_hashes: targetInfo.linkHashes,
					},
					ttl_s: VOICE_OPS_LINK_TTL_S,
				},
				target_hpke_pub: prepared.hpkePublicKey,
				fence: held.fence,
			},
		);
		secretBytes.fill(0);
		this.linkSecrets.delete(secretKey!);
		if (result.status !== 'ok') {
			Logger.warn(
				{
					jobId: job.jobId,
					room: room.room,
					moveId: room.moveId,
					home: topology!.record.home,
					target: target.serverId,
					reason: voiceOpsFailureReason(result),
				},
				'voice operations mig_link failed, the move aborts',
			);
			await this.event(job, held, room, 'link_failed');
			return;
		}
		await this.event(job, held, room, 'span_ready');
	}

	private async handHome(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		if (!room.detail.handHome) {
			const target = this.currentTarget(room);
			if (target !== null && (await this.crossSatellite(job, held, room, target)) === 'waiting') return;
			await this.event(job, held, this.stored(held, room), 'hand_home_skipped');
			return;
		}
		const outcome = await this.runHandHome(job, held, room);
		if (outcome === 'promoted')
			await this.event(job, held, this.held.get(job.jobId)!.rooms.get(room.room)!, 'promoted');
		else if (outcome === 'failed')
			await this.event(job, held, this.held.get(job.jobId)!.rooms.get(room.room)!, 'hand_home_failed');
	}

	private async runHandHome(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		target: {serverId: string; regionId: string} = this.currentTarget(room)!,
	): Promise<'promoted' | 'failed' | 'waiting'> {
		let topology = await this.deps.topology.read(room.room);
		if (topology === null) return 'failed';
		const from = {regionId: topology.record.home_region, serverId: topology.record.home};
		const targetHome = {...target, endpoint: this.deps.directory.info(target.serverId)?.endpoint ?? ''};
		if (topology.record.home !== target.serverId) {
			const handed = await this.deps.nodes.handoff(from, {
				move_id: room.moveId,
				room: room.room,
				to: target.serverId,
				home_epoch: topology.record.home_epoch,
				topology_epoch: topology.record.topology_epoch,
				fence: held.fence,
			});
			if (handed.status !== 'ok') {
				const stored = this.stored(held, room);
				await this.saveRoom(held, {
					...stored,
					detail: {...stored.detail, handHomeAttempts: stored.detail.handHomeAttempts + 1},
				});
				return 'failed';
			}
			const others = topology.record.satellites.filter((satellite) => satellite.server_id !== target.serverId);
			const next = {
				...topology.record,
				home: target.serverId,
				home_region: target.regionId,
				home_epoch: topology.record.home_epoch + 1,
				topology_epoch: topology.record.topology_epoch + 1,
				satellites: [
					{server_id: from.serverId, region_id: from.regionId, purpose: 'move' as const, since: this.deps.now()},
					...others,
				],
			};
			try {
				topology = await this.deps.topology.commit(room.room, topology, next, targetHome);
			} catch (error) {
				if (error instanceof VoiceRoomTopologyConflict) {
					voiceOpsTopologyCasConflictsTotal.inc();
					return 'waiting';
				}
				throw error;
			}
			await this.saveRoom(held, {...this.stored(held, room), topologyEpoch: topology.record.topology_epoch});
		} else {
			try {
				await this.deps.topology.align(room.room, targetHome);
			} catch (error) {
				if (error instanceof VoiceRoomTopologyConflict) {
					voiceOpsTopologyCasConflictsTotal.inc();
					return 'waiting';
				}
				throw error;
			}
		}
		const previous = topology.record.satellites.find((satellite) => satellite.purpose === 'move') ?? null;
		if (previous !== null) {
			const demoted = await this.deps.nodes.demote(
				{regionId: previous.region_id, serverId: previous.server_id},
				{
					move_id: room.moveId,
					room: room.room,
					home_epoch: topology.record.home_epoch,
					topology_epoch: topology.record.topology_epoch,
					fence: held.fence,
				},
			);
			if (demoted.status !== 'ok' && !(await this.promotionAllowed(room.room, previous.server_id, target)))
				return 'waiting';
		}
		const promoted = await this.deps.nodes.promote(target, {
			move_id: room.moveId,
			room: room.room,
			home_epoch: topology.record.home_epoch,
			topology_epoch: topology.record.topology_epoch,
			cause: 'handoff',
			fence: held.fence,
		});
		if (promoted.status !== 'ok') return 'waiting';
		await this.deps.leaseHome(room.room, topology.record);
		const others = topology.record.satellites.filter(
			(satellite) => satellite.server_id !== target.serverId && satellite.server_id !== previous?.server_id,
		);
		const shed = this.stored(held, room).detail.retried;
		const meshedFrom = this.deps.now();
		const outcomes = await Promise.all(
			others.map(async (satellite) => {
				const node = {serverId: satellite.server_id, regionId: satellite.region_id};
				const meshed = shed.includes(`${SHED_MARK}${node.serverId}`)
					? 'unmeshable'
					: await voiceOpsMeshSatellite(
							this.deps,
							{
								moveId: room.moveId,
								room: room.room,
								topologyEpoch: topology.record.topology_epoch,
								homeEpoch: topology.record.home_epoch,
								fence: held.fence,
							},
							target,
							node,
						);
				return {node, meshed};
			}),
		);
		let pending = false;
		for (const {node, meshed} of outcomes) {
			if (meshed === 'ok') continue;
			if (meshed === 'retry' && (await this.meshRetried(held, room, node.serverId))) {
				pending = true;
				continue;
			}
			if (!(await this.shedSatellite(job, held, room, target, node))) pending = true;
		}
		const linked = new Set(outcomes.filter(({meshed}) => meshed === 'ok').map(({node}) => node.serverId));
		if (!(await this.restampLinks(held, room, target, linked, meshedFrom))) return 'waiting';
		if (pending) return 'waiting';
		if (previous !== null) {
			const demoted = {serverId: previous.server_id, regionId: previous.region_id};
			if ((await this.crossSatellite(job, held, room, demoted)) === 'waiting') return 'waiting';
		}
		return 'promoted';
	}

	private async restampLinks(
		held: HeldJob,
		room: VoiceOpsJobRoom,
		home: {serverId: string; regionId: string},
		linked: ReadonlySet<string>,
		linkedAt: number,
	): Promise<boolean> {
		if (linked.size === 0) return true;
		const topology = await this.deps.topology.read(room.room);
		if (topology === null || topology.record.home !== home.serverId) return true;
		const {record} = topology;
		if (!record.satellites.some((entry) => linked.has(entry.server_id) && entry.since < linkedAt)) return true;
		const next = {
			...record,
			topology_epoch: record.topology_epoch + 1,
			satellites: record.satellites.map((entry) =>
				linked.has(entry.server_id) && entry.since < linkedAt ? {...entry, since: linkedAt} : entry,
			),
		};
		try {
			await this.deps.topology.commit(room.room, topology, next, {
				regionId: record.home_region,
				serverId: record.home,
				endpoint: this.deps.directory.info(record.home)?.endpoint ?? '',
			});
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return false;
			}
			throw error;
		}
		await this.saveRoom(held, {...this.stored(held, room), topologyEpoch: next.topology_epoch});
		return true;
	}

	private async crossSatellite(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		node: {serverId: string; regionId: string},
	): Promise<'done' | 'waiting'> {
		const topology = await this.deps.topology.read(room.room);
		if (topology === null) return 'done';
		const {record} = topology;
		if (!record.satellites.some((entry) => entry.server_id === node.serverId)) return 'done';
		const others = record.satellites.filter(
			(entry) =>
				entry.server_id !== node.serverId &&
				!this.stored(held, room).detail.retried.includes(`${SHED_MARK}${entry.server_id}`),
		);
		const move = {
			moveId: room.moveId,
			room: room.room,
			topologyEpoch: record.topology_epoch,
			homeEpoch: record.home_epoch,
			fence: held.fence,
		};
		const outcomes = await Promise.all(
			others.map(async (entry) => {
				const other = {serverId: entry.server_id, regionId: entry.region_id};
				return {other, crossed: await voiceOpsCrossLink(this.deps, move, node, other)};
			}),
		);
		let pending = false;
		for (const {other, crossed} of outcomes) {
			if (crossed !== 'retry') continue;
			if (await this.crossRetried(held, room, node.serverId, other.serverId)) {
				pending = true;
				continue;
			}
			Logger.warn(
				{room: room.room, node: node.serverId, other: other.serverId},
				'fluxer_voice satellite could not link another satellite of its span, it is shed',
			);
			if (!(await this.shedSatellite(job, held, room, {serverId: record.home, regionId: record.home_region}, node)))
				return 'waiting';
			return 'done';
		}
		return pending ? 'waiting' : 'done';
	}

	private async crossRetried(held: HeldJob, room: VoiceOpsJobRoom, node: string, other: string): Promise<boolean> {
		const stored = this.stored(held, room);
		const mark = `${CROSS_MARK}${node}:${other}`;
		const attempts = stored.detail.retried.filter((entry) => entry === mark).length;
		if (attempts >= VOICE_OPS_MESH_ATTEMPTS_MAX) return false;
		await this.saveRoom(held, {...stored, detail: {...stored.detail, retried: [...stored.detail.retried, mark]}});
		return true;
	}

	private async meshRetried(held: HeldJob, room: VoiceOpsJobRoom, serverId: string): Promise<boolean> {
		const stored = this.stored(held, room);
		const mark = `${MESH_MARK}${serverId}`;
		const attempts = stored.detail.retried.filter((entry) => entry === mark).length;
		if (attempts >= VOICE_OPS_MESH_ATTEMPTS_MAX) return false;
		await this.saveRoom(held, {...stored, detail: {...stored.detail, retried: [...stored.detail.retried, mark]}});
		return true;
	}

	private async shedSatellite(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		home: {serverId: string; regionId: string},
		satellite: {serverId: string; regionId: string},
	): Promise<boolean> {
		let stored = this.stored(held, room);
		const mark = `${SHED_MARK}${satellite.serverId}`;
		if (!stored.detail.retried.includes(mark)) {
			stored = await this.saveRoom(held, {
				...stored,
				detail: {...stored.detail, retried: [...stored.detail.retried, mark]},
			});
		}
		const topology = await this.deps.topology.read(room.room);
		if (topology === null) return false;
		if (!topology.record.satellites.some((entry) => entry.server_id === satellite.serverId)) return true;
		const alive = await this.deps.nodes.status(satellite, {room: room.room});
		if (alive.status === 'ok' && alive.value.room !== undefined) {
			const read = await this.owners(stored);
			if (read === null) return false;
			const homeInfo = this.deps.directory.info(home.serverId);
			if (homeInfo === null) return false;
			const sent = new Set(stored.detail.retried.filter((entry) => entry.startsWith(`${mark}:`)));
			const owned = [...read.owners.values()].filter(
				(entry) => entry.owner === satellite.serverId && !sent.has(`${mark}:${entry.conn}`),
			);
			if (owned.length > 0) {
				const allowed = await this.deps.pacer.takeLegacy(
					satellite.serverId,
					home.serverId,
					job.spec.options.pace,
					Math.min(owned.length, PARTICIPANT_BATCH_MAX),
				);
				if (allowed === 0) return false;
				const batch = owned.slice(0, allowed);
				voiceOpsParticipantsTotal.inc('client_class="legacy"', batch.length);
				const closed = await this.deps.nodes.participants(satellite, {
					move_id: room.moveId,
					room: room.room,
					topology_epoch: topology.record.topology_epoch,
					target: {
						server_id: home.serverId,
						endpoint: homeInfo.endpoint,
						certificate_hashes: homeInfo.clientCertificateHashes,
						region_id: home.regionId,
					},
					reason: moveReason(job),
					items: batch.map((entry) => ({user_id: entry.user_id, conn: entry.conn, mode: 'legacy'})),
					deadline_ms: VOICE_OPS_PARTICIPANT_DEADLINE_MS,
					fence: held.fence,
				});
				if (closed.status !== 'ok') return false;
				await this.deps.pacer.noteLegacy(home.serverId, 'closes', batch.length);
				stored = this.stored(held, room);
				stored = await this.saveRoom(held, {
					...stored,
					detail: {
						...stored.detail,
						retried: [...stored.detail.retried, ...batch.map((entry) => `${mark}:${entry.conn}`)],
					},
				});
				if (batch.length < owned.length) return false;
			}
		}
		const satellites = topology.record.satellites.filter((entry) => entry.server_id !== satellite.serverId);
		const next = {
			...topology.record,
			topology_epoch: topology.record.topology_epoch + 1,
			satellites,
			owners_hint: Object.fromEntries(
				Object.entries(topology.record.owners_hint).filter(([, serverId]) => serverId !== satellite.serverId),
			),
		};
		try {
			await this.deps.topology.commit(room.room, topology, next, {
				regionId: topology.record.home_region,
				serverId: topology.record.home,
				endpoint: this.deps.directory.info(topology.record.home)?.endpoint ?? '',
			});
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return false;
			}
			throw error;
		}
		voiceOpsTopologyRepairsTotal.inc('outcome="collapsed"');
		await this.saveRoom(held, {...this.stored(held, room), topologyEpoch: next.topology_epoch});
		return true;
	}

	private stored(held: HeldJob, room: VoiceOpsJobRoom): VoiceOpsJobRoom {
		return held.rooms.get(room.room) ?? room;
	}

	private async promotionAllowed(
		room: string,
		oldHome: string,
		candidate: {serverId: string; regionId: string},
	): Promise<boolean> {
		const verdict = await voiceOpsMayPromote(
			{lease: this.deps.lease, nodes: this.deps.nodes, now: this.deps.now},
			room,
			oldHome,
			candidate,
			null,
		);
		return verdict.allowed;
	}

	private async revertHandHome(held: HeldJob, room: VoiceOpsJobRoom): Promise<'reverted' | 'nothing' | 'waiting'> {
		const topology = await this.deps.topology.read(room.room);
		const target = this.currentTarget(room);
		if (topology === null || target === null) return 'nothing';
		const {record} = topology;
		const source = {serverId: room.source, regionId: room.sourceRegion};
		if (record.home === room.source) {
			if (!room.detail.retried.includes(REVERT_MARK)) return 'nothing';
			return (await this.promoteSource(held, room, record, source)) ? 'reverted' : 'waiting';
		}
		if (record.home !== target.serverId) return 'nothing';
		const satellite = record.satellites.find((entry) => entry.server_id === room.source);
		if (satellite === undefined) return 'nothing';
		const next = {
			...record,
			home: room.source,
			home_region: satellite.region_id,
			home_epoch: record.home_epoch + 1,
			topology_epoch: record.topology_epoch + 1,
			satellites: [
				{server_id: target.serverId, region_id: target.regionId, purpose: roomKind(room), since: this.deps.now()},
				...record.satellites.filter((entry) => entry.server_id !== room.source),
			],
		};
		const demoted = await this.deps.nodes.demote(target, {
			move_id: room.moveId,
			room: room.room,
			home_epoch: next.home_epoch,
			topology_epoch: next.topology_epoch,
			fence: held.fence,
		});
		if (demoted.status !== 'ok' && !(await this.promotionAllowed(room.room, target.serverId, source))) return 'waiting';
		let committed: StoredVoiceRoomTopology;
		try {
			committed = await this.deps.topology.commit(room.room, topology, next, {
				...source,
				endpoint: this.deps.directory.info(room.source)?.endpoint ?? '',
			});
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return 'waiting';
			}
			throw error;
		}
		const marked = await this.saveRoom(held, {
			...room,
			topologyEpoch: committed.record.topology_epoch,
			detail: {...room.detail, retried: [...room.detail.retried, REVERT_MARK]},
		});
		return (await this.promoteSource(held, marked, committed.record, source)) ? 'reverted' : 'waiting';
	}

	private async promoteSource(
		held: HeldJob,
		room: VoiceOpsJobRoom,
		record: StoredVoiceRoomTopology['record'],
		source: {serverId: string; regionId: string},
	): Promise<boolean> {
		try {
			await this.deps.topology.align(room.room, {
				...source,
				endpoint: this.deps.directory.info(source.serverId)?.endpoint ?? '',
			});
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return false;
			}
			throw error;
		}
		const promoted = await this.deps.nodes.promote(source, {
			move_id: room.moveId,
			room: room.room,
			home_epoch: record.home_epoch,
			topology_epoch: record.topology_epoch,
			cause: 'handoff',
			fence: held.fence,
		});
		if (promoted.status !== 'ok') return false;
		await this.deps.leaseHome(room.room, record);
		await this.saveRoom(held, {
			...room,
			detail: {...room.detail, retried: room.detail.retried.filter((entry) => entry !== REVERT_MARK)},
		});
		return true;
	}

	private async owners(
		room: VoiceOpsJobRoom,
	): Promise<{topology: StoredVoiceRoomTopology; owners: Owners; held: boolean; freshGroup: boolean} | null> {
		const topology = await this.deps.topology.read(room.room);
		if (topology === null) return null;
		const status: VoiceOpsCallResult<MigStatusReply> = await this.deps.nodes.status(
			{regionId: topology.record.home_region, serverId: topology.record.home},
			{room: room.room},
		);
		if (status.status !== 'ok' || status.value.room === undefined) return null;
		return {
			topology,
			owners: new Map(status.value.room.owners.map((entry) => [entry.conn, entry])),
			held: voiceOpsHoldsRoom(status.value.room),
			freshGroup: status.value.room.fresh_group_move === room.moveId,
		};
	}

	private async freshGroupAt(node: {serverId: string; regionId: string}, room: VoiceOpsJobRoom): Promise<boolean> {
		const status = await this.deps.nodes.status(node, {room: room.room});
		return status.status === 'ok' && status.value.room?.fresh_group_move === room.moveId;
	}

	private async checkFreshGroups(held: HeldJob): Promise<void> {
		const checks = [...held.freshGroupChecks];
		held.freshGroupChecks.clear();
		for (const [name, node] of checks) {
			const room = held.rooms.get(name);
			if (room === undefined || room.detail.freshGroup || !(await this.freshGroupAt(node, room))) continue;
			await this.markFreshGroup(held, room);
			const result = held.results.findLast((entry) => entry.room === name);
			if (result !== undefined) result.freshGroup = true;
		}
	}

	private async markFreshGroup(held: HeldJob, room: VoiceOpsJobRoom): Promise<VoiceOpsJobRoom> {
		if (room.detail.freshGroup) return room;
		Logger.warn(
			{room: room.room, moveId: room.moveId, target: room.target},
			'voice operations move restarted the room DAVE group',
		);
		return this.saveRoom(held, {...room, detail: {...room.detail, freshGroup: true}});
	}

	private movers(room: VoiceOpsJobRoom, owners: Owners, target: string): Array<MigOwnerEntry> {
		const pinned = room.participants === null ? null : new Set(room.participants);
		return [...owners.values()].filter((entry) => {
			if (entry.owner === target) return false;
			if (pinned !== null) return pinned.has(entry.conn);
			if (room.detail.kind === 'collapse') return true;
			return entry.owner === room.source;
		});
	}

	private async recordMoved(
		held: HeldJob,
		room: VoiceOpsJobRoom,
		owners: Owners,
		target: string,
	): Promise<VoiceOpsJobRoom> {
		const known = new Set(room.moved.map((entry) => entry.conn));
		const pinned = room.participants === null ? null : new Set(room.participants);
		const inFlight = {...room.detail.inFlight};
		const added = [...owners.values()].filter(
			(entry) =>
				entry.owner === target &&
				!known.has(entry.conn) &&
				(entry.conn in inFlight || room.detail.legacyQueued.includes(entry.conn) || (pinned?.has(entry.conn) ?? false)),
		);
		for (const conn of Object.keys(inFlight)) {
			const entry = owners.get(conn);
			if (entry === undefined || entry.owner === target) delete inFlight[conn];
		}
		if (added.length === 0 && Object.keys(inFlight).length === Object.keys(room.detail.inFlight).length) return room;
		await this.forgetReplaces(room, added);
		const admitted = added.filter((entry) => room.detail.legacyQueued.includes(entry.conn)).length;
		if (admitted > 0) await this.deps.pacer.noteLegacy(target, 'admits', admitted);
		return this.saveRoom(held, {
			...room,
			moved: [
				...room.moved,
				...added.map((entry) => ({user_id: entry.user_id, conn: entry.conn, from: room.source, to: target})),
			],
			detail: {...room.detail, inFlight},
		});
	}

	private noticeMoved(room: VoiceOpsJobRoom, landed: Array<MigOwnerEntry>, serverId: string, epoch: number): void {
		const notice = this.deps.moved ?? null;
		const regionId = this.deps.directory.info(serverId)?.regionId;
		if (notice === null || regionId === undefined) return;
		for (const entry of landed) {
			notice.notify({room: room.room, userId: entry.user_id, conn: entry.conn, serverId, regionId, epoch});
		}
	}

	private async forgetReplaces(room: VoiceOpsJobRoom, landed: Array<MigOwnerEntry>): Promise<void> {
		const replacer = this.deps.replacer;
		if (replacer === null) return;
		for (const entry of landed) {
			if (room.detail.retried.includes(`${REPLACE_MARK}${entry.conn}`)) {
				await replacer.forget(entry.conn, room.room, room.moveId);
			}
		}
	}

	private async moveParticipants(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		mayStart: boolean,
	): Promise<void> {
		const target = this.currentTarget(room)!;
		const read = await this.owners(room);
		if (read === null) return;
		if (read.freshGroup) room = await this.markFreshGroup(held, room);
		if (!read.held) {
			await this.event(job, held, room, 'abort', 'source_failed');
			return;
		}
		const landed = landedOn(room.detail.inFlight, read.owners, target.serverId);
		room = await this.recordMoved(held, room, read.owners, target.serverId);
		this.noticeMoved(room, landed, target.serverId, read.topology.record.topology_epoch);
		const now = this.deps.now();
		const inFlight = {...room.detail.inFlight};
		const retried = new Set(room.detail.retried);
		const legacyQueued = new Set(room.detail.legacyQueued);
		const expired: Array<string> = [];
		for (const [conn, sentAt] of Object.entries(inFlight)) {
			if (now - sentAt < VOICE_OPS_PARTICIPANT_DEADLINE_MS) continue;
			delete inFlight[conn];
			if (retried.has(conn)) {
				legacyQueued.add(conn);
				expired.push(conn);
			} else retried.add(conn);
		}
		const pending = this.movers(room, read.owners, target.serverId).filter(
			(entry) => !(entry.conn in inFlight) && !legacyQueued.has(entry.conn),
		);
		let fellBack = room.detail.fellBack + expired.length;
		let seamless = room.detail.seamless;
		if (mayStart && pending.length > 0) {
			const capacity = Math.min(
				PARTICIPANT_BATCH_MAX,
				job.spec.options.pace.room_participant_moves - Object.keys(inFlight).length,
			);
			const allowed =
				capacity <= 0
					? 0
					: await this.deps.pacer.takeArrivals(
							target.serverId,
							job.spec.options.pace,
							Math.min(capacity, pending.length),
						);
			if (allowed > 0) {
				const info = await this.deps.directory.participantsInfo(room.source, room.room);
				const ordered = orderVoiceOpsParticipants(
					pending.map((entry) => ({
						userId: entry.user_id,
						conn: entry.conn,
						owner: entry.owner,
						class: info.get(entry.conn)?.class ?? 0,
						camera: info.get(entry.conn)?.camera ?? false,
						screen: info.get(entry.conn)?.screen ?? false,
						legacy: null,
						talkBps: info.get(entry.conn)?.talkBps ?? 0,
					})),
					target.regionId !== room.sourceRegion,
				).slice(0, allowed);
				const byOwner = new Map<string, Array<MigOwnerEntry>>();
				for (const participant of ordered) {
					const entry = read.owners.get(participant.conn)!;
					byOwner.set(entry.owner, [...(byOwner.get(entry.owner) ?? []), entry]);
				}
				for (const [owner, entries] of byOwner) {
					const sent = await this.sendSeamless(job, held, room, read.topology, owner, target, entries);
					for (const [conn, outcome] of sent) {
						if (outcome === 'started' || outcome === 'in_flight') {
							inFlight[conn] = now;
							seamless += 1;
						} else if (outcome === 'legacy_queued' || outcome === 'dave_behind' || outcome === 'no_token') {
							legacyQueued.add(conn);
							if (outcome !== 'legacy_queued') fellBack += 1;
						}
					}
				}
			}
		}
		const detail = {
			...room.detail,
			inFlight,
			retried: [...retried],
			legacyQueued: [...legacyQueued],
			seamless,
			fellBack,
		};
		if (JSON.stringify(detail) !== JSON.stringify(room.detail)) room = await this.saveRoom(held, {...room, detail});
		const remaining = this.movers(room, read.owners, target.serverId).filter((entry) => !legacyQueued.has(entry.conn));
		if (remaining.length > 0 || Object.keys(inFlight).length > 0) return;
		if (room.detail.handHome && read.topology.record.home !== target.serverId) {
			if (room.detail.handHomeAttempts < VOICE_OPS_HAND_HOME_ATTEMPTS_MAX) {
				const outcome = await this.runHandHome(job, held, room);
				if (outcome !== 'promoted') return;
			}
		}
		room = this.held.get(job.jobId)!.rooms.get(room.room)!;
		const stillLegacy = [...legacyQueued].filter((conn) => read.owners.has(conn));
		if (room.detail.kind === 'span' && stillLegacy.length === 0) {
			await this.keepSpan(job, held, room, read.topology, target);
			return;
		}
		await this.event(job, held, room, 'participants_done');
	}

	private async sendSeamless(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		topology: StoredVoiceRoomTopology,
		owner: string,
		target: {serverId: string; regionId: string},
		entries: Array<MigOwnerEntry>,
	): Promise<Map<string, string>> {
		const outcomes = new Map<string, string>();
		const targetInfo = this.deps.directory.info(target.serverId);
		const ownerRegion = voiceRoomTopologyNodes(topology.record).find((node) => node.serverId === owner)?.regionId;
		if (targetInfo === null || ownerRegion === undefined) return outcomes;
		const homeInfo = this.deps.directory.info(topology.record.home);
		const items: Array<VoiceOpsParticipantItem> = [];
		for (const entry of entries) {
			const claim = {kind: 'move' as const, moveId: room.moveId, ownerEpoch: entry.owner_epoch};
			const minted = await this.deps.tokens.mint(entry.conn, target, claim);
			if (minted === null) {
				outcomes.set(entry.conn, 'no_token');
				continue;
			}
			const standby =
				homeInfo !== null && topology.record.home !== target.serverId
					? await this.deps.tokens.mint(
							entry.conn,
							{regionId: homeInfo.regionId, serverId: homeInfo.serverId},
							{...claim, kind: 'rescue'},
						)
					: null;
			items.push({
				user_id: entry.user_id,
				conn: entry.conn,
				mode: 'seamless',
				token: minted.token,
				...(standby !== null &&
					homeInfo !== null && {
						standby: {
							node: {
								server_id: homeInfo.serverId,
								endpoint: homeInfo.endpoint,
								certificate_hashes: homeInfo.clientCertificateHashes,
								region_id: homeInfo.regionId,
							},
							token: standby.token,
						},
					}),
			});
		}
		if (items.length === 0) return outcomes;
		voiceOpsParticipantsTotal.inc('client_class="seamless"', items.length);
		const result = await this.deps.nodes.participants(
			{regionId: ownerRegion, serverId: owner},
			{
				move_id: room.moveId,
				room: room.room,
				topology_epoch: topology.record.topology_epoch,
				target: {
					server_id: target.serverId,
					endpoint: targetInfo.endpoint,
					certificate_hashes: targetInfo.clientCertificateHashes,
					region_id: target.regionId,
				},
				reason: moveReason(job),
				items,
				deadline_ms: VOICE_OPS_PARTICIPANT_DEADLINE_MS,
				fence: held.fence,
			},
		);
		if (result.status === 'ok') {
			for (const row of result.value.results) outcomes.set(row.conn, row.outcome);
		}
		return outcomes;
	}

	private async keepSpan(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		topology: StoredVoiceRoomTopology,
		target: {serverId: string; regionId: string},
	): Promise<void> {
		const hints = {...topology.record.owners_hint};
		for (const moved of room.moved) hints[`u:${moved.user_id}`] = target.serverId;
		const next = {
			...topology.record,
			topology_epoch: topology.record.topology_epoch + 1,
			owners_hint: hints,
			span_until: this.deps.now() + job.spec.options.spanTtlS * 1000,
		};
		delete (next as {job_id?: string}).job_id;
		try {
			await this.deps.topology.commit(room.room, topology, next, {
				regionId: topology.record.home_region,
				serverId: topology.record.home,
				endpoint: this.deps.directory.info(topology.record.home)?.endpoint ?? '',
			});
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return;
			}
			throw error;
		}
		await this.event(job, held, room, 'span_kept');
	}

	private async legacy(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		if (room.detail.legacyRoom === true) {
			await this.legacyRoom(job, held, room);
			return;
		}
		const target = this.currentTarget(room)!;
		const read = await this.owners(room);
		if (read === null) return;
		if (read.freshGroup) room = await this.markFreshGroup(held, room);
		if (!read.held) {
			await this.event(job, held, room, 'abort', 'source_failed');
			return;
		}
		room = await this.recordMoved(held, room, read.owners, target.serverId);
		room = await this.expireReplaces(held, room);
		const waiting = room.detail.legacyQueued.filter((conn) => {
			const entry = read.owners.get(conn);
			return entry !== undefined && entry.owner !== target.serverId;
		});
		if (waiting.length === 0) {
			await this.event(job, held, room, 'legacy_done');
			return;
		}
		const mode = job.spec.options.legacy;
		if (mode !== 'rejoin') return;
		await this.sendLegacy(job, held, room, read, target, waiting);
	}

	private async legacyRoomOwners(
		room: VoiceOpsJobRoom,
		target: {serverId: string; regionId: string},
	): Promise<Owners | null> {
		const owners: Owners = new Map();
		const source = {serverId: room.source, regionId: room.sourceRegion};
		for (const node of this.deps.directory.up(target.serverId) ? [source, target] : [source]) {
			const listed = await this.deps.roomParticipants(node, room.room);
			if (listed === null) return null;
			for (const entry of listed) {
				owners.set(entry.conn, {user_id: entry.userId, conn: entry.conn, owner: node.serverId, owner_epoch: 0});
			}
		}
		return owners;
	}

	private async retargetLegacyRoom(held: HeldJob, room: VoiceOpsJobRoom): Promise<VoiceOpsJobRoom | null> {
		for (let attempt = room.attempts + 1; attempt < room.targets.length; attempt += 1) {
			const next = room.targets[attempt]!;
			if (next.serverId === room.source || !this.deps.directory.up(next.serverId)) continue;
			try {
				await this.deps.topology.align(room.room, {
					serverId: next.serverId,
					regionId: next.regionId,
					endpoint: this.deps.directory.info(next.serverId)?.endpoint ?? '',
				});
			} catch (error) {
				if (!(error instanceof VoiceRoomTopologyConflict)) throw error;
				voiceOpsTopologyCasConflictsTotal.inc();
				return null;
			}
			return this.saveRoom(held, {
				...room,
				attempts: attempt,
				target: next.serverId,
				targetRegion: next.regionId,
				detail: {
					...room.detail,
					inFlight: {},
					legacyTries: {},
					legacyClosed: {},
				},
			});
		}
		return null;
	}

	private async legacyRoom(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		if (!this.deps.directory.up(this.currentTarget(room)!.serverId)) {
			const moved = await this.retargetLegacyRoom(held, room);
			if (moved === null) {
				await this.event(job, held, room, 'abort', 'target_failed');
				return;
			}
			room = moved;
		}
		const target = this.currentTarget(room)!;
		const owners = await this.legacyRoomOwners(room, target);
		if (owners === null) return;
		const onSource = this.legacyMovers(room, owners).map((entry) => entry.conn);
		const queued = [...new Set([...room.detail.legacyQueued, ...onSource])];
		if (queued.length !== room.detail.legacyQueued.length) {
			room = await this.saveRoom(held, {...room, detail: {...room.detail, legacyQueued: queued}});
		}
		room = await this.recordMoved(held, room, owners, target.serverId);
		room = await this.expireReplaces(held, room);
		if (onSource.length === 0) {
			await this.event(job, held, room, 'legacy_done');
			return;
		}
		if (job.spec.options.legacy !== 'rejoin') return;
		room = await this.replaceLegacyRoom(job, held, room, owners, target, onSource);
		const exhausted = this.exhaustedLegacy(room, onSource);
		if (exhausted.length === 0) return;
		const reached = this.legacyReachedTarget(room, owners, target.serverId);
		if (!reached && Object.keys(room.detail.inFlight).length === 0 && exhausted.length === onSource.length) {
			await this.event(job, held, room, 'abort', 'replace_refused');
			return;
		}
		if (!reached) return;
		room = await this.closeLegacyStragglers(held, room, owners, exhausted);
		if (this.legacyGaveUp(room, onSource)) await this.event(job, held, room, 'abort', 'replace_refused');
	}

	private legacyReachedTarget(room: VoiceOpsJobRoom, owners: Owners, target: string): boolean {
		if (room.detail.kind === 'collapse') return room.moved.length > 0;
		return [...owners.values()].some((entry) => entry.owner === target);
	}

	private exhaustedLegacy(room: VoiceOpsJobRoom, onSource: Array<string>): Array<string> {
		const tries = room.detail.legacyTries ?? {};
		return onSource.filter(
			(conn) => !(conn in room.detail.inFlight) && (tries[conn]?.count ?? 0) >= VOICE_OPS_LEGACY_ROOM_TRIES_MAX,
		);
	}

	private legacyClosesToRejoin(room: VoiceOpsJobRoom): boolean {
		return this.source(room)?.closesMovedToRejoin === true;
	}

	private legacyGaveUp(room: VoiceOpsJobRoom, onSource: Array<string>): boolean {
		const exhausted = this.exhaustedLegacy(room, onSource);
		if (exhausted.length !== onSource.length) return false;
		if (!this.legacyClosesToRejoin(room)) return true;
		const now = this.deps.now();
		const closed = room.detail.legacyClosed ?? {};
		return exhausted.every((conn) => {
			const close = closed[conn];
			return (
				close !== undefined &&
				close.count >= VOICE_OPS_LEGACY_CLOSES_MAX &&
				now - close.at >= VOICE_OPS_PARTICIPANT_DEADLINE_MS
			);
		});
	}

	private async closeLegacyStragglers(
		held: HeldJob,
		room: VoiceOpsJobRoom,
		owners: Owners,
		exhausted: Array<string>,
	): Promise<VoiceOpsJobRoom> {
		if (!this.legacyClosesToRejoin(room)) return room;
		const now = this.deps.now();
		const closed = {...(room.detail.legacyClosed ?? {})};
		const due = exhausted.filter((conn) => {
			const close = closed[conn];
			return (
				close === undefined ||
				(close.count < VOICE_OPS_LEGACY_CLOSES_MAX && now - close.at >= VOICE_OPS_PARTICIPANT_DEADLINE_MS)
			);
		});
		if (due.length === 0) return room;
		const source = {serverId: room.source, regionId: room.sourceRegion};
		const results = await Promise.allSettled(
			due.map((conn) => this.deps.removeParticipant(source, room.room, conn, owners.get(conn)!.user_id, 'moved')),
		);
		for (const [index, conn] of due.entries()) {
			closed[conn] = {count: (closed[conn]?.count ?? 0) + 1, at: now};
			const result = results[index]!;
			if (result.status === 'rejected')
				Logger.warn({error: result.reason, room: room.room, conn}, 'voice operations straggler close failed');
			else if (closed[conn].count >= VOICE_OPS_LEGACY_CLOSES_MAX)
				Logger.warn({room: room.room, conn}, 'voice operations straggler still listed after its last close');
		}
		return this.saveRoom(held, {...room, detail: {...room.detail, legacyClosed: closed}});
	}

	private async replaceLegacyRoom(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		owners: Owners,
		target: {serverId: string; regionId: string},
		waiting: Array<string>,
	): Promise<VoiceOpsJobRoom> {
		const replacer = this.deps.replacer;
		const now = this.deps.now();
		const tries = {...(room.detail.legacyTries ?? {})};
		const unsent = waiting.filter((conn) => {
			if (conn in room.detail.inFlight) return false;
			const tried = tries[conn];
			if (tried === undefined) return true;
			const backoff = VOICE_OPS_LEGACY_RETRY_BACKOFF_MS * 2 ** (tried.count - 1);
			return tried.count < VOICE_OPS_LEGACY_ROOM_TRIES_MAX && now - tried.at >= backoff;
		});
		if (unsent.length === 0 || replacer === null || !(await replacer.capable())) return room;
		const allowed = await this.deps.pacer.takeLegacy(
			room.source,
			target.serverId,
			job.spec.options.pace,
			unsent.length,
		);
		if (allowed === 0) return room;
		if (room.moved.length === 0 && Object.keys(room.detail.inFlight).length === 0) {
			try {
				await this.deps.topology.align(room.room, {
					...target,
					endpoint: this.deps.directory.info(target.serverId)?.endpoint ?? '',
				});
			} catch (error) {
				if (error instanceof VoiceRoomTopologyConflict) {
					voiceOpsTopologyCasConflictsTotal.inc();
					return room;
				}
				throw error;
			}
		}
		const inFlight = {...room.detail.inFlight};
		const retried = [...room.detail.retried];
		let accepted = 0;
		let exhausted = 0;
		const batch = unsent.slice(0, allowed);
		voiceOpsParticipantsTotal.inc('client_class="legacy"', batch.length);
		const outcomes = await Promise.all(
			batch.map((conn) =>
				replacer.replace({
					room: room.room,
					userId: owners.get(conn)!.user_id,
					conn,
					moveId: room.moveId,
					epoch: room.detail.replaceEpoch ?? 1,
					from: room.source,
					target,
				}),
			),
		);
		for (const [index, conn] of batch.entries()) {
			if (!retried.includes(`${REPLACE_MARK}${conn}`)) retried.push(`${REPLACE_MARK}${conn}`);
			const count = (tries[conn]?.count ?? 0) + 1;
			tries[conn] = {count, at: now};
			const outcome = outcomes[index];
			if (outcome === 'accepted') {
				inFlight[conn] = now;
				accepted += 1;
			} else if (count >= VOICE_OPS_LEGACY_ROOM_TRIES_MAX) {
				exhausted += 1;
			}
		}
		if (accepted > 0) await this.deps.pacer.noteLegacy(target.serverId, 'closes', accepted);
		return this.saveRoom(held, {
			...room,
			detail: {...room.detail, inFlight, retried, legacyTries: tries, fellBack: room.detail.fellBack + exhausted},
		});
	}

	private async expireReplaces(held: HeldJob, room: VoiceOpsJobRoom): Promise<VoiceOpsJobRoom> {
		const replacer = this.deps.replacer;
		if (replacer === null) return room;
		const now = this.deps.now();
		const inFlight = {...room.detail.inFlight};
		let expired = 0;
		for (const [conn, sentAt] of Object.entries(room.detail.inFlight)) {
			if (!room.detail.retried.includes(`${REPLACE_MARK}${conn}`)) continue;
			if (now - sentAt < VOICE_OPS_PARTICIPANT_DEADLINE_MS && !(await replacer.failed(conn, room.moveId))) continue;
			await replacer.forget(conn, room.room, room.moveId);
			delete inFlight[conn];
			expired += 1;
		}
		if (expired === 0) return room;
		return this.saveRoom(held, {
			...room,
			detail: {...room.detail, inFlight, fellBack: room.detail.fellBack + expired},
		});
	}

	private async replaceLegacy(
		room: VoiceOpsJobRoom,
		read: {topology: StoredVoiceRoomTopology; owners: Owners},
		target: {serverId: string; regionId: string},
		entries: Array<MigOwnerEntry>,
		retried: Set<string>,
		inFlight: Record<string, number>,
	): Promise<Array<MigOwnerEntry>> {
		const replacer = this.deps.replacer;
		if (replacer === null || !(await replacer.capable())) return entries;
		const fresh = entries.filter((entry) => !retried.has(`${REPLACE_MARK}${entry.conn}`));
		for (const entry of fresh) retried.add(`${REPLACE_MARK}${entry.conn}`);
		const outcomes = await Promise.all(
			fresh.map((entry) =>
				replacer.replace({
					room: room.room,
					userId: entry.user_id,
					conn: entry.conn,
					moveId: room.moveId,
					epoch: read.topology.record.topology_epoch,
					from: entry.owner,
					target,
				}),
			),
		);
		const accepted = new Set(
			fresh.filter((_entry, index) => outcomes[index] === 'accepted').map((entry) => entry.conn),
		);
		for (const conn of accepted) inFlight[conn] = this.deps.now();
		return entries.filter((entry) => !accepted.has(entry.conn));
	}

	private async sendLegacy(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		read: {topology: StoredVoiceRoomTopology; owners: Owners},
		target: {serverId: string; regionId: string},
		waiting: Array<string>,
		from = room.source,
	): Promise<VoiceOpsJobRoom> {
		const unsent = waiting.filter((conn) => !(conn in room.detail.inFlight));
		if (unsent.length === 0) return room;
		const allowed = await this.deps.pacer.takeLegacy(from, target.serverId, job.spec.options.pace, unsent.length);
		if (allowed === 0) return room;
		const targetInfo = this.deps.directory.info(target.serverId);
		if (targetInfo === null) return room;
		const batch = unsent.slice(0, allowed);
		const byOwner = new Map<string, Array<MigOwnerEntry>>();
		for (const conn of batch) {
			const entry = read.owners.get(conn)!;
			byOwner.set(entry.owner, [...(byOwner.get(entry.owner) ?? []), entry]);
		}
		const inFlight = {...room.detail.inFlight};
		const retried = new Set(room.detail.retried);
		for (const [owner, owned] of byOwner) {
			const region = voiceRoomTopologyNodes(read.topology.record).find((node) => node.serverId === owner)?.regionId;
			if (region === undefined) continue;
			voiceOpsParticipantsTotal.inc('client_class="legacy"', owned.length);
			const entries = await this.replaceLegacy(room, read, target, owned, retried, inFlight);
			const replaced = owned.length - entries.length;
			if (replaced > 0) await this.deps.pacer.noteLegacy(target.serverId, 'closes', replaced);
			const chunks = Array.from({length: Math.ceil(entries.length / PARTICIPANT_BATCH_MAX)}, (_unused, index) =>
				entries.slice(index * PARTICIPANT_BATCH_MAX, (index + 1) * PARTICIPANT_BATCH_MAX),
			);
			const results = await Promise.all(
				chunks.map((chunk) =>
					this.deps.nodes.participants(
						{regionId: region, serverId: owner},
						{
							move_id: room.moveId,
							room: room.room,
							topology_epoch: read.topology.record.topology_epoch,
							target: {
								server_id: target.serverId,
								endpoint: targetInfo.endpoint,
								certificate_hashes: targetInfo.clientCertificateHashes,
								region_id: target.regionId,
							},
							reason: moveReason(job),
							items: chunk.map((entry) => ({user_id: entry.user_id, conn: entry.conn, mode: 'legacy'})),
							deadline_ms: VOICE_OPS_PARTICIPANT_DEADLINE_MS,
							fence: held.fence,
						},
					),
				),
			);
			const closed = chunks.filter((_chunk, index) => results[index]!.status === 'ok').flat();
			for (const entry of closed) inFlight[entry.conn] = this.deps.now();
			if (closed.length > 0) await this.deps.pacer.noteLegacy(target.serverId, 'closes', closed.length);
		}
		return this.saveRoom(held, {...room, detail: {...room.detail, inFlight, retried: [...retried]}});
	}

	private async onLegacyDeadline(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		const target = this.currentTarget(room)!;
		if (room.detail.legacyRoom === true) {
			await this.legacyRoomDeadline(job, held, room, target);
			return;
		}
		const read = await this.owners(room);
		if (read === null) return;
		const waiting = room.detail.legacyQueued.filter((conn) => {
			const entry = read.owners.get(conn);
			return entry !== undefined && entry.owner !== target.serverId;
		});
		if (job.spec.options.onDeadline === 'leave') {
			for (const conn of waiting) {
				const entry = read.owners.get(conn)!;
				const region = voiceRoomTopologyNodes(read.topology.record).find(
					(node) => node.serverId === entry.owner,
				)?.regionId;
				if (region !== undefined)
					await this.deps.removeParticipant(
						{regionId: region, serverId: entry.owner},
						room.room,
						conn,
						entry.user_id,
						'removed',
					);
			}
			return;
		}
		await this.sendLegacy(job, held, {...room, detail: {...room.detail, inFlight: {}}}, read, target, waiting);
	}

	private async legacyRoomDeadline(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		target: {serverId: string; regionId: string},
	): Promise<void> {
		const owners = await this.legacyRoomOwners(room, target);
		if (owners === null) return;
		const waiting = this.legacyMovers(room, owners);
		if (job.spec.options.onDeadline === 'leave') {
			for (const entry of waiting) {
				await this.deps.removeParticipant(
					{regionId: room.sourceRegion, serverId: room.source},
					room.room,
					entry.conn,
					entry.user_id,
					'removed',
				);
			}
			return;
		}
		const fresh = {
			...room,
			detail: {
				...room.detail,
				inFlight: {},
				legacyTries: {},
			},
		};
		await this.replaceLegacyRoom(
			job,
			held,
			fresh,
			owners,
			target,
			waiting.map((entry) => entry.conn),
		);
	}

	private async release(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		if (room.detail.legacyRoom === true) {
			const left = await this.deps.roomParticipants({serverId: room.source, regionId: room.sourceRegion}, room.room);
			const pinned = room.participants === null ? null : new Set(room.participants);
			if (left !== null && !left.some((entry) => pinned === null || pinned.has(entry.conn)))
				await this.event(job, held, room, 'released');
			return;
		}
		const read = await this.owners(room);
		if (read === null) return;
		const target = this.currentTarget(room)!;
		const leftover =
			room.detail.kind === 'collapse'
				? this.movers(room, read.owners, target.serverId).length > 0
				: [...read.owners.values()].some((entry) => entry.owner === room.source);
		if (!leftover) await this.event(job, held, room, 'released');
	}

	private async unlink(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		const target = this.currentTarget(room)!;
		const topology = await this.deps.topology.read(room.room);
		if (topology === null) {
			await this.event(job, held, room, 'unlinked');
			return;
		}
		const leaving =
			room.detail.kind === 'collapse'
				? topology.record.satellites.filter((satellite) => satellite.server_id !== target.serverId)
				: topology.record.satellites.filter((satellite) => satellite.server_id === room.source);
		const stayingHome =
			room.detail.kind === 'collapse'
				? target
				: {serverId: topology.record.home, regionId: topology.record.home_region};
		for (const satellite of leaving) {
			await this.deps.nodes.unlink(
				{regionId: satellite.region_id, serverId: satellite.server_id},
				{room: room.room, topology_epoch: topology.record.topology_epoch, fence: held.fence},
			);
		}
		const remaining = topology.record.satellites.filter(
			(satellite) =>
				!leaving.some((gone) => gone.server_id === satellite.server_id) && satellite.server_id !== stayingHome.serverId,
		);
		const next = {
			...topology.record,
			home: stayingHome.serverId,
			home_region: stayingHome.regionId,
			home_epoch:
				stayingHome.serverId === topology.record.home ? topology.record.home_epoch : topology.record.home_epoch + 1,
			topology_epoch: topology.record.topology_epoch + 1,
			satellites: remaining,
			owners_hint: remaining.length === 0 ? {} : topology.record.owners_hint,
		};
		delete (next as {job_id?: string}).job_id;
		if (remaining.length === 0) delete (next as {span_until?: number}).span_until;
		try {
			await this.deps.topology.commit(room.room, topology, next, {
				...stayingHome,
				endpoint: this.deps.directory.info(stayingHome.serverId)?.endpoint ?? '',
			});
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return;
			}
			throw error;
		}
		await this.event(job, held, room, 'unlinked');
	}

	private async alignLegacyHome(room: VoiceOpsJobRoom): Promise<boolean> {
		const home =
			room.detail.kind === 'collapse'
				? this.currentTarget(room)!
				: {serverId: room.source, regionId: room.sourceRegion};
		try {
			await this.deps.topology.align(room.room, {
				...home,
				endpoint: this.deps.directory.info(home.serverId)?.endpoint ?? '',
			});
			return true;
		} catch (error) {
			if (!(error instanceof VoiceRoomTopologyConflict)) throw error;
			voiceOpsTopologyCasConflictsTotal.inc();
			return false;
		}
	}

	private async abortLegacyRoom(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		const target = this.currentTarget(room)!;
		if (!this.deps.directory.up(target.serverId)) {
			if (await this.alignLegacyHome(room)) await this.event(job, held, room, 'abort_done');
			return;
		}
		const owners = await this.legacyRoomOwners(room, target);
		if (owners === null) return;
		room = await this.recordMoved(held, room, owners, target.serverId);
		const onSource = this.legacyMovers(room, owners).map((entry) => entry.conn);
		const sent = Object.keys(room.detail.legacyTries ?? {}).length > 0;
		const untouched =
			Object.keys(room.detail.inFlight).length === 0 &&
			(sent ? !this.legacyReachedTarget(room, owners, target.serverId) : room.moved.length === 0);
		if (untouched && sent && !(await this.alignLegacyHome(room))) return;
		if (untouched || onSource.length === 0) {
			await this.event(job, held, room, 'abort_done');
			return;
		}
		room = await this.replaceLegacyRoom(job, held, room, owners, target, onSource);
		room = await this.closeLegacyStragglers(held, room, owners, this.exhaustedLegacy(room, onSource));
		if (this.legacyGaveUp(room, onSource)) await this.event(job, held, room, 'abort_done');
	}

	private async abortRoom(job: VoiceOpsJob, held: HeldJob, room: VoiceOpsJobRoom): Promise<void> {
		if (room.detail.legacyRoom === true) {
			await this.abortLegacyRoom(job, held, room);
			return;
		}
		const target = this.currentTarget(room);
		const topology = await this.deps.topology.read(room.room);
		const reason = (room.detail.abortReason ?? 'operator') as Parameters<VoiceOpsNodeClient['abort']>[1]['reason'];
		const abortReason = ['cancelled', 'target_failed', 'source_failed', 'deadline', 'preempted', 'operator'].includes(
			reason,
		)
			? reason
			: 'operator';
		if (
			topology === null ||
			target === null ||
			!voiceRoomTopologyNodes(topology.record).some((node) => node.serverId === target.serverId)
		) {
			if (target !== null) {
				await this.deps.nodes.abort(target, {
					move_id: room.moveId,
					room: room.room,
					topology_epoch: room.topologyEpoch ?? 0,
					reason: abortReason,
					finish_in_flight: job.spec.options.finishInFlight,
					fence: held.fence,
				});
			}
			await this.event(job, held, room, 'abort_done');
			return;
		}
		if (topology.record.home === room.source && !this.deps.directory.up(room.source)) {
			const outcome = await this.deps.rescue(room.room, this.sourceLost(room, topology), this.holder(job, room));
			if (outcome === 'waiting' || outcome === 'locked') return;
			if (outcome === 'promoted') {
				Logger.warn(
					{jobId: job.jobId, room: room.room, source: room.source},
					'voice operations source died while its move aborted, the room is rescued on its target',
				);
				await this.event(job, held, room, 'abort_done');
				return;
			}
			if (outcome === 'forgotten') {
				Logger.warn(
					{jobId: job.jobId, room: room.room, source: room.source},
					'voice operations source died while its move aborted and no target could be rescued, everyone rejoins',
				);
				await this.event(job, held, await this.markFreshGroup(held, room), 'abort_failed');
				return;
			}
		}
		const read = await this.owners(room);
		if (read === null) return;
		const counts = new Map<string, number>();
		for (const entry of read.owners.values()) counts.set(entry.owner, (counts.get(entry.owner) ?? 0) + 1);
		const keeper =
			(counts.get(target.serverId) ?? 0) > (counts.get(room.source) ?? 0)
				? target
				: {serverId: room.source, regionId: room.sourceRegion};
		const other = keeper.serverId === room.source ? target : {serverId: room.source, regionId: room.sourceRegion};
		if (!room.detail.retried.includes('abort:sent')) {
			for (const node of voiceRoomTopologyNodes(topology.record)) {
				await this.deps.nodes.abort(node, {
					move_id: room.moveId,
					room: room.room,
					topology_epoch: topology.record.topology_epoch,
					reason: abortReason,
					finish_in_flight: job.spec.options.finishInFlight,
					fence: held.fence,
				});
			}
			room = await this.saveRoom(held, {
				...room,
				detail: {...room.detail, retried: [...room.detail.retried, 'abort:sent']},
			});
		}
		const lost = await this.spanLeavers(room.room, topology.record);
		if (lost.size > 0) {
			const outcome = await this.deps.rescue(room.room, lost, this.holder(job, room));
			if (outcome === 'waiting' || outcome === 'locked') return;
			Logger.warn(
				{jobId: job.jobId, room: room.room, lost: [...lost], outcome},
				'voice operations abort found nodes that no longer host the room, the span is repaired without them',
			);
			await this.event(job, held, room, 'abort_done');
			return;
		}
		if (topology.record.home !== keeper.serverId) {
			const handed = await this.runHandHome(job, held, room, keeper);
			if (handed === 'failed' && keeper.serverId === room.source)
				await this.revertHandHome(held, this.stored(held, room));
			return;
		}
		if (room.detail.retried.includes(REVERT_MARK)) {
			if ((await this.revertHandHome(held, room)) !== 'reverted') return;
			room = this.stored(held, room);
		}
		const stranded = [...read.owners.values()].filter((entry) => entry.owner === other.serverId);
		if (stranded.length > 0) {
			await this.returnStranded(job, held, room, read, other, keeper, stranded);
			return;
		}
		room = await this.settleReturns(held, room, read, keeper.serverId);
		await this.deps.nodes.unlink(other, {
			room: room.room,
			topology_epoch: topology.record.topology_epoch,
			fence: held.fence,
		});
		const remaining = topology.record.satellites.filter((satellite) => satellite.server_id !== other.serverId);
		const next = {
			...topology.record,
			topology_epoch: topology.record.topology_epoch + 1,
			satellites: remaining,
		};
		delete (next as {job_id?: string}).job_id;
		try {
			await this.deps.topology.commit(room.room, topology, next, {
				regionId: topology.record.home_region,
				serverId: topology.record.home,
				endpoint: this.deps.directory.info(topology.record.home)?.endpoint ?? '',
			});
		} catch (error) {
			if (error instanceof VoiceRoomTopologyConflict) {
				voiceOpsTopologyCasConflictsTotal.inc();
				return;
			}
			throw error;
		}
		await this.event(job, held, room, 'abort_done');
	}

	private async spanLeavers(room: string, record: StoredVoiceRoomTopology['record']): Promise<Set<string>> {
		const lost = new Set<string>();
		for (const node of voiceRoomTopologyNodes(record)) {
			const status = await this.deps.nodes.status(node, {room});
			if (status.status !== 'ok' || voiceOpsHoldsRoom(status.value.room)) continue;
			if (await this.hostsUnspanned(node, room)) continue;
			lost.add(node.serverId);
		}
		return lost;
	}

	private async hostsUnspanned(node: {serverId: string; regionId: string}, room: string): Promise<boolean> {
		const listed = await this.deps.nodes.inventory(node, {room, limit: 1});
		return listed.status === 'ok' && listed.value.rooms.some((entry) => entry.room === room);
	}

	private async settleReturns(
		held: HeldJob,
		room: VoiceOpsJobRoom,
		read: {topology: StoredVoiceRoomTopology; owners: Owners},
		keeper: string,
	): Promise<VoiceOpsJobRoom> {
		const returned = this.returnsLanded(room, read.owners, keeper);
		if (returned.length === 0) return room;
		const inFlight = {...room.detail.inFlight};
		for (const entry of returned) delete inFlight[entry.conn];
		const saved = await this.saveRoom(held, {...room, detail: {...room.detail, inFlight}});
		this.noticeMoved(saved, returned, keeper, read.topology.record.topology_epoch);
		return saved;
	}

	private returnsLanded(room: VoiceOpsJobRoom, owners: Owners, keeper: string): Array<MigOwnerEntry> {
		const finishing = this.currentTarget(room)?.serverId === keeper;
		return landedOn(room.detail.inFlight, owners, keeper).filter(
			(entry) => finishing || room.detail.retried.includes(`${RETURN_SENT_MARK}${entry.conn}`),
		);
	}

	private async returnStranded(
		job: VoiceOpsJob,
		held: HeldJob,
		room: VoiceOpsJobRoom,
		read: {topology: StoredVoiceRoomTopology; owners: Owners},
		other: {serverId: string; regionId: string},
		keeper: {serverId: string; regionId: string},
		stranded: Array<MigOwnerEntry>,
	): Promise<void> {
		const now = this.deps.now();
		const waiting = new Set(stranded.map((entry) => entry.conn));
		const returned = this.returnsLanded(room, read.owners, keeper.serverId);
		const retried = new Set(room.detail.retried);
		const inFlight: Record<string, number> = {};
		let fellBack = room.detail.fellBack;
		for (const [conn, sentAt] of Object.entries(room.detail.inFlight)) {
			if (!waiting.has(conn)) continue;
			if (now - sentAt < VOICE_OPS_PARTICIPANT_DEADLINE_MS) {
				inFlight[conn] = sentAt;
				continue;
			}
			if (!retried.has(`${RETURN_MARK}${conn}`)) {
				retried.add(`${RETURN_MARK}${conn}`);
				continue;
			}
			if (!retried.has(`${RETURN_LEGACY_MARK}${conn}`)) {
				retried.add(`${RETURN_LEGACY_MARK}${conn}`);
				fellBack += 1;
			}
		}
		const pending = stranded.filter((entry) => !(entry.conn in inFlight));
		const legacy = new Set(
			pending.filter((entry) => retried.has(`${RETURN_LEGACY_MARK}${entry.conn}`)).map((entry) => entry.conn),
		);
		const seamless = pending.filter((entry) => !legacy.has(entry.conn)).slice(0, PARTICIPANT_BATCH_MAX);
		if (seamless.length > 0) {
			const sent = await this.sendSeamless(job, held, room, read.topology, other.serverId, keeper, seamless);
			for (const [conn, outcome] of sent) {
				if (outcome === 'started' || outcome === 'in_flight') {
					inFlight[conn] = now;
					retried.add(`${RETURN_SENT_MARK}${conn}`);
				} else if (outcome === 'legacy_queued' || outcome === 'dave_behind' || outcome === 'no_token') {
					retried.add(`${RETURN_LEGACY_MARK}${conn}`);
					legacy.add(conn);
					if (outcome !== 'legacy_queued') fellBack += 1;
				}
			}
		}
		const detail = {...room.detail, inFlight, retried: [...retried], fellBack};
		if (JSON.stringify(detail) !== JSON.stringify(room.detail)) room = await this.saveRoom(held, {...room, detail});
		this.noticeMoved(room, returned, keeper.serverId, read.topology.record.topology_epoch);
		if (legacy.size > 0) await this.sendLegacy(job, held, room, read, keeper, [...legacy], other.serverId);
	}
}
