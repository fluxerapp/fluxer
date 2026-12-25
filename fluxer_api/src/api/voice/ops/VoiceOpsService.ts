// SPDX-License-Identifier: AGPL-3.0-or-later

import {setTimeout as sleep} from 'node:timers/promises';
import {isDMRoom, parseRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import {Logger} from '@app/api/Logger';
import type {VoiceOpsBuildRegistry} from '@app/api/voice/ops/VoiceOpsBuildRegistry';
import type {VoiceOpsConfig} from '@app/api/voice/ops/VoiceOpsConfig';
import {VOICE_OPS_ACTIVE_JOBS_KEY} from '@app/api/voice/ops/VoiceOpsExecutor';
import type {VoiceOpsFleetSnapshot} from '@app/api/voice/ops/VoiceOpsFleetReader';
import {VoiceOpsFollow} from '@app/api/voice/ops/VoiceOpsFollow';
import {
	emptyVoiceOpsCounters,
	VOICE_OPS_ACTION_LEASE_SECONDS,
	VoiceOpsActionTakenError,
	type VoiceOpsJob,
	type VoiceOpsJobOptions,
	type VoiceOpsJobSpec,
	type VoiceOpsJobStore,
	type VoiceOpsSkippedRoom,
	VoiceOpsTablesMissingError,
	voiceOpsJobRoom,
	voiceOpsSkippedJobRoom,
} from '@app/api/voice/ops/VoiceOpsJobModel';
import {voiceOpsEvacuationsTotal} from '@app/api/voice/ops/VoiceOpsMetrics';
import {
	type VoiceOpsNodeStates,
	type VoiceOpsOperatorState,
	VoiceOpsStateTransitionError,
	voiceOpsStateTransitionAllowed,
} from '@app/api/voice/ops/VoiceOpsNodeStates';
import {clampVoiceOpsPace} from '@app/api/voice/ops/VoiceOpsPacer';
import type {VoiceOpsPinIndex} from '@app/api/voice/ops/VoiceOpsPins';
import {
	planVoiceOps,
	type VoiceOpsPlan,
	type VoiceOpsPlannedRoom,
	type VoiceOpsPlanSpec,
	voiceOpsBand,
	voiceOpsMaxMoves,
} from '@app/api/voice/ops/VoiceOpsPlanner';
import {
	isLatestVoiceOpsRegionIntent,
	markVoiceOpsRegionQueued,
	recordVoiceOpsRegionIntent,
	type VoiceOpsRegionIntent,
} from '@app/api/voice/ops/VoiceOpsRegionQueue';
import {resolveVoiceOpsSelector, type VoiceOpsResolution} from '@app/api/voice/ops/VoiceOpsSelector';
import {
	serializeVoiceRoomMoveLockHolder,
	type VoiceRoomMoveLock,
	type VoiceRoomMoveLockHolder,
} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import type {VoiceQosNodeRef} from '@app/api/voice/qos/VoiceQosControlClient';
import {
	VOICE_OPS_EVACUATION_MARGIN_MS,
	VOICE_OPS_SPAN_TTL_DEFAULT_S,
	type VoiceOpsAdminState,
	type VoiceOpsGranularity,
	type VoiceOpsJobKind,
	type VoiceOpsJobOrigin,
	type VoiceOpsLegacyMode,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {
	VoiceOpsAutobalance,
	VoiceOpsCanary,
	VoiceOpsDrainRequest,
	VoiceOpsJobCreateRequest,
	VoiceOpsNodePatchRequest,
	VoiceOpsOptions,
	VoiceOpsSelector,
	VoiceOpsTarget,
	VoiceOpsUndrainRequest,
} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export type VoiceOpsConflictCode =
	| 'migration_conflict'
	| 'api_not_ready'
	| 'moves_disabled'
	| 'job_state'
	| 'unknown_node';

export class VoiceOpsConflictError extends Error {
	constructor(
		readonly code: VoiceOpsConflictCode,
		message: string,
	) {
		super(message);
		this.name = 'VoiceOpsConflictError';
	}
}

export type VoiceOpsRegionOutcome = 'moving' | 'queued' | 'in_place' | 'superseded' | 'fallback';

type VoiceOpsActor = {kind: 'user'; userId: string} | {kind: 'system'; cause: string};

export interface VoiceOpsRequestContext {
	actor: VoiceOpsActor;
	reason: string;
	includeDm: boolean;
}

export interface VoiceOpsJobResult {
	job: VoiceOpsJob | null;
	plan: VoiceOpsPlan;
	dryRun: boolean;
	existing: boolean;
}

export interface VoiceOpsServiceDeps {
	store: VoiceOpsJobStore;
	kvClient: Pick<
		IKVProvider,
		| 'sadd'
		| 'setnx'
		| 'get'
		| 'incr'
		| 'releaseLock'
		| 'compareAndSwap'
		| 'hset'
		| 'hdel'
		| 'hdelIfEquals'
		| 'hgetall'
		| 'expire'
	>;
	config: Pick<VoiceOpsConfig, 'read'>;
	builds: Pick<VoiceOpsBuildRegistry, 'readiness'>;
	fleet: {read(): Promise<VoiceOpsFleetSnapshot>};
	pins: Pick<VoiceOpsPinIndex, 'match' | 'refresh'>;
	states: Pick<VoiceOpsNodeStates, 'read' | 'change'>;
	locks: Pick<VoiceRoomMoveLock, 'holder' | 'acquire' | 'release' | 'handover'>;
	home: (room: string) => Promise<{serverId: string; regionId: string} | null>;
	node: (serverId: string) => VoiceQosNodeRef | null;
	stageHolds: (room: string, serverId: string) => Promise<boolean>;
	newJobId: () => Promise<string>;
	now: () => number;
}

interface JobInput {
	kind: VoiceOpsJobKind;
	origin: VoiceOpsJobOrigin;
	granularity: VoiceOpsGranularity;
	selector: VoiceOpsSelector | null;
	target: VoiceOpsTarget | null;
	scope: VoiceOpsJobSpec['scope'];
	band: VoiceOpsJobSpec['band'];
	maxMoves: number | null;
	options: VoiceOpsOptions;
	drain: VoiceOpsJobSpec['drain'];
	revertOf: string | null;
	deadlineAt: number | null;
	canary?: boolean;
	activates?: string;
	heldFor?: string;
}

export interface VoiceOpsRevertOptions {
	dryRun?: boolean;
	actionId?: string;
	onlyBackTo?: string;
	heldFor?: string;
}

interface OwnedLocks {
	rooms: ReadonlySet<string>;
	holder: VoiceRoomMoveLockHolder;
}

const ACTIVE_STATES = new Set(['planned', 'running', 'paused', 'cancelling']);
const ACTION_PREFIX = 'voice:ops:action';
const GATHER_PREFIX = 'voice:ops:gather';
const VOICE_OPS_GATHER_MARK_TTL_SECONDS = 24 * 60 * 60;
const ACTION_WAIT_ATTEMPTS = 20;
const ACTION_WAIT_MS = 50;
const DRAIN_HISTORY_LIMIT = 20;
const VOICE_OPS_HELD_JOBS_KEY = 'voice:ops:jobs:held';

interface HeldJobEntry {
	serverId: string;
	at: number;
}

function parseHeldJobEntry(raw: string): HeldJobEntry | null {
	try {
		const parsed = JSON.parse(raw) as Partial<HeldJobEntry>;
		return typeof parsed.serverId === 'string' && typeof parsed.at === 'number'
			? {serverId: parsed.serverId, at: parsed.at}
			: null;
	} catch {
		return null;
	}
}

function voiceOpsActionKey(actionId: string): string {
	return `${ACTION_PREFIX}:${actionId}`;
}

function voiceOpsGatherKey(room: string): string {
	return `${GATHER_PREFIX}:${room}`;
}

function voiceOpsEvacuationDeadlineS(stopGraceMs: number): number {
	const margin = Math.min(VOICE_OPS_EVACUATION_MARGIN_MS, Math.floor(stopGraceMs / 2));
	return Math.max(1, Math.floor((stopGraceMs - margin) / 1000));
}

export function voiceOpsDrainTarget(target: VoiceOpsTarget | undefined): VoiceOpsTarget {
	if (target === undefined) return {auto: true, allow_cross_region: true};
	if ('auto' in target) return {auto: true, allow_cross_region: target.allow_cross_region ?? true};
	return target;
}

function defaultLegacy(kind: VoiceOpsJobKind): VoiceOpsLegacyMode {
	return kind === 'drain' ? 'rejoin' : 'wait';
}

function skippedKind(input: JobInput): VoiceOpsSkippedRoom['kind'] {
	if (input.kind === 'collapse') return 'collapse';
	return input.granularity === 'participants' ? 'span' : 'move';
}

function selectedSkips(
	input: JobInput,
	plan: VoiceOpsPlan,
	resolution: VoiceOpsResolution | null,
	regionOf: (serverId: string) => string | null,
): Array<VoiceOpsSkippedRoom> {
	if (resolution === null || (input.kind !== 'move' && input.kind !== 'collapse')) return [];
	const resolved = new Map(resolution.rooms.map((entry) => [entry.room.room, entry]));
	const kind = skippedKind(input);
	return plan.skipped.flatMap(({room, reason}) => {
		const entry = resolved.get(room);
		if (entry === undefined) return [];
		const source = entry.participants?.[0]?.owner ?? entry.room.home;
		return [
			{
				room,
				source,
				sourceRegion: regionOf(source) ?? entry.room.homeRegion,
				kind,
				participants: entry.participants?.map((participant) => participant.conn) ?? null,
				reason,
			},
		];
	});
}

function evacuationRefusal(error: unknown): string | null {
	if (error instanceof VoiceOpsConflictError) return error.code;
	if (error instanceof VoiceOpsActionTakenError) return 'action_taken';
	if (error instanceof VoiceOpsTablesMissingError) return 'tables_missing';
	if (error instanceof VoiceOpsStateTransitionError) return 'state_transition';
	return null;
}

function actorFields(actor: VoiceOpsActor): {actorId: string | null; actorCause: string | null} {
	return actor.kind === 'user' ? {actorId: actor.userId, actorCause: null} : {actorId: null, actorCause: actor.cause};
}

export class VoiceOpsService {
	private readonly follow: VoiceOpsFollow;

	constructor(private readonly deps: VoiceOpsServiceDeps) {
		this.follow = new VoiceOpsFollow(deps.kvClient, deps.now);
	}

	async createJob(request: VoiceOpsJobCreateRequest, context: VoiceOpsRequestContext): Promise<VoiceOpsJobResult> {
		return this.submit(
			{
				kind: request.kind,
				origin: 'operator',
				granularity: request.granularity ?? 'room',
				selector: request.selector,
				target: request.target ?? (request.kind === 'move' ? null : {auto: true}),
				scope: request.scope ?? null,
				band: request.band ?? null,
				maxMoves: request.max_moves ?? null,
				options: request.options ?? {},
				drain: null,
				revertOf: null,
				deadlineAt: null,
			},
			context,
		);
	}

	async drain(
		serverId: string,
		request: VoiceOpsDrainRequest,
		context: VoiceOpsRequestContext,
	): Promise<VoiceOpsJobResult> {
		const node = this.requireNode(serverId);
		const current = await this.deps.states.read(node);
		if (!voiceOpsStateTransitionAllowed(current.adminState, 'draining')) {
			throw new VoiceOpsStateTransitionError(current.adminState, 'draining');
		}
		const deadlineAt = request.deadline_s === undefined ? null : this.deps.now() + request.deadline_s * 1000;
		const result = await this.submit(
			{
				kind: 'drain',
				origin: context.actor.kind === 'system' ? 'node_signal' : 'operator',
				granularity: 'room',
				selector: request.mode === 'move' ? {nodes: [serverId]} : null,
				target: voiceOpsDrainTarget(request.target),
				scope: null,
				band: null,
				maxMoves: null,
				options: {
					...(request.pace !== undefined && {pace: request.pace}),
					...(request.on_deadline !== undefined && {on_deadline: request.on_deadline}),
					...(request.deadline_s !== undefined && {deadline_s: request.deadline_s}),
					...(request.dry_run !== undefined && {dry_run: request.dry_run}),
					...(request.action_id !== undefined && {action_id: request.action_id}),
				},
				drain: {serverId, regionId: node.regionId, mode: request.mode},
				revertOf: null,
				deadlineAt,
			},
			context,
		);
		if (!result.dryRun && !result.existing) {
			await this.settleState(node, 'draining', context, result);
		}
		return result;
	}

	private async settleState(
		node: VoiceQosNodeRef,
		adminState: 'draining' | 'active',
		context: VoiceOpsRequestContext,
		result: VoiceOpsJobResult | null,
	): Promise<void> {
		try {
			await this.deps.states.change(node, {adminState, reason: context.reason, by: actorLabel(context.actor)});
		} catch (error) {
			const created = result !== null && !result.existing ? result.job : null;
			if (created !== null) {
				await this.cancel(created.jobId, false).catch((cancelError: unknown) => {
					Logger.warn({jobId: created.jobId, error: cancelError}, 'fluxer_voice job of a refused state change kept');
				});
			}
			throw error;
		}
	}

	async undrain(
		serverId: string,
		request: VoiceOpsUndrainRequest,
		context: VoiceOpsRequestContext,
	): Promise<VoiceOpsJobResult | null> {
		const node = this.requireNode(serverId);
		const dryRun = request.dry_run === true;
		const result = await this.rebalanceOnto(node, request, context);
		if (dryRun) return result;
		await this.cancelDrainsOf(serverId);
		const job = result?.job ?? null;
		try {
			await this.settleState(node, 'active', context, result);
		} catch (error) {
			if (job !== null && result?.existing === false) await this.deps.kvClient.hdel(VOICE_OPS_HELD_JOBS_KEY, job.jobId);
			throw error;
		}
		if (job !== null) {
			if (ACTIVE_STATES.has(job.state)) await this.deps.kvClient.sadd(VOICE_OPS_ACTIVE_JOBS_KEY, job.jobId);
			await this.deps.kvClient.hdel(VOICE_OPS_HELD_JOBS_KEY, job.jobId);
		}
		return result;
	}

	private async cancelDrainsOf(serverId: string): Promise<void> {
		const drains = await this.deps.store.drainsOf(serverId, DRAIN_HISTORY_LIMIT);
		for (const drain of drains) {
			if (ACTIVE_STATES.has(drain.state) && drain.state !== 'cancelling') await this.cancel(drain.jobId, true);
		}
	}

	private async rebalanceOnto(
		node: VoiceQosNodeRef,
		request: VoiceOpsUndrainRequest,
		context: VoiceOpsRequestContext,
	): Promise<VoiceOpsJobResult | null> {
		const serverId = node.serverId;
		const rebalance = request.rebalance ?? 'none';
		if (rebalance === 'none') return null;
		if (rebalance === 'back') {
			const last = (await this.deps.store.drainsOf(serverId, DRAIN_HISTORY_LIMIT)).find(
				(job) => !ACTIVE_STATES.has(job.state),
			);
			if (last === undefined) return null;
			if ((await this.revertPlanned(last.jobId, serverId)).length === 0) {
				if (request.dry_run !== true) await this.follow.clear(last);
				return null;
			}
			return this.revert(last.jobId, context, {
				dryRun: request.dry_run === true,
				onlyBackTo: serverId,
				heldFor: serverId,
				...(request.action_id !== undefined && {actionId: request.action_id}),
			});
		}
		return this.submit(
			{
				kind: 'rebalance',
				origin: context.actor.kind === 'system' ? 'node_signal' : 'operator',
				granularity: 'room',
				selector: {regions: [node.regionId]},
				target: {nodes: [serverId]},
				scope: {regions: [node.regionId]},
				band: null,
				maxMoves: null,
				options: {
					...(request.dry_run !== undefined && {dry_run: request.dry_run}),
					...(request.action_id !== undefined && {action_id: request.action_id}),
				},
				drain: null,
				revertOf: null,
				deadlineAt: null,
				activates: serverId,
				heldFor: serverId,
			},
			context,
		);
	}

	async drainState(serverId: string): Promise<{adminState: VoiceOpsAdminState; drainJobId: string | null}> {
		const node = this.requireNode(serverId);
		const {adminState} = await this.deps.states.read(node);
		if (adminState !== 'draining') return {adminState, drainJobId: null};
		try {
			const running = (await this.deps.store.drainsOf(serverId, DRAIN_HISTORY_LIMIT)).find((job) =>
				ACTIVE_STATES.has(job.state),
			);
			return {adminState, drainJobId: running?.jobId ?? null};
		} catch (error) {
			if (error instanceof VoiceOpsTablesMissingError) return {adminState, drainJobId: null};
			throw error;
		}
	}

	async sweepHeld(): Promise<void> {
		const now = this.deps.now();
		const entries = await this.deps.kvClient.hgetall(VOICE_OPS_HELD_JOBS_KEY);
		for (const [jobId, raw] of Object.entries(entries)) {
			const entry = parseHeldJobEntry(raw);
			if (entry !== null && now - entry.at < VOICE_OPS_ACTION_LEASE_SECONDS * 1000) continue;
			const job = await this.deps.store.get(jobId);
			if (job !== null && job.state === 'planned' && entry !== null) {
				const node = this.deps.node(entry.serverId);
				const active = node !== null && (await this.deps.states.read(node)).adminState === 'active';
				if (active) {
					await this.deps.kvClient.sadd(VOICE_OPS_ACTIVE_JOBS_KEY, jobId);
				} else {
					await this.cancel(jobId, false);
					Logger.warn({jobId, serverId: entry.serverId}, 'fluxer_voice held undrain job cancelled');
				}
			} else if (job !== null && ACTIVE_STATES.has(job.state)) {
				await this.deps.kvClient.sadd(VOICE_OPS_ACTIVE_JOBS_KEY, jobId);
			}
			await this.deps.kvClient.hdel(VOICE_OPS_HELD_JOBS_KEY, jobId);
		}
	}

	async patchNode(
		serverId: string,
		request: VoiceOpsNodePatchRequest,
		context: Pick<VoiceOpsRequestContext, 'actor' | 'reason'>,
	): Promise<{before: VoiceOpsOperatorState; after: VoiceOpsOperatorState}> {
		const node = this.requireNode(serverId);
		return this.deps.states.change(node, {
			...(request.state !== undefined && {adminState: request.state}),
			...(request.migrate_mode !== undefined && {migrateMode: request.migrate_mode}),
			...(request.labels !== undefined && {labels: request.labels}),
			reason: context.reason,
			by: actorLabel(context.actor),
		});
	}

	async pause(jobId: string): Promise<VoiceOpsJob> {
		return this.transition(jobId, (job) =>
			job.state === 'running' || job.state === 'planned' ? {...job, state: 'paused'} : null,
		);
	}

	async resume(jobId: string): Promise<VoiceOpsJob> {
		return this.transition(jobId, (job) => (job.state === 'paused' ? {...job, state: 'running', breaker: null} : null));
	}

	async cancel(jobId: string, finishInFlight: boolean): Promise<VoiceOpsJob> {
		const cancelled = await this.transition(jobId, (job) =>
			ACTIVE_STATES.has(job.state) && job.state !== 'cancelling'
				? {...job, state: 'cancelling', spec: {...job.spec, options: {...job.spec.options, finishInFlight}}}
				: null,
		);
		await this.follow.clear(cancelled);
		return cancelled;
	}

	async revert(
		jobId: string,
		context: VoiceOpsRequestContext,
		request: VoiceOpsRevertOptions = {},
	): Promise<VoiceOpsJobResult> {
		const dryRun = request.dryRun === true;
		const onlyBackTo = request.onlyBackTo ?? null;
		if (!dryRun) {
			const found = await this.existing(request.actionId);
			if (found !== null)
				return {job: found, plan: emptyPlan([], found.spec.options.pace), dryRun: false, existing: true};
		}
		const original = await this.deps.store.get(jobId);
		if (original === null) throw new VoiceOpsConflictError('job_state', 'The job does not exist');
		if (ACTIVE_STATES.has(original.state)) {
			throw new VoiceOpsConflictError('job_state', 'Only a finished job can be reverted');
		}
		if (!dryRun) await this.follow.clear(original);
		const planned = await this.revertPlanned(jobId, onlyBackTo);
		const options: VoiceOpsOptions = {
			legacy: original.spec.options.legacy,
			...(dryRun && {dry_run: true}),
			...(request.actionId !== undefined && {action_id: request.actionId}),
		};
		const input: JobInput = {
			kind: 'move',
			origin: 'revert',
			granularity: original.spec.granularity,
			selector: {rooms: planned.length > 0 ? planned.map((room) => room.room) : [original.jobId]},
			target: null,
			scope: null,
			band: null,
			maxMoves: null,
			options,
			drain: null,
			revertOf: jobId,
			deadlineAt: null,
			...(request.heldFor !== undefined && {heldFor: request.heldFor}),
		};
		const plan = emptyPlan(planned, await this.pace(options));
		return this.persist(input, context, plan, null);
	}

	private async revertPlanned(jobId: string, onlyBackTo: string | null): Promise<Array<VoiceOpsPlannedRoom>> {
		const done = (await this.deps.store.rooms(jobId)).filter(
			(room) => room.step === 'done' && (onlyBackTo === null || room.source === onlyBackTo),
		);
		if (done.every((room) => room.target === null)) return [];
		const current = new Map((await this.deps.fleet.read()).rooms.map((room) => [room.room, room]));
		const planned: Array<VoiceOpsPlannedRoom> = [];
		for (const room of done) {
			const {target, targetRegion} = room;
			if (target === null || targetRegion === null) continue;
			const placed = current.get(room.room);
			const whole = room.participants === null;
			if (placed === undefined || (whole && placed.home !== target) || !placed.nodes.includes(target)) continue;
			const back = room.moved
				.filter((entry) => entry.to === target)
				.map((entry) => entry.conn)
				.filter((conn) => placed.participants.some((entry) => entry.conn === conn && entry.owner === target));
			if (!whole && back.length === 0) continue;
			planned.push({
				room: room.room,
				guildId: guildOf(room.room),
				dm: isDm(room.room),
				source: target,
				sourceRegion: targetRegion,
				kind: whole ? 'move' : 'span',
				targets: [{serverId: room.source, regionId: room.sourceRegion, score: 0}],
				participants: whole ? null : back,
				handHome: whole,
				seamless: 0,
				legacy: 0,
				egressBps: room.detail.load.egressBps,
				ingressBps: room.detail.load.ingressBps,
				crossRegion: room.sourceRegion !== targetRegion,
				addedDelayMs: 0,
			});
		}
		return planned;
	}

	async evacuate(
		server: VoiceQosNodeRef,
		stopGraceMs: number,
		bootId: string | null,
	): Promise<VoiceOpsJobResult | null> {
		try {
			const result = await this.drain(
				server.serverId,
				{
					mode: 'move',
					deadline_s: voiceOpsEvacuationDeadlineS(stopGraceMs),
					on_deadline: 'rejoin',
					action_id: evacuationActionId(server, bootId),
				},
				{
					actor: {kind: 'system', cause: `node_signal:${server.serverId}:${bootId ?? 'unknown'}`},
					reason: 'The server is stopping and requested a move of its calls',
					includeDm: true,
				},
			);
			voiceOpsEvacuationsTotal.inc(`outcome="${result.existing ? 'existing' : 'started'}"`);
			return result;
		} catch (error) {
			const outcome = evacuationRefusal(error);
			if (outcome !== null) {
				voiceOpsEvacuationsTotal.inc(`outcome="${outcome}"`);
				Logger.warn(
					{serverId: server.serverId, outcome, error: (error as Error).message},
					'fluxer_voice evacuation not started',
				);
				return null;
			}
			voiceOpsEvacuationsTotal.inc('outcome="error"');
			throw error;
		}
	}

	async returnAfterEvacuation(node: VoiceQosNodeRef, bootId: string): Promise<boolean> {
		const state = await this.deps.states.read(node);
		if (state.adminState !== 'draining' && state.adminState !== 'drained') return false;
		const signal = `node_signal:${node.serverId}:`;
		const by = state.by ?? '';
		if (!by.startsWith(`system:${signal}`) || by === `system:${signal}${bootId}`) return false;
		const evacuations = (await this.deps.store.drainsOf(node.serverId, DRAIN_HISTORY_LIMIT)).filter(
			(job) =>
				ACTIVE_STATES.has(job.state) &&
				job.origin === 'node_signal' &&
				job.actorCause?.startsWith(signal) === true &&
				job.actorCause !== `${signal}${bootId}`,
		);
		for (const job of evacuations) {
			if (job.state !== 'cancelling') await this.cancel(job.jobId, false);
		}
		await this.deps.states.change(node, {
			adminState: 'active',
			reason: 'The server restarted after it requested a move of its calls',
			by: `system:node_boot:${node.serverId}:${bootId}`,
		});
		return true;
	}

	async regionChange(input: {room: string; regionId: string | null; cause: string}): Promise<VoiceOpsRegionOutcome> {
		const intent = await recordVoiceOpsRegionIntent(this.deps.kvClient, input.room, {
			regionId: input.regionId,
			cause: input.cause,
		});
		return this.applyRegionIntent(input.room, intent);
	}

	async applyRegionIntent(room: string, intent: VoiceOpsRegionIntent): Promise<VoiceOpsRegionOutcome> {
		const outcome = await this.settleRegionIntent(room, intent);
		if (outcome === 'queued') await markVoiceOpsRegionQueued(this.deps.kvClient, room, intent);
		return outcome;
	}

	private async settleRegionIntent(room: string, intent: VoiceOpsRegionIntent): Promise<VoiceOpsRegionOutcome> {
		const home = await this.deps.home(room);
		if (home === null) return 'fallback';
		if (intent.regionId === null || home.regionId === intent.regionId) {
			return (await this.deps.locks.holder(room)) === null ? 'in_place' : 'queued';
		}
		const config = await this.deps.config.read(true);
		if (!config.movesEnabled || !(await this.deps.builds.readiness()).ready) return 'fallback';
		const jobId = await this.deps.newJobId();
		const holder = {job_id: jobId, origin: 'region_change', drain: false};
		const fenced = await this.deps.locks.acquire(room, holder);
		if (!fenced.acquired) return 'queued';
		let started = false;
		try {
			if (!(await isLatestVoiceOpsRegionIntent(this.deps.kvClient, room, intent))) return 'superseded';
			const current = await this.deps.home(room);
			if (current === null) return 'fallback';
			if (current.regionId === intent.regionId) return 'in_place';
			const result = await this.submit(
				{
					kind: 'move',
					origin: 'region_change',
					granularity: 'room',
					selector: {rooms: [room]},
					target: {region: intent.regionId},
					scope: null,
					band: null,
					maxMoves: null,
					options: {legacy: 'rejoin'},
					drain: null,
					revertOf: null,
					deadlineAt: null,
				},
				{
					actor: {kind: 'system', cause: intent.cause},
					reason: 'The voice region of the channel changed',
					includeDm: true,
				},
				jobId,
				{rooms: new Set([room]), holder},
			);
			if (result.job === null || result.plan.rooms.length === 0) return 'fallback';
			started = true;
			return 'moving';
		} catch (error) {
			if (error instanceof VoiceOpsConflictError || error instanceof VoiceOpsTablesMissingError) return 'fallback';
			throw error;
		} finally {
			if (!started) await this.deps.locks.release(room, holder);
		}
	}

	async gather(room: string, cause: string, from: VoiceRoomMoveLockHolder | null = null): Promise<VoiceOpsJob | null> {
		const key = voiceOpsGatherKey(room);
		const previous = await this.deps.kvClient.get(key);
		if (previous !== null) {
			const running = await this.deps.store.get(previous);
			if (running !== null && ACTIVE_STATES.has(running.state)) return running;
		}
		const jobId = await this.deps.newJobId();
		const marked =
			previous === null
				? await this.deps.kvClient.setnx(key, jobId, VOICE_OPS_GATHER_MARK_TTL_SECONDS)
				: await this.deps.kvClient.compareAndSwap(key, previous, jobId, VOICE_OPS_GATHER_MARK_TTL_SECONDS);
		if (!marked) return null;
		const holder: VoiceRoomMoveLockHolder = {job_id: jobId, origin: 'span_expiry', drain: false};
		const fenced =
			from === null
				? (await this.deps.locks.acquire(room, holder)).acquired
				: await this.deps.locks.handover(room, from, holder);
		if (!fenced) {
			await this.deps.kvClient.releaseLock(key, jobId);
			return null;
		}
		const input: JobInput = {
			kind: 'collapse',
			origin: 'span_expiry',
			granularity: 'room',
			selector: {rooms: [room]},
			target: {auto: true},
			scope: null,
			band: null,
			maxMoves: null,
			options: {legacy: 'rejoin'},
			drain: null,
			revertOf: null,
			deadlineAt: null,
		};
		const owned = {rooms: new Set([room]), holder};
		try {
			const {plan, resolution} = await this.plan(input, jobId, true, owned.rooms);
			if (plan.rooms.length > 0) {
				const result = await this.persist(
					input,
					{actor: {kind: 'system', cause}, reason: 'The call is being gathered onto one voice server', includeDm: true},
					plan,
					jobId,
					false,
					resolution,
					owned,
				);
				if (result.job !== null) return result.job;
			}
		} catch (error) {
			await this.deps.locks.release(room, holder);
			await this.deps.kvClient.releaseLock(key, jobId);
			if (error instanceof VoiceOpsConflictError || error instanceof VoiceOpsTablesMissingError) {
				Logger.warn({room, cause, error: error.message}, 'fluxer_voice span gather not started');
				return null;
			}
			throw error;
		}
		await this.deps.locks.release(room, holder);
		await this.deps.kvClient.releaseLock(key, jobId);
		return null;
	}

	async spill(
		room: string,
		home: VoiceQosNodeRef,
		satellite: VoiceQosNodeRef,
		cause: string,
	): Promise<VoiceOpsJob | null> {
		const jobId = await this.deps.newJobId();
		const holder: VoiceRoomMoveLockHolder = {job_id: jobId, origin: 'overflow', drain: false};
		if (!(await this.deps.locks.acquire(room, holder)).acquired) return null;
		const input: JobInput = {
			kind: 'move',
			origin: 'overflow',
			granularity: 'participants',
			selector: {rooms: [room]},
			target: {nodes: [satellite.serverId]},
			scope: null,
			band: null,
			maxMoves: null,
			options: {legacy: 'wait'},
			drain: null,
			revertOf: null,
			deadlineAt: null,
		};
		const config = await this.deps.config.read(true);
		const plan = emptyPlan(
			[
				{
					room,
					guildId: guildOf(room),
					dm: isDm(room),
					source: home.serverId,
					sourceRegion: home.regionId,
					kind: 'span',
					targets: [{serverId: satellite.serverId, regionId: satellite.regionId, score: 0}],
					participants: [],
					handHome: false,
					seamless: 0,
					legacy: 0,
					egressBps: 0,
					ingressBps: 0,
					crossRegion: satellite.regionId !== home.regionId,
					addedDelayMs: 0,
				},
			],
			clampVoiceOpsPace(config.paceLimits, undefined),
		);
		try {
			const result = await this.persist(
				input,
				{actor: {kind: 'system', cause}, reason: 'The call is growing onto another voice server', includeDm: true},
				plan,
				jobId,
				false,
				null,
				{rooms: new Set([room]), holder},
			);
			if (result.job !== null && result.job.jobId === jobId) return result.job;
		} catch (error) {
			await this.deps.locks.release(room, holder);
			if (error instanceof VoiceOpsConflictError || error instanceof VoiceOpsTablesMissingError) {
				Logger.warn({room, cause, error: error.message}, 'fluxer_voice span spill not started');
				return null;
			}
			throw error;
		}
		await this.deps.locks.release(room, holder);
		return null;
	}

	async canaryFill(
		canary: VoiceOpsCanary,
		actionId: string,
		context: VoiceOpsRequestContext,
	): Promise<VoiceOpsJobResult | null> {
		const regions = [
			...new Set(
				canary.nodes.map((serverId) => this.deps.node(serverId)?.regionId).filter((id): id is string => id != null),
			),
		];
		if (!canary.fill_rooms || canary.weight_percent === 0 || regions.length === 0) return null;
		return this.submit(
			{
				kind: 'move',
				origin: 'operator',
				granularity: 'room',
				selector: {
					regions,
					client_mix: 'seamless_only',
					fraction: canary.weight_percent,
					exclude: {nodes: canary.nodes},
				},
				target: {nodes: canary.nodes},
				scope: null,
				band: null,
				maxMoves: null,
				options: {legacy: 'skip_room', action_id: actionId},
				drain: null,
				revertOf: null,
				deadlineAt: null,
				canary: true,
			},
			context,
		);
	}

	async autobalance(
		policy: VoiceOpsAutobalance,
		cause: string,
		actionId: string,
		dryRun = false,
	): Promise<VoiceOpsJobResult> {
		return this.submit(
			{
				kind: 'rebalance',
				origin: 'autobalance',
				granularity: 'room',
				selector: null,
				target: {auto: true, allow_cross_region: false},
				scope: policy.scope ?? null,
				band: policy.band ?? null,
				maxMoves: policy.max_moves ?? null,
				options: {action_id: actionId, ...(dryRun && {dry_run: true})},
				drain: null,
				revertOf: null,
				deadlineAt: null,
			},
			{
				actor: {kind: 'system', cause},
				reason: 'The automatic balance policy evened out the voice servers',
				includeDm: true,
			},
		);
	}

	private requireNode(serverId: string): VoiceQosNodeRef {
		const node = this.deps.node(serverId);
		if (node === null) throw new VoiceOpsConflictError('unknown_node', 'The voice server does not exist');
		return node;
	}

	private async transition(jobId: string, update: (job: VoiceOpsJob) => VoiceOpsJob | null): Promise<VoiceOpsJob> {
		for (let attempt = 0; attempt < 5; attempt += 1) {
			const job = await this.deps.store.get(jobId);
			if (job === null) throw new VoiceOpsConflictError('job_state', 'The job does not exist');
			const next = update(job);
			if (next === null) throw new VoiceOpsConflictError('job_state', `The job is ${job.state}`);
			const written = {...next, updatedAt: this.deps.now(), version: job.version + 1};
			if (await this.deps.store.update(written)) {
				if (ACTIVE_STATES.has(written.state)) await this.deps.kvClient.sadd(VOICE_OPS_ACTIVE_JOBS_KEY, jobId);
				return written;
			}
		}
		throw new VoiceOpsConflictError('job_state', 'The job changed while it was being updated');
	}

	private async pace(options: VoiceOpsOptions) {
		const config = await this.deps.config.read();
		return clampVoiceOpsPace(config.paceLimits, options.pace);
	}

	private async existing(actionId: string | undefined): Promise<VoiceOpsJob | null> {
		if (actionId === undefined) return null;
		const reserved = await this.deps.kvClient.get(voiceOpsActionKey(actionId));
		if (reserved !== null) {
			const job = await this.deps.store.get(reserved);
			if (job !== null) return job;
		}
		return this.deps.store.byAction(actionId);
	}

	private async reserveAction(actionId: string, jobId: string): Promise<VoiceOpsJob | null> {
		const key = voiceOpsActionKey(actionId);
		if (await this.deps.kvClient.setnx(key, jobId, VOICE_OPS_ACTION_LEASE_SECONDS)) return null;
		for (let attempt = 0; attempt < ACTION_WAIT_ATTEMPTS; attempt += 1) {
			const holder = await this.deps.kvClient.get(key);
			if (holder === null) {
				if (await this.deps.kvClient.setnx(key, jobId, VOICE_OPS_ACTION_LEASE_SECONDS)) return null;
				continue;
			}
			const job = await this.deps.store.get(holder);
			if (job !== null) return job;
			await sleep(ACTION_WAIT_MS);
		}
		throw new VoiceOpsConflictError('migration_conflict', 'The same action is still being created');
	}

	private async submit(
		input: JobInput,
		context: VoiceOpsRequestContext,
		presetJobId: string | null = null,
		owned: OwnedLocks | null = null,
	): Promise<VoiceOpsJobResult> {
		const dryRun = input.options.dry_run === true;
		if (!dryRun) {
			const found = await this.existing(input.options.action_id);
			if (found !== null)
				return {job: found, plan: emptyPlan([], found.spec.options.pace), dryRun: false, existing: true};
		}
		const jobId = presetJobId ?? (await this.deps.newJobId());
		const {plan, resolution} = await this.plan(input, jobId, context.includeDm, owned?.rooms ?? new Set());
		return this.persist(input, context, plan, jobId, dryRun, resolution, owned);
	}

	async replanDrain(job: VoiceOpsJob): Promise<Array<VoiceOpsPlannedRoom>> {
		const drain = job.spec.drain;
		if (job.kind !== 'drain' || drain === null || drain.mode !== 'move') return [];
		const {plan} = await this.plan(
			{
				kind: 'drain',
				origin: job.origin,
				granularity: 'room',
				selector: {nodes: [drain.serverId]},
				target: job.spec.target,
				scope: null,
				band: null,
				maxMoves: null,
				options: {legacy: job.spec.options.legacy, pace: job.spec.options.pace},
				drain,
				revertOf: null,
				deadlineAt: job.deadlineAt,
				canary: job.spec.canary,
			},
			job.jobId,
			job.spec.options.includeDm,
			new Set(),
		);
		return plan.rooms;
	}

	private async plan(
		input: JobInput,
		jobId: string,
		includeDm: boolean,
		ownLocks: ReadonlySet<string>,
	): Promise<{plan: VoiceOpsPlan; resolution: VoiceOpsResolution | null}> {
		const config = await this.deps.config.read(true);
		const moves = input.drain === null || input.drain.mode === 'move';
		await this.deps.pins.refresh();
		const fleet = moves ? await this.deps.fleet.read() : null;
		const pace = clampVoiceOpsPace(config.paceLimits, input.options.pace);
		const spec: VoiceOpsPlanSpec = {
			kind: input.kind,
			jobId,
			granularity: input.granularity,
			target: input.target,
			scope: input.scope,
			band: voiceOpsBand(input.band ?? undefined),
			maxMoves: voiceOpsMaxMoves(input.maxMoves ?? undefined),
			legacy: input.options.legacy ?? defaultLegacy(input.kind),
			deadlineMs: input.deadlineAt === null ? null : input.deadlineAt - this.deps.now(),
			drainSource: input.drain?.serverId ?? null,
			allowLowerBounds: input.options.allow_lower_bounds === true,
			allowModeChange: input.options.allow_mode_change === true,
			canaryJob: input.canary === true,
			weights: config.weights,
			pace,
			pinsFor: (room) => this.deps.pins.match({guildId: room.guildId, channelId: room.channelId}),
			stageRooms: new Set(),
		};
		if (fleet === null) return {plan: emptyPlan([], pace), resolution: null};
		const rooms = fleet.rooms.map((room) => (ownLocks.has(room.room) ? {...room, locked: false} : room));
		const nodes =
			input.activates === undefined
				? fleet.nodes
				: fleet.nodes.map((node) =>
						node.serverId === input.activates ? {...node, adminState: 'active' as const} : node,
					);
		const resolution =
			input.selector === null
				? null
				: resolveVoiceOpsSelector({
						selector: input.selector,
						granularity: input.granularity,
						rooms,
						nodes: nodes.map((node) => ({
							serverId: node.serverId,
							regionId: node.regionId,
							labels: node.labels,
						})),
						access: {includeDm, nodeDrain: input.kind === 'drain'},
						jobId,
					});
		const stageRooms = await this.stageRooms(input, resolution);
		return {plan: planVoiceOps({...spec, stageRooms}, {...fleet, nodes, rooms}, resolution), resolution};
	}

	private async stageRooms(input: JobInput, resolution: VoiceOpsResolution | null): Promise<ReadonlySet<string>> {
		if (resolution === null) return new Set();
		const {drain} = input;
		const sources = (entry: VoiceOpsResolution['rooms'][number]): Array<string> => {
			if (drain !== null) return drain.mode === 'move' ? [drain.serverId] : [];
			if (entry.participants === null) return [];
			return [...new Set([entry.room.home, ...entry.participants.map((participant) => participant.owner)])];
		};
		const held = await Promise.all(
			resolution.rooms.map(async (entry) => {
				for (const serverId of sources(entry)) {
					if (await this.deps.stageHolds(entry.room.room, serverId)) return entry.room.room;
				}
				return null;
			}),
		);
		return new Set(held.filter((room): room is string => room !== null));
	}

	private async persist(
		input: JobInput,
		context: VoiceOpsRequestContext,
		plan: VoiceOpsPlan,
		presetJobId: string | null,
		dryRun = input.options.dry_run === true,
		resolution: VoiceOpsResolution | null = null,
		owned: OwnedLocks | null = null,
	): Promise<VoiceOpsJobResult> {
		if (dryRun) return {job: null, plan, dryRun: true, existing: false};
		const found = await this.existing(input.options.action_id);
		if (found !== null) return {job: found, plan, dryRun: false, existing: true};
		const config = await this.deps.config.read(true);
		const movesNeeded = plan.rooms.length > 0 || (input.drain !== null && input.drain.mode === 'move');
		if (movesNeeded && !config.movesEnabled) {
			throw new VoiceOpsConflictError('moves_disabled', 'Moving calls is turned off');
		}
		if (movesNeeded && !(await this.deps.builds.readiness()).ready) {
			throw new VoiceOpsConflictError('api_not_ready', 'Every API server must run a build that can move calls');
		}
		const lockedSkips = plan.skipped.filter((skip) => skip.reason === 'locked').length;
		if (
			input.kind !== 'drain' &&
			plan.rooms.length === 0 &&
			lockedSkips > 0 &&
			lockedSkips === (resolution?.rooms.length ?? 0)
		) {
			throw new VoiceOpsConflictError('migration_conflict', 'Every selected call is already being moved');
		}
		const jobId = presetJobId ?? (await this.deps.newJobId());
		const actionId = input.options.action_id;
		if (actionId !== undefined) {
			const racing = await this.reserveAction(actionId, jobId);
			if (racing !== null) return {job: racing, plan, dryRun: false, existing: true};
		}
		const now = this.deps.now();
		const skippedRooms = selectedSkips(
			input,
			plan,
			resolution,
			(serverId) => this.deps.node(serverId)?.regionId ?? null,
		).map((skipped) => voiceOpsSkippedJobRoom(jobId, skipped, now));
		const pace = plan.pace;
		const options: VoiceOpsJobOptions = {
			legacy: input.options.legacy ?? defaultLegacy(input.kind),
			deadlineS: input.options.deadline_s ?? null,
			onDeadline: input.options.on_deadline ?? 'rejoin',
			pace,
			follow: input.options.follow === true,
			allowLowerBounds: input.options.allow_lower_bounds === true,
			allowModeChange: input.options.allow_mode_change === true,
			spanTtlS: input.options.span_ttl_s ?? VOICE_OPS_SPAN_TTL_DEFAULT_S,
			includeDm: context.includeDm,
			finishInFlight: true,
		};
		const deadlineAt = input.deadlineAt ?? (options.deadlineS === null ? null : now + options.deadlineS * 1000);
		const job: VoiceOpsJob = {
			jobId,
			kind: input.kind,
			state: 'planned',
			origin: input.origin,
			...actorFields(context.actor),
			reason: context.reason,
			actionId: input.options.action_id ?? null,
			spec: {
				kind: input.kind,
				granularity: input.granularity,
				selector: input.selector,
				target: input.target,
				scope: input.scope,
				band: input.band,
				maxMoves: input.maxMoves,
				options,
				drain: input.drain,
				canary: input.canary === true,
				revertOf: input.revertOf,
			},
			counters: {
				...emptyVoiceOpsCounters(),
				rooms_total: plan.rooms.length + skippedRooms.length,
				rooms_skipped: skippedRooms.length,
			},
			breaker: null,
			fence: 0,
			deadlineAt,
			createdAt: now,
			updatedAt: now,
			finishedAt: null,
			version: 1,
		};
		const rooms = [
			...plan.rooms.map((room) => {
				const row = voiceOpsJobRoom(jobId, room, now);
				return owned?.rooms.has(room.room) === true
					? {...row, lockedBy: serializeVoiceRoomMoveLockHolder(owned.holder)}
					: row;
			}),
			...skippedRooms,
		];
		const heldFor = input.heldFor;
		if (heldFor !== undefined) {
			await this.deps.kvClient.hset(VOICE_OPS_HELD_JOBS_KEY, jobId, JSON.stringify({serverId: heldFor, at: now}));
		}
		try {
			await this.deps.store.create(job, rooms, now);
		} catch (error) {
			if (heldFor !== undefined) await this.deps.kvClient.hdel(VOICE_OPS_HELD_JOBS_KEY, jobId);
			if (actionId !== undefined) await this.deps.kvClient.releaseLock(voiceOpsActionKey(actionId), jobId);
			if (error instanceof VoiceOpsActionTakenError) {
				const taken = await this.deps.store.get(error.jobId);
				if (taken !== null) return {job: taken, plan, dryRun: false, existing: true};
				throw new VoiceOpsConflictError('migration_conflict', 'The same action is still being created');
			}
			throw error;
		}
		if (heldFor === undefined) await this.deps.kvClient.sadd(VOICE_OPS_ACTIVE_JOBS_KEY, jobId);
		await this.follow.start(job, plan.rooms);
		return {job, plan, dryRun: false, existing: false};
	}
}

function actorLabel(actor: VoiceOpsActor): string {
	return actor.kind === 'user' ? actor.userId : `system:${actor.cause}`;
}

function evacuationActionId(server: VoiceQosNodeRef, bootId: string | null): string {
	const raw = `evacuate_${server.serverId}_${bootId ?? 'boot'}`.replace(/[^A-Za-z0-9_-]/g, '_');
	return raw.slice(0, 64);
}

function guildOf(room: string): string | null {
	const context = parseRoomName(room);
	return context === null || isDMRoom(context) ? null : context.guildId.toString();
}

function isDm(room: string): boolean {
	const context = parseRoomName(room);
	return context !== null && isDMRoom(context);
}

function emptyPlan(rooms: Array<VoiceOpsPlannedRoom>, pace: VoiceOpsPlan['pace']): VoiceOpsPlan {
	return {
		rooms,
		skipped: [],
		warnings: [],
		perTarget: {},
		clients: {seamless: 0, legacy: 0},
		classMix: {},
		linkBps: 0,
		expectedSeconds: 0,
		pace,
	};
}
