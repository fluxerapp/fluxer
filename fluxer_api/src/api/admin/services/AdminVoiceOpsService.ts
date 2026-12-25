// SPDX-License-Identifier: AGPL-3.0-or-later

import type {AdminAuditService} from '@app/api/admin/services/AdminAuditService';
import {createChannelID, createGuildID, type UserID} from '@app/api/BrandedTypes';
import {isDMRoom, parseRoomName, voiceRoomName} from '@app/api/infrastructure/VoiceRoomContext';
import type {VoiceOpsAdminBackend, VoiceOpsAdminNode} from '@app/api/voice/ops/VoiceOpsAdminBackend';
import {
	VOICE_OPS_PACE_LIMITS_KEY,
	VOICE_OPS_WEIGHTS_KEY,
	voiceOpsPaceLimitsFrom,
	voiceOpsWeightsFrom,
} from '@app/api/voice/ops/VoiceOpsConfig';
import {VOICE_OPS_ACTIVE_JOBS_KEY} from '@app/api/voice/ops/VoiceOpsExecutor';
import type {VoiceOpsFleetSnapshot} from '@app/api/voice/ops/VoiceOpsFleetReader';
import {VoiceOpsFollow, voiceOpsCallFollowSubjects} from '@app/api/voice/ops/VoiceOpsFollow';
import {
	isMissingVoiceOpsTable,
	VoiceOpsActionTakenError,
	type VoiceOpsJob,
	VoiceOpsTablesMissingError,
} from '@app/api/voice/ops/VoiceOpsJobModel';
import type {VoiceOpsCallResult} from '@app/api/voice/ops/VoiceOpsNodeClient';
import {VoiceOpsStateTransitionError} from '@app/api/voice/ops/VoiceOpsNodeStates';
import type {VoiceOpsPin, VoiceOpsPinMatch} from '@app/api/voice/ops/VoiceOpsPins';
import type {VoiceOpsPlan, VoiceOpsPlannedRoom, VoiceOpsPlanWarning} from '@app/api/voice/ops/VoiceOpsPlanner';
import {
	abortVoiceOpsCanary,
	promoteVoiceOpsCanary,
	readVoiceOpsPolicyMeta,
	setVoiceOpsAutobalance,
	setVoiceOpsCanary,
	steerVoiceOpsCanary,
	VOICE_OPS_AUTOBALANCE_META_KEY,
	VOICE_OPS_CANARY_META_KEY,
	type VoiceOpsCanaryAbort,
	type VoiceOpsPolicyMeta,
} from '@app/api/voice/ops/VoiceOpsPolicies';
import {
	rankVoiceNodes,
	rankVoiceNodesForNewRoomSteered,
	type VoiceOpsNodeScore,
	type VoiceOpsNodeView,
	type VoiceOpsRoomLoad,
	voiceOpsPermille,
	voiceOpsUtilisationAfter,
} from '@app/api/voice/ops/VoiceOpsScoring';
import type {VoiceOpsFleetRoom} from '@app/api/voice/ops/VoiceOpsSelector';
import {
	VoiceOpsConflictError,
	type VoiceOpsJobResult,
	type VoiceOpsRequestContext,
	voiceOpsDrainTarget,
} from '@app/api/voice/ops/VoiceOpsService';
import {parseVoiceRoomTopology, voiceRoomTopologyKey} from '@app/api/voice/ops/VoiceRoomTopologyStore';
import {
	VOICE_OPS_PACE_KEYS,
	VOICE_OPS_TERMINAL_JOB_STATES,
	VOICE_OPS_WEIGHT_KEYS,
	type VoiceOpsPace,
	type VoiceOpsWeights,
} from '@fluxer/constants/src/VoiceOpsConstants';
import {UnknownVoiceOpsJobError} from '@fluxer/errors/src/domains/voice/UnknownVoiceOpsJobError';
import {UnknownVoiceOpsPinError} from '@fluxer/errors/src/domains/voice/UnknownVoiceOpsPinError';
import {UnknownVoiceServerError} from '@fluxer/errors/src/domains/voice/UnknownVoiceServerError';
import {VoiceMigrationApiNotReadyError} from '@fluxer/errors/src/domains/voice/VoiceMigrationApiNotReadyError';
import {VoiceMigrationConflictError} from '@fluxer/errors/src/domains/voice/VoiceMigrationConflictError';
import {VoiceMovesDisabledError} from '@fluxer/errors/src/domains/voice/VoiceMovesDisabledError';
import {VoiceOpsCanaryNotRunningError} from '@fluxer/errors/src/domains/voice/VoiceOpsCanaryNotRunningError';
import {VoiceOpsJobStateConflictError} from '@fluxer/errors/src/domains/voice/VoiceOpsJobStateConflictError';
import {VoiceOpsPinVersionConflictError} from '@fluxer/errors/src/domains/voice/VoiceOpsPinVersionConflictError';
import {VoiceOpsStateTransitionInvalidError} from '@fluxer/errors/src/domains/voice/VoiceOpsStateTransitionInvalidError';
import {VoiceOpsStorageMissingError} from '@fluxer/errors/src/domains/voice/VoiceOpsStorageMissingError';
import {FluxerError} from '@fluxer/errors/src/FluxerError';
import type {
	AdminVoiceOpsAutobalanceRequest,
	AdminVoiceOpsAutobalanceResponse,
	AdminVoiceOpsCanaryRequest,
	AdminVoiceOpsCanaryResponse,
	AdminVoiceOpsDrainRequest,
	AdminVoiceOpsDrainResponse,
	AdminVoiceOpsEvacuateResponse,
	AdminVoiceOpsExplainQuery,
	AdminVoiceOpsExplainResponse,
	AdminVoiceOpsJob,
	AdminVoiceOpsJobCreateRequest,
	AdminVoiceOpsJobResponse,
	AdminVoiceOpsJobResult,
	AdminVoiceOpsJobRoomsResponse,
	AdminVoiceOpsListJobsQuery,
	AdminVoiceOpsListJobsResponse,
	AdminVoiceOpsListNodesResponse,
	AdminVoiceOpsListPinsResponse,
	AdminVoiceOpsMovesRequest,
	AdminVoiceOpsMovesResponse,
	AdminVoiceOpsNode,
	AdminVoiceOpsNodePatchRequest,
	AdminVoiceOpsNodeResponse,
	AdminVoiceOpsPaceLimitsRequest,
	AdminVoiceOpsPaceLimitsResponse,
	AdminVoiceOpsPin,
	AdminVoiceOpsPinCreateRequest,
	AdminVoiceOpsPinResponse,
	AdminVoiceOpsPinUpdateRequest,
	AdminVoiceOpsPlan,
	AdminVoiceOpsPlanWarning,
	AdminVoiceOpsRevertRequest,
	AdminVoiceOpsTopologyResponse,
	AdminVoiceOpsUndrainRequest,
	AdminVoiceOpsWeightsRequest,
	AdminVoiceOpsWeightsResponse,
} from '@fluxer/schema/src/domains/voice/VoiceOpsAdminSchemas';
import type {VoiceOpsCanary, VoiceOpsSelector, VoiceOpsTarget} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';

export interface VoiceOpsAdminActor {
	adminUserId: UserID;
	auditLogReason: string | null;
	canListDm: boolean;
}

interface VoiceOpsAdminChannelLookup {
	guildOfChannel(channelId: bigint): Promise<{exists: boolean; guildId: string | null}>;
}

export interface VoiceOpsExplainSubject {
	guildId: string | null;
	channelId: string | null;
	dm: boolean;
}

export interface AdminVoiceOpsServiceDeps {
	backend: () => Promise<VoiceOpsAdminBackend>;
	channels: VoiceOpsAdminChannelLookup;
	auditService: Pick<AdminAuditService, 'createAuditLog'>;
	snowflake: {generate(): Promise<bigint>};
	now?: () => number;
}

const LIST_JOBS_SCAN_PAGES = 8;
const LIST_JOBS_PAGE_ROWS = 50;

type Metadata = Record<string, string | number | boolean | null | undefined>;

const ACTIVE_STATES = new Set(['planned', 'running', 'paused', 'cancelling']);
const TERMINAL_STATES = new Set<string>(VOICE_OPS_TERMINAL_JOB_STATES);

function iso(ms: number | null): string | null {
	return ms === null ? null : new Date(ms).toISOString();
}

function isoOf(ms: number): string {
	return new Date(ms).toISOString();
}

function newCallRoom(location: VoiceOpsExplainSubject): string | null {
	if (location.channelId === null) return null;
	const channelId = createChannelID(BigInt(location.channelId));
	return voiceRoomName(location.guildId === null ? undefined : createGuildID(BigInt(location.guildId)), channelId);
}

function roomLocation(room: string): {guildId: string | null; channelId: string | null; dm: boolean} {
	const context = parseRoomName(room);
	if (context === null) return {guildId: null, channelId: null, dm: false};
	if (isDMRoom(context)) return {guildId: null, channelId: context.channelId.toString(), dm: true};
	return {guildId: context.guildId.toString(), channelId: context.channelId.toString(), dm: false};
}

export function isVoiceOpsDmRoom(room: string): boolean {
	return roomLocation(room).dm;
}

function people(count: number): string {
	return count === 1 ? '1 person' : `${count} people`;
}

function dmCalls(count: number): string {
	return count === 1 ? '1 direct message call' : `${count} direct message calls`;
}

function voiceOpsWarningMessage(warning: VoiceOpsPlanWarning, canListDm: boolean): string {
	switch (warning.code) {
		case 'legacy_participants':
			return `${people(warning.count)} will reconnect because their app is out of date${
				warning.media_stops ? ', and their camera or screen share will stop' : ''
			}`;
		case 'observe_target':
			return `${warning.target} only observes voice quality, so the limits in ${warning.room} won't be enforced there`;
		case 'persistent_span':
			return `${warning.room} will keep running on more than one voice server`;
		case 'dm_calls':
			if (canListDm) return `${dmCalls(warning.count)} ${warning.count === 1 ? 'is' : 'are'} in this plan`;
			return `${dmCalls(warning.count)} will move with this plan, but you can't see which ${
				warning.count === 1 ? 'one' : 'ones'
			}`;
		case 'dm_calls_left_out':
			return `${dmCalls(warning.count)} ${
				warning.count === 1 ? 'matches' : 'match'
			} but won't move, because you don't have access to direct message calls`;
		case 'cross_region':
			return `${warning.room} moves from ${warning.from} to ${warning.to}, which adds about ${warning.added_ms} ms while it moves`;
		case 'link_capacity':
			return `${warning.room} sends too much for a link between voice servers, so it stays where it is`;
		case 'deadline_risk':
			return `This needs about ${warning.expected_s} seconds but the deadline is ${warning.deadline_s} seconds`;
	}
}

function warningResponse(warning: VoiceOpsPlanWarning, canListDm: boolean): AdminVoiceOpsPlanWarning {
	const base: AdminVoiceOpsPlanWarning = {
		code: warning.code,
		room: null,
		count: null,
		hidden: null,
		media_stops: null,
		target: null,
		from: null,
		to: null,
		added_ms: null,
		ingress_bps: null,
		expected_s: null,
		deadline_s: null,
		message: voiceOpsWarningMessage(warning, canListDm),
	};
	switch (warning.code) {
		case 'legacy_participants':
			return {...base, room: warning.room, count: warning.count, media_stops: warning.media_stops};
		case 'observe_target':
			return {...base, room: warning.room, target: warning.target};
		case 'persistent_span':
			return {...base, room: warning.room};
		case 'dm_calls':
			return {...base, count: warning.count, hidden: canListDm ? 0 : warning.count};
		case 'dm_calls_left_out':
			return {...base, count: warning.count};
		case 'cross_region':
			return {...base, room: warning.room, from: warning.from, to: warning.to, added_ms: warning.added_ms};
		case 'link_capacity':
			return {...base, room: warning.room, ingress_bps: warning.ingress_bps};
		case 'deadline_risk':
			return {...base, expected_s: warning.expected_s, deadline_s: warning.deadline_s};
	}
}

function plannedRoom(room: VoiceOpsPlannedRoom): AdminVoiceOpsPlan['rooms'][number] {
	return {
		room: room.room,
		guild_id: room.guildId,
		dm: room.dm,
		source: room.source,
		source_region: room.sourceRegion,
		kind: room.kind,
		targets: room.targets.map((target) => ({
			server_id: target.serverId,
			region_id: target.regionId,
			score: target.score,
		})),
		participants: room.participants === null ? null : room.participants.length,
		hand_home: room.handHome,
		seamless: room.seamless,
		legacy: room.legacy,
		egress_bps: room.egressBps,
		ingress_bps: room.ingressBps,
		cross_region: room.crossRegion,
		added_delay_ms: room.addedDelayMs,
	};
}

function voiceOpsPlanResponse(plan: VoiceOpsPlan, canListDm: boolean): AdminVoiceOpsPlan {
	const hidden = new Set(canListDm ? [] : plan.rooms.filter((room) => room.dm).map((room) => room.room));
	for (const skip of plan.skipped) if (!canListDm && isVoiceOpsDmRoom(skip.room)) hidden.add(skip.room);
	const visibleWarnings = plan.warnings.filter(
		(warning) => !('room' in warning) || typeof warning.room !== 'string' || !hidden.has(warning.room),
	);
	return {
		rooms: plan.rooms.filter((room) => !hidden.has(room.room)).map(plannedRoom),
		skipped: plan.skipped.filter((skip) => !hidden.has(skip.room)).map((skip) => ({...skip})),
		hidden_dm_rooms: hidden.size,
		warnings: visibleWarnings.map((warning) => warningResponse(warning, canListDm)),
		per_target: Object.fromEntries(Object.entries(plan.perTarget).map(([key, value]) => [key, {...value}])),
		clients: {...plan.clients},
		class_mix: {...plan.classMix},
		link_bps: plan.linkBps,
		expected_seconds: plan.expectedSeconds,
		pace: {...plan.pace},
	};
}

function voiceOpsSelectorFields(selector: VoiceOpsSelector | null): Record<string, number> {
	const fields: Record<string, number> = {};
	if (selector === null) return fields;
	const count = (prefix: string, entries: Record<string, unknown>) => {
		for (const [key, value] of Object.entries(entries)) {
			if (value === undefined) continue;
			if (key === 'exclude' && typeof value === 'object' && value !== null) {
				count('exclude.', value as Record<string, unknown>);
				continue;
			}
			fields[`${prefix}${key}`] = Array.isArray(value) ? value.length : 1;
		}
	};
	count('', selector as Record<string, unknown>);
	return fields;
}

function voiceOpsJobResponse(job: VoiceOpsJob): AdminVoiceOpsJob {
	const {spec} = job;
	return {
		job_id: job.jobId,
		kind: job.kind,
		state: job.state,
		origin: job.origin,
		actor_id: job.actorId,
		actor_cause: job.actorCause,
		reason: job.reason,
		action_id: job.actionId,
		granularity: spec.granularity,
		selector_fields: voiceOpsSelectorFields(spec.selector),
		target: spec.target,
		scope: spec.scope,
		band: spec.band,
		max_moves: spec.maxMoves,
		legacy: spec.options.legacy,
		deadline_s: spec.options.deadlineS,
		on_deadline: spec.options.onDeadline,
		pace: {...spec.options.pace},
		follow: spec.options.follow,
		drain:
			spec.drain === null
				? null
				: {server_id: spec.drain.serverId, region_id: spec.drain.regionId, mode: spec.drain.mode},
		canary: spec.canary,
		revert_of: spec.revertOf,
		counters: {...job.counters},
		breaker:
			job.breaker === null
				? null
				: {
						reason: job.breaker.reason,
						percent: job.breaker.percent,
						at: isoOf(job.breaker.at),
						target: job.breaker.target ?? null,
					},
		deadline_at: iso(job.deadlineAt),
		created_at: isoOf(job.createdAt),
		updated_at: isoOf(job.updatedAt),
		finished_at: iso(job.finishedAt),
		version: job.version,
	};
}

function redactVoiceOpsSelector(selector: VoiceOpsSelector | null, canListDm: boolean): VoiceOpsSelector | null {
	if (selector === null || canListDm) return selector;
	const {dm_calls: _dmCalls, exclude, ...rest} = selector;
	if (exclude === undefined) return rest;
	const {dm_calls: _excludedDmCalls, ...excludeRest} = exclude;
	return {...rest, exclude: excludeRest};
}

function pinResponse(pin: VoiceOpsPin, now: number): AdminVoiceOpsPin {
	return {
		rule_id: pin.ruleId,
		subject: {kind: pin.subjectKind, id: pin.subjectId},
		target: pin.target,
		mode: pin.mode,
		note: pin.note,
		expires_at: iso(pin.expiresAt),
		active: pin.expiresAt === null || pin.expiresAt > now,
		created_by: pin.createdBy,
		created_at: isoOf(pin.createdAt),
		updated_by: pin.updatedBy,
		updated_at: isoOf(pin.updatedAt),
		version: pin.version,
	};
}

function pinSelector(pin: VoiceOpsPin): VoiceOpsSelector {
	const subject: VoiceOpsSelector = {
		guild: {guilds: [pin.subjectId]},
		channel: {channels: [pin.subjectId]},
		dm_call: {dm_calls: [pin.subjectId]},
	}[pin.subjectKind];
	const target = pin.target;
	if ('nodes' in target) return {...subject, exclude: {nodes: target.nodes}};
	if ('pool' in target) return {...subject, exclude: {pools: [target.pool]}};
	if ('region' in target) return {...subject, exclude: {regions: [target.region]}};
	return subject;
}

function nodeResponse(node: VoiceOpsAdminNode, runningJobs: ReadonlyArray<string>): AdminVoiceOpsNode {
	const {view, state, ping} = node;
	return {
		server_id: view.serverId,
		region_id: view.regionId,
		status: node.reported ? 'ok' : 'unreachable',
		up: view.up,
		self_draining: view.selfDraining,
		admin_state: state.adminState,
		admin_state_reason: state.reason,
		admin_state_by: state.by,
		admin_state_at: iso(state.at),
		reported_state: ping?.admin_state ?? null,
		migrate_mode: state.migrateMode,
		labels: [...state.labels],
		build: view.build,
		canary: view.canary,
		capabilities: [...node.capabilities],
		migrate_capable: view.migrateCapable,
		sessions: view.sessions,
		sessions_max: view.sessionsMax,
		egress_bps: view.egressBps,
		egress_budget_bps: view.egressBudgetBps,
		utilisation_permille: voiceOpsPermille(voiceOpsUtilisationAfter(view, null, undefined)),
		rooms: ping?.rooms ?? null,
		spanned_rooms: ping?.spanned_rooms ?? null,
		links: ping?.links ?? null,
		reservations: ping?.reservations ?? null,
		running_jobs: [...runningJobs],
	};
}

function evacuateOutcome(result: VoiceOpsCallResult<unknown>): AdminVoiceOpsEvacuateResponse['outcome'] {
	if (result.status === 'ok') return 'evacuating';
	if (result.status === 'error' && result.errorCode === 'unsupported') return 'unsupported';
	return 'unreachable';
}

function jobTouches(job: VoiceOpsJob, serverId: string): boolean {
	const {spec} = job;
	if (spec.drain?.serverId === serverId) return true;
	return spec.selector?.nodes?.includes(serverId) === true;
}

function changedKeys(before: Record<string, unknown>, after: Record<string, unknown>): Array<string> {
	return [...new Set([...Object.keys(before), ...Object.keys(after)])]
		.filter((key) => JSON.stringify(before[key]) !== JSON.stringify(after[key]))
		.sort();
}

function full<K extends string>(keys: ReadonlyArray<K>, source: Record<K, number>): Record<K, number> {
	return Object.fromEntries(keys.map((key) => [key, source[key]])) as Record<K, number>;
}

export class AdminVoiceOpsService {
	constructor(private readonly deps: AdminVoiceOpsServiceDeps) {}

	private now(): number {
		return this.deps.now?.() ?? Date.now();
	}

	private async guarded<T>(run: (backend: VoiceOpsAdminBackend) => Promise<T>): Promise<T> {
		const backend = await this.deps.backend();
		try {
			return await run(backend);
		} catch (error) {
			throw translateVoiceOpsError(error);
		}
	}

	async listNodes(): Promise<AdminVoiceOpsListNodesResponse> {
		return this.guarded(async (backend) => {
			const [nodes, config, readiness, running] = await Promise.all([
				backend.nodes(),
				backend.config.read(),
				backend.builds.readiness(),
				this.activeJobs(backend),
			]);
			return {
				nodes: nodes.map((node) =>
					nodeResponse(
						node,
						running.filter((job) => jobTouches(job, node.view.serverId)).map((job) => job.jobId),
					),
				),
				moves_enabled: config.movesEnabled,
				api_ready: readiness.ready,
				lagging_api_pods: readiness.lagging,
			};
		});
	}

	private async activeJobs(backend: VoiceOpsAdminBackend): Promise<Array<VoiceOpsJob>> {
		const ids = await backend.kv.smembers(VOICE_OPS_ACTIVE_JOBS_KEY);
		const jobs = await Promise.all(
			ids.map((jobId) =>
				backend.store.get(jobId).catch((error: unknown) => {
					if (error instanceof VoiceOpsTablesMissingError) return null;
					throw error;
				}),
			),
		);
		return jobs.filter((job): job is VoiceOpsJob => job !== null && ACTIVE_STATES.has(job.state));
	}

	private async findNode(backend: VoiceOpsAdminBackend, serverId: string): Promise<VoiceOpsAdminNode> {
		const node = (await backend.nodes()).find((entry) => entry.view.serverId === serverId);
		if (node === undefined) throw new UnknownVoiceServerError();
		return node;
	}

	private context(actor: VoiceOpsAdminActor): VoiceOpsRequestContext {
		return {
			actor: {kind: 'user', userId: actor.adminUserId.toString()},
			reason: actor.auditLogReason ?? '',
			includeDm: actor.canListDm,
		};
	}

	async patchNode(
		serverId: string,
		body: AdminVoiceOpsNodePatchRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsNodeResponse> {
		return this.guarded(async (backend) => {
			const node = await this.findNode(backend, serverId);
			const {before, after} = await backend.service.patchNode(serverId, body, this.context(actor));
			const beforeView = {admin_state: before.adminState, migrate_mode: before.migrateMode, labels: before.labels};
			const afterView = {admin_state: after.adminState, migrate_mode: after.migrateMode, labels: after.labels};
			await this.audit(actor, 'voice_ops_node', 0n, 'update_voice_ops_node', {
				server_id: serverId,
				region_id: node.view.regionId,
				changed: changedKeys(beforeView, afterView).join(','),
				before: JSON.stringify(beforeView),
				after: JSON.stringify(afterView),
			});
			return {node: nodeResponse({...node, state: after}, [])};
		});
	}

	async drain(
		serverId: string,
		body: AdminVoiceOpsDrainRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsDrainResponse> {
		return this.guarded(async (backend) => {
			const node = await this.findNode(backend, serverId);
			const dryRun = body.dry_run === true;
			if (dryRun) {
				await this.audit(actor, 'voice_ops_node', 0n, 'preview_voice_ops_drain', {
					server_id: serverId,
					mode: body.mode,
				});
			}
			const result = await backend.service.drain(serverId, body, this.context(actor));
			if (!dryRun) {
				await this.audit(actor, 'voice_ops_node', 0n, 'drain_voice_ops_node', {
					server_id: serverId,
					region_id: node.view.regionId,
					mode: body.mode,
					target: body.mode === 'move' ? targetLabel(voiceOpsDrainTarget(body.target)) : undefined,
					job_id: result.job?.jobId,
					existing: result.existing,
					rooms: result.plan.rooms.length,
					deadline_s: body.deadline_s,
					on_deadline: body.on_deadline,
				});
			}
			const fresh = dryRun ? node : ((await backend.nodes()).find((entry) => entry.view.serverId === serverId) ?? node);
			return {
				...this.jobResult(result, actor.canListDm),
				node: nodeResponse(fresh, result.job === null || dryRun ? [] : [result.job.jobId]),
			};
		});
	}

	async evacuateNode(serverId: string, actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsEvacuateResponse> {
		return this.guarded(async (backend) => {
			const node = await this.findNode(backend, serverId);
			const result = await backend.evacuate(serverId);
			const outcome = evacuateOutcome(result);
			await this.audit(actor, 'voice_ops_node', 0n, 'evacuate_voice_ops_node', {
				server_id: serverId,
				region_id: node.view.regionId,
				sessions: node.view.sessions,
				outcome,
			});
			return {server_id: serverId, outcome};
		});
	}

	async putMoves(body: AdminVoiceOpsMovesRequest, actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsMovesResponse> {
		return this.guarded(async (backend) => {
			const before = (await backend.config.read(true)).movesEnabled;
			await backend.config.setMovesEnabled(body.enabled);
			await this.audit(actor, 'voice_ops_policy', 0n, 'update_voice_ops_moves', {
				before,
				after: body.enabled,
			});
			return {moves_enabled: (await backend.config.read(true)).movesEnabled};
		});
	}

	async undrain(
		serverId: string,
		body: AdminVoiceOpsUndrainRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsDrainResponse> {
		return this.guarded(async (backend) => {
			const node = await this.findNode(backend, serverId);
			const dryRun = body.dry_run === true;
			if (dryRun) {
				await this.audit(actor, 'voice_ops_node', 0n, 'preview_voice_ops_undrain', {
					server_id: serverId,
					rebalance: body.rebalance ?? 'none',
				});
			}
			const result = await backend.service.undrain(serverId, body, this.context(actor));
			if (!dryRun) {
				await this.audit(actor, 'voice_ops_node', 0n, 'undrain_voice_ops_node', {
					server_id: serverId,
					region_id: node.view.regionId,
					rebalance: body.rebalance ?? 'none',
					job_id: result?.job?.jobId,
				});
			}
			const fresh = (await backend.nodes()).find((entry) => entry.view.serverId === serverId) ?? node;
			if (result === null)
				return {job: null, plan: null, dry_run: dryRun, existing: false, node: nodeResponse(fresh, [])};
			return {...this.jobResult(result, actor.canListDm), node: nodeResponse(fresh, [])};
		});
	}

	async createJob(body: AdminVoiceOpsJobCreateRequest, actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsJobResult> {
		return this.guarded(async (backend) => {
			const dryRun = body.options?.dry_run === true;
			const metadata: Metadata = {
				kind: body.kind,
				granularity: body.granularity ?? 'room',
				selector_fields: Object.keys(voiceOpsSelectorFields(body.selector)).join(','),
				target: body.target === undefined ? undefined : targetLabel(body.target),
			};
			if (dryRun) await this.audit(actor, 'voice_ops_job', 0n, 'preview_voice_ops_job', metadata);
			const result = await backend.service.createJob(body, this.context(actor));
			if (!dryRun) {
				await this.audit(actor, 'voice_ops_job', jobTarget(result), 'create_voice_ops_job', {
					...metadata,
					selector: JSON.stringify(body.selector),
					existing: result.existing,
					rooms: result.plan.rooms.length,
				});
			}
			return this.jobResult(result, actor.canListDm);
		});
	}

	private jobResult(result: VoiceOpsJobResult, canListDm: boolean): AdminVoiceOpsJobResult {
		return {
			job: result.job === null ? null : voiceOpsJobResponse(result.job),
			plan: result.existing ? null : voiceOpsPlanResponse(result.plan, canListDm),
			dry_run: result.dryRun,
			existing: result.existing,
		};
	}

	async listJobs(query: AdminVoiceOpsListJobsQuery): Promise<AdminVoiceOpsListJobsResponse> {
		return this.guarded(async (backend) => {
			const wanted = (job: VoiceOpsJob) =>
				(query.state === undefined || job.state === query.state) &&
				(query.kind === undefined || job.kind === query.kind) &&
				(query.node === undefined || jobTouches(job, query.node)) &&
				(query.active === undefined || (query.active === 'true') === !TERMINAL_STATES.has(job.state));
			const matches: Array<VoiceOpsJob> = [];
			let before = query.cursor ?? null;
			let nextCursor: string | null = null;
			for (let scanned = 0; scanned < LIST_JOBS_SCAN_PAGES; scanned += 1) {
				const page = await backend.store.page(before, Math.max(query.limit + 1, LIST_JOBS_PAGE_ROWS));
				matches.push(...page.jobs.filter(wanted));
				if (matches.length > query.limit) {
					nextCursor = matches[query.limit - 1]?.jobId ?? null;
					break;
				}
				nextCursor = page.next;
				if (page.next === null) break;
				before = page.next;
			}
			return {jobs: matches.slice(0, query.limit).map(voiceOpsJobResponse), next_cursor: nextCursor};
		});
	}

	async getJob(jobId: bigint): Promise<AdminVoiceOpsJobResponse> {
		return this.guarded(async (backend) => ({job: voiceOpsJobResponse(await this.requireJob(backend, jobId))}));
	}

	private async requireJob(backend: VoiceOpsAdminBackend, jobId: bigint): Promise<VoiceOpsJob> {
		const job = await backend.store.get(jobId.toString());
		if (job === null) throw new UnknownVoiceOpsJobError();
		return job;
	}

	async jobRooms(jobId: bigint, canListDm: boolean): Promise<AdminVoiceOpsJobRoomsResponse> {
		return this.guarded(async (backend) => {
			const job = await this.requireJob(backend, jobId);
			const rooms = await backend.store.rooms(job.jobId);
			const visible = rooms.filter((room) => canListDm || !isVoiceOpsDmRoom(room.room));
			return {
				job_id: job.jobId,
				selector: redactVoiceOpsSelector(job.spec.selector, canListDm),
				hidden_dm_rooms: rooms.length - visible.length,
				rooms: visible.map((room) => {
					const location = roomLocation(room.room);
					return {
						room: room.room,
						guild_id: location.guildId,
						channel_id: location.channelId,
						dm: location.dm,
						source: room.source,
						source_region: room.sourceRegion,
						targets: room.targets.map((target) => ({
							server_id: target.serverId,
							region_id: target.regionId,
							score: target.score,
						})),
						target: room.target,
						target_region: room.targetRegion,
						step: room.step,
						step_at: isoOf(room.stepAt),
						attempts: room.attempts,
						outcome: room.outcome,
						participants: room.participants === null ? null : room.participants.length,
						moved: room.moved.length,
						seamless: room.detail.seamless,
						fell_back: room.detail.fellBack,
						fresh_group: room.detail.freshGroup,
						locked_by: room.lockedBy,
						abort_reason: room.detail.abortReason,
					};
				}),
			};
		});
	}

	async controlJob(
		jobId: bigint,
		action: 'pause' | 'resume' | 'cancel',
		actor: VoiceOpsAdminActor,
		finishInFlight = true,
	): Promise<AdminVoiceOpsJobResponse> {
		return this.guarded(async (backend) => {
			const before = await this.requireJob(backend, jobId);
			const id = before.jobId;
			const run = {
				pause: () => backend.service.pause(id),
				resume: () => backend.service.resume(id),
				cancel: () => backend.service.cancel(id, finishInFlight),
			}[action];
			const job = await run();
			await this.audit(actor, 'voice_ops_job', jobId, `${action}_voice_ops_job`, {
				job_id: id,
				kind: job.kind,
				before: before.state,
				after: job.state,
				...(action === 'cancel' && {finish_in_flight: finishInFlight}),
			});
			return {job: voiceOpsJobResponse(job)};
		});
	}

	async revertJob(
		jobId: bigint,
		body: AdminVoiceOpsRevertRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsJobResult> {
		return this.guarded(async (backend) => {
			const original = await this.requireJob(backend, jobId);
			const dryRun = body.dry_run === true;
			if (dryRun) {
				await this.audit(actor, 'voice_ops_job', jobId, 'preview_voice_ops_revert', {job_id: original.jobId});
			}
			const result = await backend.service.revert(original.jobId, this.context(actor), {
				dryRun,
				...(body.action_id !== undefined && {actionId: body.action_id}),
			});
			if (!dryRun) {
				await this.audit(actor, 'voice_ops_job', jobId, 'revert_voice_ops_job', {
					job_id: original.jobId,
					revert_job_id: result.job?.jobId,
					existing: result.existing,
					rooms: result.plan.rooms.length,
				});
			}
			return this.jobResult(result, actor.canListDm);
		});
	}

	async topology(room: string): Promise<AdminVoiceOpsTopologyResponse> {
		return this.guarded(async (backend) => {
			const raw = await backend.kv.get(voiceRoomTopologyKey(room));
			const record = raw === null ? null : parseVoiceRoomTopology(raw);
			const holder = await backend.locks.holder(room);
			const servers = record === null ? [] : [record.home, ...record.satellites.map((entry) => entry.server_id)];
			const nodes = await Promise.all(
				servers.map(async (serverId) => {
					const status = await backend.status(serverId, {room});
					if (status.status !== 'ok') {
						return {
							server_id: serverId,
							status: status.status === 'refused' ? ('error' as const) : ('unreachable' as const),
							error: status.status === 'refused' ? status.refusal.error : status.errorCode,
							role: null,
							topology_epoch: null,
							home_epoch: null,
							held: null,
							lagging: [],
							owners: [],
							links: [],
						};
					}
					const reply = status.value;
					return {
						server_id: serverId,
						status: 'ok' as const,
						error: null,
						role: reply.room?.role ?? null,
						topology_epoch: reply.room?.topology_epoch ?? null,
						home_epoch: reply.room?.home_epoch ?? null,
						held: reply.room?.held ?? null,
						lagging: reply.room?.lagging ?? [],
						owners: (reply.room?.owners ?? []).map((owner) => ({
							user_id: owner.user_id,
							conn: owner.conn,
							owner: owner.owner,
							owner_epoch: owner.owner_epoch,
							phase: owner.phase ?? null,
						})),
						links: reply.links,
					};
				}),
			);
			return {
				room,
				home: record?.home ?? null,
				home_region: record?.home_region ?? null,
				home_epoch: record?.home_epoch ?? null,
				topology_epoch: record?.topology_epoch ?? null,
				satellites: (record?.satellites ?? []).map((entry) => ({
					server_id: entry.server_id,
					region_id: entry.region_id,
					purpose: entry.purpose,
					since: isoOf(entry.since),
				})),
				span_until: record?.span_until === undefined ? null : isoOf(record.span_until),
				job_id: record?.job_id ?? null,
				move_lock: holder === null ? null : {...holder},
				nodes,
			};
		});
	}

	async explainSubject(query: AdminVoiceOpsExplainQuery): Promise<VoiceOpsExplainSubject> {
		if (query.room !== undefined) return roomLocation(query.room);
		const guildId = query.guild_id?.toString() ?? null;
		if (query.channel_id === undefined) return {guildId, channelId: null, dm: false};
		const channel = await this.deps.channels.guildOfChannel(query.channel_id);
		const resolved = channel.exists ? channel.guildId : guildId;
		return {guildId: resolved, channelId: query.channel_id.toString(), dm: resolved === null};
	}

	async explain(
		query: AdminVoiceOpsExplainQuery,
		location: VoiceOpsExplainSubject,
	): Promise<AdminVoiceOpsExplainResponse> {
		return this.guarded(async (backend) => {
			const config = await backend.config.read();
			await backend.pinIndex.refresh();
			const fleet = await backend.fleet();
			const live = query.room === undefined ? undefined : fleet.rooms.find((room) => room.room === query.room);
			const pins = backend.pinIndex.match({guildId: location.guildId, channelId: location.channelId});
			const purpose = live === undefined ? ('new_room' as const) : ('move' as const);
			const scores: Array<VoiceOpsNodeScore> =
				live === undefined
					? await this.explainNewRoom(backend, query, location, fleet.nodes, pins, config.weights, config.canary)
					: this.explainMove(live, query.region_id ?? live.homeRegion, location, fleet, pins, config.weights);
			return {
				room: query.room ?? null,
				purpose,
				weights: full(VOICE_OPS_WEIGHT_KEYS, config.weights),
				nodes: scores.map((score) => ({
					server_id: score.serverId,
					region_id: score.regionId,
					eligible: score.eligible,
					failed: [...score.failed],
					utilisation_permille: score.utilisationPermille,
					terms: {...score.terms},
					score: score.score,
				})),
			};
		});
	}

	private async explainNewRoom(
		backend: VoiceOpsAdminBackend,
		query: AdminVoiceOpsExplainQuery,
		location: VoiceOpsExplainSubject,
		nodes: ReadonlyArray<VoiceOpsNodeView>,
		pins: VoiceOpsPinMatch,
		weights: VoiceOpsWeights,
		canary: VoiceOpsCanary | null,
	): Promise<Array<VoiceOpsNodeScore>> {
		const selectionKey = `${location.guildId ?? 'dm'}:${location.channelId ?? '0'}`;
		const room = query.room ?? newCallRoom(location) ?? selectionKey;
		const follow = await new VoiceOpsFollow(backend.kv, () => this.now()).read(
			voiceOpsCallFollowSubjects({room, guildId: location.guildId, channelId: location.channelId, userId: null}),
			location.dm,
		);
		return rankVoiceNodesForNewRoomSteered(
			nodes,
			{
				room,
				guildId: location.guildId,
				maxClass: 0,
				regionId: query.region_id ?? null,
				allowCrossRegion: true,
				requirePins: pins.require,
				preferPins: [...pins.prefer, ...follow.targets],
				avoidNodes: follow.avoid,
				weights,
				selectionKey,
			},
			(candidates) =>
				steerVoiceOpsCanary(
					candidates,
					canary,
					selectionKey,
					(serverId) => nodes.find((node) => node.serverId === serverId)?.build ?? null,
				),
		);
	}

	private explainMove(
		live: VoiceOpsFleetRoom,
		regionId: string,
		location: VoiceOpsExplainSubject,
		fleet: VoiceOpsFleetSnapshot,
		pins: VoiceOpsPinMatch,
		weights: VoiceOpsWeights,
	): Array<VoiceOpsNodeScore> {
		const source = fleet.nodes.find((node) => node.serverId === live.home);
		const load: VoiceOpsRoomLoad = {
			room: live.room,
			guildId: location.guildId,
			sessions: live.sessions,
			egressBps: live.egressBps,
			ingressBps: live.ingressBps,
			maxClass: live.maxClass,
			qosActive: live.qosActive,
			sourceServerId: live.home,
			sourceRegionId: live.homeRegion,
			sourceBuild: source?.build ?? null,
			sourceQos: source?.qos ?? null,
			latitude: source?.latitude ?? null,
			longitude: source?.longitude ?? null,
		};
		const guildRooms = new Map<string, number>();
		for (const room of fleet.rooms) {
			if (room.guildId === null || room.guildId !== location.guildId) continue;
			for (const serverId of room.nodes) guildRooms.set(serverId, (guildRooms.get(serverId) ?? 0) + 1);
		}
		return rankVoiceNodes(
			load,
			fleet.nodes.filter((node) => !live.nodes.includes(node.serverId)),
			{
				purpose: 'move',
				regionId,
				allowCrossRegion: true,
				seamless: true,
				allowLegacyOnlyTargets: true,
				requirePins: pins.require,
				preferPins: pins.prefer,
				avoidNodes: null,
				jobTargets: null,
				canaryJob: false,
				allowLowerBounds: false,
				allowModeChange: false,
				weights,
				reservations: new Map(),
				guildRoomsOn: (serverId) => guildRooms.get(serverId) ?? 0,
				fleetBuild: fleet.fleetBuild,
				selectionKey: live.room,
			},
		);
	}

	async listPins(canListDm: boolean): Promise<AdminVoiceOpsListPinsResponse> {
		return this.guarded(async (backend) => {
			const now = this.now();
			const pins = await backend.pins.listAll();
			const visible = pins.filter((pin) => canListDm || pin.subjectKind !== 'dm_call');
			const config = await backend.config.read();
			return {
				pins: visible.sort((left, right) => compareIds(right.ruleId, left.ruleId)).map((pin) => pinResponse(pin, now)),
				hidden_dm_pins: pins.length - visible.length,
				weights: full(VOICE_OPS_WEIGHT_KEYS, config.weights),
			};
		});
	}

	private async requirePin(backend: VoiceOpsAdminBackend, ruleId: bigint, canListDm: boolean): Promise<VoiceOpsPin> {
		const pin = (await backend.pins.listAll()).find((entry) => entry.ruleId === ruleId.toString());
		if (pin === undefined || (pin.subjectKind === 'dm_call' && !canListDm)) throw new UnknownVoiceOpsPinError();
		return pin;
	}

	async getPin(ruleId: bigint, canListDm: boolean): Promise<AdminVoiceOpsPinResponse> {
		return this.guarded(async (backend) => ({
			pin: pinResponse(await this.requirePin(backend, ruleId, canListDm), this.now()),
			job: null,
			job_error: null,
		}));
	}

	async createPin(body: AdminVoiceOpsPinCreateRequest, actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsPinResponse> {
		return this.guarded(async (backend) => {
			const now = this.now();
			const pin: VoiceOpsPin = {
				ruleId: (await this.deps.snowflake.generate()).toString(),
				subjectKind: body.subject.kind,
				subjectId: body.subject.id,
				target: body.target,
				mode: body.mode,
				note: body.note ?? null,
				expiresAt: body.expires_at === undefined ? null : Date.parse(body.expires_at),
				createdBy: actor.adminUserId.toString(),
				createdAt: now,
				updatedBy: actor.adminUserId.toString(),
				updatedAt: now,
				version: 1,
			};
			if (!(await backend.pins.create(pin))) throw new VoiceOpsPinVersionConflictError();
			await backend.pinIndex.refresh();
			const enforced =
				body.enforce_now === true && pin.mode === 'require' ? await this.enforceOrWithdraw(backend, pin, actor) : null;
			await this.audit(actor, 'voice_ops_pin', BigInt(pin.ruleId), 'create_voice_ops_pin', {
				rule_id: pin.ruleId,
				subject: `${pin.subjectKind}:${pin.subjectId}`,
				target: targetLabel(pin.target),
				mode: pin.mode,
				enforce_job_id: enforced?.job?.jobId,
				enforce_error: enforced?.error ?? undefined,
			});
			return {
				pin: pinResponse(pin, now),
				job: enforced?.job == null ? null : voiceOpsJobResponse(enforced.job),
				job_error: enforced?.error ?? null,
			};
		});
	}

	private async enforceOrWithdraw(
		backend: VoiceOpsAdminBackend,
		pin: VoiceOpsPin,
		actor: VoiceOpsAdminActor,
	): Promise<{job: VoiceOpsJob | null; error: string | null}> {
		try {
			const result = await backend.service.createJob(
				{kind: 'move', selector: pinSelector(pin), target: pin.target, options: {legacy: 'wait'}},
				this.context(actor),
			);
			return {job: result.job, error: null};
		} catch (error) {
			const refusal = voiceOpsJobRefusalCode(error);
			if (refusal !== null) return {job: null, error: refusal};
			await backend.pins.delete(pin.ruleId, pin.version).catch(() => false);
			await backend.pinIndex.refresh();
			throw error;
		}
	}

	async updatePin(
		ruleId: bigint,
		body: AdminVoiceOpsPinUpdateRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsPinResponse> {
		return this.guarded(async (backend) => {
			const current = await this.requirePin(backend, ruleId, actor.canListDm);
			if (current.version !== body.version) throw new VoiceOpsPinVersionConflictError();
			const now = this.now();
			const next: VoiceOpsPin = {
				...current,
				...(body.target !== undefined && {target: body.target}),
				...(body.mode !== undefined && {mode: body.mode}),
				...(body.note !== undefined && {note: body.note}),
				...(body.expires_at !== undefined && {
					expiresAt: body.expires_at === null ? null : Date.parse(body.expires_at),
				}),
				updatedBy: actor.adminUserId.toString(),
				updatedAt: now,
				version: current.version + 1,
			};
			if (!(await backend.pins.update(next))) throw new VoiceOpsPinVersionConflictError();
			await backend.pinIndex.refresh();
			const before = pinResponse(current, now);
			const after = pinResponse(next, now);
			await this.audit(actor, 'voice_ops_pin', ruleId, 'update_voice_ops_pin', {
				rule_id: current.ruleId,
				changed: changedKeys(
					{target: before.target, mode: before.mode, note: before.note, expires_at: before.expires_at},
					{target: after.target, mode: after.mode, note: after.note, expires_at: after.expires_at},
				).join(','),
				before: JSON.stringify(before),
				after: JSON.stringify(after),
			});
			return {pin: after, job: null, job_error: null};
		});
	}

	async deletePin(ruleId: bigint, version: number, actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsPinResponse> {
		return this.guarded(async (backend) => {
			const current = await this.requirePin(backend, ruleId, actor.canListDm);
			if (current.version !== version || !(await backend.pins.delete(current.ruleId, version))) {
				throw new VoiceOpsPinVersionConflictError();
			}
			await backend.pinIndex.refresh();
			const before = pinResponse(current, this.now());
			await this.audit(actor, 'voice_ops_pin', ruleId, 'delete_voice_ops_pin', {
				rule_id: current.ruleId,
				before: JSON.stringify(before),
			});
			return {pin: before, job: null, job_error: null};
		});
	}

	async putWeights(
		body: AdminVoiceOpsWeightsRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsWeightsResponse> {
		return this.guarded(async (backend) => {
			const before = full(VOICE_OPS_WEIGHT_KEYS, (await backend.config.read(true)).weights);
			const after: VoiceOpsWeights = voiceOpsWeightsFrom(JSON.stringify(body));
			await backend.config.write(VOICE_OPS_WEIGHTS_KEY, after);
			await this.audit(actor, 'voice_ops_policy', 0n, 'update_voice_ops_weights', {
				changed: changedKeys(before, after).join(','),
				before: JSON.stringify(before),
				after: JSON.stringify(after),
			});
			return {weights: full(VOICE_OPS_WEIGHT_KEYS, after)};
		});
	}

	async putPaceLimits(
		body: AdminVoiceOpsPaceLimitsRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsPaceLimitsResponse> {
		return this.guarded(async (backend) => {
			const before = full(VOICE_OPS_PACE_KEYS, (await backend.config.read(true)).paceLimits);
			const after: VoiceOpsPace = voiceOpsPaceLimitsFrom(JSON.stringify(body));
			await backend.config.write(VOICE_OPS_PACE_LIMITS_KEY, after);
			await this.audit(actor, 'voice_ops_policy', 0n, 'update_voice_ops_pace_limits', {
				changed: changedKeys(before, after).join(','),
				before: JSON.stringify(before),
				after: JSON.stringify(after),
			});
			return {pace_limits: full(VOICE_OPS_PACE_KEYS, after)};
		});
	}

	async getCanary(): Promise<AdminVoiceOpsCanaryResponse> {
		return this.guarded(async (backend) => {
			const config = await backend.config.read(true);
			const meta = await readVoiceOpsPolicyMeta(backend.kv, VOICE_OPS_CANARY_META_KEY);
			return canaryResponse(config.canary, meta, null);
		});
	}

	async putCanary(body: AdminVoiceOpsCanaryRequest, actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsCanaryResponse> {
		return this.guarded(async (backend) => {
			const known = new Set((await backend.nodes()).map((node) => node.view.serverId));
			if (body.nodes.some((serverId) => !known.has(serverId))) throw new UnknownVoiceServerError();
			const before = (await backend.config.read(true)).canary;
			const {meta} = await setVoiceOpsCanary(
				this.policyDeps(backend),
				body,
				this.context(actor),
				actor.adminUserId.toString(),
			);
			await this.audit(actor, 'voice_ops_policy', 0n, 'update_voice_ops_canary', {
				build: body.build,
				nodes: body.nodes.join(','),
				weight_percent: body.weight_percent,
				fill_rooms: body.fill_rooms,
				fill_job_id: meta.jobId ?? undefined,
				before: JSON.stringify(before),
				after: JSON.stringify(body),
			});
			return canaryResponse(body, meta, null);
		});
	}

	async promoteCanary(actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsCanaryResponse> {
		return this.guarded(async (backend) => {
			const promoted = await promoteVoiceOpsCanary(this.policyDeps(backend), actor.adminUserId.toString());
			if (promoted === null) throw new VoiceOpsCanaryNotRunningError();
			const meta = await readVoiceOpsPolicyMeta(backend.kv, VOICE_OPS_CANARY_META_KEY);
			await this.audit(actor, 'voice_ops_policy', 0n, 'promote_voice_ops_canary', {
				build: promoted.build,
				nodes: promoted.nodes.join(','),
			});
			return canaryResponse(null, meta, null);
		});
	}

	async abortCanary(actor: VoiceOpsAdminActor): Promise<AdminVoiceOpsCanaryResponse> {
		return this.guarded(async (backend) => {
			const aborted = await abortVoiceOpsCanary(
				this.policyDeps(backend),
				this.context(actor),
				actor.adminUserId.toString(),
				null,
			);
			if (aborted === null) throw new VoiceOpsCanaryNotRunningError();
			const meta = await readVoiceOpsPolicyMeta(backend.kv, VOICE_OPS_CANARY_META_KEY);
			await this.audit(actor, 'voice_ops_policy', 0n, 'abort_voice_ops_canary', {
				build: aborted.canary.build,
				nodes: aborted.result.nodes.map((node) => `${node.serverId}:${node.outcome}`).join(','),
			});
			return canaryResponse((await backend.config.read(true)).canary, meta, aborted.result);
		});
	}

	async getAutobalance(): Promise<AdminVoiceOpsAutobalanceResponse> {
		return this.guarded(async (backend) => {
			const config = await backend.config.read(true);
			const meta = await readVoiceOpsPolicyMeta(backend.kv, VOICE_OPS_AUTOBALANCE_META_KEY);
			return autobalanceResponse(config.autobalance, meta, config.paceLimits);
		});
	}

	async putAutobalance(
		body: AdminVoiceOpsAutobalanceRequest,
		actor: VoiceOpsAdminActor,
	): Promise<AdminVoiceOpsAutobalanceResponse> {
		return this.guarded(async (backend) => {
			const before = (await backend.config.read(true)).autobalance;
			const meta = await setVoiceOpsAutobalance(this.policyDeps(backend), body, actor.adminUserId.toString());
			await this.audit(actor, 'voice_ops_policy', 0n, 'update_voice_ops_autobalance', {
				enabled: body.enabled,
				version: meta.version,
				before: JSON.stringify(before),
				after: JSON.stringify(body),
			});
			const config = await backend.config.read(true);
			return autobalanceResponse(body, meta, config.paceLimits);
		});
	}

	private policyDeps(backend: VoiceOpsAdminBackend) {
		return {config: backend.config, kvClient: backend.kv, service: backend.service, now: () => this.now()};
	}

	private async audit(
		actor: VoiceOpsAdminActor,
		targetType: string,
		targetId: bigint,
		action: string,
		metadata: Metadata,
	): Promise<void> {
		const entries = new Map<string, string>();
		for (const [key, value] of Object.entries(metadata)) {
			if (value !== undefined && value !== null) entries.set(key, String(value));
		}
		await this.deps.auditService.createAuditLog({
			adminUserId: actor.adminUserId,
			targetType,
			targetId,
			action,
			auditLogReason: actor.auditLogReason,
			metadata: entries,
		});
	}
}

function compareIds(left: string, right: string): number {
	const a = BigInt(left);
	const b = BigInt(right);
	if (a === b) return 0;
	return a < b ? -1 : 1;
}

function jobTarget(result: VoiceOpsJobResult): bigint {
	return result.job === null ? 0n : BigInt(result.job.jobId);
}

function targetLabel(target: VoiceOpsTarget): string {
	if ('nodes' in target) return `nodes:${target.nodes.join(',')}`;
	if ('pool' in target) return `pool:${target.pool}`;
	if ('region' in target) return `region:${target.region}`;
	return target.allow_cross_region === true ? 'auto:cross_region' : 'auto';
}

function canaryResponse(
	canary: AdminVoiceOpsCanaryRequest | null,
	meta: VoiceOpsPolicyMeta | null,
	abort: VoiceOpsCanaryAbort | null,
): AdminVoiceOpsCanaryResponse {
	const stopped = meta?.state === 'promoted' || meta?.state === 'aborted' ? meta.state : 'none';
	const state = canary !== null ? 'running' : stopped;
	return {
		canary,
		state,
		version: meta?.version ?? 0,
		by: meta?.by ?? null,
		at: iso(meta?.at ?? null),
		cause: meta?.cause ?? null,
		fill_job_id: meta?.jobId ?? null,
		nodes: (abort?.nodes ?? []).map((node) => ({
			server_id: node.serverId,
			outcome: node.outcome,
			job_id: node.jobId,
		})),
	};
}

function autobalanceResponse(
	policy: AdminVoiceOpsAutobalanceRequest | null,
	meta: VoiceOpsPolicyMeta | null,
	pace: VoiceOpsPace,
): AdminVoiceOpsAutobalanceResponse {
	return {
		autobalance: policy,
		version: meta?.version ?? 0,
		by: meta?.by ?? null,
		at: iso(meta?.at ?? null),
		last_job_id: meta?.jobId ?? null,
		pace_limits: full(VOICE_OPS_PACE_KEYS, pace),
	};
}

function voiceOpsJobRefusalCode(error: unknown): string | null {
	const refused =
		error instanceof VoiceOpsConflictError ||
		error instanceof VoiceOpsActionTakenError ||
		error instanceof VoiceOpsTablesMissingError ||
		isMissingVoiceOpsTable(error);
	if (!refused) return null;
	const translated = translateVoiceOpsError(error);
	return translated instanceof FluxerError ? translated.code : null;
}

function translateVoiceOpsError(error: unknown): unknown {
	if (error instanceof VoiceOpsConflictError) {
		switch (error.code) {
			case 'migration_conflict':
				return new VoiceMigrationConflictError();
			case 'api_not_ready':
				return new VoiceMigrationApiNotReadyError();
			case 'moves_disabled':
				return new VoiceMovesDisabledError();
			case 'unknown_node':
				return new UnknownVoiceServerError();
			case 'job_state':
				return error.message === 'The job does not exist'
					? new UnknownVoiceOpsJobError()
					: new VoiceOpsJobStateConflictError();
		}
	}
	if (error instanceof VoiceOpsActionTakenError) return new VoiceMigrationConflictError();
	if (error instanceof VoiceOpsStateTransitionError) return new VoiceOpsStateTransitionInvalidError();
	if (error instanceof VoiceOpsTablesMissingError || isMissingVoiceOpsTable(error)) {
		return new VoiceOpsStorageMissingError();
	}
	return error;
}
