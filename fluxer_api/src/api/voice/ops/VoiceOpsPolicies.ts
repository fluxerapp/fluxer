// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {VOICE_OPS_AUTOBALANCE_KEY, VOICE_OPS_CANARY_KEY, type VoiceOpsConfig} from '@app/api/voice/ops/VoiceOpsConfig';
import {type VoiceOpsJob, VoiceOpsTablesMissingError} from '@app/api/voice/ops/VoiceOpsJobModel';
import {voiceOpsRendezvousWeight} from '@app/api/voice/ops/VoiceOpsScoring';
import {
	VoiceOpsConflictError,
	type VoiceOpsRequestContext,
	type VoiceOpsService,
} from '@app/api/voice/ops/VoiceOpsService';
import type {VoiceOpsAdminState} from '@fluxer/constants/src/VoiceOpsConstants';
import type {VOICE_OPS_CANARY_NODE_OUTCOMES} from '@fluxer/schema/src/domains/voice/VoiceOpsAdminSchemas';
import type {VoiceOpsAutobalance, VoiceOpsCanary} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export const VOICE_OPS_CANARY_META_KEY = 'voice:ops:canary_meta';
export const VOICE_OPS_AUTOBALANCE_META_KEY = 'voice:ops:autobalance_meta';
const AUTOBALANCE_SLOT_PREFIX = 'voice:ops:autobalance_slot';
const PERMILLE = 1000;
const PERCENT = 100;
const VOICE_OPS_CANARY_ABORT_DEADLINE_S = 15 * 60;
const CANARY_HEALTH_PREFIX = 'voice:ops:canary_health';
const CANARY_STOPPING_PREFIX = 'voice:ops:canary_stopping';
const CANARY_HEALTH_TTL_S = 7 * 24 * 60 * 60;
const CANARY_STOPPING_TTL_S = 15 * 60;
const VOICE_OPS_CANARY_SESSION_SAMPLE_MIN = 50;
const FAILED_SESSION_REASONS: ReadonlySet<string> = new Set(['media_lost', 'timeout', 'media_unreachable']);
const UNCOUNTED_SESSION_REASONS: ReadonlySet<string> = new Set(['removed', 'server_shutdown']);
const CANARY_HEALTH_FIELDS = [
	'canary_ended',
	'canary_failed',
	'fleet_ended',
	'fleet_failed',
	'canary_crashes',
] as const;
type CanaryHealthField = (typeof CANARY_HEALTH_FIELDS)[number];

export interface VoiceOpsPolicyMeta {
	version: number;
	by: string;
	at: number;
	jobId: string | null;
	state: 'running' | 'promoted' | 'aborted' | 'set';
	cause: string | null;
}

function parseVoiceOpsPolicyMeta(raw: string | null): VoiceOpsPolicyMeta | null {
	const record = raw === null ? null : parseJsonRecord(raw);
	if (record === null) return null;
	const {version, by, at, job_id: jobId, state, cause} = record;
	if (typeof version !== 'number' || typeof by !== 'string' || typeof at !== 'number') return null;
	return {
		version,
		by,
		at,
		jobId: typeof jobId === 'string' ? jobId : null,
		state: state === 'running' || state === 'promoted' || state === 'aborted' ? state : 'set',
		cause: typeof cause === 'string' ? cause : null,
	};
}

function serializeVoiceOpsPolicyMeta(meta: VoiceOpsPolicyMeta): string {
	return JSON.stringify({
		version: meta.version,
		by: meta.by,
		at: meta.at,
		job_id: meta.jobId,
		state: meta.state,
		cause: meta.cause,
	});
}

function voiceOpsCanaryPicks(canary: VoiceOpsCanary, selectionKey: string): boolean {
	if (canary.weight_percent <= 0) return false;
	if (canary.weight_percent >= PERCENT) return true;
	return voiceOpsRendezvousWeight(`canary\u0000${canary.build}\u0000${selectionKey}`) % PERCENT < canary.weight_percent;
}

export function steerVoiceOpsCanary<T extends {serverId: string}>(
	candidates: ReadonlyArray<T>,
	canary: VoiceOpsCanary | null,
	selectionKey: string,
	buildOf: (serverId: string) => string | null,
): Array<T> {
	if (canary === null) return [...candidates];
	const listed = (candidate: T) => canary.nodes.includes(candidate.serverId);
	const onCanary = candidates.filter((candidate) => listed(candidate) && buildOf(candidate.serverId) === canary.build);
	const offCanary = candidates.filter((candidate) => !listed(candidate));
	if (voiceOpsCanaryPicks(canary, selectionKey) && onCanary.length > 0) return onCanary;
	return offCanary.length > 0 ? offCanary : [...candidates];
}

export interface VoiceOpsCanaryGuardTrip {
	reason: 'fell_back' | 'failures' | 'sessions' | 'crashes';
	permille: number;
}

interface VoiceOpsCanaryHealth {
	canaryEnded: number;
	canaryFailed: number;
	fleetEnded: number;
	fleetFailed: number;
	canaryCrashes: number;
}

function canaryHealthKey(field: CanaryHealthField): string {
	return `${CANARY_HEALTH_PREFIX}:${field}`;
}

async function bump(kv: Pick<IKVProvider, 'incr' | 'expire'>, field: CanaryHealthField): Promise<void> {
	const key = canaryHealthKey(field);
	if ((await kv.incr(key)) === 1) await kv.expire(key, CANARY_HEALTH_TTL_S);
}

export async function recordVoiceOpsCanarySessionEnd(
	kv: Pick<IKVProvider, 'incr' | 'expire'>,
	canary: VoiceOpsCanary | null,
	serverId: string,
	reason: string | null,
): Promise<void> {
	if (canary === null || (reason !== null && UNCOUNTED_SESSION_REASONS.has(reason))) return;
	const side = canary.nodes.includes(serverId) ? 'canary' : 'fleet';
	await bump(kv, `${side}_ended`);
	if (reason !== null && FAILED_SESSION_REASONS.has(reason)) await bump(kv, `${side}_failed`);
}

export async function markVoiceOpsCanaryNodeStopping(
	kv: Pick<IKVProvider, 'setex'>,
	canary: VoiceOpsCanary | null,
	serverId: string,
): Promise<void> {
	if (canary === null || !canary.nodes.includes(serverId)) return;
	await kv.setex(`${CANARY_STOPPING_PREFIX}:${serverId}`, CANARY_STOPPING_TTL_S, '1');
}

export async function recordVoiceOpsCanaryNodeRestart(
	kv: Pick<IKVProvider, 'incr' | 'expire' | 'getdel'>,
	canary: VoiceOpsCanary | null,
	serverId: string,
): Promise<void> {
	if (canary === null || !canary.nodes.includes(serverId)) return;
	if ((await kv.getdel(`${CANARY_STOPPING_PREFIX}:${serverId}`)) !== null) return;
	await bump(kv, 'canary_crashes');
}

async function readVoiceOpsCanaryHealth(kv: Pick<IKVProvider, 'mget'>): Promise<VoiceOpsCanaryHealth> {
	const raw = await kv.mget(...CANARY_HEALTH_FIELDS.map(canaryHealthKey));
	const count = (index: number) => {
		const value = Number(raw[index] ?? 0);
		return Number.isSafeInteger(value) && value > 0 ? value : 0;
	};
	return {
		canaryEnded: count(0),
		canaryFailed: count(1),
		fleetEnded: count(2),
		fleetFailed: count(3),
		canaryCrashes: count(4),
	};
}

async function resetVoiceOpsCanaryHealth(kv: Pick<IKVProvider, 'del'>): Promise<void> {
	await kv.del(...CANARY_HEALTH_FIELDS.map(canaryHealthKey));
}

function failedPermille(failed: number, ended: number): number {
	return ended === 0 ? 0 : Math.floor((Math.min(failed, ended) * PERMILLE) / ended);
}

function voiceOpsCanaryHealthGuard(
	canary: VoiceOpsCanary,
	health: VoiceOpsCanaryHealth,
): VoiceOpsCanaryGuardTrip | null {
	if (health.canaryCrashes > 0) {
		const nodes = Math.max(1, canary.nodes.length);
		return {reason: 'crashes', permille: Math.min(PERMILLE, Math.floor((health.canaryCrashes * PERMILLE) / nodes))};
	}
	if (health.canaryEnded < VOICE_OPS_CANARY_SESSION_SAMPLE_MIN) return null;
	const canaryPermille = failedPermille(health.canaryFailed, health.canaryEnded);
	const baseline =
		health.fleetEnded < VOICE_OPS_CANARY_SESSION_SAMPLE_MIN ? 0 : failedPermille(health.fleetFailed, health.fleetEnded);
	if (canaryPermille - baseline >= canary.guard.failure_permille) {
		return {reason: 'sessions', permille: canaryPermille};
	}
	return null;
}

function voiceOpsCanaryGuard(
	canary: VoiceOpsCanary,
	jobs: ReadonlyArray<Pick<VoiceOpsJob, 'spec' | 'counters'>>,
): VoiceOpsCanaryGuardTrip | null {
	let moved = 0;
	let fellBack = 0;
	let settled = 0;
	let failed = 0;
	for (const job of jobs) {
		if (!job.spec.canary) continue;
		moved += job.counters.participants_moved;
		fellBack += job.counters.fell_back;
		settled += job.counters.rooms_done + job.counters.rooms_failed;
		failed += job.counters.rooms_failed;
	}
	const fellBackPermille = moved + fellBack === 0 ? 0 : Math.floor((fellBack * PERMILLE) / (moved + fellBack));
	if (fellBackPermille >= canary.guard.fell_back_permille) return {reason: 'fell_back', permille: fellBackPermille};
	const failurePermille = settled === 0 ? 0 : Math.floor((failed * PERMILLE) / settled);
	if (failurePermille >= canary.guard.failure_permille) return {reason: 'failures', permille: failurePermille};
	return null;
}

type VoiceOpsCanaryNodeOutcome = (typeof VOICE_OPS_CANARY_NODE_OUTCOMES)[number];

export interface VoiceOpsCanaryAbort {
	nodes: Array<{serverId: string; outcome: VoiceOpsCanaryNodeOutcome; jobId: string | null}>;
}

interface PolicyDeps {
	config: Pick<VoiceOpsConfig, 'read' | 'write'>;
	kvClient: Pick<IKVProvider, 'get' | 'set' | 'setnx' | 'mget' | 'del'>;
	service: Pick<VoiceOpsService, 'drain' | 'drainState' | 'cancel' | 'canaryFill' | 'autobalance' | 'patchNode'>;
	now: () => number;
}

async function writeMeta(deps: PolicyDeps, key: string, meta: VoiceOpsPolicyMeta): Promise<void> {
	await deps.kvClient.set(key, serializeVoiceOpsPolicyMeta(meta));
}

export async function readVoiceOpsPolicyMeta(
	kvClient: Pick<IKVProvider, 'get'>,
	key: string,
): Promise<VoiceOpsPolicyMeta | null> {
	return parseVoiceOpsPolicyMeta(await kvClient.get(key));
}

export async function setVoiceOpsCanary(
	deps: PolicyDeps,
	canary: VoiceOpsCanary,
	context: VoiceOpsRequestContext,
	by: string,
): Promise<{meta: VoiceOpsPolicyMeta; fillJobId: string | null}> {
	const previous = await readVoiceOpsPolicyMeta(deps.kvClient, VOICE_OPS_CANARY_META_KEY);
	const version = (previous?.version ?? 0) + 1;
	const before = (await deps.config.read(true)).canary;
	const fill = canary.fill_rooms ? await deps.service.canaryFill(canary, `canary_fill_${version}`, context) : null;
	const meta: VoiceOpsPolicyMeta = {
		version,
		by,
		at: deps.now(),
		jobId: fill?.job?.jobId ?? null,
		state: 'running',
		cause: null,
	};
	const replaced = before !== null && previous?.state === 'running' ? previous.jobId : null;
	try {
		await resetVoiceOpsCanaryHealth(deps.kvClient);
		await deps.config.write(VOICE_OPS_CANARY_KEY, canary);
		await writeMeta(deps, VOICE_OPS_CANARY_META_KEY, meta);
		if (replaced !== null && replaced !== meta.jobId) await cancelFill(deps, replaced);
	} catch (error) {
		const created = fill !== null && !fill.existing ? fill.job : null;
		if (created !== null) await deps.service.cancel(created.jobId, false).catch(() => null);
		await deps.config.write(VOICE_OPS_CANARY_KEY, before).catch(() => null);
		await (previous === null
			? deps.kvClient.del(VOICE_OPS_CANARY_META_KEY)
			: writeMeta(deps, VOICE_OPS_CANARY_META_KEY, previous)
		).catch(() => null);
		throw error;
	}
	return {meta, fillJobId: meta.jobId};
}

async function cancelFill(deps: PolicyDeps, jobId: string): Promise<void> {
	try {
		await deps.service.cancel(jobId, true);
	} catch (error) {
		if (error instanceof VoiceOpsConflictError && error.code === 'job_state') return;
		throw error;
	}
}

export async function promoteVoiceOpsCanary(deps: PolicyDeps, by: string): Promise<VoiceOpsCanary | null> {
	const config = await deps.config.read(true);
	const canary = config.canary;
	if (canary === null) return null;
	const previous = await readVoiceOpsPolicyMeta(deps.kvClient, VOICE_OPS_CANARY_META_KEY);
	if (previous?.state !== 'running') return null;
	await deps.config.write(VOICE_OPS_CANARY_KEY, null);
	await writeMeta(deps, VOICE_OPS_CANARY_META_KEY, {
		version: (previous?.version ?? 0) + 1,
		by,
		at: deps.now(),
		jobId: previous?.jobId ?? null,
		state: 'promoted',
		cause: null,
	});
	return canary;
}

export async function abortVoiceOpsCanary(
	deps: PolicyDeps,
	context: VoiceOpsRequestContext,
	by: string,
	cause: string | null,
): Promise<{canary: VoiceOpsCanary; result: VoiceOpsCanaryAbort} | null> {
	const config = await deps.config.read(true);
	const canary = config.canary;
	if (canary === null) return null;
	const previous = await readVoiceOpsPolicyMeta(deps.kvClient, VOICE_OPS_CANARY_META_KEY);
	const version = (previous?.version ?? 0) + 1;
	if (previous?.jobId != null) {
		await deps.service.cancel(previous.jobId, true).catch(() => null);
	}
	const nodes: VoiceOpsCanaryAbort['nodes'] = [];
	const uncontained: Array<string> = [];
	for (const serverId of canary.nodes) {
		const {node, contained} = await evacuateCanaryNode(deps, serverId, version, context);
		nodes.push(node);
		if (!contained) uncontained.push(serverId);
	}
	await deps.config.write(
		VOICE_OPS_CANARY_KEY,
		uncontained.length === 0 ? null : {...canary, nodes: uncontained, weight_percent: 0, fill_rooms: false},
	);
	await writeMeta(deps, VOICE_OPS_CANARY_META_KEY, {
		version,
		by,
		at: deps.now(),
		jobId: previous?.jobId ?? null,
		state: 'aborted',
		cause,
	});
	return {canary, result: {nodes}};
}

async function evacuateCanaryNode(
	deps: PolicyDeps,
	serverId: string,
	version: number,
	context: VoiceOpsRequestContext,
): Promise<{node: VoiceOpsCanaryAbort['nodes'][number]; contained: boolean}> {
	const actionId = `canary_abort_${version}_${serverId}`.replace(/[^A-Za-z0-9_-]/g, '_').slice(0, 64);
	let adminState: VoiceOpsAdminState | null = null;
	try {
		const current = await deps.service.drainState(serverId);
		adminState = current.adminState;
		if (adminState === 'draining') {
			return {node: {serverId, outcome: 'evacuating', jobId: current.drainJobId}, contained: true};
		}
		if (adminState === 'drained' || adminState === 'maintenance') {
			return {node: {serverId, outcome: 'unchanged', jobId: null}, contained: true};
		}
	} catch (error) {
		if (error instanceof VoiceOpsConflictError && error.code === 'unknown_node') {
			Logger.warn({serverId}, 'fluxer_voice canary server is gone');
			return {node: {serverId, outcome: 'failed', jobId: null}, contained: true};
		}
		Logger.warn({serverId, error}, 'fluxer_voice canary server state unreadable');
	}
	let storable = true;
	try {
		const moved = await deps.service.drain(
			serverId,
			{mode: 'move', deadline_s: VOICE_OPS_CANARY_ABORT_DEADLINE_S, on_deadline: 'rejoin', action_id: actionId},
			context,
		);
		return {node: {serverId, outcome: 'evacuating', jobId: moved.job?.jobId ?? null}, contained: true};
	} catch (error) {
		if (error instanceof VoiceOpsConflictError && error.code === 'unknown_node') {
			Logger.warn({serverId}, 'fluxer_voice canary server is gone');
			return {node: {serverId, outcome: 'failed', jobId: null}, contained: true};
		}
		storable = !(error instanceof VoiceOpsTablesMissingError);
		Logger.warn({serverId, error}, 'fluxer_voice canary evacuation not started');
	}
	if (adminState === 'cordoned') {
		return {node: {serverId, outcome: 'unchanged', jobId: null}, contained: true};
	}
	if (storable) {
		try {
			const waited = await deps.service.drain(
				serverId,
				{mode: 'wait', action_id: `${actionId}_w`.slice(0, 64)},
				context,
			);
			return {node: {serverId, outcome: 'cordoned', jobId: waited.job?.jobId ?? null}, contained: true};
		} catch (error) {
			Logger.warn({serverId, error}, 'fluxer_voice canary waiting drain not started');
		}
	}
	try {
		await deps.service.patchNode(serverId, {state: 'cordoned'}, context);
		return {node: {serverId, outcome: 'cordoned', jobId: null}, contained: true};
	} catch (error) {
		Logger.warn({serverId, error}, 'fluxer_voice canary cordon failed');
		return {node: {serverId, outcome: 'failed', jobId: null}, contained: false};
	}
}

export async function setVoiceOpsAutobalance(
	deps: PolicyDeps,
	policy: VoiceOpsAutobalance,
	by: string,
): Promise<VoiceOpsPolicyMeta> {
	const previous = await readVoiceOpsPolicyMeta(deps.kvClient, VOICE_OPS_AUTOBALANCE_META_KEY);
	await deps.config.write(VOICE_OPS_AUTOBALANCE_KEY, policy);
	const meta: VoiceOpsPolicyMeta = {
		version: (previous?.version ?? 0) + 1,
		by,
		at: deps.now(),
		jobId: previous?.jobId ?? null,
		state: 'set',
		cause: null,
	};
	await writeMeta(deps, VOICE_OPS_AUTOBALANCE_META_KEY, meta);
	return meta;
}

export async function runVoiceOpsAutobalance(deps: PolicyDeps): Promise<string | null> {
	const policy = (await deps.config.read(true)).autobalance;
	if (policy === null || !policy.enabled) return null;
	const meta = await readVoiceOpsPolicyMeta(deps.kvClient, VOICE_OPS_AUTOBALANCE_META_KEY);
	const version = meta?.version ?? 0;
	const slot = Math.floor(deps.now() / (policy.interval_s * 1000));
	const claimed = await deps.kvClient.setnx(
		`${AUTOBALANCE_SLOT_PREFIX}:${version}:${slot}`,
		String(deps.now()),
		policy.interval_s * 2,
	);
	if (!claimed) return null;
	const cause = `autobalance:v${version}:${meta?.by ?? 'unknown'}`;
	const actionId = `autobalance_${version}_${slot}`.slice(0, 64);
	try {
		const preview = await deps.service.autobalance(policy, cause, actionId, true);
		if (preview.plan.rooms.length === 0) return null;
		const result = await deps.service.autobalance(policy, cause, actionId);
		const jobId = result.job?.jobId ?? null;
		if (jobId !== null && meta !== null) {
			await writeMeta(deps, VOICE_OPS_AUTOBALANCE_META_KEY, {...meta, jobId});
		}
		return jobId;
	} catch (error) {
		if (error instanceof VoiceOpsConflictError) {
			Logger.info({code: error.code}, 'fluxer_voice autobalance skipped');
			return null;
		}
		throw error;
	}
}

export async function guardVoiceOpsCanary(
	deps: PolicyDeps,
	jobs: () => Promise<Array<VoiceOpsJob>>,
): Promise<VoiceOpsCanaryGuardTrip | null> {
	const canary = (await deps.config.read(true)).canary;
	if (canary === null) return null;
	const meta = await readVoiceOpsPolicyMeta(deps.kvClient, VOICE_OPS_CANARY_META_KEY);
	const since = meta?.at ?? 0;
	const trip =
		voiceOpsCanaryGuard(
			canary,
			(await jobs()).filter((job) => job.createdAt >= since),
		) ?? voiceOpsCanaryHealthGuard(canary, await readVoiceOpsCanaryHealth(deps.kvClient));
	if (trip === null) return null;
	const cause = `canary_guard:${trip.reason}:${trip.permille}`;
	await abortVoiceOpsCanary(
		deps,
		{
			actor: {kind: 'system', cause: `${cause}:v${meta?.version ?? 0}`},
			reason: 'The canary guard tripped',
			includeDm: true,
		},
		'system',
		cause,
	);
	return trip;
}
