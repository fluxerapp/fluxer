// SPDX-License-Identifier: AGPL-3.0-or-later

import {DeferredCounter, DeferredHistogram, DeferredLabeledGauge} from '@app/api/voice/DeferredMetrics';
import type {VoiceOpsJob, VoiceOpsJobRoom} from '@app/api/voice/ops/VoiceOpsJobModel';
import {isTerminalVoiceOpsRoomStep} from '@app/api/voice/ops/VoiceOpsRoomSteps';
import {
	VOICE_OPS_BREAKER_REASONS,
	VOICE_OPS_JOB_KINDS,
	VOICE_OPS_JOB_STATES,
	VOICE_OPS_ROOM_STEPS,
	VOICE_OPS_TERMINAL_JOB_STATES,
	VOICE_OPS_TOPOLOGY_PURPOSES,
	type VoiceOpsJobKind,
	type VoiceOpsJobState,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {VoiceRoomTopology} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';

const JOBS = 'fluxer_api_voice_ops_jobs';
const ROOM_STEPS = 'fluxer_api_voice_ops_room_steps_total';
const ROOM_MOVE_SECONDS = 'fluxer_api_voice_ops_room_move_seconds';
const BREAKER_TRIPS = 'fluxer_api_voice_ops_breaker_trips_total';
const PLACEMENT_DECISIONS = 'fluxer_api_voice_ops_placement_decisions_total';
const LOCK_CONTENTION = 'fluxer_api_voice_ops_lock_contention_total';
const TOPOLOGY_CAS_CONFLICTS = 'fluxer_api_voice_ops_topology_cas_conflicts_total';
const PARTICIPANTS = 'fluxer_api_voice_ops_participants_total';
const SPANNED_ROOMS = 'fluxer_api_voice_topology_spanned_rooms';
const CONTROL_REQUESTS = 'fluxer_api_voice_ops_control_requests_total';
const EVENTS_GATED = 'fluxer_api_voice_ops_events_gated_total';
const SWEEP_CLOSED = 'fluxer_api_voice_ops_sweep_closed_total';
const TOPOLOGY_REPAIRS = 'fluxer_api_voice_ops_topology_repairs_total';
const LEGACY_REPLACES = 'fluxer_api_voice_ops_legacy_replaces_total';
const ROOM_STEP_AGE = 'fluxer_api_voice_ops_room_step_age_seconds';
const BREAKER_PAUSED_JOBS = 'fluxer_api_voice_ops_breaker_paused_jobs';
const SPAN_AGE = 'fluxer_api_voice_topology_span_age_seconds';
const SPAN_OVERDUE = 'fluxer_api_voice_topology_span_overdue_seconds';
const MOVES_ENABLED = 'fluxer_api_voice_ops_moves_enabled';
const EVACUATIONS = 'fluxer_api_voice_ops_evacuations_total';
const DRAIN_ETA = 'fluxer_api_voice_ops_drain_eta_seconds';
const DRAIN_ROOMS_REMAINING = 'fluxer_api_voice_ops_drain_rooms_remaining';

const MOVE_BUCKETS = [1, 2, 5, 10, 20, 30, 60, 120, 300, 600, 1800];

export const voiceOpsJobs = new DeferredLabeledGauge(JOBS, 'Voice operations jobs by kind and state');
export const voiceOpsRoomStepsTotal = new DeferredCounter(ROOM_STEPS, 'Room move steps finished, by step and outcome');
export const voiceOpsRoomMoveSeconds = new DeferredHistogram(
	ROOM_MOVE_SECONDS,
	'Time from the start of a room move to its terminal step',
	MOVE_BUCKETS,
);
export const voiceOpsBreakerTripsTotal = new DeferredCounter(BREAKER_TRIPS, 'Jobs paused by the breaker, by reason');
export const voiceOpsPlacementDecisionsTotal = new DeferredCounter(
	PLACEMENT_DECISIONS,
	'Placement decisions made by the scored placement, by source and outcome',
);
export const voiceOpsLockContentionTotal = new DeferredCounter(
	LOCK_CONTENTION,
	'Room move lock attempts that found the room locked by another job',
);
export const voiceOpsTopologyCasConflictsTotal = new DeferredCounter(
	TOPOLOGY_CAS_CONFLICTS,
	'Room topology writes that lost a compare and set',
);
export const voiceOpsParticipantsTotal = new DeferredCounter(
	PARTICIPANTS,
	'Participants a job asked a node to move, by client class',
);
export const voiceTopologySpannedRooms = new DeferredLabeledGauge(
	SPANNED_ROOMS,
	'Rooms spanning more than one voice server, by purpose',
);
export const voiceOpsControlRequestsTotal = new DeferredCounter(
	CONTROL_REQUESTS,
	'Migration control calls from the API to voice nodes, by method and outcome',
);
export const voiceOpsEventsGatedTotal = new DeferredCounter(
	EVENTS_GATED,
	'fluxer_voice participant events dropped by the topology and owner epoch gate, by reason',
);
export const voiceOpsSweepClosedTotal = new DeferredCounter(
	SWEEP_CLOSED,
	'Sessions and voice states the owner aware sweep removed, by kind',
);
export const voiceOpsTopologyRepairsTotal = new DeferredCounter(
	TOPOLOGY_REPAIRS,
	'Room topologies forgotten, collapsed, transferred to a surviving node or kept for an operator after a node lost the room, by outcome',
);
export const voiceOpsLegacyReplacesTotal = new DeferredCounter(
	LEGACY_REPLACES,
	'Legacy participants moved by a gateway voice server replace instead of a rejoin, by outcome',
);

export const voiceOpsMovesEnabled = new DeferredLabeledGauge(
	MOVES_ENABLED,
	'1 while calls may be moved between voice servers, 0 while the moves switch is off or its key is missing',
);
export const voiceOpsEvacuationsTotal = new DeferredCounter(
	EVACUATIONS,
	'Requests from stopping voice nodes to move their calls away, by outcome',
);

export const voiceOpsDrainEtaSeconds = new DeferredLabeledGauge(
	DRAIN_ETA,
	'Estimated seconds until a live drain job has moved its last room, or until its deadline for a waiting drain, by server',
);
export const voiceOpsDrainRoomsRemaining = new DeferredLabeledGauge(
	DRAIN_ROOMS_REMAINING,
	'Rooms a live move drain job has not settled yet, by server',
);

export const voiceOpsRoomStepAgeSeconds = new DeferredLabeledGauge(
	ROOM_STEP_AGE,
	'Age of the oldest room in each working step of a running or cancelling job',
);
export const voiceOpsBreakerPausedJobs = new DeferredLabeledGauge(
	BREAKER_PAUSED_JOBS,
	'Jobs the breaker paused that are still paused, by breaker reason',
);
export const voiceTopologySpanAgeSeconds = new DeferredLabeledGauge(
	SPAN_AGE,
	'Age of the oldest satellite of a spanned room, by purpose',
);
export const voiceTopologySpanOverdueSeconds = new DeferredLabeledGauge(
	SPAN_OVERDUE,
	'Time the most overdue spanned room has run past its span_until',
);

const STEP_AGE_JOB_STATES: ReadonlyArray<VoiceOpsJobState> = ['running', 'cancelling'];
const WORKING_ROOM_STEPS = VOICE_OPS_ROOM_STEPS.filter(
	(step) => step !== 'planned' && !isTerminalVoiceOpsRoomStep(step),
);

const LIVE_JOB_STATES = VOICE_OPS_JOB_STATES.filter(
	(state) => !(VOICE_OPS_TERMINAL_JOB_STATES as ReadonlyArray<VoiceOpsJobState>).includes(state),
);

export function voiceOpsJobGaugeValues(
	jobs: ReadonlyArray<{kind: VoiceOpsJobKind; state: VoiceOpsJobState}>,
): Map<string, number> {
	const values = new Map<string, number>();
	for (const kind of VOICE_OPS_JOB_KINDS) {
		for (const state of LIVE_JOB_STATES) values.set(`kind="${kind}",state="${state}"`, 0);
	}
	for (const job of jobs) {
		const key = `kind="${job.kind}",state="${job.state}"`;
		const count = values.get(key);
		if (count !== undefined) values.set(key, count + 1);
	}
	return values;
}

export function voiceTopologySpannedGaugeValues(records: ReadonlyArray<VoiceRoomTopology>): Map<string, number> {
	const values = new Map<string, number>(VOICE_OPS_TOPOLOGY_PURPOSES.map((purpose) => [`purpose="${purpose}"`, 0]));
	for (const record of records) {
		for (const purpose of new Set(record.satellites.map((satellite) => satellite.purpose))) {
			const key = `purpose="${purpose}"`;
			values.set(key, (values.get(key) ?? 0) + 1);
		}
	}
	return values;
}

export function voiceOpsRoomStepAgeGaugeValues(
	jobs: ReadonlyArray<{
		job: Pick<VoiceOpsJob, 'state'>;
		rooms: ReadonlyArray<Pick<VoiceOpsJobRoom, 'step' | 'stepAt'>>;
	}>,
	now: number,
): Map<string, number> {
	const values = new Map<string, number>(WORKING_ROOM_STEPS.map((step) => [`step="${step}"`, 0]));
	for (const {job, rooms} of jobs) {
		if (!STEP_AGE_JOB_STATES.includes(job.state)) continue;
		for (const room of rooms) {
			const key = `step="${room.step}"`;
			const current = values.get(key);
			if (current === undefined) continue;
			values.set(key, Math.max(current, Math.max(0, now - room.stepAt) / 1000));
		}
	}
	return values;
}

export function voiceOpsBreakerPausedGaugeValues(
	jobs: ReadonlyArray<Pick<VoiceOpsJob, 'state' | 'breaker'>>,
): Map<string, number> {
	const values = new Map<string, number>(VOICE_OPS_BREAKER_REASONS.map((reason) => [`reason="${reason}"`, 0]));
	for (const job of jobs) {
		if (job.state !== 'paused' || job.breaker === null) continue;
		const key = `reason="${job.breaker.reason}"`;
		values.set(key, (values.get(key) ?? 0) + 1);
	}
	return values;
}

export function voiceTopologySpanAgeGaugeValues(
	records: ReadonlyArray<VoiceRoomTopology>,
	now: number,
): Map<string, number> {
	const values = new Map<string, number>(VOICE_OPS_TOPOLOGY_PURPOSES.map((purpose) => [`purpose="${purpose}"`, 0]));
	for (const record of records) {
		for (const satellite of record.satellites) {
			const key = `purpose="${satellite.purpose}"`;
			values.set(key, Math.max(values.get(key) ?? 0, Math.max(0, now - satellite.since) / 1000));
		}
	}
	return values;
}

export function voiceTopologySpanOverdueGaugeValues(
	records: ReadonlyArray<VoiceRoomTopology>,
	now: number,
): Map<string, number> {
	let overdue = 0;
	for (const record of records) {
		if (record.satellites.length === 0 || record.span_until === undefined) continue;
		overdue = Math.max(overdue, Math.max(0, now - record.span_until) / 1000);
	}
	return new Map([['', overdue]]);
}

const DRAIN_LIVE_STATES: ReadonlyArray<VoiceOpsJobState> = ['planned', 'running', 'paused', 'cancelling'];

export function voiceOpsDrainGaugeValues(
	jobs: ReadonlyArray<Pick<VoiceOpsJob, 'kind' | 'state' | 'spec' | 'counters' | 'createdAt' | 'deadlineAt'>>,
	now: number,
): {eta: Map<string, number>; remaining: Map<string, number>} {
	const eta = new Map<string, number>();
	const remaining = new Map<string, number>();
	for (const job of jobs) {
		const drain = job.spec.drain;
		if (job.kind !== 'drain' || drain === null || !DRAIN_LIVE_STATES.includes(job.state)) continue;
		const key = `server_id="${drain.serverId}"`;
		const untilDeadline = job.deadlineAt === null ? null : Math.max(0, job.deadlineAt - now) / 1000;
		if (drain.mode === 'wait') {
			if (untilDeadline !== null) eta.set(key, untilDeadline);
			continue;
		}
		const {rooms_total, rooms_done, rooms_failed, rooms_skipped} = job.counters;
		const settled = rooms_done + rooms_failed + rooms_skipped;
		const left = Math.max(0, rooms_total - settled);
		remaining.set(key, left);
		if (left === 0) eta.set(key, 0);
		else if (settled > 0) eta.set(key, ((Math.max(0, now - job.createdAt) / settled) * left) / 1000);
		else if (untilDeadline !== null) eta.set(key, untilDeadline);
	}
	return {eta, remaining};
}
