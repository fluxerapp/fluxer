// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import {Logger} from '@app/api/Logger';
import type {VoiceOpsPlannedRoom, VoiceOpsPlannedTarget} from '@app/api/voice/ops/VoiceOpsPlanner';
import type {VoiceOpsRoomJobKind} from '@app/api/voice/ops/VoiceOpsRoomSteps';
import {
	VOICE_OPS_JOB_BUCKETS,
	type VoiceOpsBreakerReason,
	type VoiceOpsDrainMode,
	type VoiceOpsGranularity,
	type VoiceOpsJobKind,
	type VoiceOpsJobOrigin,
	type VoiceOpsJobState,
	type VoiceOpsLegacyMode,
	type VoiceOpsOnDeadline,
	type VoiceOpsPace,
	type VoiceOpsRoomOutcome,
	type VoiceOpsRoomStep,
} from '@fluxer/constants/src/VoiceOpsConstants';
import type {
	VoiceOpsBand,
	VoiceOpsScope,
	VoiceOpsSelector,
	VoiceOpsTarget,
} from '@fluxer/schema/src/domains/voice/VoiceOpsSchemas';
import {extractTimestamp} from '@fluxer/snowflake/src/SnowflakeUtils';

export const VOICE_OPS_ROW_TTL_SECONDS = 90 * 24 * 60 * 60;
export const VOICE_OPS_ACTION_LEASE_SECONDS = 5 * 60;
export const VOICE_OPS_JOB_LEASE_TTL_SECONDS = 15;
export const VOICE_OPS_JOB_LEASE_RENEW_MS = 5_000;
const ACTION_CLAIM_ATTEMPTS = 3;

export interface VoiceOpsJobOptions {
	legacy: VoiceOpsLegacyMode;
	deadlineS: number | null;
	onDeadline: VoiceOpsOnDeadline;
	pace: VoiceOpsPace;
	follow: boolean;
	allowLowerBounds: boolean;
	allowModeChange: boolean;
	spanTtlS: number;
	includeDm: boolean;
	finishInFlight: boolean;
}

export interface VoiceOpsJobSpec {
	kind: VoiceOpsJobKind;
	granularity: VoiceOpsGranularity;
	selector: VoiceOpsSelector | null;
	target: VoiceOpsTarget | null;
	scope: VoiceOpsScope | null;
	band: VoiceOpsBand | null;
	maxMoves: number | null;
	options: VoiceOpsJobOptions;
	drain: {serverId: string; regionId: string; mode: VoiceOpsDrainMode} | null;
	canary: boolean;
	revertOf: string | null;
}

export interface VoiceOpsJobCounters {
	rooms_total: number;
	rooms_done: number;
	rooms_failed: number;
	rooms_skipped: number;
	participants_moved: number;
	legacy_moved: number;
	fell_back: number;
	fresh_groups: number;
}

interface VoiceOpsBreakerState {
	reason: VoiceOpsBreakerReason;
	percent: number;
	at: number;
	target?: string;
}

export interface VoiceOpsJob {
	jobId: string;
	kind: VoiceOpsJobKind;
	state: VoiceOpsJobState;
	origin: VoiceOpsJobOrigin;
	actorId: string | null;
	actorCause: string | null;
	reason: string;
	actionId: string | null;
	spec: VoiceOpsJobSpec;
	counters: VoiceOpsJobCounters;
	breaker: VoiceOpsBreakerState | null;
	fence: number;
	deadlineAt: number | null;
	createdAt: number;
	updatedAt: number;
	finishedAt: number | null;
	version: number;
}

interface VoiceOpsMovedParticipant {
	user_id: string;
	conn: string;
	from: string;
	to: string;
}

interface VoiceOpsRoomDetail {
	kind: VoiceOpsRoomJobKind | 'collapse';
	handHome: boolean;
	handHomeAttempts: number;
	rounds: number;
	retried: Array<string>;
	legacyQueued: Array<string>;
	inFlight: Record<string, number>;
	seamless: number;
	fellBack: number;
	freshGroup: boolean;
	legacyRoom: boolean;
	replaceEpoch?: number;
	legacyTries?: Record<string, {count: number; at: number}>;
	legacyClosed?: Record<string, {count: number; at: number}>;
	startedAt: number | null;
	abortReason: string | null;
	prepared: {hpkePublicKey: string; linkGeneration: number} | null;
	load: {sessions: number; ingressBps: number; egressBps: number};
}

export interface VoiceOpsJobRoom {
	jobId: string;
	room: string;
	source: string;
	sourceRegion: string;
	targets: Array<VoiceOpsPlannedTarget>;
	target: string | null;
	targetRegion: string | null;
	step: VoiceOpsRoomStep;
	stepAt: number;
	attempts: number;
	moveId: string;
	topologyEpoch: number | null;
	participants: Array<string> | null;
	moved: Array<VoiceOpsMovedParticipant>;
	outcome: VoiceOpsRoomOutcome | null;
	lockedBy: string | null;
	detail: VoiceOpsRoomDetail;
	version: number;
}

export function voiceOpsJobBucket(jobId: string): number {
	return Number(BigInt(jobId) % BigInt(VOICE_OPS_JOB_BUCKETS));
}

export function emptyVoiceOpsCounters(): VoiceOpsJobCounters {
	return {
		rooms_total: 0,
		rooms_done: 0,
		rooms_failed: 0,
		rooms_skipped: 0,
		participants_moved: 0,
		legacy_moved: 0,
		fell_back: 0,
		fresh_groups: 0,
	};
}

function emptyVoiceOpsRoomDetail(
	kind: VoiceOpsRoomDetail['kind'],
	handHome: boolean,
	load: VoiceOpsRoomDetail['load'] = {sessions: 0, ingressBps: 0, egressBps: 0},
): VoiceOpsRoomDetail {
	return {
		kind,
		handHome,
		handHomeAttempts: 0,
		rounds: 0,
		retried: [],
		legacyQueued: [],
		inFlight: {},
		seamless: 0,
		fellBack: 0,
		freshGroup: false,
		legacyRoom: false,
		startedAt: null,
		abortReason: null,
		prepared: null,
		load,
	};
}

export function voiceOpsJobRoom(jobId: string, room: VoiceOpsPlannedRoom, now: number): VoiceOpsJobRoom {
	return {
		jobId,
		room: room.room,
		source: room.source,
		sourceRegion: room.sourceRegion,
		targets: room.targets,
		target: null,
		targetRegion: null,
		step: 'planned',
		stepAt: now,
		attempts: 0,
		moveId: randomUUID(),
		topologyEpoch: null,
		participants: room.participants,
		moved: [],
		outcome: null,
		lockedBy: null,
		detail: emptyVoiceOpsRoomDetail(room.kind, room.handHome, {
			sessions: room.seamless + room.legacy,
			ingressBps: room.ingressBps,
			egressBps: room.egressBps,
		}),
		version: 1,
	};
}

export interface VoiceOpsSkippedRoom {
	room: string;
	source: string;
	sourceRegion: string;
	kind: VoiceOpsRoomDetail['kind'];
	participants: Array<string> | null;
	reason: string;
}

export function voiceOpsSkippedJobRoom(jobId: string, skipped: VoiceOpsSkippedRoom, now: number): VoiceOpsJobRoom {
	return {
		jobId,
		room: skipped.room,
		source: skipped.source,
		sourceRegion: skipped.sourceRegion,
		targets: [],
		target: null,
		targetRegion: null,
		step: 'aborted',
		stepAt: now,
		attempts: 0,
		moveId: randomUUID(),
		topologyEpoch: null,
		participants: skipped.participants,
		moved: [],
		outcome: skipped.reason === 'locked' ? 'locked' : 'skipped',
		lockedBy: null,
		detail: {...emptyVoiceOpsRoomDetail(skipped.kind, false), abortReason: skipped.reason},
		version: 1,
	};
}

export class VoiceOpsTablesMissingError extends Error {
	constructor() {
		super('The voice operations tables do not exist yet');
		this.name = 'VoiceOpsTablesMissingError';
	}
}

export class VoiceOpsActionTakenError extends Error {
	constructor(readonly jobId: string) {
		super('The action already created a voice operations job');
		this.name = 'VoiceOpsActionTakenError';
	}
}

export interface VoiceOpsActionRows {
	insert(actionId: string, jobId: string): Promise<boolean>;
	holder(actionId: string): Promise<string | null>;
	replace(actionId: string, from: string, to: string): Promise<boolean>;
	release(actionId: string, jobId: string): Promise<void>;
}

function voiceOpsActionLeaseExpired(holderJobId: string, now: number): boolean {
	const createdAt = extractTimestamp(holderJobId);
	return Number.isNaN(createdAt) || now - createdAt >= VOICE_OPS_ACTION_LEASE_SECONDS * 1000;
}

async function claimVoiceOpsAction(
	actions: VoiceOpsActionRows,
	jobs: Pick<VoiceOpsJobStore, 'get'>,
	actionId: string,
	jobId: string,
	now: number,
): Promise<void> {
	let holder: string | null = null;
	for (let attempt = 0; attempt < ACTION_CLAIM_ATTEMPTS; attempt += 1) {
		if (await actions.insert(actionId, jobId)) return;
		holder = await actions.holder(actionId);
		if (holder === null) continue;
		if (holder === jobId) return;
		if ((await jobs.get(holder)) !== null || !voiceOpsActionLeaseExpired(holder, now)) {
			throw new VoiceOpsActionTakenError(holder);
		}
		if (await actions.replace(actionId, holder, jobId)) return;
	}
	throw new VoiceOpsActionTakenError(holder ?? jobId);
}

export async function createVoiceOpsJobWithAction(
	actions: VoiceOpsActionRows,
	jobs: Pick<VoiceOpsJobStore, 'get'>,
	job: VoiceOpsJob,
	now: number,
	write: () => Promise<void>,
): Promise<void> {
	const actionId = job.actionId;
	if (actionId === null) return write();
	await claimVoiceOpsAction(actions, jobs, actionId, job.jobId, now);
	try {
		await write();
	} catch (error) {
		try {
			await actions.release(actionId, job.jobId);
		} catch (releaseError) {
			Logger.warn(
				{
					actionId,
					jobId: job.jobId,
					error: releaseError instanceof Error ? releaseError.message : String(releaseError),
				},
				'Voice operations action row outlived its failed job until its lease ends',
			);
		}
		throw error;
	}
}

const CASSANDRA_INVALID_REQUEST = 0x2200;

export function isMissingVoiceOpsTable(error: unknown): boolean {
	if (!(error instanceof Error)) return false;
	const code = (error as Error & {code?: unknown}).code;
	return code === CASSANDRA_INVALID_REQUEST && /unconfigured table/i.test(error.message);
}

export interface VoiceOpsJobPage {
	jobs: Array<VoiceOpsJob>;
	next: string | null;
}

export interface VoiceOpsJobStore {
	create(job: VoiceOpsJob, rooms: ReadonlyArray<VoiceOpsJobRoom>, now: number): Promise<void>;
	get(jobId: string): Promise<VoiceOpsJob | null>;
	byAction(actionId: string): Promise<VoiceOpsJob | null>;
	drainsOf(serverId: string, limit: number): Promise<Array<VoiceOpsJob>>;
	page(before: string | null, limit: number): Promise<VoiceOpsJobPage>;
	update(job: VoiceOpsJob): Promise<boolean>;
	rooms(jobId: string): Promise<Array<VoiceOpsJobRoom>>;
	addRoom(room: VoiceOpsJobRoom): Promise<boolean>;
	updateRoom(room: VoiceOpsJobRoom): Promise<boolean>;
}
