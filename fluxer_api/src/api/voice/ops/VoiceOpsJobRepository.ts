// SPDX-License-Identifier: AGPL-3.0-or-later

import {executeConditional, fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import {Db, type DbOp} from '@app/api/database/CassandraTypes';
import type {
	VoiceOpsDrainByNodeRow,
	VoiceOpsJobActionRow,
	VoiceOpsJobRoomRow,
	VoiceOpsJobRow,
} from '@app/api/database/types/VoiceTypes';
import {Logger} from '@app/api/Logger';
import {VoiceOpsDrainsByNode, VoiceOpsJobActions, VoiceOpsJobRooms, VoiceOpsJobs} from '@app/api/Tables';
import {parseJsonRecord} from '@app/api/utils/JsonBoundaryUtils';
import {
	createVoiceOpsJobWithAction,
	isMissingVoiceOpsTable,
	VOICE_OPS_ROW_TTL_SECONDS,
	type VoiceOpsActionRows,
	type VoiceOpsJob,
	type VoiceOpsJobPage,
	type VoiceOpsJobRoom,
	type VoiceOpsJobStore,
	VoiceOpsTablesMissingError,
	voiceOpsJobBucket,
} from '@app/api/voice/ops/VoiceOpsJobModel';
import {
	VOICE_OPS_JOB_BUCKETS,
	VOICE_OPS_JOB_KINDS,
	VOICE_OPS_JOB_ORIGINS,
	VOICE_OPS_JOB_STATES,
	VOICE_OPS_ROOM_OUTCOMES,
	VOICE_OPS_ROOM_STEPS,
	type VoiceOpsJobKind,
	type VoiceOpsJobOrigin,
	type VoiceOpsJobState,
	type VoiceOpsRoomOutcome,
	type VoiceOpsRoomStep,
} from '@fluxer/constants/src/VoiceOpsConstants';

const GET_JOB_CQL = VoiceOpsJobs.selectCql({where: [VoiceOpsJobs.where.eq('bucket'), VoiceOpsJobs.where.eq('job_id')]});
const LIST_ROOMS_CQL = VoiceOpsJobRooms.selectCql({where: VoiceOpsJobRooms.where.eq('job_id')});
const GET_ACTION_CQL = VoiceOpsJobActions.selectCql({where: VoiceOpsJobActions.where.eq('action_id')});
const PAGE_QUERIES = new Map<string, ReturnType<typeof VoiceOpsJobs.select>>();
const DRAIN_QUERIES = new Map<number, ReturnType<typeof VoiceOpsDrainsByNode.select>>();

function bucketPageQuery(limit: number, bounded: boolean) {
	const key = `${limit}:${bounded}`;
	let query = PAGE_QUERIES.get(key);
	if (query === undefined) {
		query = VoiceOpsJobs.select({
			where: bounded
				? [VoiceOpsJobs.where.eq('bucket'), VoiceOpsJobs.where.lt('job_id', 'before_job_id')]
				: VoiceOpsJobs.where.eq('bucket'),
			orderBy: {col: 'job_id', direction: 'DESC'},
			limit,
		});
		PAGE_QUERIES.set(key, query);
	}
	return query;
}

function drainsQuery(limit: number) {
	let query = DRAIN_QUERIES.get(limit);
	if (query === undefined) {
		query = VoiceOpsDrainsByNode.select({
			where: VoiceOpsDrainsByNode.where.eq('server_id'),
			orderBy: {col: 'job_id', direction: 'DESC'},
			limit,
		});
		DRAIN_QUERIES.set(limit, query);
	}
	return query;
}

function compareDescending(left: bigint, right: bigint): number {
	if (left === right) return 0;
	return right > left ? 1 : -1;
}

function mergeVoiceOpsJobBuckets<T extends {job_id: bigint}>(
	buckets: ReadonlyArray<ReadonlyArray<T>>,
	limit: number,
): {rows: Array<T>; next: bigint | null} {
	let frontier: bigint | null = null;
	for (const rows of buckets) {
		const last = rows.at(-1);
		if (rows.length < limit || last === undefined) continue;
		if (frontier === null || last.job_id > frontier) frontier = last.job_id;
	}
	const merged = buckets
		.flat()
		.filter((row) => frontier === null || row.job_id >= frontier)
		.sort((left, right) => compareDescending(left.job_id, right.job_id));
	if (merged.length > limit) {
		const rows = merged.slice(0, limit);
		return {rows, next: rows.at(-1)?.job_id ?? null};
	}
	return {rows: merged, next: frontier};
}

function oneOf<T extends string>(values: ReadonlyArray<T>, value: string): value is T {
	return (values as ReadonlyArray<string>).includes(value);
}

function json<T>(text: string | null): T | null {
	if (text === null) return null;
	try {
		return JSON.parse(text) as T;
	} catch {
		return null;
	}
}

function voiceOpsJobToRow(job: VoiceOpsJob): VoiceOpsJobRow {
	return {
		bucket: voiceOpsJobBucket(job.jobId),
		job_id: BigInt(job.jobId),
		kind: job.kind,
		state: job.state,
		origin: job.origin,
		actor_id: job.actorId === null ? null : BigInt(job.actorId),
		actor_cause: job.actorCause,
		reason: job.reason,
		action_id: job.actionId,
		spec: JSON.stringify(job.spec),
		counters: JSON.stringify(job.counters),
		breaker: job.breaker === null ? null : JSON.stringify(job.breaker),
		fence: BigInt(job.fence),
		deadline_at: job.deadlineAt === null ? null : new Date(job.deadlineAt),
		created_at: new Date(job.createdAt),
		updated_at: new Date(job.updatedAt),
		finished_at: job.finishedAt === null ? null : new Date(job.finishedAt),
		version: BigInt(job.version),
	};
}

function voiceOpsJobFromRow(row: VoiceOpsJobRow): VoiceOpsJob | null {
	const spec = json<VoiceOpsJob['spec']>(row.spec);
	const counters = json<VoiceOpsJob['counters']>(row.counters);
	if (
		spec === null ||
		counters === null ||
		!oneOf<VoiceOpsJobKind>(VOICE_OPS_JOB_KINDS, row.kind) ||
		!oneOf<VoiceOpsJobState>(VOICE_OPS_JOB_STATES, row.state) ||
		!oneOf<VoiceOpsJobOrigin>(VOICE_OPS_JOB_ORIGINS, row.origin)
	) {
		return null;
	}
	return {
		jobId: row.job_id.toString(),
		kind: row.kind,
		state: row.state,
		origin: row.origin,
		actorId: row.actor_id === null ? null : row.actor_id.toString(),
		actorCause: row.actor_cause,
		reason: row.reason,
		actionId: row.action_id,
		spec,
		counters,
		breaker: json<VoiceOpsJob['breaker']>(row.breaker),
		fence: Number(row.fence),
		deadlineAt: row.deadline_at?.getTime() ?? null,
		createdAt: row.created_at.getTime(),
		updatedAt: row.updated_at.getTime(),
		finishedAt: row.finished_at?.getTime() ?? null,
		version: Number(row.version),
	};
}

function voiceOpsJobRoomToRow(room: VoiceOpsJobRoom): VoiceOpsJobRoomRow {
	return {
		job_id: BigInt(room.jobId),
		room: room.room,
		source: room.source,
		source_region: room.sourceRegion,
		targets: JSON.stringify(room.targets),
		target: room.target,
		target_region: room.targetRegion,
		step: room.step,
		step_at: new Date(room.stepAt),
		attempts: room.attempts,
		move_id: room.moveId,
		topology_epoch: room.topologyEpoch === null ? null : BigInt(room.topologyEpoch),
		participants: room.participants === null ? null : JSON.stringify(room.participants),
		moved: JSON.stringify(room.moved),
		outcome: room.outcome,
		locked_by: room.lockedBy,
		detail: JSON.stringify(room.detail),
		updated_at: new Date(),
		version: BigInt(room.version),
	};
}

function voiceOpsJobRoomFromRow(row: VoiceOpsJobRoomRow): VoiceOpsJobRoom | null {
	const targets = json<VoiceOpsJobRoom['targets']>(row.targets);
	const detail = row.detail === null ? null : parseJsonRecord(row.detail);
	if (targets === null || detail === null || !oneOf<VoiceOpsRoomStep>(VOICE_OPS_ROOM_STEPS, row.step)) return null;
	const outcome = row.outcome;
	if (outcome !== null && !oneOf<VoiceOpsRoomOutcome>(VOICE_OPS_ROOM_OUTCOMES, outcome)) return null;
	return {
		jobId: row.job_id.toString(),
		room: row.room,
		source: row.source,
		sourceRegion: row.source_region,
		targets,
		target: row.target,
		targetRegion: row.target_region,
		step: row.step,
		stepAt: row.step_at.getTime(),
		attempts: row.attempts,
		moveId: row.move_id,
		topologyEpoch: row.topology_epoch === null ? null : Number(row.topology_epoch),
		participants: json<Array<string>>(row.participants),
		moved: json<VoiceOpsJobRoom['moved']>(row.moved) ?? [],
		outcome,
		lockedBy: row.locked_by,
		detail: detail as unknown as VoiceOpsJobRoom['detail'],
		version: Number(row.version),
	};
}

function voiceOpsJobPatch(job: VoiceOpsJob) {
	const row = voiceOpsJobToRow(job);
	return {
		state: row.state,
		spec: row.spec,
		counters: row.counters,
		breaker: row.breaker,
		fence: row.fence,
		deadline_at: row.deadline_at,
		updated_at: row.updated_at,
		finished_at: row.finished_at,
		version: row.version,
	};
}

function voiceOpsJobRoomPatch(room: VoiceOpsJobRoom) {
	const row = voiceOpsJobRoomToRow(room);
	return {
		source: row.source,
		source_region: row.source_region,
		targets: row.targets,
		target: row.target,
		target_region: row.target_region,
		step: row.step,
		step_at: row.step_at,
		attempts: row.attempts,
		move_id: row.move_id,
		topology_epoch: row.topology_epoch,
		participants: row.participants,
		moved: row.moved,
		outcome: row.outcome,
		locked_by: row.locked_by,
		detail: row.detail,
		updated_at: row.updated_at,
		version: row.version,
	};
}

function setAll<T extends object>(values: T): {[K in keyof T]: DbOp<T[K]>} {
	return Object.fromEntries(Object.entries(values).map(([column, value]) => [column, Db.set(value)])) as {
		[K in keyof T]: DbOp<T[K]>;
	};
}

async function guard<T>(run: () => Promise<T>): Promise<T> {
	try {
		return await run();
	} catch (error) {
		if (isMissingVoiceOpsTable(error)) throw new VoiceOpsTablesMissingError();
		throw error;
	}
}

const actionRows: VoiceOpsActionRows = {
	insert: (actionId, jobId) =>
		executeConditional(
			VoiceOpsJobActions.insertIfNotExistsWithTtl(
				{action_id: actionId, job_id: BigInt(jobId)},
				VOICE_OPS_ROW_TTL_SECONDS,
			),
		),
	holder: async (actionId) => {
		const row = await fetchOne<VoiceOpsJobActionRow>(GET_ACTION_CQL, {action_id: actionId});
		return row === null ? null : row.job_id.toString();
	},
	replace: (actionId, from, to) =>
		executeConditional(
			VoiceOpsJobActions.conditionalPatchByPkWithTtl(
				{action_id: actionId},
				{job_id: Db.set(BigInt(to))},
				{job_id: BigInt(from)},
				VOICE_OPS_ROW_TTL_SECONDS,
			),
		),
	release: async (actionId, jobId) => {
		await executeConditional(VoiceOpsJobActions.conditionalDeleteByPk({action_id: actionId}, {job_id: BigInt(jobId)}));
	},
};

export class VoiceOpsJobRepository implements VoiceOpsJobStore {
	async create(job: VoiceOpsJob, rooms: ReadonlyArray<VoiceOpsJobRoom>, now: number): Promise<void> {
		await guard(() =>
			createVoiceOpsJobWithAction(actionRows, this, job, now, async () => {
				for (const room of rooms) {
					if (
						!(await executeConditional(
							VoiceOpsJobRooms.insertIfNotExistsWithTtl(voiceOpsJobRoomToRow(room), VOICE_OPS_ROW_TTL_SECONDS),
						))
					) {
						throw new Error(`voice operations job room ${job.jobId}/${room.room} already exists`);
					}
				}
				const drained = job.kind === 'drain' ? job.spec.drain?.serverId : undefined;
				if (drained !== undefined) {
					await upsertOne(
						VoiceOpsDrainsByNode.insertWithTtl(
							{server_id: drained, job_id: BigInt(job.jobId)},
							VOICE_OPS_ROW_TTL_SECONDS,
						),
					);
				}
				if (
					!(await executeConditional(
						VoiceOpsJobs.insertIfNotExistsWithTtl(voiceOpsJobToRow(job), VOICE_OPS_ROW_TTL_SECONDS),
					))
				) {
					throw new Error(`voice operations job ${job.jobId} already exists`);
				}
			}),
		);
	}

	async get(jobId: string): Promise<VoiceOpsJob | null> {
		const row = await guard(() =>
			fetchOne<VoiceOpsJobRow>(GET_JOB_CQL, {bucket: voiceOpsJobBucket(jobId), job_id: BigInt(jobId)}),
		);
		return row === null ? null : voiceOpsJobFromRow(row);
	}

	async byAction(actionId: string): Promise<VoiceOpsJob | null> {
		const row = await guard(() => fetchOne<VoiceOpsJobActionRow>(GET_ACTION_CQL, {action_id: actionId}));
		return row === null ? null : this.get(row.job_id.toString());
	}

	async drainsOf(serverId: string, limit: number): Promise<Array<VoiceOpsJob>> {
		const rows = await guard(() => fetchMany<VoiceOpsDrainByNodeRow>(drainsQuery(limit).bind({server_id: serverId})));
		const jobs = await Promise.all(rows.map((row) => this.get(row.job_id.toString())));
		return jobs.filter((job): job is VoiceOpsJob => job !== null);
	}

	async page(before: string | null, limit: number): Promise<VoiceOpsJobPage> {
		const query = bucketPageQuery(limit, before !== null);
		const buckets = await guard(() =>
			Promise.all(
				Array.from({length: VOICE_OPS_JOB_BUCKETS}, (_unused, bucket) =>
					fetchMany<VoiceOpsJobRow>(query.bind(before === null ? {bucket} : {bucket, before_job_id: BigInt(before)})),
				),
			),
		);
		const {rows, next} = mergeVoiceOpsJobBuckets(buckets, limit);
		const jobs: Array<VoiceOpsJob> = [];
		for (const row of rows) {
			const job = voiceOpsJobFromRow(row);
			if (job === null) {
				Logger.error({jobId: row.job_id.toString()}, 'Skipping a voice operations job row that does not parse');
				continue;
			}
			jobs.push(job);
		}
		return {jobs, next: next === null ? null : next.toString()};
	}

	async update(job: VoiceOpsJob): Promise<boolean> {
		return guard(() =>
			executeConditional(
				VoiceOpsJobs.conditionalPatchByPkWithTtl(
					{bucket: voiceOpsJobBucket(job.jobId), job_id: BigInt(job.jobId)},
					setAll(voiceOpsJobPatch(job)),
					{version: BigInt(job.version - 1)},
					VOICE_OPS_ROW_TTL_SECONDS,
				),
			),
		);
	}

	async rooms(jobId: string): Promise<Array<VoiceOpsJobRoom>> {
		const rows = await guard(() => fetchMany<VoiceOpsJobRoomRow>(LIST_ROOMS_CQL, {job_id: BigInt(jobId)}));
		return rows.map(voiceOpsJobRoomFromRow).filter((room): room is VoiceOpsJobRoom => room !== null);
	}

	async addRoom(room: VoiceOpsJobRoom): Promise<boolean> {
		return guard(() =>
			executeConditional(
				VoiceOpsJobRooms.insertIfNotExistsWithTtl(voiceOpsJobRoomToRow(room), VOICE_OPS_ROW_TTL_SECONDS),
			),
		);
	}

	async updateRoom(room: VoiceOpsJobRoom): Promise<boolean> {
		return guard(() =>
			executeConditional(
				VoiceOpsJobRooms.conditionalPatchByPkWithTtl(
					{job_id: BigInt(room.jobId), room: room.room},
					setAll(voiceOpsJobRoomPatch(room)),
					{version: BigInt(room.version - 1)},
					VOICE_OPS_ROW_TTL_SECONDS,
				),
			),
		);
	}
}
