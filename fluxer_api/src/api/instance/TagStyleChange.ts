// SPDX-License-Identifier: AGPL-3.0-or-later

import {randomUUID} from 'node:crypto';
import type {UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import type {InstanceConfigRepository, TagStyleMigration} from '@app/api/instance/InstanceConfigRepository';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import type {TagStyle} from '@fluxer/constants/src/AccountIdentityConstants';
import {APIErrorCodes} from '@fluxer/constants/src/ApiErrorCodes';
import {ConflictError} from '@fluxer/errors/src/domains/core/ConflictError';
import {InputValidationError} from '@fluxer/errors/src/domains/core/InputValidationError';
import type {JobLedgerEntry} from '@fluxer/schema/src/domains/admin/JobsSchemas';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import {ms} from 'itty-time';

const TAG_STYLE_TASK = 'migrateTagStyle';
const UNQUEUED_MIGRATION_GRACE_MS = ms('1 minute');
const TAG_STYLE_JOB_ATTEMPTS = 3;

interface TagStyleChangeDeps {
	repository: InstanceConfigRepository;
	worker: IWorkerService<WorkerTaskName>;
	getJob: (jobId: bigint) => Promise<JobLedgerEntry | null>;
	recordAudit: (entry: {from: TagStyle; migrationId: string | null; jobId: bigint | null}) => Promise<void>;
}

interface TagStyleChangeInput {
	to: TagStyle;
	dryRun: boolean;
	previewJobId: string | undefined;
	adminUserId: UserID;
	auditLogReason: string | null;
}

function isActiveJob(job: JobLedgerEntry | null): boolean {
	return job !== null && !job.cancel_requested && (job.status === 'queued' || job.status === 'running');
}

async function isMigrationRunning(deps: TagStyleChangeDeps, migration: TagStyleMigration): Promise<boolean> {
	if (migration.job_id === null) {
		return Date.now() - Date.parse(migration.started_at) < UNQUEUED_MIGRATION_GRACE_MS;
	}
	return isActiveJob(await deps.getJob(BigInt(migration.job_id)));
}

async function previewedTotal(
	deps: TagStyleChangeDeps,
	previewJobId: string | undefined,
	to: TagStyle,
): Promise<number | null> {
	if (previewJobId === undefined) return null;
	const job = await deps.getJob(BigInt(previewJobId));
	if (job?.task_type !== TAG_STYLE_TASK || job.status !== 'succeeded' || job.result === null) return null;
	const result: unknown = JSON.parse(job.result);
	if (typeof result !== 'object' || result === null || !('to' in result) || !('checked' in result)) return null;
	return result.to === to && typeof result.checked === 'number' ? result.checked : null;
}

export async function startTagStyleChange(deps: TagStyleChangeDeps, input: TagStyleChangeInput): Promise<bigint> {
	if (!Config.instance.selfHosted) {
		throw InputValidationError.create('tag_style', 'This setting is only available on self-hosted instances');
	}
	const {tagStyle: from, migration} = await deps.repository.getTagStyleState();
	if (migration && (await isMigrationRunning(deps, migration))) {
		throw new ConflictError({code: APIErrorCodes.CONFLICT, message: 'A tag change is already running'});
	}
	if (input.to === from && migration === null) {
		throw InputValidationError.create('tag_style', 'The tag style is already set to this value');
	}
	const jobOptions = {
		requestedByUserId: input.adminUserId,
		requireLedger: true,
		maxAttempts: TAG_STYLE_JOB_ATTEMPTS,
		...(input.auditLogReason && {auditLogReason: input.auditLogReason}),
	};
	if (input.dryRun) {
		const jobId = await deps.worker.addJob(TAG_STYLE_TASK, {dry_run: true, to: input.to}, jobOptions);
		await deps.recordAudit({from, migrationId: null, jobId});
		return jobId;
	}
	const expectedTotal = await previewedTotal(deps, input.previewJobId, input.to);
	const next: TagStyleMigration = {
		id: randomUUID(),
		job_id: null,
		to: input.to,
		started_at: new Date().toISOString(),
		admin_user_id: input.adminUserId.toString(),
	};
	if (!(await deps.repository.startTagStyleChange(next, migration?.id ?? null))) {
		throw new ConflictError({code: APIErrorCodes.CONFLICT, message: 'A tag change is already running'});
	}
	let jobId: bigint | null = null;
	try {
		jobId = await deps.worker.addJob(
			TAG_STYLE_TASK,
			{
				dry_run: false,
				to: input.to,
				migration_id: next.id,
				admin_user_id: next.admin_user_id,
				expected_total: expectedTotal,
			},
			jobOptions,
		);
		await deps.repository.setTagStyleMigrationJob(next.id, jobId.toString());
	} finally {
		await deps.recordAudit({from, migrationId: next.id, jobId});
	}
	return jobId;
}
