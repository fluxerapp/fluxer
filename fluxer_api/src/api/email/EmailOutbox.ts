// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomUUID} from 'node:crypto';
import {Logger} from '@app/api/Logger';
import type {WorkerTaskName} from '@app/api/worker/WorkerLaneConfig';
import {registerCounter, registerLabeledHistogram} from '@fluxer/hono/src/middleware/Metrics';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import {
	type EmailDeliveryOutcome,
	type EmailSendParams,
	type EmailTemplateName,
	type IEmailService,
	isEmailDelivered,
} from '@pkgs/email/src/IEmailService';
import type {IWorkerService} from '@pkgs/worker/src/contracts/IWorkerService';
import type {WorkerTaskHelpers} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';
import {z} from 'zod';

type EmailOutboxKind = 'code' | 'link' | 'notice' | 'billing';

interface EmailOutboxPolicy {
	kind: EmailOutboxKind;
	ttlMs: number;
	dedupeParam?: string;
}

const CODE: EmailOutboxPolicy = {kind: 'code', ttlMs: ms('10 minutes')};
const NOTICE: EmailOutboxPolicy = {kind: 'notice', ttlMs: ms('1 day')};
const BILLING: EmailOutboxPolicy = {kind: 'billing', ttlMs: 0};

const EMAIL_OUTBOX_POLICY: {readonly [K in EmailTemplateName]: EmailOutboxPolicy} = {
	sign_in_code: CODE,
	sign_up_code: CODE,
	email_verification_code: CODE,
	reauth_code: CODE,
	dsa_report_verification: CODE,
	email_change_original: CODE,
	email_change_new: CODE,
	password_change_verification: CODE,
	mfa_backup_codes_view: CODE,
	ip_authorization: {kind: 'link', ttlMs: ms('15 minutes'), dedupeParam: 'ipAddress'},
	password_reset: {kind: 'link', ttlMs: ms('1 hour')},
	email_verification: {kind: 'link', ttlMs: ms('1 day')},
	email_change_revert: {kind: 'link', ttlMs: ms('1 day')},
	donation_magic_link: {kind: 'link', ttlMs: ms('1 day')},
	harvest_completed: NOTICE,
	bulk_message_deletion_completed: NOTICE,
	registration_approved: NOTICE,
	registration_pending: NOTICE,
	self_deletion_scheduled: NOTICE,
	account_deletion_scheduled_requested: NOTICE,
	account_deletion_scheduled_inactivity: NOTICE,
	account_deletion_cancelled: NOTICE,
	account_deletion_completed: NOTICE,
	inactivity_warning: NOTICE,
	enforcement_notice: NOTICE,
	enforcement_ended: NOTICE,
	report_received: NOTICE,
	report_resolved: NOTICE,
	dsa_report_resolved: NOTICE,
	gift_chargeback_notification: NOTICE,
	payment_dispute_warning: NOTICE,
	payment_dispute_review_alert: NOTICE,
	billing_support_alert: NOTICE,
	operator_pass_offer_received: NOTICE,
	operator_pass_offer_accepted: NOTICE,
	operator_pass_offer_ended: NOTICE,
	operator_pass_revoked: NOTICE,
	operator_pass_removal_notice: NOTICE,
	operator_pass_wall_hidden: NOTICE,
	operator_pass_wall_name_replaced: NOTICE,
	operator_pass_wall_quote_cleared: NOTICE,
	operator_pass_perks_removed: NOTICE,
	donation_confirmation: BILLING,
	donation_receipt: BILLING,
	donation_refund_receipt: BILLING,
	donation_payment_failed: BILLING,
	donation_renewal_notice: BILLING,
	donation_card_expiring: BILLING,
	donation_cancellation_confirmation: BILLING,
	operator_pass_welcome: BILLING,
	operator_pass_purchase_confirmation: BILLING,
	operator_pass_withdrawal_receipt: BILLING,
	operator_pass_refund_receipt: BILLING,
	operator_pass_visionary_turned_on: BILLING,
	operator_pass_purchase_refused: BILLING,
	plutonium_payment_receipt: BILLING,
	plutonium_refund_receipt: BILLING,
	plutonium_withdrawal_receipt: BILLING,
	plutonium_payment_failed: BILLING,
	plutonium_renewal_notice: BILLING,
	plutonium_card_expiring: BILLING,
	plutonium_cancellation_confirmation: BILLING,
	plutonium_ended_unpaid: BILLING,
	plutonium_gift_applied: BILLING,
};

const EMAIL_TEMPLATE_KEYS = Object.keys(EMAIL_OUTBOX_POLICY) as Array<EmailTemplateName>;

const RETRY_DELAYS_MS = [
	ms('20 seconds'),
	ms('1 minute'),
	ms('2 minutes'),
	ms('5 minutes'),
	ms('10 minutes'),
	ms('20 minutes'),
];
const LATE_RETRY_DELAY_MS = ms('30 minutes');
const USELESS_REMAINDER_MS = ms('1 minute');
const LOCK_TTL_SECONDS = 150;
const BUSY_RECHECK_MS = ms('30 seconds');
const EXCEPTION_ATTEMPTS = 3;

export const SEND_EMAIL_TASK = 'sendEmail' satisfies WorkerTaskName;

const enqueuedTotal = registerCounter(
	'fluxer_api_email_outbox_enqueued_total',
	'Emails a request asked for, by template and whether they were queued, sent directly or sent directly after the queue refused them',
);
const resultsTotal = registerCounter(
	'fluxer_api_email_outbox_results_total',
	'Queued email attempts, by template, result and SMTP reply code',
);
const delaySeconds = registerLabeledHistogram(
	'fluxer_api_email_outbox_delay_seconds',
	'Seconds from queueing an email to the relay accepting it, by template',
	[1, 5, 15, 30, 60, 120, 300, 600, 1800, 3600, 7200, 21600, 86400],
);

export function resolveOutboxTemplates(configured: ReadonlyArray<string>): ReadonlySet<EmailTemplateName> {
	const requested = configured.includes('all')
		? EMAIL_TEMPLATE_KEYS.filter((name) => EMAIL_OUTBOX_POLICY[name].kind !== 'billing')
		: configured;
	const templates = new Set<EmailTemplateName>();
	for (const name of requested) {
		const template = name as EmailTemplateName;
		if (!Object.hasOwn(EMAIL_OUTBOX_POLICY, name) || EMAIL_OUTBOX_POLICY[template].kind === 'billing') {
			Logger.error(
				{template: name},
				'FLUXER_EMAIL_OUTBOX_TEMPLATES lists a template the outbox cannot queue, sending it directly',
			);
			continue;
		}
		templates.add(template);
	}
	return templates;
}

function recipientHash(email: string): string {
	return createHash('sha256').update(email.trim().toLowerCase()).digest('hex');
}

function encodeParams(value: unknown): unknown {
	if (value instanceof Date) return {$date: value.toISOString()};
	if (value instanceof Uint8Array) throw new Error('Queued emails cannot hold attachments');
	if (Array.isArray(value)) return value.map(encodeParams);
	if (value !== null && typeof value === 'object') {
		return Object.fromEntries(Object.entries(value).map(([key, entry]) => [key, encodeParams(entry)]));
	}
	return value;
}

function decodeParams(value: unknown): unknown {
	if (Array.isArray(value)) return value.map(decodeParams);
	if (value !== null && typeof value === 'object') {
		const entries = Object.entries(value);
		if (entries.length === 1 && entries[0]![0] === '$date' && typeof entries[0]![1] === 'string') {
			return new Date(entries[0]![1]);
		}
		return Object.fromEntries(entries.map(([key, entry]) => [key, decodeParams(entry)]));
	}
	return value;
}

function paramsExpiry(params: unknown): number | null {
	if (params === null || typeof params !== 'object') return null;
	const expiresAt = (params as {expiresAt?: unknown}).expiresAt;
	return expiresAt instanceof Date && Number.isFinite(expiresAt.getTime()) ? expiresAt.getTime() : null;
}

export const EmailOutboxJobSchema = z.object({
	v: z.literal(1),
	id: z.string().min(1),
	template: z.enum(EMAIL_TEMPLATE_KEYS as [EmailTemplateName, ...Array<EmailTemplateName>]),
	to: z.string().min(3),
	params: z.record(z.string(), z.unknown()),
	locale: z.string().nullable(),
	dedupe: z.string(),
	queuedAt: z.iso.datetime(),
	expiresAt: z.iso.datetime(),
	attempt: z.number().int().nonnegative(),
});

type EmailOutboxJob = z.infer<typeof EmailOutboxJobSchema>;

function latestKey(dedupe: string): string {
	return `email-outbox:latest:${dedupe}`;
}

function sentKey(id: string): string {
	return `email-outbox:sent:${id}`;
}

function lockKey(id: string): string {
	return `email-outbox:lock:${id}`;
}

function secondsUntil(at: number, now: number): number {
	return Math.max(1, Math.ceil((at - now) / 1000));
}

function canonicalJson(value: unknown): string {
	if (Array.isArray(value)) return `[${value.map(canonicalJson).join(',')}]`;
	if (value !== null && typeof value === 'object') {
		const entries = Object.entries(value).sort(([a], [b]) => a.localeCompare(b, 'en'));
		return `{${entries.map(([key, entry]) => `${JSON.stringify(key)}:${canonicalJson(entry)}`).join(',')}}`;
	}
	return JSON.stringify(value) ?? 'null';
}

function dedupeScope(policy: EmailOutboxPolicy, params: Record<string, unknown>): unknown {
	return policy.dedupeParam === undefined ? null : (params[policy.dedupeParam] ?? null);
}

function buildOutboxJob<K extends EmailTemplateName>(
	template: K,
	to: string,
	params: EmailSendParams[K],
	locale: string | null,
	now: number,
): EmailOutboxJob {
	const policy = EMAIL_OUTBOX_POLICY[template];
	const encoded = encodeParams(params) as Record<string, unknown>;
	const capped = now + policy.ttlMs;
	const fromParams = paramsExpiry(params);
	const expiresAt = fromParams === null ? capped : Math.min(capped, fromParams);
	const rcpt = recipientHash(to);
	const scope = policy.kind === 'notice' ? encoded : dedupeScope(policy, encoded);
	const dedupe =
		scope === null
			? `${template}:${rcpt}`
			: `${template}:${rcpt}:${createHash('sha256').update(canonicalJson(scope)).digest('hex')}`;
	return {
		v: 1,
		id: randomUUID(),
		template,
		to,
		params: encoded,
		locale,
		dedupe,
		queuedAt: new Date(now).toISOString(),
		expiresAt: new Date(expiresAt).toISOString(),
		attempt: 0,
	};
}

interface EmailOutboxDeps {
	direct: IEmailService;
	cache: ICacheService;
	workerService: () => IWorkerService<WorkerTaskName>;
	templates: ReadonlySet<EmailTemplateName>;
}

export class EmailOutbox implements IEmailService {
	private readonly direct: IEmailService;
	private readonly cache: ICacheService;
	private readonly workerService: () => IWorkerService<WorkerTaskName>;
	private readonly templates: ReadonlySet<EmailTemplateName>;

	constructor(deps: EmailOutboxDeps) {
		this.direct = deps.direct;
		this.cache = deps.cache;
		this.workerService = deps.workerService;
		this.templates = deps.templates;
	}

	async send<K extends EmailTemplateName>(
		templateKey: K,
		email: string,
		params: EmailSendParams[K],
		locale: string | null = null,
	): Promise<boolean> {
		if (!this.templates.has(templateKey)) {
			enqueuedTotal.inc(`template="${templateKey}",outcome="direct"`);
			return this.direct.send(templateKey, email, params, locale);
		}
		let job: EmailOutboxJob;
		try {
			job = buildOutboxJob(templateKey, email, params, locale, Date.now());
		} catch (error) {
			enqueuedTotal.inc(`template="${templateKey}",outcome="enqueue_failed"`);
			Logger.error({error, templateKey}, 'Could not build a queued email, sending it directly');
			return this.direct.send(templateKey, email, params, locale);
		}
		try {
			await this.enqueue(job);
			enqueuedTotal.inc(`template="${templateKey}",outcome="queued"`);
			return true;
		} catch (error) {
			enqueuedTotal.inc(`template="${templateKey}",outcome="enqueue_failed"`);
			Logger.error({error, templateKey}, 'Could not queue an email, sending it directly');
			return this.sendInsteadOfQueued(job, params);
		}
	}

	private async sendInsteadOfQueued<K extends EmailTemplateName>(
		job: EmailOutboxJob,
		params: EmailSendParams[K],
	): Promise<boolean> {
		const template = job.template as K;
		let token: string | null = null;
		try {
			token = await this.cache.acquireLock(lockKey(job.id), LOCK_TTL_SECONDS);
			if (!token) return true;
		} catch (error) {
			Logger.warn({error, templateKey: template}, 'Could not lock an email the queue may still hold');
		}
		try {
			const outcome = await this.direct.sendWithResult(template, job.to, params, job.locale);
			const delivered = isEmailDelivered(outcome);
			if (delivered) {
				await this.cache
					.set(sentKey(job.id), true, secondsUntil(Date.parse(job.expiresAt), Date.now()))
					.catch((error) => Logger.warn({error, templateKey: template}, 'Could not record a direct send'));
			}
			return delivered;
		} finally {
			if (token) {
				await this.cache
					.releaseLock(lockKey(job.id), token)
					.catch((error) => Logger.warn({error, templateKey: template}, 'Could not release a queued email lock'));
			}
		}
	}

	sendWithResult<K extends EmailTemplateName>(
		templateKey: K,
		email: string,
		params: EmailSendParams[K],
		locale: string | null = null,
	): Promise<EmailDeliveryOutcome> {
		return this.direct.sendWithResult(templateKey, email, params, locale);
	}

	isEmailBounced(email: string): Promise<boolean> {
		return this.direct.isEmailBounced(email);
	}

	private async enqueue(job: EmailOutboxJob): Promise<void> {
		const policy = EMAIL_OUTBOX_POLICY[job.template];
		if (policy.kind !== 'notice') {
			await this.cache.set(latestKey(job.dedupe), job.id, secondsUntil(Date.parse(job.expiresAt), Date.now()));
		}
		await this.workerService().addJob(SEND_EMAIL_TASK, job, {
			skipLedger: true,
			jobKey: policy.kind === 'notice' ? job.dedupe : `${job.id}:0`,
		});
	}
}

type QueuedEmailResult =
	| 'sent'
	| 'disabled'
	| 'rejected'
	| 'retry'
	| 'expired'
	| 'superseded'
	| 'bounced'
	| 'unrenderable'
	| 'error'
	| 'duplicate'
	| 'busy';

interface DeliverQueuedEmailDeps {
	emailService: IEmailService;
	cache: ICacheService;
	addJob: WorkerTaskHelpers['addJob'];
}

function nextRetryAt(job: EmailOutboxJob, now: number): number | null {
	const delay = RETRY_DELAYS_MS[job.attempt] ?? LATE_RETRY_DELAY_MS;
	const margin = EMAIL_OUTBOX_POLICY[job.template].kind === 'notice' ? 0 : USELESS_REMAINDER_MS;
	const at = now + delay;
	return at < Date.parse(job.expiresAt) - margin ? at : null;
}

function record(job: EmailOutboxJob, result: QueuedEmailResult, replyCode = 'none'): QueuedEmailResult {
	resultsTotal.inc(`template="${job.template}",result="${result}",reply_code="${replyCode}"`);
	return result;
}

async function scheduleRetry(
	job: EmailOutboxJob,
	deps: DeliverQueuedEmailDeps,
	now: number,
	reason: {replyCode: string; errorCode: string},
): Promise<QueuedEmailResult> {
	const retryAt = nextRetryAt(job, now);
	if (retryAt === null) {
		Logger.error(
			{templateKey: job.template, attempt: job.attempt, replyCode: reason.replyCode, errorCode: reason.errorCode},
			'Queued email expired while sending kept failing',
		);
		return record(job, 'expired', reason.replyCode);
	}
	await deps.addJob(
		SEND_EMAIL_TASK,
		{...job, attempt: job.attempt + 1},
		{skipLedger: true, runAt: new Date(retryAt), jobKey: `${job.id}:${job.attempt + 1}`},
	);
	Logger.warn(
		{
			templateKey: job.template,
			attempt: job.attempt,
			replyCode: reason.replyCode,
			errorCode: reason.errorCode,
			retryInSeconds: Math.round((retryAt - now) / 1000),
		},
		'Queued email failed, trying again later',
	);
	return record(job, 'retry', reason.replyCode);
}

type SendGate = {result: QueuedEmailResult} | {token: string} | {busy: true};

async function recheckLater(
	job: EmailOutboxJob,
	deps: DeliverQueuedEmailDeps,
	now: number,
): Promise<QueuedEmailResult> {
	await deps.addJob(SEND_EMAIL_TASK, job, {skipLedger: true, runAt: new Date(now + BUSY_RECHECK_MS)});
	Logger.warn(
		{templateKey: job.template, attempt: job.attempt},
		'Another worker holds this queued email, checking it again later',
	);
	return record(job, 'busy');
}

async function openSendGate(job: EmailOutboxJob, deps: DeliverQueuedEmailDeps, key: string): Promise<SendGate> {
	if (await deps.cache.get<boolean>(sentKey(job.id))) {
		return {result: record(job, 'duplicate')};
	}
	if (EMAIL_OUTBOX_POLICY[job.template].kind !== 'notice') {
		const latest = await deps.cache.get<string>(latestKey(job.dedupe));
		if (latest !== null && latest !== job.id) {
			return {result: record(job, 'superseded')};
		}
	}
	const token = await deps.cache.acquireLock(key, LOCK_TTL_SECONDS);
	if (!token) {
		return {busy: true};
	}
	if (await deps.cache.get<boolean>(sentKey(job.id))) {
		await deps.cache.releaseLock(key, token);
		return {result: record(job, 'duplicate')};
	}
	return {token};
}

export async function isQueuedEmailSettled(payload: unknown, cache: ICacheService, now: number): Promise<boolean> {
	const parsed = EmailOutboxJobSchema.safeParse(payload);
	if (!parsed.success) return true;
	const job = parsed.data;
	const kind = EMAIL_OUTBOX_POLICY[job.template].kind;
	if (now >= Date.parse(job.expiresAt) - (kind === 'notice' ? 0 : USELESS_REMAINDER_MS)) return true;
	if (await cache.get<boolean>(sentKey(job.id))) return true;
	if (kind === 'notice') return false;
	const latest = await cache.get<string>(latestKey(job.dedupe));
	return latest !== null && latest !== job.id;
}

export async function deliverQueuedEmail(
	job: EmailOutboxJob,
	deps: DeliverQueuedEmailDeps,
): Promise<QueuedEmailResult> {
	const kind = EMAIL_OUTBOX_POLICY[job.template].kind;
	const margin = kind === 'notice' ? 0 : USELESS_REMAINDER_MS;
	if (Date.now() >= Date.parse(job.expiresAt) - margin) {
		Logger.warn({templateKey: job.template, attempt: job.attempt}, 'Queued email expired before it could be sent');
		return record(job, 'expired');
	}
	let gate: SendGate;
	try {
		gate = await openSendGate(job, deps, lockKey(job.id));
	} catch (error) {
		Logger.error(
			{error, templateKey: job.template, attempt: job.attempt},
			'Queued email could not check its send state',
		);
		return scheduleRetry(job, deps, Date.now(), {replyCode: 'none', errorCode: 'CACHE'});
	}
	if ('result' in gate) return gate.result;
	if ('busy' in gate) return recheckLater(job, deps, Date.now());
	try {
		let outcome: EmailDeliveryOutcome;
		try {
			outcome = await deps.emailService.sendWithResult(
				job.template,
				job.to,
				decodeParams(job.params) as EmailSendParams[typeof job.template],
				job.locale,
			);
		} catch (error) {
			Logger.error({error, templateKey: job.template, attempt: job.attempt}, 'Queued email send threw');
			if (job.attempt + 1 >= EXCEPTION_ATTEMPTS) {
				return record(job, 'error');
			}
			return scheduleRetry(job, deps, Date.now(), {replyCode: 'none', errorCode: 'EXCEPTION'});
		}
		switch (outcome.status) {
			case 'sent':
			case 'disabled': {
				await deps.cache
					.set(sentKey(job.id), true, secondsUntil(Date.parse(job.expiresAt), Date.now()))
					.catch((error) =>
						Logger.error({error, templateKey: job.template}, 'Sent a queued email but could not record it'),
					);
				if (outcome.status === 'sent') {
					delaySeconds.observe(`template="${job.template}"`, (Date.now() - Date.parse(job.queuedAt)) / 1000);
					return record(job, 'sent', outcome.replyCode);
				}
				return record(job, 'disabled');
			}
			case 'bounced':
				return record(job, 'bounced');
			case 'unrenderable':
				return record(job, 'unrenderable');
			case 'failed':
				if (outcome.scope === 'recipient') {
					return record(job, 'rejected', outcome.replyCode);
				}
				return scheduleRetry(job, deps, Date.now(), outcome);
		}
	} finally {
		await deps.cache
			.releaseLock(lockKey(job.id), gate.token)
			.catch((error) => Logger.warn({error, templateKey: job.template}, 'Could not release a queued email lock'));
	}
}
