// SPDX-License-Identifier: AGPL-3.0-or-later

import {AsyncLocalStorage} from 'node:async_hooks';
import type {RequestOutcomesData} from '@app/api/infrastructure/events/RequestOutcomeCounts';
import {Logger} from '@app/api/Logger';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';
import {getRequestClientIp} from '@app/api/utils/RequestClientIp';
import {stripApiPrefix} from '@app/api/utils/RequestPathUtils';
import {parseAcceptLanguage} from '@fluxer/i18n/src/locale/resolution/AcceptLanguageNegotiation';
import {createSnowflake} from '@fluxer/snowflake/src/Snowflake';
import type {JetStreamClient} from '@nats-io/jetstream';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';

type Id = string;

export type ProductEventSource = 'admin' | 'bulk' | 'api_key' | 'extension' | 'user' | 'system';

export interface ProductEventData {
	'user.registered': {user_id: Id; method: string; invite_code: string | null; username_user_chosen: boolean};
	'user.email.changed': {
		user_id: Id;
		was_unclaimed: boolean;
		origin: 'user' | 'pending_superseded' | 'admin' | 'sso';
	};
	'user.profile.updated': {
		user_id: Id;
		before?: {username: string; global_name: string | null; avatar_hash: string | null};
		changed?: Array<'username' | 'global_name' | 'bio' | 'avatar' | 'pronouns'>;
	};
	'user.preferences.changed': {user_id: Id; fields: Array<string>};
	'user.state.changed': {
		user_id: Id;
		flags: string;
		flags_before: string;
		temp_banned_until_ms: number | null;
		pending_deletion_at_ms: number | null;
		deletion_reason_code: number | null;
		content_hidden_since_ms: number | null;
		source: ProductEventSource;
		extension: string | null;
	};
	'user.deleted': {user_id: Id};
	'user.claimed': {user_id: Id};
	'user.date_of_birth.set': {user_id: Id; result: string};
	'admin.action': {
		admin_id: Id;
		target_id: Id;
		action: string;
		reason_code: number | null;
		duration_h: number | null;
		source: ProductEventSource;
		extension: string | null;
		target_type: 'user' | 'guild' | 'ip';
		flags_before: string | null;
		flags_after: string | null;
	};
	'report.created': {report_id: Id; reported_user_id: Id | null; category: string};
	'report.resolved': {report_id: Id; reported_user_id: Id | null; outcome: string; resolved_by: string};
	'email.bounced': {address: string; bucket: string; permanent: boolean};
	'auth.sign_in': {
		user_id: Id | null;
		ok: boolean;
		method: string;
		failure: string | null;
		mfa: boolean;
		new_location: boolean;
	};
	'auth.identifier.checked': {outcome: 'existing' | 'new'};
	'auth.email_code.sent': {user_id: Id | null; purpose: string; email_domain: string};
	'session.started': {
		user_id: Id;
		flags: string;
		app_platform: string | null;
		app_version: string | null;
		user_agent: string | null;
	};
	'http.request.outcomes': RequestOutcomesData;
	'guild.created': {guild_id: Id; owner_id: Id};
	'guild.updated': {
		guild_id: Id;
		actor_id: Id | null;
		features_before: Array<string>;
		features_after: Array<string>;
	};
	'guild.member.joined': {
		user_id: Id;
		guild_id: Id;
		member_count: number;
		source: string;
		invite_code: string | null;
		inviter_id: Id | null;
		from_visit: boolean;
	};
	'guild.member.removed': {user_id: Id; guild_id: Id; moderator_id: Id | null; reason: string};
	'guild.member.banned': {
		user_id: Id;
		guild_id: Id;
		moderator_id: Id;
		expires_at_ms: number | null;
		guild_member_count: number;
		target_moderator: boolean;
	};
	'guild.member.unbanned': {user_id: Id; guild_id: Id; moderator_id: Id};
	'guild.member.join_refused': {user_id: Id; guild_id: Id; source: string; reason: string};
	'guild.visit.started': {user_id: Id; guild_id: Id; source: string};
	'guild.visit.ended': {user_id: Id; guild_id: Id; cause: string};
	'guild.visit.history_read': {user_id: Id; guild_id: Id; pages: number};
	'invite.created': {code: string; guild_id: Id; inviter_id: Id | null};
	'invite.deleted': {code: string; guild_id: Id; inviter_id: Id | null};
	'channel.dm.opened': {user_id: Id; channel_id: Id; recipient_id: Id; delivered: boolean};
	'message.created': {message_id: Id; channel_id: Id; guild_id: Id | null; author_id: Id; delivered: boolean};
	'message.updated': {message_id: Id; channel_id: Id; guild_id: Id | null; author_id: Id; delivered: boolean};
	'relationship.requested': {user_id: Id; target_id: Id; delivered: boolean};
	'relationship.blocked': {user_id: Id; target_id: Id};
	'relationship.friendship_ended': {user_id: Id; target_id: Id};
	'premium.changed': {user_id: Id; premium_type: number; premium_type_before: number};
	'gift_code.redeemed': {code: string; user_id: Id};
	'gift_code.revoked': {code: string};
	'payment.refunded': {payment_intent_id: string; user_id: Id | null};
	'payment.disputed': {payment_intent_id: string; user_id: Id | null};
}

export type ProductEventType = keyof ProductEventData;

export type ProductEventCause = 'request' | 'admin' | 'system' | 'deletion' | 'extension';

export interface ProductEventActor {
	cause: ProductEventCause;
	source: ProductEventSource;
	extension: string | null;
	op: string | null;
	requestId: string | null;
}

type PublishResult = 'published' | 'spooled' | 'dropped';
type SpoolStore = Pick<IKVProvider, 'rpush' | 'llen' | 'lrange' | 'ltrim'>;

interface SpoolEntry {
	subject: string;
	id: string;
	at_ms: number;
	data: string;
}

interface Runtime {
	js: JetStreamClient;
	kv: SpoolStore;
	prefix: string;
	spool: boolean;
}

const SPOOL_KEY = 'events:spool';
const SPOOL_CAP = 2_000_000;
const SPOOL_MAX_AGE_MS = 7 * 24 * 60 * 60 * 1000;
const PUBLISH_TIMEOUT_MS = 1000;
const RETRY_DELAYS_MS = [100, 400];
const QUEUE_CAPACITY = 20_000;
const QUEUE_CONCURRENCY = 64;
const DRAIN_BATCH = 200;
const DRAIN_BUDGET_MS = 15_000;
const UA_MAX_CHARS = 512;
const SUBJECT_PREFIX_PATTERN = /^[A-Za-z0-9_-]+(\.[A-Za-z0-9_-]+)*$/;

const requestContext = new AsyncLocalStorage<Context<HonoEnv>>();
const actorContext = new AsyncLocalStorage<ProductEventActor>();
let runtime: Runtime | null = null;
const queue: Array<SpoolEntry> = [];
let inFlight = 0;
let idleWaiters: Array<() => void> = [];
const counts = new Map<string, number>();
let spoolDepth = 0;

function delay(ms: number): Promise<void> {
	return new Promise((resolve) => {
		setTimeout(resolve, ms).unref?.();
	});
}

function readSubjectPrefix(): string | null {
	const prefix = readOptionalEnv('FLUXER_EVENTS_SUBJECT_PREFIX')?.trim();
	if (!prefix) return null;
	if (!SUBJECT_PREFIX_PATTERN.test(prefix)) {
		throw new Error('FLUXER_EVENTS_SUBJECT_PREFIX must be dot separated letters, digits, underscores or hyphens');
	}
	return prefix;
}

function readBoolean(name: string): boolean {
	return ['1', 'true', 'yes', 'on'].includes(readOptionalEnv(name)?.trim().toLowerCase() ?? '');
}

function count(type: string, result: PublishResult): void {
	const key = `type="${type}",result="${result}"`;
	counts.set(key, (counts.get(key) ?? 0) + 1);
}

function typeOf(subject: string): string {
	const prefix = runtime?.prefix;
	return prefix && subject.startsWith(`${prefix}.`) ? subject.slice(prefix.length + 1) : subject;
}

async function publish(active: Runtime, entry: SpoolEntry): Promise<boolean> {
	for (let attempt = 0; ; attempt++) {
		try {
			await active.js.publish(entry.subject, entry.data, {msgID: entry.id, timeout: PUBLISH_TIMEOUT_MS});
			return true;
		} catch (error) {
			const wait = RETRY_DELAYS_MS[attempt];
			if (wait === undefined) {
				Logger.debug({err: error, subject: entry.subject}, 'Event publish failed');
				return false;
			}
			await delay(wait);
		}
	}
}

async function spool(active: Runtime, entry: SpoolEntry): Promise<boolean> {
	if (!active.spool) return false;
	try {
		if ((await active.kv.llen(SPOOL_KEY)) >= SPOOL_CAP) return false;
		await active.kv.rpush(SPOOL_KEY, JSON.stringify(entry));
		spoolDepth++;
		return true;
	} catch (error) {
		Logger.warn({err: error, subject: entry.subject}, 'Event could not be spooled');
		return false;
	}
}

async function deliver(entry: SpoolEntry): Promise<void> {
	const active = runtime;
	const type = typeOf(entry.subject);
	if (!active) {
		count(type, 'dropped');
		return;
	}
	if (await publish(active, entry)) {
		count(type, 'published');
		return;
	}
	count(type, (await spool(active, entry)) ? 'spooled' : 'dropped');
}

function pump(): void {
	while (inFlight < QUEUE_CONCURRENCY && queue.length > 0) {
		const entry = queue.shift()!;
		inFlight++;
		void deliver(entry).finally(() => {
			inFlight--;
			pump();
		});
	}
	if (inFlight === 0 && queue.length === 0) {
		const waiters = idleWaiters;
		idleWaiters = [];
		for (const resolve of waiters) resolve();
	}
}

function freshId(nowMs: number): string {
	return createSnowflake({
		timestamp: nowMs,
		workerId: Math.floor(Math.random() * 1024),
		sequence: Math.floor(Math.random() * 4096),
	}).toString();
}

function currentCause(ctx: Context<HonoEnv> | undefined, override: ProductEventCause | undefined): ProductEventCause {
	if (override) return override;
	const actor = actorContext.getStore();
	if (actor) return actor.cause;
	if (!ctx) return 'system';
	return stripApiPrefix(ctx.req.path).startsWith('/admin/') ? 'admin' : 'request';
}

export function runWithProductEventActor<T>(actor: ProductEventActor, fn: () => T): T {
	return actorContext.run(actor, fn);
}

export function currentProductEventActor(): {source: ProductEventSource; extension: string | null} {
	const actor = actorContext.getStore();
	if (actor) return {source: actor.source, extension: actor.extension};
	const ctx = requestContext.getStore();
	if (!ctx) return {source: 'system', extension: null};
	if (!stripApiPrefix(ctx.req.path).startsWith('/admin/')) return {source: 'user', extension: null};
	return {source: ctx.get('authTokenType') === 'admin_api_key' ? 'api_key' : 'admin', extension: null};
}

function operationOf(ctx: Context<HonoEnv>): string | null {
	const route = ctx.req.routePath;
	return route && route !== '*' && route !== '/*' ? `${ctx.req.method} ${stripApiPrefix(route)}` : null;
}

function requestIp(ctx: Context<HonoEnv> | undefined): string | null {
	return ctx ? getRequestClientIp(ctx) : null;
}

function currentContext(ipOverride: string | null | undefined, causeOverride: ProductEventCause | undefined) {
	const ctx = requestContext.getStore();
	const actor = actorContext.getStore();
	const ua = ctx?.req.header('user-agent');
	const acceptLanguage = ctx?.req.header('accept-language');
	return {
		ip: ipOverride === undefined ? requestIp(ctx) : ipOverride,
		ua: ua ? ua.slice(0, UA_MAX_CHARS) : null,
		locale: acceptLanguage ? parseAcceptLanguage(acceptLanguage) : null,
		origin: ctx?.req.header('origin') ?? null,
		request_id: actor?.requestId ?? ctx?.get('requestId') ?? null,
		op: actor?.op ?? (ctx ? operationOf(ctx) : null),
		cause: currentCause(ctx, causeOverride),
	};
}

export function emitProductEvent<T extends ProductEventType>(
	type: T,
	data: ProductEventData[T],
	options: {naturalId?: string; ip?: string | null; cause?: ProductEventCause} = {},
): void {
	const active = runtime;
	if (!active) return;
	const atMs = Date.now();
	const id = `${type}:${options.naturalId ?? freshId(atMs)}`;
	const entry: SpoolEntry = {
		subject: `${active.prefix}.${type}`,
		id,
		at_ms: atMs,
		data: JSON.stringify({v: 1, id, type, at_ms: atMs, ctx: currentContext(options.ip, options.cause), data}),
	};
	if (queue.length >= QUEUE_CAPACITY) {
		void spool(active, entry).then((spooled) => count(type, spooled ? 'spooled' : 'dropped'));
		return;
	}
	queue.push(entry);
	pump();
}

export const ProductEventContextMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	if (!runtime) {
		await next();
		return;
	}
	await requestContext.run(ctx, next);
});

function idleProductEvents(): Promise<void> {
	if (inFlight === 0 && queue.length === 0) return Promise.resolve();
	return new Promise((resolve) => {
		idleWaiters.push(resolve);
	});
}

export function startProductEvents(options: {js: JetStreamClient; kv: SpoolStore}): boolean {
	const prefix = readSubjectPrefix();
	if (!prefix) {
		runtime = null;
		return false;
	}
	runtime = {js: options.js, kv: options.kv, prefix, spool: readBoolean('FLUXER_EVENTS_SPOOL')};
	return true;
}

export async function shutdownProductEvents(timeoutMs = 2000): Promise<void> {
	await Promise.race([idleProductEvents(), delay(timeoutMs)]);
	runtime = null;
}

export function productEventsActive(): boolean {
	return runtime !== null;
}

export function productEventSpoolEnabled(): boolean {
	return runtime?.spool ?? false;
}

function parseSpoolEntry(raw: string): SpoolEntry | null {
	try {
		const value = JSON.parse(raw) as Partial<SpoolEntry>;
		if (
			typeof value.subject === 'string' &&
			typeof value.id === 'string' &&
			typeof value.at_ms === 'number' &&
			typeof value.data === 'string'
		) {
			return value as SpoolEntry;
		}
		return null;
	} catch {
		return null;
	}
}

export interface ProductEventDrainResult {
	published: number;
	expired: number;
	failed: number;
	remaining: number;
	error: unknown;
}

export async function drainProductEventSpool(
	options: {keepLock?: () => Promise<boolean>} = {},
): Promise<ProductEventDrainResult | null> {
	const active = runtime;
	if (!active?.spool) return null;
	const deadline = Date.now() + DRAIN_BUDGET_MS;
	const result: ProductEventDrainResult = {published: 0, expired: 0, failed: 0, remaining: 0, error: null};
	while (Date.now() < deadline) {
		const batch = await active.kv.lrange(SPOOL_KEY, 0, DRAIN_BATCH - 1);
		if (batch.length === 0) break;
		let consumed = 0;
		for (const raw of batch) {
			if (Date.now() >= deadline) break;
			const entry = parseSpoolEntry(raw);
			if (!entry) {
				result.failed++;
				consumed++;
				continue;
			}
			if (entry.at_ms < Date.now() - SPOOL_MAX_AGE_MS) {
				result.expired++;
				consumed++;
				continue;
			}
			try {
				await active.js.publish(entry.subject, entry.data, {msgID: entry.id, timeout: PUBLISH_TIMEOUT_MS});
			} catch (error) {
				result.error = error;
				break;
			}
			result.published++;
			consumed++;
		}
		if (consumed > 0) {
			if (options.keepLock && !(await options.keepLock())) {
				result.error = new Error('event spool drain lock lost before trim');
				break;
			}
			await active.kv.ltrim(SPOOL_KEY, consumed, -1);
		}
		if (result.error !== null || consumed < batch.length) break;
	}
	result.remaining = await active.kv.llen(SPOOL_KEY);
	spoolDepth = result.remaining;
	return result;
}

export function renderProductEventMetrics(): string {
	return [
		'# HELP fluxer_api_events_total Events by type and result',
		'# TYPE fluxer_api_events_total counter',
		...[...counts].map(([labels, value]) => `fluxer_api_events_total{${labels}} ${value}`),
		'# HELP fluxer_api_event_spool_depth Events waiting in the spool',
		'# TYPE fluxer_api_event_spool_depth gauge',
		`fluxer_api_event_spool_depth ${spoolDepth}`,
	].join('\n');
}
