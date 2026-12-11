// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash, randomBytes} from 'node:crypto';
import {isIpBanExempt} from '@app/api/ban/IpBanExemptions';
import {emitProductEvent, productEventsActive} from '@app/api/infrastructure/events/ProductEvents';
import type {HonoEnv} from '@app/api/types/HonoEnv';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';
import {getRequestClientIp} from '@app/api/utils/RequestClientIp';
import {stripApiPrefix} from '@app/api/utils/RequestPathUtils';
import {getSameIpDecisionKey, isPublicIpAddress, parseIpAddress} from '@fluxer/ip_utils/src/IpAddress';
import type {Context} from 'hono';
import {createMiddleware} from 'hono/factory';
import {matchedRoutes} from 'hono/route';

type RequestFailureMode = 'none' | 'unauthenticated' | 'all';

interface StatusCounts {
	s401: number;
	s403: number;
	s404: number;
	s429: number;
	s4xx: number;
}

interface IpGroupCounts extends StatusCounts {
	ip: string;
	invalidCredential: number;
	digests: Set<string>;
}

interface Overflow {
	ips: number;
	routes: number;
	requests: number;
}

interface OutcomeWindow {
	startMs: number;
	byIp: Map<string, IpGroupCounts>;
	byRoute: Map<string, StatusCounts>;
	overflow: Overflow;
}

export interface RequestOutcomesData {
	window_start_ms: number;
	window_ms: number;
	by_ip: Array<StatusCounts & {ip: string; invalid_credential: number; distinct_credentials: number}>;
	by_route: Array<StatusCounts & {route: string}>;
	overflow: Overflow;
}

const FLUSH_INTERVAL_MS = 5000;
const MAX_WINDOW_MS = 60_000;
const MAX_IP_GROUPS = 2000;
const MAX_ROUTES = 256;
const MAX_DIGESTS_PER_GROUP = 32;
const MAX_IP_ROWS = 500;
const MAX_ROUTE_ROWS = 32;
const MAX_PAYLOAD_BYTES = 60_000;
const ROUTE_MAX_CHARS = 96;
const UNMATCHED_ROUTE = 'unmatched';

const processId = randomBytes(8).toString('hex');
const digestSalt = randomBytes(16);
const requestFailureMode = readRequestFailureMode();
const recordedRequests = new WeakSet<Request>();
let current = emptyWindow(Date.now());
let flushTimer: ReturnType<typeof setInterval> | null = null;

function readRequestFailureMode(): RequestFailureMode {
	const value = readOptionalEnv('FLUXER_EVENTS_REQUEST_FAILURES')?.trim() || 'none';
	if (value !== 'none' && value !== 'unauthenticated' && value !== 'all') {
		throw new Error('FLUXER_EVENTS_REQUEST_FAILURES must be none, unauthenticated or all');
	}
	return value;
}

function emptyWindow(startMs: number): OutcomeWindow {
	return {startMs, byIp: new Map(), byRoute: new Map(), overflow: {ips: 0, routes: 0, requests: 0}};
}

function emptyStatusCounts(): StatusCounts {
	return {s401: 0, s403: 0, s404: 0, s429: 0, s4xx: 0};
}

function totalOf(counts: StatusCounts): number {
	return counts.s401 + counts.s403 + counts.s404 + counts.s429 + counts.s4xx;
}

function counting(): boolean {
	return flushTimer !== null && requestFailureMode !== 'none' && productEventsActive();
}

function ipGroupFor(ip: string | null): IpGroupCounts | null | undefined {
	if (!ip) return undefined;
	const parsed = parseIpAddress(ip);
	if (!parsed || !isPublicIpAddress(parsed.normalized) || isIpBanExempt(parsed.normalized)) return undefined;
	const key = getSameIpDecisionKey(parsed.normalized) ?? parsed.normalized;
	let group = current.byIp.get(key);
	if (!group) {
		if (current.byIp.size >= MAX_IP_GROUPS) return null;
		group = {ip: parsed.normalized, ...emptyStatusCounts(), invalidCredential: 0, digests: new Set()};
		current.byIp.set(key, group);
	}
	return group;
}

function routeOf(ctx: Context<HonoEnv>): string {
	const route = matchedRoutes(ctx).findLast((matched) => matched.method !== 'ALL');
	if (!route) return UNMATCHED_ROUTE;
	return `${ctx.req.method} ${stripApiPrefix(route.path)}`.slice(0, ROUTE_MAX_CHARS);
}

function routeCountsFor(route: string): StatusCounts | null {
	let counts = current.byRoute.get(route);
	if (!counts) {
		if (current.byRoute.size >= MAX_ROUTES) return null;
		counts = emptyStatusCounts();
		current.byRoute.set(route, counts);
	}
	return counts;
}

function statusKey(status: number): keyof StatusCounts {
	if (status === 401) return 's401';
	if (status === 403) return 's403';
	if (status === 404) return 's404';
	if (status === 429) return 's429';
	return 's4xx';
}

export function recordRequestOutcome(ctx: Context<HonoEnv>, status: number): void {
	if (status < 400 || status >= 500 || !counting()) return;
	if (recordedRequests.has(ctx.req.raw)) return;
	recordedRequests.add(ctx.req.raw);
	if (requestFailureMode === 'unauthenticated' && ctx.get('user')) return;
	const key = statusKey(status);
	const group = ipGroupFor(getRequestClientIp(ctx));
	if (group === undefined) return;
	if (group === null) {
		current.overflow.requests++;
	} else {
		group[key]++;
	}
	const routeCounts = routeCountsFor(routeOf(ctx));
	if (routeCounts) {
		routeCounts[key]++;
	} else {
		current.overflow.requests++;
	}
}

export function recordRefusedCredential(ctx: Context<HonoEnv>, credential: string): void {
	if (!counting()) return;
	const group = ipGroupFor(getRequestClientIp(ctx));
	if (!group) return;
	group.invalidCredential++;
	if (group.digests.size < MAX_DIGESTS_PER_GROUP) {
		group.digests.add(
			createHash('sha256').update(digestSalt).update(credential).digest().subarray(0, 8).toString('hex'),
		);
	}
}

export const RequestOutcomeMiddleware = createMiddleware<HonoEnv>(async (ctx, next) => {
	await next();
	recordRequestOutcome(ctx, ctx.res.status);
});

function byTotalThen<T extends StatusCounts>(name: (row: T) => string) {
	return (left: T, right: T): number => totalOf(right) - totalOf(left) || name(left).localeCompare(name(right));
}

function buildPayload(window: OutcomeWindow, nowMs: number): RequestOutcomesData | null {
	const overflow = {...window.overflow};
	const ipRows = [...window.byIp.values()].sort(byTotalThen((row) => row.ip));
	for (const cut of ipRows.splice(MAX_IP_ROWS)) {
		overflow.ips++;
		overflow.requests += totalOf(cut);
	}
	const routeRows = [...window.byRoute.entries()]
		.map(([route, counts]) => ({route, ...counts}))
		.sort(byTotalThen((row) => row.route));
	for (const cut of routeRows.splice(MAX_ROUTE_ROWS)) {
		overflow.routes++;
		overflow.requests += totalOf(cut);
	}
	if (ipRows.length === 0 && routeRows.length === 0 && overflow.requests === 0) return null;
	const payload: RequestOutcomesData = {
		window_start_ms: window.startMs,
		window_ms: Math.max(0, Math.min(nowMs - window.startMs, MAX_WINDOW_MS)),
		by_ip: ipRows.map((row) => ({
			ip: row.ip,
			s401: row.s401,
			s403: row.s403,
			s404: row.s404,
			s429: row.s429,
			s4xx: row.s4xx,
			invalid_credential: row.invalidCredential,
			distinct_credentials: row.digests.size,
		})),
		by_route: routeRows,
		overflow,
	};
	while (Buffer.byteLength(JSON.stringify(payload)) > MAX_PAYLOAD_BYTES && payload.by_ip.length > 0) {
		const cut = payload.by_ip.pop()!;
		overflow.ips++;
		overflow.requests += totalOf(cut);
	}
	return payload;
}

function flushRequestOutcomes(nowMs = Date.now()): void {
	const window = current;
	current = emptyWindow(nowMs);
	const payload = buildPayload(window, nowMs);
	if (!payload) return;
	emitProductEvent('http.request.outcomes', payload, {
		naturalId: `${processId}:${payload.window_start_ms}`,
		ip: null,
		cause: 'system',
	});
}

export function startRequestOutcomeCounts(): void {
	if (flushTimer || requestFailureMode === 'none') return;
	current = emptyWindow(Date.now());
	flushTimer = setInterval(() => flushRequestOutcomes(), FLUSH_INTERVAL_MS);
	flushTimer.unref?.();
}

export function stopRequestOutcomeCounts(): void {
	if (!flushTimer) return;
	clearInterval(flushTimer);
	flushTimer = null;
	flushRequestOutcomes();
}
