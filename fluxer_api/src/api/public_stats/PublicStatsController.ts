// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import {RateLimitMiddleware} from '@app/api/middleware/RateLimitMiddleware';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import {
	bucketIndex,
	buildData,
	type Data,
	DEFAULT_LIMIT,
	type Format,
	type Granularity,
	MAX_LIMIT,
	type Page,
	renderError,
	renderIndex,
	renderSeries,
	renderUsers,
} from '@app/api/public_stats/PublicStatsDocuments';
import SCHEMA from '@app/api/public_stats/PublicStatsSchema.json' with {type: 'json'};
import {loadPublicStats, publicStatsAvailable} from '@app/api/public_stats/PublicStatsStore';
import {RateLimitConfigs} from '@app/api/RateLimitConfig';
import type {HonoApp} from '@app/api/types/HonoEnv';
import {PUBLIC_STATS_GRANULARITIES, type PublicStatsConfig} from '@fluxer/schema/src/domains/admin/PublicStatsSchemas';
import {getDefaultPostgresClient} from '@pkgs/postgres/src/Client';
import type {Context} from 'hono';

export const PUBLIC_STATS_PATH = '/.well-known/fluxer-stats';

const JSON_TYPE = 'application/json';
const SCHEMA_TYPE = 'application/schema+json';
const CSV_TYPE = 'text/csv; charset=utf-8; header=present';
const CURRENT_CACHE = 'public, max-age=60, stale-while-revalidate=30, stale-if-error=300';
const MINUTE_CACHE = 'public, max-age=30, stale-while-revalidate=60, stale-if-error=600';
const SERIES_CACHE = 'public, max-age=60, stale-while-revalidate=300, stale-if-error=3600';
const SCHEMA_CACHE = 'public, max-age=3600';
const ERROR_CACHE = 'public, max-age=60';
const MAX_TIME = 253_402_300_799;
const DATA_TTL_MS = 15_000;
const RENDERED_LIMIT_BYTES = 32 * 1024 * 1024;

type Doc = {kind: 'index'} | {kind: 'users'} | {kind: 'series'; granularity: Granularity; format: Format};
type Route = {kind: 'schema'} | Doc;

interface Entry {
	body: string;
	etag: string;
	contentType: string;
	cacheControl: string;
	lastModified: number | null;
}

interface Params {
	from: number | null;
	to: number | null;
	limit: number | null;
}

class BadRequest extends Error {}

function publicBase(): string {
	return `${new URL(Config.endpoints.webApp).origin}${PUBLIC_STATS_PATH}`;
}

function parseRoute(rest: string): Route | null {
	if (rest === '/schema.json') return {kind: 'schema'};
	if (rest === '' || rest === '/') return {kind: 'index'};
	if (rest === '/users.json') return {kind: 'users'};
	const match = /^\/users\/([a-z]+)\.(json|csv)$/.exec(rest);
	const granularity = PUBLIC_STATS_GRANULARITIES.find((name) => name === match?.[1]);
	if (!match || granularity === undefined) return null;
	return {kind: 'series', granularity, format: match[2] as Format};
}

function shared(route: Route, config: PublicStatsConfig): boolean {
	return route.kind !== 'series' || config.granularities.includes(route.granularity);
}

function short(value: string): string {
	return [...value].slice(0, 40).join('');
}

function percentDecode(raw: string): string {
	if (/%(?![0-9a-fA-F]{2})/.test(raw)) throw new BadRequest('the query string has a bad percent escape');
	try {
		return decodeURIComponent(raw);
	} catch {
		throw new BadRequest('the query string is not valid UTF-8');
	}
}

function parseTime(name: string, value: string): number {
	const invalid = () =>
		new BadRequest(`${name} must be an RFC 3339 time, a date (YYYY-MM-DD) or Unix seconds, got "${short(value)}"`);
	let seconds: number;
	if (/^[0-9]{1,12}$/.test(value)) {
		seconds = Number(value);
	} else {
		const match =
			value.length === 10
				? /^([0-9]{4})-([0-9]{2})-([0-9]{2})$/.exec(value)
				: /^([0-9]{4})-([0-9]{2})-([0-9]{2})[Tt ]([0-9]{2}):([0-9]{2}):([0-9]{2})(\.[0-9]+)?([Zz]|[+-](?:[01][0-9]|2[0-3]):[0-5][0-9])$/.exec(
						value,
					);
		if (!match) throw invalid();
		const [year = 0, month = 0, day = 0, hour = 0, minute = 0, second = 0] = match
			.slice(1, 7)
			.map((part) => Number(part ?? 0));
		const date = new Date(0);
		date.setUTCFullYear(year, month - 1, day);
		date.setUTCHours(hour, minute, second);
		if (date.getUTCMonth() !== month - 1 || date.getUTCDate() !== day || hour > 23 || minute > 59 || second > 59) {
			throw invalid();
		}
		const zone = match[8] ?? 'Z';
		const offset =
			zone.toUpperCase() === 'Z'
				? 0
				: (zone.startsWith('-') ? -1 : 1) * (Number(zone.slice(1, 3)) * 3600 + Number(zone.slice(4, 6)) * 60);
		seconds = date.getTime() / 1000 - offset;
	}
	if (!(seconds >= 0 && seconds <= MAX_TIME)) throw new BadRequest(`${name} must be between 1970 and 9999`);
	return seconds;
}

function parseQuery(query: string | null, granularity: Granularity | null): Params {
	const params: Params = {from: null, to: null, limit: null};
	if (query === null) return params;
	for (const pair of query.split('&').filter((part) => part !== '')) {
		const split = pair.indexOf('=');
		const name = percentDecode(split === -1 ? pair : pair.slice(0, split));
		const value = percentDecode(split === -1 ? '' : pair.slice(split + 1));
		if (granularity === null) throw new BadRequest(`this document takes no parameters, got "${short(name)}"`);
		if (name !== 'from' && name !== 'to' && name !== 'limit') {
			throw new BadRequest(`unknown parameter "${short(name)}"`);
		}
		let parsed: number;
		if (name === 'limit') {
			const max = MAX_LIMIT[granularity];
			parsed = /^\+?[0-9]+$/.test(value) ? Number(value) : 0;
			if (!(parsed >= 1 && parsed <= max)) throw new BadRequest(`limit must be a whole number from 1 to ${max}`);
		} else {
			parsed = parseTime(name, value);
		}
		if (params[name] !== null) throw new BadRequest(`${name} is given more than once`);
		params[name] = parsed;
	}
	return params;
}

function pageOf(data: Data, granularity: Granularity, params: Params): Page {
	const {lo, hi} = data.series[granularity];
	if (params.from !== null && params.to !== null && params.from >= params.to) {
		throw new BadRequest('from must be before to');
	}
	const clamp = (index: number) => Math.min(Math.max(index, lo), hi);
	const from = params.from === null ? null : clamp(bucketIndex(granularity, params.from));
	const to = params.to === null ? null : clamp(bucketIndex(granularity, params.to - 1) + 1);
	const limit = params.limit ?? DEFAULT_LIMIT[granularity];
	const upper = to ?? hi;
	const [start, end] =
		from === null ? [Math.max(upper - limit, lo), upper] : [from, Math.max(Math.min(from + limit, upper), from)];
	return {start, end, limit, forward: from !== null, upper, to};
}

function entry(body: string, contentType: string, cacheControl: string, lastModified: number | null): Entry {
	const etag = `"${createHash('sha256').update(body).digest('hex').slice(0, 16)}"`;
	return {body, etag, contentType, cacheControl, lastModified};
}

let schemaEntry: Entry | null = null;

function schema(): Entry {
	schemaEntry ??= entry(
		`${JSON.stringify(SCHEMA, null, 2).replaceAll('{base}', publicBase())}\n`,
		SCHEMA_TYPE,
		SCHEMA_CACHE,
		null,
	);
	return schemaEntry;
}

let loaded: {data: Data | null; at: number} | null = null;
let loading: Promise<Data | null> | null = null;
let rendered = new Map<string, Entry>();
let renderedBytes = 0;

async function refresh(): Promise<Data | null> {
	try {
		const snapshot = await loadPublicStats(getDefaultPostgresClient());
		let data: Data | null = null;
		if (snapshot !== null) data = loaded?.data?.asOf === snapshot.asOf ? loaded.data : buildData(snapshot);
		if (data !== loaded?.data) {
			rendered = new Map();
			renderedBytes = 0;
		}
		loaded = {data, at: Date.now()};
		return data;
	} catch (error) {
		if (loaded === null) throw error;
		Logger.warn({error}, 'Failed to refresh public statistics, serving the last load');
		loaded = {data: loaded.data, at: Date.now()};
		return loaded.data;
	}
}

function currentData(): Promise<Data | null> {
	if (loaded !== null && Date.now() - loaded.at < DATA_TTL_MS) return Promise.resolve(loaded.data);
	loading ??= refresh().finally(() => {
		loading = null;
	});
	return loading;
}

function render(data: Data, doc: Doc, page: Page | null, config: PublicStatsConfig): Entry {
	const key = JSON.stringify([config, doc, page]);
	const cached = rendered.get(key);
	if (cached !== undefined) return cached;
	const base = publicBase();
	let created: Entry;
	if (doc.kind === 'series' && page !== null) {
		created = entry(
			renderSeries(data, doc.granularity, page, doc.format, base, config),
			doc.format === 'json' ? JSON_TYPE : CSV_TYPE,
			doc.granularity === 'minute' ? MINUTE_CACHE : SERIES_CACHE,
			data.asOf,
		);
	} else {
		created = entry(
			doc.kind === 'index' ? renderIndex(data, base, config) : renderUsers(data, base),
			JSON_TYPE,
			CURRENT_CACHE,
			data.asOf,
		);
	}
	if (renderedBytes >= RENDERED_LIMIT_BYTES) return created;
	rendered.set(key, created);
	renderedBytes += created.body.length;
	return created;
}

function commonHeaders(ctx: Context, describedBy: boolean): void {
	ctx.header('X-Content-Type-Options', 'nosniff');
	ctx.header('X-Robots-Tag', 'noindex');
	if (describedBy) ctx.header('Link', `<${publicBase()}/schema.json>; rel="describedby"`);
}

function small(
	ctx: Context,
	status: 400 | 404 | 405 | 503,
	cacheControl: string,
	message: string,
	describedBy: boolean,
): Response {
	commonHeaders(ctx, describedBy);
	ctx.header('Content-Type', JSON_TYPE);
	ctx.header('Cache-Control', cacheControl);
	if (status === 405) ctx.header('Allow', 'GET, HEAD, OPTIONS');
	if (status === 503) ctx.header('Retry-After', '60');
	return ctx.body(renderError(message), status);
}

function notModified(ctx: Context, etag: string, lastModified: number | null): boolean {
	const ifNoneMatch = ctx.req.header('If-None-Match');
	if (ifNoneMatch !== undefined) {
		return ifNoneMatch
			.split(',')
			.map((tag) => tag.trim())
			.some((tag) => tag === '*' || tag.replace(/^W\//, '') === etag);
	}
	const ifModifiedSince = ctx.req.header('If-Modified-Since');
	if (ifModifiedSince === undefined || lastModified === null) return false;
	const since = Date.parse(ifModifiedSince);
	return !Number.isNaN(since) && lastModified <= Math.floor(since / 1000);
}

function serve(ctx: Context, served: Entry): Response {
	commonHeaders(ctx, true);
	ctx.header('Cache-Control', served.cacheControl);
	ctx.header('Vary', 'Accept-Encoding');
	ctx.header('ETag', served.etag);
	if (served.lastModified !== null) ctx.header('Last-Modified', new Date(served.lastModified * 1000).toUTCString());
	if (notModified(ctx, served.etag, served.lastModified)) return ctx.body(null, 304);
	ctx.header('Content-Type', served.contentType);
	return ctx.body(served.body, 200);
}

async function handle(ctx: Context): Promise<Response> {
	const route = parseRoute(ctx.req.path.slice(PUBLIC_STATS_PATH.length));
	const config = publicStatsAvailable() ? await getInstanceConfigRepository().getPublicStatsConfig() : null;
	if (config === null || !config.enabled) return small(ctx, 404, ERROR_CACHE, 'not found', false);
	if (route === null || !shared(route, config)) return small(ctx, 404, ERROR_CACHE, 'not found', true);
	if (ctx.req.method !== 'GET' && ctx.req.method !== 'HEAD') {
		return small(ctx, 405, ERROR_CACHE, 'only GET, HEAD and OPTIONS are allowed', true);
	}
	const url = new URL(ctx.req.url);
	const query = url.search === '' ? null : url.search.slice(1);
	try {
		const params = parseQuery(query, route.kind === 'series' ? route.granularity : null);
		if (route.kind === 'schema') return serve(ctx, schema());
		const data = await currentData();
		if (data === null) return small(ctx, 503, 'no-store', 'the statistics are loading', true);
		const page = route.kind === 'series' ? pageOf(data, route.granularity, params) : null;
		return serve(ctx, render(data, route, page, config));
	} catch (error) {
		if (error instanceof BadRequest) return small(ctx, 400, ERROR_CACHE, error.message, true);
		throw error;
	}
}

export function PublicStatsController(app: HonoApp) {
	for (const path of [PUBLIC_STATS_PATH, `${PUBLIC_STATS_PATH}/*`]) {
		app.all(path, RateLimitMiddleware(RateLimitConfigs.PUBLIC_STATS), handle);
	}
}
