// SPDX-License-Identifier: AGPL-3.0-or-later

import {MINUTE_ROWS, type PublicStatsSnapshot} from '@app/api/public_stats/PublicStatsStore';
import {
	PUBLIC_STATS_GRANULARITIES,
	type PublicStatsConfig,
	type PublicStatsGranularity,
} from '@fluxer/schema/src/domains/admin/PublicStatsSchemas';

export type Granularity = PublicStatsGranularity;
export type Format = 'json' | 'csv';

const REFRESH_SECONDS = 60;
const HOUR_ROWS = 90 * 24;
const COLUMNS = '"start","users","change","retained_signups","retained_total","complete"';

export const DEFAULT_LIMIT: Record<Granularity, number> = {minute: 60, hour: 168, day: 366, month: 1200};
export const MAX_LIMIT: Record<Granularity, number> = {minute: 1440, hour: 2160, day: 3660, month: 1200};
const RETENTION: Record<Granularity, string | null> = {minute: 'P7D', hour: null, day: null, month: null};
const USERS_RETENTION: Record<Granularity, string | null> = {minute: 'P7D', hour: 'P90D', day: null, month: null};

export function bucketIndex(granularity: Granularity, t: number): number {
	switch (granularity) {
		case 'minute':
			return Math.floor(t / 60);
		case 'hour':
			return Math.floor(t / 3600);
		case 'day':
			return Math.floor(t / 86400);
		case 'month': {
			const date = new Date(t * 1000);
			return date.getUTCFullYear() * 12 + date.getUTCMonth();
		}
	}
}

function bucketStart(granularity: Granularity, index: number): number {
	switch (granularity) {
		case 'minute':
			return index * 60;
		case 'hour':
			return index * 3600;
		case 'day':
			return index * 86400;
		case 'month':
			return Date.UTC(Math.floor(index / 12), ((index % 12) + 12) % 12, 1) / 1000;
	}
}

interface Row {
	users: number | null;
	change: number | null;
	signups: number;
	total: number;
}

interface Series {
	granularity: Granularity;
	lo: number;
	hi: number;
	rows: Array<Row>;
}

export interface Data {
	asOf: number;
	users: number;
	recordingStartedAt: number | null;
	signupsStart: number;
	series: Record<Granularity, Series>;
}

export interface Page {
	start: number;
	end: number;
	limit: number;
	forward: boolean;
	upper: number;
	to: number | null;
}

function lastCloseBefore(minutes: Array<[number, number]>, from: number, to: number): number | null {
	let low = 0;
	let high = minutes.length;
	while (low < high) {
		const middle = (low + high) >> 1;
		if (minutes[middle]![0] < to) low = middle + 1;
		else high = middle;
	}
	const close = minutes[low - 1];
	return close !== undefined && close[0] >= from ? close[1] : null;
}

function buildSeries(granularity: Granularity, snapshot: PublicStatsSnapshot, users: number, signupsStart: number) {
	const current = bucketIndex(granularity, snapshot.asOf);
	const lo =
		granularity === 'minute' ? current - MINUTE_ROWS + 1 : Math.min(bucketIndex(granularity, signupsStart), current);
	const keptFrom = granularity === 'hour' ? current - HOUR_ROWS : Number.NEGATIVE_INFINITY;
	const hi = current + 1;
	const close = (index: number): number | null => {
		if (index === current) return users;
		if (index < keptFrom) return null;
		return lastCloseBefore(snapshot.minutes, bucketStart(granularity, index), bucketStart(granularity, index + 1));
	};
	const counts = new Array<number>(hi - lo).fill(0);
	let running = 0;
	for (const [minute, count] of snapshot.signups) {
		const index = Math.min(bucketIndex(granularity, minute * 60), current);
		if (index < lo) running += count;
		else counts[index - lo]! += count;
	}
	let previous = lo > 0 ? close(lo - 1) : null;
	const rows: Array<Row> = [];
	for (let index = lo; index < hi; index++) {
		const value = close(index);
		const signups = counts[index - lo]!;
		running += signups;
		rows.push({
			users: value,
			change: value !== null && previous !== null ? value - previous : null,
			signups,
			total: running,
		});
		previous = value;
	}
	return {granularity, lo, hi, rows};
}

export function buildData(snapshot: PublicStatsSnapshot): Data {
	const users = snapshot.signups.reduce((sum, [, count]) => sum + count, 0);
	const firstSignup = snapshot.signups[0];
	const signupsStart = Math.floor((firstSignup === undefined ? snapshot.asOf : firstSignup[0] * 60) / 86400) * 86400;
	const firstClose = snapshot.minutes[0]?.[0] ?? null;
	const recorded = [snapshot.firstMinute, firstClose].filter((minute) => minute !== null);
	const series = Object.fromEntries(
		PUBLIC_STATS_GRANULARITIES.map((granularity) => [
			granularity,
			buildSeries(granularity, snapshot, users, signupsStart),
		]),
	) as Record<Granularity, Series>;
	return {
		asOf: snapshot.asOf,
		users,
		recordingStartedAt: recorded.length > 0 ? Math.min(...recorded) : null,
		signupsStart,
		series,
	};
}

function formatTime(t: number): string {
	return `${new Date(t * 1000).toISOString().slice(0, 19)}Z`;
}

function optionalTime(t: number | null): string {
	return t === null ? 'null' : `"${formatTime(t)}"`;
}

function optional(value: number | string | null): string {
	if (value === null) return 'null';
	return typeof value === 'string' ? `"${value}"` : String(value);
}

function sharedGranularities(config: PublicStatsConfig): Array<Granularity> {
	return PUBLIC_STATS_GRANULARITIES.filter((granularity) => config.granularities.includes(granularity));
}

function seriesUrl(base: string, granularity: Granularity, format: Format): string {
	return `${base}/users/${granularity}.${format}`;
}

export function renderError(message: string): string {
	return `${JSON.stringify({error: message})}\n`;
}

export function renderUsers(data: Data, base: string): string {
	return `{"schema":"${base}/schema.json#/$defs/users","as_of":${optionalTime(data.asOf)},"users":${data.users},"refresh_seconds":${REFRESH_SECONDS}}\n`;
}

export function renderIndex(data: Data, base: string, config: PublicStatsConfig): string {
	const series = sharedGranularities(config).map((granularity) => {
		const {lo, hi} = data.series[granularity];
		return `\n{"metric":"users","granularity":"${granularity}","json":"${seriesUrl(base, granularity, 'json')}","csv":"${seriesUrl(base, granularity, 'csv')}","first":${optionalTime(hi > lo ? bucketStart(granularity, lo) : null)},"retention":${optional(RETENTION[granularity])},"users_retention":${optional(USERS_RETENTION[granularity])},"default_limit":${DEFAULT_LIMIT[granularity]},"max_limit":${MAX_LIMIT[granularity]},"columns":[${COLUMNS}]}`;
	});
	const recordingStartedAt = config.user_history ? data.recordingStartedAt : null;
	return `{"schema":"${base}/schema.json#/$defs/index","as_of":${optionalTime(data.asOf)},"refresh_seconds":${REFRESH_SECONDS},"recording_started_at":${optionalTime(recordingStartedAt)},"retained_signups_start":${optionalTime(data.signupsStart)},"users_url":"${base}/users.json","schema_url":"${base}/schema.json","series":[${series.join(',')}\n]}\n`;
}

function pageLink(
	base: string,
	granularity: Granularity,
	format: Format,
	from: number | null,
	to: number | null,
	limit: number,
): string {
	const query = [
		...(from === null ? [] : [`from=${formatTime(bucketStart(granularity, from))}`]),
		...(to === null ? [] : [`to=${formatTime(bucketStart(granularity, to))}`]),
		`limit=${limit}`,
	];
	return `${seriesUrl(base, granularity, format)}?${query.join('&')}`;
}

export function renderSeries(
	data: Data,
	granularity: Granularity,
	page: Page,
	format: Format,
	base: string,
	config: PublicStatsConfig,
): string {
	const series = data.series[granularity];
	const current = series.hi - 1;
	const rows = series.rows.slice(page.start - series.lo, page.end - series.lo).map((row, offset) => {
		const index = page.start + offset;
		return {
			start: formatTime(bucketStart(granularity, index)),
			users: config.user_history ? row.users : null,
			change: config.user_history ? row.change : null,
			signups: config.signups ? row.signups : null,
			total: config.signups ? row.total : null,
			complete: index !== current,
		};
	});
	if (format === 'csv') {
		const cell = (value: number | null) => (value === null ? '' : String(value));
		return [
			'start,users,change,retained_signups,retained_total,complete\r\n',
			...rows.map(
				(row) =>
					`${row.start},${cell(row.users)},${cell(row.change)},${cell(row.signups)},${cell(row.total)},${row.complete}\r\n`,
			),
		].join('');
	}
	const prev =
		!page.forward && page.start > series.lo
			? `"${pageLink(base, granularity, format, null, page.start, page.limit)}"`
			: 'null';
	const next =
		page.forward && page.end < page.upper
			? `"${pageLink(base, granularity, format, page.end, page.to, page.limit)}"`
			: 'null';
	const body = rows.map(
		(row) =>
			`\n{"start":"${row.start}","users":${optional(row.users)},"change":${optional(row.change)},"retained_signups":${optional(row.signups)},"retained_total":${optional(row.total)},"complete":${row.complete}}`,
	);
	return `{"schema":"${base}/schema.json#/$defs/series","metric":"users","granularity":"${granularity}","as_of":${optionalTime(data.asOf)},"from":${optionalTime(bucketStart(granularity, page.start))},"to":${optionalTime(bucketStart(granularity, page.end))},"prev":${prev},"next":${next},"rows":[${body.join(',')}${rows.length > 0 ? '\n' : ''}]}\n`;
}
