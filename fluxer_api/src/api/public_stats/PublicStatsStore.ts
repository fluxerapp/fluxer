// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {FLUXER_EPOCH} from '@fluxer/constants/src/Core';
import {DELETED_USER_USERNAME, UserFlags} from '@fluxer/constants/src/UserConstants';
import {type IPostgresClient, quoteIdentifier} from '@pkgs/postgres/src/Client';

export const MINUTE_ROWS = 7 * 1440;
const MINUTE_RETENTION_SECONDS = 7 * 86400;
const HOUR_RETENTION_SECONDS = 90 * 86400 + 3600;
const CLOSE_WINDOW_SECONDS = 45;
const UNDEFINED_TABLE = '42P01';

export interface PublicStatsSnapshot {
	asOf: number;
	firstMinute: number | null;
	signups: Array<[number, number]>;
	minutes: Array<[number, number]>;
}

export function publicStatsAvailable(): boolean {
	return Config.instance.selfHosted && Config.database.backend === 'postgres';
}

function tables(client: IPostgresClient): {minutes: string; snapshot: string} {
	return {
		minutes: quoteIdentifier(`${client.kvTable()}_public_stats_minutes`),
		snapshot: quoteIdentifier(`${client.kvTable()}_public_stats_snapshot`),
	};
}

let tablesReady: Promise<void> | null = null;

function ensureTables(client: IPostgresClient): Promise<void> {
	const {minutes, snapshot} = tables(client);
	tablesReady ??= client
		.transaction(async (db) => {
			await db.query('SELECT pg_advisory_xact_lock(hashtext($1))', [minutes]);
			await db.query(`CREATE TABLE IF NOT EXISTS ${minutes} (minute bigint PRIMARY KEY, users bigint NOT NULL)`);
			await db.query(
				`CREATE TABLE IF NOT EXISTS ${snapshot} (id boolean PRIMARY KEY DEFAULT true CHECK (id), as_of bigint NOT NULL, first_minute bigint, signups jsonb NOT NULL)`,
			);
		})
		.catch((error: unknown) => {
			tablesReady = null;
			throw error;
		});
	return tablesReady;
}

function signupsSql(kvTable: string): string {
	const userId = "(kv.row_data->'user_id'->>'value')::bigint";
	const flags = "coalesce((kv.row_data->'flags'->>'value')::bigint, 0)";
	return `SELECT k, count(*) AS n FROM (
	SELECT CASE WHEN m >= $1 THEN m ELSE m / 60 * 60 END AS k FROM (
		SELECT ((${userId} >> 22) + ${FLUXER_EPOCH}) / 60000 AS m
		FROM ${quoteIdentifier(kvTable)} kv
		WHERE kv.table_name = 'users'
			AND (kv.expires_at IS NULL OR kv.expires_at > now())
			AND ${userId} > 0
			AND coalesce((kv.row_data->>'bot')::boolean, false) = false
			AND coalesce((kv.row_data->>'system')::boolean, false) = false
			AND kv.row_data->>'username' <> '${DELETED_USER_USERNAME}'
			AND coalesce((kv.row_data->>'deletion_reason_code')::int, 0) <= 1
			AND (${flags} & ${UserFlags.ACCOUNT_LIMITED} = 0 OR ${flags} & ${UserFlags.STAFF | UserFlags.LIMIT_EXEMPT} <> 0)
			AND NOT (${flags} & ${UserFlags.DISABLED} <> 0
				AND coalesce((kv.row_data->'temp_banned_until'->>'value')::timestamptz > now(), false))
	) users
) buckets GROUP BY k ORDER BY k`;
}

export async function recordPublicStats(client: IPostgresClient): Promise<{users: number; recorded: number | null}> {
	await ensureTables(client);
	const {minutes, snapshot} = tables(client);
	const asOf = Math.floor(Date.now() / 1000);
	const result = await client.query<{k: string; n: string}>(signupsSql(client.kvTable()), [
		Math.floor(asOf / 60) - MINUTE_ROWS,
	]);
	const signups = result.rows.map((row): [number, number] => [Number(row.k), Number(row.n)]);
	const users = signups.reduce((sum, [, count]) => sum + count, 0);
	const minute = Math.floor(asOf / 60) * 60 - 60;
	const recorded = asOf - (minute + 60) < CLOSE_WINDOW_SECONDS ? minute : null;
	await client.transaction(async (db) => {
		if (recorded !== null) {
			await db.query(`INSERT INTO ${minutes} (minute, users) VALUES ($1, $2) ON CONFLICT DO NOTHING`, [
				recorded,
				users,
			]);
		}
		await db.query(
			`INSERT INTO ${snapshot} (id, as_of, first_minute, signups) VALUES (true, $1, $2, $3::jsonb)
ON CONFLICT (id) DO UPDATE SET as_of = EXCLUDED.as_of, signups = EXCLUDED.signups,
	first_minute = coalesce(${snapshot}.first_minute, EXCLUDED.first_minute)
WHERE EXCLUDED.as_of > ${snapshot}.as_of`,
			[asOf, recorded, JSON.stringify(signups)],
		);
		await db.query(
			`DELETE FROM ${minutes} WHERE minute IN (
	SELECT minute FROM (
		SELECT minute,
			minute = max(minute) OVER (PARTITION BY minute / 3600) AS hour_close,
			minute = max(minute) OVER (PARTITION BY minute / 86400) AS day_close
		FROM ${minutes} WHERE minute < $1
	) closes WHERE NOT day_close AND (NOT hour_close OR minute < $2)
)`,
			[asOf - MINUTE_RETENTION_SECONDS, asOf - HOUR_RETENTION_SECONDS],
		);
	});
	return {users, recorded};
}

export async function loadPublicStats(client: IPostgresClient): Promise<PublicStatsSnapshot | null> {
	const {minutes, snapshot} = tables(client);
	try {
		const current = await client.query<{
			as_of: string;
			first_minute: string | null;
			signups: Array<[number, number]>;
		}>(`SELECT as_of, first_minute, signups FROM ${snapshot} WHERE id`);
		const row = current.rows[0];
		if (row === undefined) return null;
		const closes = await client.query<{minute: string; users: string}>(
			`SELECT minute, users FROM ${minutes} ORDER BY minute`,
		);
		return {
			asOf: Number(row.as_of),
			firstMinute: row.first_minute === null ? null : Number(row.first_minute),
			signups: row.signups,
			minutes: closes.rows.map((close): [number, number] => [Number(close.minute), Number(close.users)]),
		};
	} catch (error) {
		if (error instanceof Error && 'code' in error && error.code === UNDEFINED_TABLE) return null;
		throw error;
	}
}
