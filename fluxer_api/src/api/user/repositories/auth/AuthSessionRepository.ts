// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {BatchBuilder, fetchMany, fetchOne, fetchPage} from '@app/api/database/CassandraQueryExecution';
import {Db, type PreparedQuery} from '@app/api/database/CassandraTypes';
import type {AuthSessionRow, AuthSessionTombstoneRow} from '@app/api/database/types/AuthTypes';
import {Logger} from '@app/api/Logger';
import {getCacheService, getUserActivityBuffer} from '@app/api/middleware/ServiceSingletons';
import {AuthSession, AuthSessionTombstone} from '@app/api/models/AuthSession';
import {
	AuthSessions,
	AuthSessionsByAppChannel,
	AuthSessionsByUserId,
	AuthSessionTombstones,
	Users,
} from '@app/api/Tables';
import {isUnderLegalHold} from '@app/api/user/UserHelpers';
import {awaitAll} from '@app/api/utils/ConcurrencyUtils';
import {isValidTimestamp} from '@app/api/utils/TimestampUtils';
import {SnowflakeType} from '@fluxer/schema/src/primitives/SchemaPrimitives';
import {BACKGROUND_READ_TIMEOUT_MS} from '@pkgs/cassandra/src/Client';
import {z} from 'zod';

const AUTH_SESSION_CACHE_TTL_SECONDS = 30;
const AUTH_SESSION_MISS_CACHE_TTL_SECONDS = 5;
const AUTH_SESSION_READ_SLICE = 100;
const AUTH_SESSIONS_PER_BATCH = 20;
const APP_CHANNEL_PAGE_SIZE = 200;
const DELETE_ALL_AUTH_SESSIONS_MAX_PASSES = 8;

interface CachedAuthSession {
	user_id: string;
	session_id_hash: string;
	created_at: number;
	approx_last_used_at: number;
	client_ip: string | null;
	client_user_agent: string | null;
	client_os: string | null;
	client_country: string | null;
	app_platform?: string | null;
	app_version?: string | null;
	app_release_channel?: string | null;
	app_build_number?: number | null;
	app_beta_number?: number | null;
	auth_method?: string | null;
	version: number;
}

const CachedAuthSessionSchema = z.object({
	user_id: z
		.string()
		.refine((value) => value.length <= 19 && !/\D/.test(value) && SnowflakeType.safeParse(value).success),
	session_id_hash: z.string(),
	created_at: z.custom<number>(isValidTimestamp),
	approx_last_used_at: z.custom<number>(isValidTimestamp),
	client_ip: z.string().nullable(),
	client_user_agent: z.string().nullable(),
	client_os: z.string().nullable(),
	client_country: z.string().nullable(),
	app_platform: z.string().nullish(),
	app_version: z.string().nullish(),
	app_release_channel: z.string().nullish(),
	app_build_number: z.int().nullish(),
	app_beta_number: z.int().nullish(),
	auth_method: z.string().nullish(),
	version: z.int().nonnegative(),
}) satisfies z.ZodType<CachedAuthSession>;

function authSessionCacheKey(sessionIdHash: Buffer): string {
	return `auth:session:${sessionIdHash.toString('base64url')}`;
}

function encodeCachedAuthSession(row: AuthSessionRow): CachedAuthSession {
	return {
		user_id: row.user_id.toString(),
		session_id_hash: row.session_id_hash.toString('base64url'),
		created_at: row.created_at.getTime(),
		approx_last_used_at: row.approx_last_used_at.getTime(),
		client_ip: row.client_ip,
		client_user_agent: row.client_user_agent,
		client_os: row.client_os,
		client_country: row.client_country,
		app_platform: row.app_platform,
		app_version: row.app_version,
		app_release_channel: row.app_release_channel,
		app_build_number: row.app_build_number,
		app_beta_number: row.app_beta_number,
		auth_method: row.auth_method,
		version: row.version,
	};
}

function decodeCachedAuthSession(value: unknown, sessionIdHash: Buffer): AuthSessionRow {
	const parsed = CachedAuthSessionSchema.safeParse(value);
	if (!parsed.success) {
		throw new TypeError('Cached auth session has an invalid shape', {cause: parsed.error});
	}
	const cached = parsed.data;
	if (cached.session_id_hash !== sessionIdHash.toString('base64url')) {
		throw new Error('Cached auth session does not match the requested token hash');
	}
	return {
		user_id: createUserID(BigInt(cached.user_id)),
		session_id_hash: Buffer.from(sessionIdHash),
		created_at: new Date(cached.created_at),
		approx_last_used_at: new Date(cached.approx_last_used_at),
		client_ip: cached.client_ip,
		client_user_agent: cached.client_user_agent,
		client_os: cached.client_os,
		client_country: cached.client_country,
		app_platform: cached.app_platform ?? null,
		app_version: cached.app_version ?? null,
		app_release_channel: cached.app_release_channel ?? null,
		app_build_number: cached.app_build_number ?? null,
		app_beta_number: cached.app_beta_number ?? null,
		auth_method: cached.auth_method ?? null,
		version: cached.version,
	};
}

async function invalidateAuthSessionCache(sessionIdHashes: ReadonlyArray<Buffer>): Promise<void> {
	if (sessionIdHashes.length === 0) return;
	try {
		const cache = getCacheService();
		await awaitAll(
			sessionIdHashes.map(async (sessionIdHash) => cache.delete(authSessionCacheKey(sessionIdHash))),
			'Failed to invalidate cached auth sessions',
		);
	} catch (error) {
		Logger.error({error}, 'Failed to invalidate cached auth sessions; they expire with the cache ttl');
	}
}

const FETCH_AUTH_SESSIONS_CQL = AuthSessions.selectCql({
	where: AuthSessions.where.in('session_id_hash', 'session_id_hashes'),
});
const FETCH_AUTH_SESSION_BY_TOKEN_CQL = AuthSessions.selectCql({
	where: AuthSessions.where.eq('session_id_hash'),
	limit: 1,
});
const FETCH_AUTH_SESSION_HASHES_BY_USER_ID_CQL = AuthSessionsByUserId.selectCql({
	columns: ['session_id_hash'],
	where: AuthSessionsByUserId.where.eq('user_id'),
});
const FETCH_APP_CHANNEL_SESSIONS_FIRST = AuthSessionsByAppChannel.select({
	columns: ['session_id_hash'],
	where: [AuthSessionsByAppChannel.where.eq('app_platform'), AuthSessionsByAppChannel.where.eq('app_release_channel')],
	limit: APP_CHANNEL_PAGE_SIZE,
});
const FETCH_APP_CHANNEL_SESSIONS_AFTER = AuthSessionsByAppChannel.select({
	columns: ['session_id_hash'],
	where: [
		AuthSessionsByAppChannel.where.eq('app_platform'),
		AuthSessionsByAppChannel.where.eq('app_release_channel'),
		AuthSessionsByAppChannel.where.gt('session_id_hash', 'after'),
	],
	limit: APP_CHANNEL_PAGE_SIZE,
});
const FETCH_AUTH_SESSION_TOMBSTONES_BY_USER_ID_CQL = AuthSessionTombstones.selectCql({
	where: AuthSessionTombstones.where.eq('user_id'),
});
const FETCH_USER_FLAGS_CQL = Users.selectCql({
	columns: ['flags'],
	where: Users.where.eq('user_id'),
	limit: 1,
});
const SCAN_AUTH_SESSION_IPS_CQL = AuthSessions.selectCql({
	columns: ['session_id_hash', 'user_id', 'approx_last_used_at', 'client_ip', 'client_country'],
});

export interface DeleteAllAuthSessionsOptions {
	exceptSessionIdHash?: Buffer;
	onDelete: (sessionIdHashes: ReadonlyArray<Buffer>) => void;
}

export type AuthSessionIpRow = Pick<
	AuthSessionRow,
	'session_id_hash' | 'user_id' | 'approx_last_used_at' | 'client_ip' | 'client_country'
>;

export class AuthSessionRepository {
	async createAuthSession(sessionData: AuthSessionRow): Promise<AuthSession> {
		const batch = new BatchBuilder();
		batch.addPrepared(AuthSessions.insert(sessionData));
		batch.addPrepared(
			AuthSessionsByUserId.insert({
				user_id: sessionData.user_id,
				session_id_hash: sessionData.session_id_hash,
			}),
		);
		await batch.execute();
		await invalidateAuthSessionCache([sessionData.session_id_hash]);
		return new AuthSession(sessionData);
	}

	async getAuthSessionByToken(sessionIdHash: Buffer): Promise<AuthSession | null> {
		let sessionRead: Promise<AuthSessionRow | null> | undefined;
		const readSession = () => (sessionRead ??= this.fetchAuthSessionByToken(sessionIdHash));
		try {
			const cached = await getCacheService().getOrSet<unknown>(
				authSessionCacheKey(sessionIdHash),
				async () => {
					const session = await readSession();
					return session ? encodeCachedAuthSession(session) : null;
				},
				(value) => (value === null ? AUTH_SESSION_MISS_CACHE_TTL_SECONDS : AUTH_SESSION_CACHE_TTL_SECONDS),
			);
			return cached === null ? null : new AuthSession(decodeCachedAuthSession(cached, sessionIdHash));
		} catch (error) {
			const session = await readSession();
			Logger.warn({error}, 'Auth session cache lookup failed; falling back to the datastore');
			return session ? new AuthSession(session) : null;
		}
	}

	private async fetchAuthSessionByToken(sessionIdHash: Buffer): Promise<AuthSessionRow | null> {
		const row = await fetchOne<AuthSessionRow>(FETCH_AUTH_SESSION_BY_TOKEN_CQL, {
			session_id_hash: sessionIdHash,
		});
		return row && isLiveAuthSessionRow(row) ? row : null;
	}

	async listAuthSessions(userId: UserID): Promise<Array<AuthSession>> {
		const sessionHashes = await fetchMany<{
			session_id_hash: Buffer;
		}>(FETCH_AUTH_SESSION_HASHES_BY_USER_ID_CQL, {
			user_id: userId,
		});
		if (sessionHashes.length === 0) return [];
		const sessions = await fetchAuthSessionRows(sessionHashes.map((s) => s.session_id_hash));
		return sessions.filter((session) => session.user_id === userId).map((session) => new AuthSession(session));
	}

	async listAuthSessionsByAppChannel(params: {
		platform: string;
		releaseChannel: string;
		after: Buffer | null;
	}): Promise<{sessions: Array<AuthSession>; nextCursor: Buffer | null}> {
		const partition = {app_platform: params.platform, app_release_channel: params.releaseChannel};
		const refs = await fetchMany<{session_id_hash: Buffer}>(
			params.after === null
				? FETCH_APP_CHANNEL_SESSIONS_FIRST.bind(partition)
				: FETCH_APP_CHANNEL_SESSIONS_AFTER.bind({...partition, after: params.after}),
		);
		const rows = refs.length === 0 ? [] : await fetchAuthSessionRows(refs.map((ref) => ref.session_id_hash));
		return {
			sessions: rows
				.filter((row) => row.app_platform === params.platform && row.app_release_channel === params.releaseChannel)
				.map((row) => new AuthSession(row)),
			nextCursor: refs.length === APP_CHANNEL_PAGE_SIZE ? refs[refs.length - 1]!.session_id_hash : null,
		};
	}

	async listAuthSessionTombstones(userId: UserID): Promise<Array<AuthSessionTombstone>> {
		const rows = await fetchMany<AuthSessionTombstoneRow>(FETCH_AUTH_SESSION_TOMBSTONES_BY_USER_ID_CQL, {
			user_id: userId,
		});
		return rows.map((row) => new AuthSessionTombstone(row));
	}

	async scanAuthSessionIpsPage(
		limit: number,
		pageState: string | null,
	): Promise<{rows: Array<AuthSessionIpRow>; pageState: string | null}> {
		const result = await fetchPage<AuthSessionIpRow>(
			SCAN_AUTH_SESSION_IPS_CQL,
			{},
			{pageSize: limit, pageState, readTimeout: BACKGROUND_READ_TIMEOUT_MS},
		);
		return {rows: result.rows, pageState: result.pageState};
	}

	async clearAuthSessionIps(sessionIdHashes: ReadonlyArray<Buffer>): Promise<void> {
		if (sessionIdHashes.length === 0) return;
		await executeSessionGroups(
			sessionIdHashes.map((sessionIdHash) => [
				AuthSessions.patchByPk({session_id_hash: sessionIdHash}, {client_ip: Db.clear(), client_country: Db.clear()}),
			]),
		);
		await invalidateAuthSessionCache(sessionIdHashes);
	}

	async deleteAuthSessions(userId: UserID, sessionIdHashes: Array<Buffer>): Promise<void> {
		if (sessionIdHashes.length === 0) return;
		await invalidateAuthSessionCache(sessionIdHashes);
		const originals = new Map(
			(await fetchRawAuthSessionRows(sessionIdHashes)).map((row) => [row.session_id_hash.toString('base64url'), row]),
		);
		const deletedAt = new Date();
		const keepTombstones = await isUserUnderLegalHold(userId);
		const revoked: Array<Buffer> = [];
		const groups: Array<Array<PreparedQuery>> = [];
		for (const sessionIdHash of sessionIdHashes) {
			const original = originals.get(sessionIdHash.toString('base64url'));
			if (original && isLiveAuthSessionRow(original) && original.user_id !== userId) continue;
			revoked.push(sessionIdHash);
			groups.push(
				revokeStatements(userId, sessionIdHash, original && isLiveAuthSessionRow(original) ? original : null, {
					deletePrimary: original !== undefined,
					deletedAt,
					keepTombstones,
				}),
			);
		}
		await executeSessionGroups(groups);
		await forgetAuthSessionActivity(revoked);
		await invalidateAuthSessionCache(sessionIdHashes);
	}

	async deleteAllAuthSessions(
		userId: UserID,
		{exceptSessionIdHash, onDelete}: DeleteAllAuthSessionsOptions,
	): Promise<void> {
		const seen = new Set(exceptSessionIdHash ? [exceptSessionIdHash.toString('base64url')] : []);
		for (let pass = 0; pass < DELETE_ALL_AUTH_SESSIONS_MAX_PASSES; pass++) {
			const sessionRefs = await fetchMany<{
				session_id_hash: Buffer;
			}>(FETCH_AUTH_SESSION_HASHES_BY_USER_ID_CQL, {
				user_id: userId,
			});
			const sessionIdHashes = sessionRefs
				.map((session) => session.session_id_hash)
				.filter((sessionIdHash) => !seen.has(sessionIdHash.toString('base64url')));
			if (sessionIdHashes.length === 0) return;
			for (const sessionIdHash of sessionIdHashes) seen.add(sessionIdHash.toString('base64url'));
			onDelete(sessionIdHashes);
			await deleteAuthSessionsOfUser(userId, sessionIdHashes);
		}
		throw new Error('New auth sessions kept appearing while deleting all auth sessions');
	}
}

async function deleteAuthSessionsOfUser(userId: UserID, sessionIdHashes: Array<Buffer>): Promise<void> {
	await invalidateAuthSessionCache(sessionIdHashes);
	let originals = new Map<string, AuthSessionRow>();
	try {
		originals = new Map(
			(await fetchAuthSessionRows(sessionIdHashes)).map((row) => [row.session_id_hash.toString('base64url'), row]),
		);
	} catch (error) {
		Logger.warn(
			{userId: userId.toString(), error},
			'Failed to read auth sessions before bulk delete; tombstones will be skipped',
		);
	}
	const deletedAt = new Date();
	const keepTombstones = await isUserUnderLegalHold(userId);
	const groups = sessionIdHashes.map((sessionIdHash) => {
		const original = originals.get(sessionIdHash.toString('base64url'));
		return revokeStatements(userId, sessionIdHash, original?.user_id === userId ? original : null, {
			deletePrimary: true,
			deletedAt,
			keepTombstones,
		});
	});
	await executeSessionGroups(groups);
	await forgetAuthSessionActivity(sessionIdHashes);
	await invalidateAuthSessionCache(sessionIdHashes);
}

async function isUserUnderLegalHold(userId: UserID): Promise<boolean> {
	try {
		const row = await fetchOne<{flags: bigint | null}>(FETCH_USER_FLAGS_CQL, {user_id: userId});
		return row?.flags != null && isUnderLegalHold({flags: row.flags});
	} catch (error) {
		Logger.warn({userId: userId.toString(), error}, 'Failed to read the legal hold flag; session tombstones are kept');
		return true;
	}
}

function isLiveAuthSessionRow(row: AuthSessionRow): boolean {
	return row.user_id != null && row.created_at != null;
}

async function fetchRawAuthSessionRows(sessionIdHashes: ReadonlyArray<Buffer>): Promise<Array<AuthSessionRow>> {
	const rows: Array<AuthSessionRow> = [];
	for (let index = 0; index < sessionIdHashes.length; index += AUTH_SESSION_READ_SLICE) {
		rows.push(
			...(await fetchMany<AuthSessionRow>(FETCH_AUTH_SESSIONS_CQL, {
				session_id_hashes: sessionIdHashes.slice(index, index + AUTH_SESSION_READ_SLICE),
			})),
		);
	}
	return rows;
}

async function fetchAuthSessionRows(sessionIdHashes: ReadonlyArray<Buffer>): Promise<Array<AuthSessionRow>> {
	return (await fetchRawAuthSessionRows(sessionIdHashes)).filter(isLiveAuthSessionRow);
}

function revokeStatements(
	userId: UserID,
	sessionIdHash: Buffer,
	original: AuthSessionRow | null,
	options: {deletePrimary: boolean; deletedAt: Date; keepTombstones: boolean},
): Array<PreparedQuery> {
	const statements: Array<PreparedQuery> = [];
	if (options.deletePrimary) statements.push(AuthSessions.deleteByPk({session_id_hash: sessionIdHash}));
	statements.push(AuthSessionsByUserId.deleteByPk({user_id: userId, session_id_hash: sessionIdHash}));
	if (original?.app_platform && original.app_release_channel) {
		statements.push(
			AuthSessionsByAppChannel.deleteByPk({
				app_platform: original.app_platform,
				app_release_channel: original.app_release_channel,
				session_id_hash: sessionIdHash,
			}),
		);
	}
	if (original) {
		const tombstone = toTombstoneRow(original, options.deletedAt);
		statements.push(
			options.keepTombstones
				? AuthSessionTombstones.insertWithTtl(tombstone, 0)
				: AuthSessionTombstones.insert(tombstone),
		);
	}
	return statements;
}

async function executeSessionGroups(groups: ReadonlyArray<ReadonlyArray<PreparedQuery>>): Promise<void> {
	for (let index = 0; index < groups.length; index += AUTH_SESSIONS_PER_BATCH) {
		const batch = new BatchBuilder();
		for (const group of groups.slice(index, index + AUTH_SESSIONS_PER_BATCH)) {
			for (const statement of group) batch.addPrepared(statement);
		}
		await batch.execute();
	}
}

async function forgetAuthSessionActivity(sessionIdHashes: ReadonlyArray<Buffer>): Promise<void> {
	if (sessionIdHashes.length === 0) return;
	try {
		await getUserActivityBuffer().forgetAuthSessions(sessionIdHashes);
	} catch (error) {
		Logger.warn({error}, 'Failed to clear pending activity for revoked auth sessions');
	}
}

function toTombstoneRow(row: AuthSessionRow, deletedAt: Date): AuthSessionTombstoneRow {
	return {
		user_id: row.user_id,
		session_id_hash: row.session_id_hash,
		created_at: row.created_at,
		approx_last_used_at: row.approx_last_used_at,
		client_ip: row.client_ip,
		client_user_agent: row.client_user_agent,
		client_os: row.client_os ?? null,
		client_country: row.client_country ?? null,
		deleted_at: deletedAt,
		version: row.version,
	};
}
