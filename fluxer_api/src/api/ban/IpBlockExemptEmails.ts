// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {deleteOneOrMany, fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {IpBlockExemptEmailRow} from '@app/api/database/types/AdminArchiveTypes';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
import {IpBlockExemptEmails} from '@app/api/Tables';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';
import {RefreshedCache} from '@app/api/utils/RefreshedCache';

export const IP_BLOCK_EXEMPT_EMAILS_REFRESH_CHANNEL = 'ip_block_exempt_emails:refresh';

const LOAD_ALL_QUERY = IpBlockExemptEmails.select();
const FETCH_ONE_QUERY = IpBlockExemptEmails.select({where: IpBlockExemptEmails.where.eq('email_lower')});

export interface IpBlockExemptEmail {
	email: string;
	expiresAt: Date | null;
	createdAt: Date | null;
	createdBy: bigint | null;
}

function normalizeEmail(email: string): string {
	return email.trim().toLowerCase();
}

function isActive(row: Pick<IpBlockExemptEmailRow, 'expires_at'>, now = Date.now()): boolean {
	return row.expires_at === null || row.expires_at.getTime() > now;
}

function toEntry(row: IpBlockExemptEmailRow): IpBlockExemptEmail {
	return {email: row.email_lower, expiresAt: row.expires_at, createdAt: row.created_at, createdBy: row.created_by};
}

export async function loadIpBlockExemptEmails(): Promise<Array<IpBlockExemptEmail>> {
	const rows = await fetchMany<IpBlockExemptEmailRow>(LOAD_ALL_QUERY.bind({}));
	const now = Date.now();
	return rows.filter((row) => isActive(row, now)).map(toEntry);
}

export async function findIpBlockExemptEmail(email: string): Promise<IpBlockExemptEmail | null> {
	const row = await fetchOne<IpBlockExemptEmailRow>(FETCH_ONE_QUERY.bind({email_lower: normalizeEmail(email)}));
	return row && isActive(row) ? toEntry(row) : null;
}

export async function writeIpBlockExemptEmail(
	email: string,
	createdBy: UserID,
	ttlSeconds: number | null,
): Promise<IpBlockExemptEmail> {
	const createdAt = new Date();
	const row: IpBlockExemptEmailRow = {
		email_lower: normalizeEmail(email),
		expires_at: ttlSeconds === null ? null : new Date(createdAt.getTime() + ttlSeconds * 1000),
		created_at: createdAt,
		created_by: createdBy,
	};
	await upsertOne(
		ttlSeconds === null ? IpBlockExemptEmails.insert(row) : IpBlockExemptEmails.insertWithTtl(row, ttlSeconds),
	);
	return toEntry(row);
}

export async function deleteIpBlockExemptEmail(email: string): Promise<void> {
	await deleteOneOrMany(IpBlockExemptEmails.deleteByPk({email_lower: normalizeEmail(email)}));
}

class IpBlockExemptEmailCache extends RefreshedCache {
	private expiries = new Map<string, Date | null>();
	constructor() {
		super({
			name: 'IP block exempt email cache',
			channels: [IP_BLOCK_EXEMPT_EMAILS_REFRESH_CHANNEL],
			periodicIntervalMs: () => {
				const intervalMs = Number(readOptionalEnv('FLUXER_IP_BAN_REFRESH_INTERVAL_MS') ?? '300000');
				return Number.isFinite(intervalMs) && intervalMs > 0 ? intervalMs : null;
			},
			onPeriodicRefreshError: (error) =>
				Logger.warn(
					{error: error instanceof Error ? error.message : String(error)},
					'Periodic IP block exempt email cache refresh failed',
				),
		});
	}

	protected async load(): Promise<void> {
		const entries = await loadIpBlockExemptEmails();
		this.expiries = new Map(entries.map((entry) => [entry.email, entry.expiresAt]));
	}

	has(email: string): boolean {
		const key = normalizeEmail(email);
		if (!this.expiries.has(key)) return false;
		const expiresAt = this.expiries.get(key) ?? null;
		return expiresAt === null || expiresAt.getTime() > Date.now();
	}

	resetCaches(): void {
		this.expiries = new Map();
	}
}

export const ipBlockExemptEmailCache = new IpBlockExemptEmailCache();

export function isIpBlockExemptEmail(email: string | null | undefined): boolean {
	return !!email && ipBlockExemptEmailCache.has(email);
}

export function isIpBlockExemptUser(user: Pick<User, 'email' | 'emailVerified' | 'isBot'>): boolean {
	return !user.isBot && user.emailVerified && isIpBlockExemptEmail(user.email);
}
