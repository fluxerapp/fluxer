// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import type {AuthSessionIpRow, AuthSessionRepository} from '@app/api/user/repositories/auth/AuthSessionRepository';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {ms} from 'itty-time';

const SCAN_PAGE_SIZE = 500;
const USER_LOOKUP_CHUNK = 20;

function sessionIpRetentionMs(): number | null {
	const raw = readOptionalEnv('FLUXER_SESSION_IP_RETENTION_DAYS')?.trim();
	const days = raw ? Number(raw) : 0;
	if (!Number.isSafeInteger(days) || days < 0) {
		throw new Error(`FLUXER_SESSION_IP_RETENTION_DAYS must be a whole number of days, got ${JSON.stringify(raw)}`);
	}
	return days === 0 ? null : days * ms('1 day');
}

sessionIpRetentionMs();

export function isSessionIpRetentionEnabled(): boolean {
	return sessionIpRetentionMs() !== null;
}

export interface IdleSessionIpResult {
	scanned: number;
	cleared: number;
	held: number;
}

async function heldUsers(
	users: Pick<UserRepository, 'listUsers'>,
	userIds: ReadonlyArray<UserID>,
): Promise<ReadonlySet<UserID>> {
	const held = new Set<UserID>();
	for (let index = 0; index < userIds.length; index += USER_LOOKUP_CHUNK) {
		for (const user of await users.listUsers(userIds.slice(index, index + USER_LOOKUP_CHUNK))) {
			if ((user.flags & UserFlags.LEGAL_HOLD) !== 0n) held.add(user.id);
		}
	}
	return held;
}

function isIdle(row: AuthSessionIpRow, cutoffMs: number): boolean {
	if (row.user_id == null || row.approx_last_used_at == null) return false;
	if (row.client_ip === null && row.client_country === null) return false;
	return row.approx_last_used_at.getTime() < cutoffMs;
}

export async function clearIdleSessionIps(
	deps: {
		sessions: Pick<AuthSessionRepository, 'scanAuthSessionIpsPage' | 'clearAuthSessionIps'>;
		users: Pick<UserRepository, 'listUsers'>;
	},
	now: Date,
): Promise<IdleSessionIpResult> {
	const result: IdleSessionIpResult = {scanned: 0, cleared: 0, held: 0};
	const retentionMs = sessionIpRetentionMs();
	if (retentionMs === null) return result;
	const cutoffMs = now.getTime() - retentionMs;
	let pageState: string | null = null;
	do {
		const page = await deps.sessions.scanAuthSessionIpsPage(SCAN_PAGE_SIZE, pageState);
		pageState = page.pageState;
		result.scanned += page.rows.length;
		const idle = page.rows.filter((row) => isIdle(row, cutoffMs));
		if (idle.length === 0) continue;
		const held = await heldUsers(deps.users, [...new Set(idle.map((row) => row.user_id))]);
		const clear = idle.filter((row) => !held.has(row.user_id));
		result.held += idle.length - clear.length;
		await deps.sessions.clearAuthSessionIps(clear.map((row) => row.session_id_hash));
		result.cleared += clear.length;
	} while (pageState);
	Logger.info(result, 'Cleared IP addresses of idle sessions');
	return result;
}
