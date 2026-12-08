// SPDX-License-Identifier: AGPL-3.0-or-later

import type {User} from '@app/api/models/User';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {ms} from 'itty-time';

const DEFAULT_RETENTION_DAYS = 90;

function lastActiveIpRetentionMs(): number | null {
	const raw = readOptionalEnv('FLUXER_LAST_ACTIVE_IP_RETENTION_DAYS')?.trim();
	const days = raw ? Number(raw) : DEFAULT_RETENTION_DAYS;
	if (!Number.isSafeInteger(days) || days < 0) {
		throw new Error(`FLUXER_LAST_ACTIVE_IP_RETENTION_DAYS must be a whole number of days, got ${JSON.stringify(raw)}`);
	}
	return days === 0 ? null : days * ms('1 day');
}

lastActiveIpRetentionMs();

export function lastActiveIpIndexTtlSeconds(flags: bigint): number | null {
	const retentionMs = lastActiveIpRetentionMs();
	return retentionMs === null || (flags & UserFlags.LEGAL_HOLD) !== 0n ? null : (retentionMs + ms('1 day')) / 1000;
}

export async function clearExpiredLastActiveIp(
	user: User,
	users: Pick<UserRepository, 'patchUpsert'>,
	now: Date,
): Promise<User> {
	const retentionMs = lastActiveIpRetentionMs();
	if (retentionMs === null || user.lastActiveIp === null || (user.flags & UserFlags.LEGAL_HOLD) !== 0n) return user;
	const lastActiveAt = user.lastActiveAt?.getTime() ?? 0;
	if (now.getTime() - lastActiveAt < retentionMs) return user;
	return users.patchUpsert(user.id, {last_active_ip: null}, user.toRow());
}
