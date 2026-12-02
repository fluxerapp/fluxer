// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHmac} from 'node:crypto';
import {userHasMfa} from '@app/api/auth/services/SudoMethods';
import {createIpAuthorizationToken, type UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {deleteOneOrMany, fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {
	AuthorizedNetworkRow,
	IpAuthorizationTokenRow,
	LegacyAuthorizedIpRow,
	LegacyAuthorizedIpTrustKeyRow,
} from '@app/api/database/types/AuthTypes';
import {
	AuthorizedNetworks,
	IpAuthorizationTokens,
	LegacyAuthorizedIps,
	LegacyAuthorizedIpTrustKeys,
} from '@app/api/Tables';
import type {UserAccountRepository} from '@app/api/user/repositories/account/UserAccountRepository';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {getSameIpDecisionKey, normalizeIpString, parseIpAddress} from '@fluxer/ip_utils/src/IpAddress';
import {ms} from 'itty-time';

const AUTHORIZED_NETWORK_IDLE_MS = ms('90 days');
const MAX_AUTHORIZED_NETWORKS_PER_USER = 20;
const AUTHORIZED_NETWORK_REFRESH_MS = ms('1 day');
const NETWORK_HASH_KEY_LABEL = 'authorized-network-v1';

const AUTHORIZE_IP_BY_TOKEN_CQL = IpAuthorizationTokens.selectCql({
	where: IpAuthorizationTokens.where.eq('token_'),
	limit: 1,
});
const GET_AUTHORIZED_NETWORK_CQL = AuthorizedNetworks.selectCql({
	where: [AuthorizedNetworks.where.eq('user_id'), AuthorizedNetworks.where.eq('network_hash')],
	limit: 1,
});
const LIST_AUTHORIZED_NETWORKS_CQL = AuthorizedNetworks.selectCql({
	where: AuthorizedNetworks.where.eq('user_id'),
});
const CHECK_LEGACY_AUTHORIZED_IP_CQL = LegacyAuthorizedIps.selectCql({
	where: [LegacyAuthorizedIps.where.eq('user_id'), LegacyAuthorizedIps.where.eq('ip')],
	limit: 1,
});
const CHECK_LEGACY_TRUST_KEY_CQL = LegacyAuthorizedIpTrustKeys.selectCql({
	where: [LegacyAuthorizedIpTrustKeys.where.eq('user_id'), LegacyAuthorizedIpTrustKeys.where.eq('trust_key')],
	limit: 1,
});
const LIST_LEGACY_AUTHORIZED_IPS_CQL = LegacyAuthorizedIps.selectCql({
	where: LegacyAuthorizedIps.where.eq('user_id'),
});
const LIST_LEGACY_AUTHORIZED_IP_TRUST_KEYS_CQL = LegacyAuthorizedIpTrustKeys.selectCql({
	where: LegacyAuthorizedIpTrustKeys.where.eq('user_id'),
});

interface MfaSubject {
	id: UserID;
	authenticatorTypes?: Set<number> | null;
}

function networkHashKey(): Buffer {
	return createHmac('sha256', Config.auth.sudoModeSecret).update(NETWORK_HASH_KEY_LABEL).digest();
}

function hashAuthorizedNetwork(userId: UserID, networkKey: string): string {
	return createHmac('sha256', networkHashKey()).update(`${userId}:${networkKey}`).digest('base64url').slice(0, 22);
}

function normalizeLegacyIp(ip: string): string {
	return parseIpAddress(ip)?.normalized ?? normalizeIpString(ip);
}

function isFresh(lastUsedAt: Date, now: number): boolean {
	return now - lastUsedAt.getTime() < AUTHORIZED_NETWORK_IDLE_MS;
}

export class IpAuthorizationRepository {
	constructor(private userAccountRepository: UserAccountRepository) {}

	async checkIpAuthorized(userId: UserID, ip: string, now = Date.now()): Promise<boolean> {
		const networkKey = getSameIpDecisionKey(ip);
		if (networkKey) {
			const networkHash = hashAuthorizedNetwork(userId, networkKey);
			const row = await fetchOne<AuthorizedNetworkRow>(GET_AUTHORIZED_NETWORK_CQL, {
				user_id: userId,
				network_hash: networkHash,
			});
			if (row && isFresh(row.last_used_at, now)) {
				if (now - row.last_used_at.getTime() >= AUTHORIZED_NETWORK_REFRESH_MS) {
					await upsertOne(
						AuthorizedNetworks.insert({user_id: userId, network_hash: networkHash, last_used_at: new Date(now)}),
					);
				}
				return true;
			}
		}
		if (!(await this.checkLegacyIpAuthorized(userId, ip))) {
			return false;
		}
		const user = await this.userAccountRepository.findUnique(userId);
		if (networkKey && user && !userHasMfa(user)) {
			await this.rememberNetwork(userId, networkKey, now);
		}
		return true;
	}

	async createAuthorizedIp(user: MfaSubject, ip: string, now = Date.now()): Promise<void> {
		if (userHasMfa(user)) {
			return;
		}
		const networkKey = getSameIpDecisionKey(ip);
		if (!networkKey) {
			return;
		}
		await this.rememberNetwork(user.id, networkKey, now);
		const legacyIp = normalizeLegacyIp(ip);
		await upsertOne(LegacyAuthorizedIps.insert({user_id: user.id, ip: legacyIp}));
		const legacyTrustKey = getSameIpDecisionKey(legacyIp);
		if (legacyTrustKey) {
			await upsertOne(LegacyAuthorizedIpTrustKeys.insert({user_id: user.id, trust_key: legacyTrustKey}));
		}
	}

	async createIpAuthorizationToken(userId: UserID, token: string, email: string): Promise<void> {
		await upsertOne(
			IpAuthorizationTokens.insert({
				token_: createIpAuthorizationToken(token),
				user_id: userId,
				email,
			}),
		);
	}

	async authorizeIpByToken(token: string): Promise<{
		userId: UserID;
		email: string;
	} | null> {
		const result = await fetchOne<IpAuthorizationTokenRow>(AUTHORIZE_IP_BY_TOKEN_CQL, {token_: token});
		if (!result) {
			return null;
		}
		await deleteOneOrMany(
			IpAuthorizationTokens.deleteByPk({
				token_: createIpAuthorizationToken(token),
				user_id: result.user_id,
			}),
		);
		const user = await this.userAccountRepository.findUnique(result.user_id);
		if (!user || user.flags & UserFlags.DELETED) {
			return null;
		}
		return {userId: result.user_id, email: result.email};
	}

	async listAuthorizedNetworks(userId: UserID, now = Date.now()): Promise<Array<{lastUsedAt: Date}>> {
		const rows = await fetchMany<AuthorizedNetworkRow>(LIST_AUTHORIZED_NETWORKS_CQL, {user_id: userId});
		return rows
			.filter((row) => isFresh(row.last_used_at, now))
			.map((row) => ({lastUsedAt: row.last_used_at}))
			.sort((left, right) => right.lastUsedAt.getTime() - left.lastUsedAt.getTime());
	}

	async deleteAllAuthorizedIps(userId: UserID): Promise<void> {
		await deleteOneOrMany(AuthorizedNetworks.deletePartition({user_id: userId}));
		await this.deleteLegacyAuthorizedIps(userId);
	}

	private async deleteLegacyAuthorizedIps(userId: UserID): Promise<void> {
		const [ips, trustKeys] = await Promise.all([
			fetchMany<LegacyAuthorizedIpRow>(LIST_LEGACY_AUTHORIZED_IPS_CQL, {user_id: userId}),
			fetchMany<LegacyAuthorizedIpTrustKeyRow>(LIST_LEGACY_AUTHORIZED_IP_TRUST_KEYS_CQL, {user_id: userId}),
		]);
		for (const row of ips) {
			await deleteOneOrMany(LegacyAuthorizedIps.deleteByPk({user_id: userId, ip: row.ip}));
		}
		for (const row of trustKeys) {
			await deleteOneOrMany(LegacyAuthorizedIpTrustKeys.deleteByPk({user_id: userId, trust_key: row.trust_key}));
		}
	}

	private async checkLegacyIpAuthorized(userId: UserID, ip: string): Promise<boolean> {
		const legacyIp = normalizeLegacyIp(ip);
		const trustKey = getSameIpDecisionKey(legacyIp);
		if (
			trustKey &&
			(await fetchOne<LegacyAuthorizedIpTrustKeyRow>(CHECK_LEGACY_TRUST_KEY_CQL, {
				user_id: userId,
				trust_key: trustKey,
			}))
		) {
			return true;
		}
		if (await fetchOne<LegacyAuthorizedIpRow>(CHECK_LEGACY_AUTHORIZED_IP_CQL, {user_id: userId, ip: legacyIp})) {
			return true;
		}
		if (!trustKey || trustKey === legacyIp) {
			return false;
		}
		const rows = await fetchMany<LegacyAuthorizedIpRow>(LIST_LEGACY_AUTHORIZED_IPS_CQL, {user_id: userId});
		return rows.some((row) => getSameIpDecisionKey(row.ip) === trustKey);
	}

	private async rememberNetwork(userId: UserID, networkKey: string, now: number): Promise<void> {
		await upsertOne(
			AuthorizedNetworks.insert({
				user_id: userId,
				network_hash: hashAuthorizedNetwork(userId, networkKey),
				last_used_at: new Date(now),
			}),
		);
		await this.trimAuthorizedNetworks(userId, now);
	}

	private async trimAuthorizedNetworks(userId: UserID, now: number): Promise<void> {
		const rows = await fetchMany<AuthorizedNetworkRow>(LIST_AUTHORIZED_NETWORKS_CQL, {user_id: userId});
		const stale = rows
			.sort((left, right) => right.last_used_at.getTime() - left.last_used_at.getTime())
			.filter((row, index) => index >= MAX_AUTHORIZED_NETWORKS_PER_USER || !isFresh(row.last_used_at, now));
		for (const row of stale) {
			await deleteOneOrMany(AuthorizedNetworks.deleteByPk({user_id: userId, network_hash: row.network_hash}));
		}
	}
}
