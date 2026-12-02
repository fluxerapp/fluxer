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
import {getSameIpDecisionKey} from '@fluxer/ip_utils/src/IpAddress';
import {ms} from 'itty-time';

export const AUTHORIZED_NETWORK_IDLE_MS = ms('90 days');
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

function isFresh(lastUsedAt: Date, now: number): boolean {
	return now - lastUsedAt.getTime() < AUTHORIZED_NETWORK_IDLE_MS;
}

function remainingTtlSeconds(lastUsedAt: Date, now: number): number {
	return Math.ceil((lastUsedAt.getTime() + AUTHORIZED_NETWORK_IDLE_MS - now) / 1000);
}

export class IpAuthorizationRepository {
	constructor(private userAccountRepository: UserAccountRepository) {}

	async checkIpAuthorized(userId: UserID, ip: string, now = Date.now()): Promise<boolean> {
		const networkKey = getSameIpDecisionKey(ip);
		if (!networkKey) {
			return false;
		}
		const networkHash = hashAuthorizedNetwork(userId, networkKey);
		const row = await fetchOne<AuthorizedNetworkRow>(GET_AUTHORIZED_NETWORK_CQL, {
			user_id: userId,
			network_hash: networkHash,
		});
		if (!row || !isFresh(row.last_used_at, now)) {
			return false;
		}
		if (now - row.last_used_at.getTime() >= AUTHORIZED_NETWORK_REFRESH_MS) {
			await upsertOne(
				AuthorizedNetworks.insert({user_id: userId, network_hash: networkHash, last_used_at: new Date(now)}),
			);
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
		await upsertOne(
			AuthorizedNetworks.insert({
				user_id: user.id,
				network_hash: hashAuthorizedNetwork(user.id, networkKey),
				last_used_at: new Date(now),
			}),
		);
		await this.trimAuthorizedNetworks(user.id, now);
	}

	async importAuthorizedNetworks(
		userId: UserID,
		networks: ReadonlyArray<{networkKey: string; lastUsedAt: Date}>,
		now = Date.now(),
	): Promise<number> {
		const newest = [...networks]
			.filter((network) => isFresh(network.lastUsedAt, now))
			.sort((left, right) => right.lastUsedAt.getTime() - left.lastUsedAt.getTime())
			.slice(0, MAX_AUTHORIZED_NETWORKS_PER_USER);
		for (const network of newest) {
			await upsertOne(
				AuthorizedNetworks.insertWithTtl(
					{
						user_id: userId,
						network_hash: hashAuthorizedNetwork(userId, network.networkKey),
						last_used_at: network.lastUsedAt,
					},
					remainingTtlSeconds(network.lastUsedAt, now),
				),
			);
		}
		await this.trimAuthorizedNetworks(userId, now);
		return newest.length;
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

	async listLegacyAuthorizedIps(userId: UserID): Promise<{ips: Array<string>; trustKeys: Array<string>}> {
		const [ips, trustKeys] = await Promise.all([
			fetchMany<LegacyAuthorizedIpRow>(LIST_LEGACY_AUTHORIZED_IPS_CQL, {user_id: userId}),
			fetchMany<LegacyAuthorizedIpTrustKeyRow>(LIST_LEGACY_AUTHORIZED_IP_TRUST_KEYS_CQL, {user_id: userId}),
		]);
		return {ips: ips.map((row) => row.ip), trustKeys: trustKeys.map((row) => row.trust_key)};
	}

	async deleteLegacyAuthorizedIps(userId: UserID): Promise<number> {
		const {ips, trustKeys} = await this.listLegacyAuthorizedIps(userId);
		for (const ip of ips) {
			await deleteOneOrMany(LegacyAuthorizedIps.deleteByPk({user_id: userId, ip}));
		}
		for (const trustKey of trustKeys) {
			await deleteOneOrMany(LegacyAuthorizedIpTrustKeys.deleteByPk({user_id: userId, trust_key: trustKey}));
		}
		return ips.length + trustKeys.length;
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
