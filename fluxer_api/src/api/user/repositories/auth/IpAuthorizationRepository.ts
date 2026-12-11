// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHmac} from 'node:crypto';
import {userHasMfa} from '@app/api/auth/services/SudoMethods';
import {createIpAuthorizationToken, type UserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {deleteOneOrMany, fetchMany, fetchOne, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {AuthorizedNetworkRow, IpAuthorizationTokenRow} from '@app/api/database/types/AuthTypes';
import {AuthorizedNetworks, IpAuthorizationTokens} from '@app/api/Tables';
import type {UserAccountRepository} from '@app/api/user/repositories/account/UserAccountRepository';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {getSameIpDecisionKey} from '@fluxer/ip_utils/src/IpAddress';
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
interface MfaSubject {
	id: UserID;
	authenticatorTypes?: Set<number> | null;
}

function networkHash(secret: string, userId: UserID, networkKey: string): string {
	const key = createHmac('sha256', secret).update(NETWORK_HASH_KEY_LABEL).digest();
	return createHmac('sha256', key).update(`${userId}:${networkKey}`).digest('base64url').slice(0, 22);
}

function hashAuthorizedNetwork(userId: UserID, networkKey: string): string {
	return networkHash(Config.auth.addressHashSecret, userId, networkKey);
}

function legacyAuthorizedNetworkHash(userId: UserID, networkKey: string): string {
	return networkHash(Config.auth.sudoModeSecret, userId, networkKey);
}

function isFresh(lastUsedAt: Date, now: number): boolean {
	return now - lastUsedAt.getTime() < AUTHORIZED_NETWORK_IDLE_MS;
}

export class IpAuthorizationRepository {
	constructor(private userAccountRepository: UserAccountRepository) {}

	async checkIpAuthorized(userId: UserID, ip: string, now = Date.now()): Promise<boolean> {
		const networkKey = getSameIpDecisionKey(ip);
		if (!networkKey) {
			return false;
		}
		const hash = hashAuthorizedNetwork(userId, networkKey);
		const row = await fetchOne<AuthorizedNetworkRow>(GET_AUTHORIZED_NETWORK_CQL, {user_id: userId, network_hash: hash});
		if (row && isFresh(row.last_used_at, now)) {
			if (now - row.last_used_at.getTime() >= AUTHORIZED_NETWORK_REFRESH_MS) {
				await upsertOne(AuthorizedNetworks.insert({user_id: userId, network_hash: hash, last_used_at: new Date(now)}));
			}
			return true;
		}
		const legacyHash = legacyAuthorizedNetworkHash(userId, networkKey);
		const legacy = await fetchOne<AuthorizedNetworkRow>(GET_AUTHORIZED_NETWORK_CQL, {
			user_id: userId,
			network_hash: legacyHash,
		});
		if (!legacy || !isFresh(legacy.last_used_at, now)) {
			return false;
		}
		await upsertOne(AuthorizedNetworks.insert({user_id: userId, network_hash: hash, last_used_at: new Date(now)}));
		await deleteOneOrMany(AuthorizedNetworks.deleteByPk({user_id: userId, network_hash: legacyHash}));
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
