// SPDX-License-Identifier: AGPL-3.0-or-later

import {userHasMfa} from '@app/api/auth/services/SudoMethods';
import type {UserID} from '@app/api/BrandedTypes';
import {fetchMany} from '@app/api/database/CassandraQueryExecution';
import {Logger} from '@app/api/Logger';
import {LegacyAuthorizedIps, LegacyAuthorizedIpTrustKeys} from '@app/api/Tables';
import {AUTHORIZED_NETWORK_IDLE_MS} from '@app/api/user/repositories/auth/IpAuthorizationRepository';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {WorkerQueueOverflowError} from '@app/api/worker/WorkerQueueOverflowError';
import type {WorkerService} from '@app/api/worker/WorkerService';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {getSameIpDecisionKey} from '@fluxer/ip_utils/src/IpAddress';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';

const DONE_KEY = 'backfill:authorized_networks:done';
const CLAIM_KEY = 'backfill:authorized_networks:queued';
const CLAIM_TTL_SECONDS = ms('6 hours') / 1000;
const DEFAULT_PAGE_SIZE = 500;

type MigrationRepository = Pick<
	UserRepository,
	| 'findUnique'
	| 'listAuthSessions'
	| 'listAuthSessionTombstones'
	| 'listLegacyAuthorizedIps'
	| 'deleteLegacyAuthorizedIps'
	| 'importAuthorizedNetworks'
>;

interface AuthorizedNetworksMigrationSummary {
	users: number;
	legacyRowsDeleted: number;
	networksKept: number;
	usersCleared: number;
	failed: number;
}

const LEGACY_TABLES = [
	{
		first: (limit: number) => LegacyAuthorizedIps.select({limit}),
		next: (limit: number) =>
			LegacyAuthorizedIps.select({where: LegacyAuthorizedIps.where.tokenGt('user_id', 'last_user_id'), limit}),
	},
	{
		first: (limit: number) => LegacyAuthorizedIpTrustKeys.select({limit}),
		next: (limit: number) =>
			LegacyAuthorizedIpTrustKeys.select({
				where: LegacyAuthorizedIpTrustKeys.where.tokenGt('user_id', 'last_user_id'),
				limit,
			}),
	},
];

async function collectNetworkUse(
	repository: MigrationRepository,
	userId: UserID,
	lastActive: {ip: string | null; at: Date | null},
): Promise<Map<string, Date>> {
	const [sessions, tombstones] = await Promise.all([
		repository.listAuthSessions(userId),
		repository.listAuthSessionTombstones(userId),
	]);
	const sightings: Array<{ip: string | null; at: Date | null}> = [
		lastActive,
		...sessions.map((session) => ({ip: session.clientIp, at: session.approximateLastUsedAt ?? session.createdAt})),
		...tombstones.map((tombstone) => ({ip: tombstone.clientIp, at: tombstone.approximateLastUsedAt})),
	];
	const latest = new Map<string, Date>();
	for (const {ip, at} of sightings) {
		const key = ip ? getSameIpDecisionKey(ip) : null;
		if (!key || !at) continue;
		const previous = latest.get(key);
		if (!previous || previous.getTime() < at.getTime()) latest.set(key, at);
	}
	return latest;
}

async function migrateUserAuthorizedNetworks(
	repository: MigrationRepository,
	userId: UserID,
	now = Date.now(),
): Promise<{deleted: number; kept: number}> {
	const user = await repository.findUnique(userId);
	const eligible = user !== null && !user.isBot && (user.flags & UserFlags.DELETED) === 0n && !userHasMfa(user);
	let kept = 0;
	if (eligible) {
		const legacy = await repository.listLegacyAuthorizedIps(userId);
		const legacyKeys = new Set([...legacy.ips.flatMap((ip) => getSameIpDecisionKey(ip) ?? []), ...legacy.trustKeys]);
		const use = await collectNetworkUse(repository, userId, {ip: user.lastActiveIp, at: user.lastActiveAt});
		const networks = [...legacyKeys].flatMap((networkKey) => {
			const lastUsedAt = use.get(networkKey);
			return lastUsedAt && now - lastUsedAt.getTime() < AUTHORIZED_NETWORK_IDLE_MS ? [{networkKey, lastUsedAt}] : [];
		});
		kept = networks.length > 0 ? await repository.importAuthorizedNetworks(userId, networks) : 0;
	}
	const deleted = await repository.deleteLegacyAuthorizedIps(userId);
	return {deleted, kept};
}

async function migrateAuthorizedNetworks(
	repository: MigrationRepository,
	pageSize = DEFAULT_PAGE_SIZE,
): Promise<AuthorizedNetworksMigrationSummary> {
	const summary: AuthorizedNetworksMigrationSummary = {
		users: 0,
		legacyRowsDeleted: 0,
		networksKept: 0,
		usersCleared: 0,
		failed: 0,
	};
	for (const table of LEGACY_TABLES) {
		let cursor: UserID | undefined;
		while (true) {
			const page =
				cursor === undefined
					? await fetchMany<{user_id: UserID}>(table.first(pageSize).bind({}))
					: await fetchMany<{user_id: UserID}>(table.next(pageSize).bind({last_user_id: cursor}));
			for (const userId of new Set(page.map((row) => row.user_id))) {
				summary.users++;
				try {
					const result = await migrateUserAuthorizedNetworks(repository, userId);
					summary.legacyRowsDeleted += result.deleted;
					summary.networksKept += result.kept;
					if (result.kept === 0) summary.usersCleared++;
				} catch (error) {
					summary.failed++;
					Logger.error({error, userId: userId.toString()}, 'Failed to migrate the authorized networks of a user');
				}
			}
			if (page.length < pageSize) break;
			cursor = page[page.length - 1]!.user_id;
		}
	}
	Logger.info(summary, 'Migrated authorized IPs to authorized networks');
	return summary;
}

export async function queueAuthorizedNetworksMigration(
	kvClient: Pick<IKVProvider, 'get' | 'setnx' | 'del'>,
	workerService: Pick<WorkerService, 'addJob'>,
): Promise<void> {
	if ((await kvClient.get(DONE_KEY)) !== null) return;
	if (!(await kvClient.setnx(CLAIM_KEY, '1', CLAIM_TTL_SECONDS))) return;
	try {
		await workerService.addJob('migrateAuthorizedNetworks', {});
	} catch (error) {
		await kvClient.del(CLAIM_KEY);
		if (!(error instanceof WorkerQueueOverflowError)) throw error;
		Logger.warn('Dropped the authorized networks migration job, jobs stream is at its limit');
	}
}

const migrateAuthorizedNetworksTask: WorkerTaskHandler = async () => {
	const {userRepository, kvClient} = getWorkerDependencies();
	const summary = await migrateAuthorizedNetworks(userRepository);
	if (summary.failed > 0) throw new Error(`Authorized networks migration failed for ${summary.failed} users`);
	await kvClient.set(DONE_KEY, new Date().toISOString());
};

export default migrateAuthorizedNetworksTask;
