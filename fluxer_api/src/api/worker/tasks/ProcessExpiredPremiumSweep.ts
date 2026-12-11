// SPDX-License-Identifier: AGPL-3.0-or-later

import type {PremiumSourceRow} from '@app/api/database/types/ExtensionTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import type {PremiumStateReconciliationQueueService} from '@app/api/infrastructure/PremiumStateReconciliationQueueService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import {Logger} from '@app/api/Logger';
import type {User} from '@app/api/models/User';
import {listPremiumSources} from '@app/api/premium/PremiumSources';
import {isPremiumTieringActive} from '@app/api/stripe/BillingConfigCache';
import {endPremium} from '@app/api/user/PremiumEnd';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {checkIsPremium, shouldStripExpiredPremium} from '@app/api/user/UserHelpers';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import {PremiumFlags, UserPremiumTypes} from '@fluxer/constants/src/UserConstants';
import type {WorkerTaskHandler} from '@pkgs/worker/src/contracts/WorkerTask';
import {ms} from 'itty-time';

const BATCH_SIZE = 100;
const SOURCE_REFRESH_STALE_MS = ms('30 minutes');
const SOURCE_REFRESH_DEFER_LIMIT_MS = ms('1 day');

interface SweepResult {
	processed: number;
	stripped: number;
	sanitized: number;
	reconcileEnqueued: number;
	sourceRefreshPending: number;
	skipped: number;
	failed: number;
}

interface SweepDeps {
	userRepository: UserRepository;
	guildRepository: GuildRepository;
	userCacheService: UserCacheService;
	gatewayService: IGatewayService;
	premiumStateReconciliationQueueService: PremiumStateReconciliationQueueService;
}

function isAwaitingSourceRefresh(row: PremiumSourceRow, now: number): boolean {
	if (row.premium_type !== UserPremiumTypes.SUBSCRIPTION || !row.until) {
		return false;
	}
	const accessEndMs = Math.max(row.until.getTime(), row.grace_ends_at?.getTime() ?? 0);
	const updatedMs = row.updated_at?.getTime() ?? 0;
	return (
		updatedMs < now - SOURCE_REFRESH_STALE_MS &&
		updatedMs < accessEndMs &&
		accessEndMs > now - SOURCE_REFRESH_DEFER_LIMIT_MS
	);
}

async function countSourcesAwaitingRefresh(user: User): Promise<number> {
	const now = Date.now();
	return (await listPremiumSources(user.id)).filter((row) => isAwaitingSourceRefresh(row, now)).length;
}

async function processUser(user: User, deps: SweepDeps, result: SweepResult): Promise<void> {
	if (user.isBot) {
		result.skipped += 1;
		return;
	}
	if ((user.premiumType ?? 0) <= 0) {
		result.skipped += 1;
		return;
	}
	if (user.premiumType === UserPremiumTypes.LIFETIME) {
		result.skipped += 1;
		return;
	}
	if ((user.premiumFlags & PremiumFlags.ENABLED_OVERRIDE) !== 0) {
		result.skipped += 1;
		return;
	}
	if (!shouldStripExpiredPremium(user)) {
		if (user.premiumType === UserPremiumTypes.SUBSCRIPTION && (user.stripeSubscriptionId || user.stripeCustomerId)) {
			try {
				await deps.premiumStateReconciliationQueueService.enqueueUser(user.id);
				result.reconcileEnqueued += 1;
			} catch (error) {
				Logger.warn(
					{userId: user.id.toString(), error},
					'Failed to enqueue active subscription user for reconciliation during sweep',
				);
			}
		}
		result.skipped += 1;
		return;
	}
	if (checkIsPremium(user)) {
		result.skipped += 1;
		return;
	}
	const pendingSources = await countSourcesAwaitingRefresh(user);
	if (pendingSources > 0) {
		result.sourceRefreshPending += pendingSources;
		result.skipped += 1;
		return;
	}
	try {
		const {sanitized} = await endPremium(user, deps);
		result.stripped += 1;
		if (sanitized) {
			result.sanitized += 1;
		}
	} catch (error) {
		Logger.error({userId: user.id.toString(), error}, 'Failed to strip expired premium during sweep');
		result.failed += 1;
	}
}

async function processExpiredPremiumSweepCore(deps: SweepDeps): Promise<SweepResult> {
	const result: SweepResult = {
		processed: 0,
		stripped: 0,
		sanitized: 0,
		reconcileEnqueued: 0,
		sourceRefreshPending: 0,
		skipped: 0,
		failed: 0,
	};
	if (!isPremiumTieringActive()) {
		Logger.debug('Skipping expired premium sweep because premium tiering is not active');
		return result;
	}
	Logger.debug('Starting expired premium sweep');
	let pageState: string | null = null;
	do {
		const page = await deps.userRepository.scanAllUsersPage(BATCH_SIZE, pageState);
		pageState = page.pageState;
		const users = page.users;
		if (users.length === 0) continue;
		for (const user of users) {
			try {
				await processUser(user, deps, result);
			} catch (error) {
				Logger.error({error, userId: user.id}, 'Unhandled error processing user in expired premium sweep');
				result.failed += 1;
			}
		}
		result.processed += users.length;
		if (result.processed % 1000 === 0) {
			Logger.debug(
				{processed: result.processed, stripped: result.stripped, sanitized: result.sanitized},
				'Expired premium sweep progress',
			);
		}
	} while (pageState);
	Logger.info(
		{
			processed: result.processed,
			stripped: result.stripped,
			sanitized: result.sanitized,
			reconcileEnqueued: result.reconcileEnqueued,
			sourceRefreshPending: result.sourceRefreshPending,
			skipped: result.skipped,
			failed: result.failed,
		},
		'Completed expired premium sweep',
	);
	return result;
}

const processExpiredPremiumSweep: WorkerTaskHandler = async (_payload, helpers) => {
	helpers.logger.debug('Processing expired premium sweep task');
	const {userRepository, guildRepository, userCacheService, gatewayService, premiumStateReconciliationQueueService} =
		getWorkerDependencies();
	await processExpiredPremiumSweepCore({
		userRepository,
		guildRepository,
		userCacheService,
		gatewayService,
		premiumStateReconciliationQueueService,
	});
};

export default processExpiredPremiumSweep;
