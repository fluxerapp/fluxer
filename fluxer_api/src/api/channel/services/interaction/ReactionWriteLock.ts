// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {ResourceLockedError} from '@fluxer/errors/src/domains/core/ResourceLockedError';
import {FluxerError} from '@fluxer/errors/src/FluxerError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

const REACTION_LOCK_TTL_SECONDS = 10;
const REACTION_LOCK_RENEW_MS = 3_000;
const REACTION_LOCK_WAIT_MS = 3_000;
const REACTION_LOCK_RETRY_MS = 25;

interface ReactionWriteLockOptions<T> {
	cacheService: ICacheService;
	lockKey: string;
	run: () => Promise<T>;
	markForRecount: () => Promise<void>;
}

async function acquireReactionLock(cacheService: ICacheService, lockKey: string): Promise<string | null> {
	const deadline = Date.now() + REACTION_LOCK_WAIT_MS;
	try {
		for (;;) {
			const token = await cacheService.acquireLock(lockKey, REACTION_LOCK_TTL_SECONDS);
			if (token !== null) return token;
			if (Date.now() >= deadline) throw new ResourceLockedError();
			await new Promise((resolve) => setTimeout(resolve, REACTION_LOCK_RETRY_MS));
		}
	} catch (error) {
		if (error instanceof ResourceLockedError) throw error;
		Logger.warn({lockKey, error}, 'Reaction lock unavailable, writing without it');
		return null;
	}
}

async function markOrLog(lockKey: string, markForRecount: () => Promise<void>): Promise<void> {
	try {
		await markForRecount();
	} catch (error) {
		Logger.error({lockKey, error}, 'Failed to mark message for a reaction recount');
	}
}

export async function withReactionWriteLock<T>({
	cacheService,
	lockKey,
	run,
	markForRecount,
}: ReactionWriteLockOptions<T>): Promise<T> {
	const token = await acquireReactionLock(cacheService, lockKey);
	if (token === null) {
		try {
			return await run();
		} finally {
			await markOrLog(lockKey, markForRecount);
		}
	}
	let held = true;
	let failedMidWrite = false;
	let confirmedAt = Date.now();
	let renewal = Promise.resolve();
	const renew = async (): Promise<void> => {
		if (!held) return;
		const renewedAt = Date.now();
		try {
			held = await cacheService.extendLock(lockKey, token, REACTION_LOCK_TTL_SECONDS);
		} catch {
			held = false;
		}
		if (held) confirmedAt = renewedAt;
	};
	const timer = setInterval(() => {
		renewal = renewal.then(renew);
	}, REACTION_LOCK_RENEW_MS);
	try {
		return await run();
	} catch (error) {
		failedMidWrite = !(error instanceof FluxerError);
		throw error;
	} finally {
		clearInterval(timer);
		await renewal;
		let released: boolean;
		try {
			released = await cacheService.releaseLock(lockKey, token);
		} catch {
			released = Date.now() - confirmedAt < REACTION_LOCK_TTL_SECONDS * 1000;
		}
		if (!held || !released) Logger.warn({lockKey}, 'Reaction lock lost during the write');
		if (!held || !released || failedMidWrite) await markOrLog(lockKey, markForRecount);
	}
}
