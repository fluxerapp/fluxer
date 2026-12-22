// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {ResourceLockedError} from '@fluxer/errors/src/domains/core/ResourceLockedError';
import {FluxerError} from '@fluxer/errors/src/FluxerError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';

const REACTION_LOCK_TTL_SECONDS = 10;
const REACTION_LOCK_RENEW_MS = 3_000;
const REACTION_LOCK_WAIT_MS = 3_000;
const REACTION_LOCK_RETRY_MS = 25;
const RECOUNT_MARK_CLAIM_SECONDS = 2;

interface ReactionWriteLockOptions<T> {
	cacheService: ICacheService;
	lockKey: string;
	recountKey: string;
	run: () => Promise<T>;
	markForRecount: () => Promise<Date | null>;
}

interface RecountMark {
	cacheService: ICacheService;
	lockKey: string;
	recountKey: string;
	markForRecount: () => Promise<Date | null>;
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

async function pendingRecountKnown(cacheService: ICacheService, cutoffKey: string): Promise<boolean> {
	const cutoff = await cacheService.get<number>(cutoffKey);
	return cutoff !== null && cutoff > Date.now();
}

async function claimRecountMark(
	cacheService: ICacheService,
	recountKey: string,
): Promise<{pending: boolean; token: string | null}> {
	const cutoffKey = `${recountKey}:cutoff`;
	const deadline = Date.now() + RECOUNT_MARK_CLAIM_SECONDS * 1000;
	for (;;) {
		if (await pendingRecountKnown(cacheService, cutoffKey)) return {pending: true, token: null};
		const token = await cacheService.acquireLock(`${recountKey}:claim`, RECOUNT_MARK_CLAIM_SECONDS);
		if (token !== null || Date.now() >= deadline) return {pending: false, token};
		await new Promise((resolve) => setTimeout(resolve, REACTION_LOCK_RETRY_MS));
	}
}

async function markOrLog(
	{cacheService, lockKey, recountKey, markForRecount}: RecountMark,
	kvReachable: boolean,
): Promise<void> {
	let claim: string | null = null;
	try {
		if (kvReachable) {
			const {pending, token} = await claimRecountMark(cacheService, recountKey);
			if (pending) return;
			claim = token;
		}
	} catch {
		claim = null;
	}
	try {
		const cutoff = await markForRecount();
		const seconds = cutoff ? Math.floor((cutoff.getTime() - Date.now()) / 1000) : 0;
		if (cutoff && seconds > 0) {
			await cacheService.set(`${recountKey}:cutoff`, cutoff.getTime(), seconds).catch(() => undefined);
		}
	} catch (error) {
		Logger.error({lockKey, error}, 'Failed to mark message for a reaction recount');
	} finally {
		if (claim !== null) await cacheService.releaseLock(`${recountKey}:claim`, claim).catch(() => false);
	}
}

export async function withReactionWriteLock<T>({
	cacheService,
	lockKey,
	recountKey,
	run,
	markForRecount,
}: ReactionWriteLockOptions<T>): Promise<T> {
	const mark = {cacheService, lockKey, recountKey, markForRecount};
	const token = await acquireReactionLock(cacheService, lockKey);
	if (token === null) {
		try {
			return await run();
		} finally {
			await markOrLog(mark, false);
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
		if (!held || !released || failedMidWrite) await markOrLog(mark, true);
	}
}
