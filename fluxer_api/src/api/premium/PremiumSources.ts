// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {deleteOneOrMany, fetchMany, upsertOne} from '@app/api/database/CassandraQueryExecution';
import type {PremiumSourceRow} from '@app/api/database/types/ExtensionTypes';
import type {UserRow} from '@app/api/database/types/UserTypes';
import {Logger} from '@app/api/Logger';
import {getGatewayService} from '@app/api/middleware/ServiceRegistry';
import {getUserCacheService, getUserRepository} from '@app/api/middleware/ServiceSingletons';
import type {User} from '@app/api/models/User';
import {PremiumSources} from '@app/api/Tables';
import {shiftGiftExtensionEnd} from '@app/api/user/GiftExtensionShift';
import {clearPerksSanitizedFlag, PREMIUM_GRACE_PERIOD_MS} from '@app/api/user/UserHelpers';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';
import {UserFlags, UserPremiumTypes} from '@fluxer/constants/src/UserConstants';

const USER_WRITE_ATTEMPTS = 3;

const LIST_PREMIUM_SOURCES = PremiumSources.select({where: PremiumSources.where.eq('user_id')});

export interface PremiumSourceUpdate {
	userId: UserID;
	source: string;
	premiumType: 1 | 2 | null;
	until: Date | null;
	billingCycle: string | null;
	willCancel: boolean;
	graceEndsAt: Date | null;
	provider: string | null;
	since?: Date | null;
	endedAt?: Date | null;
}

interface WriteHints {
	since: Date | null;
	endedAt: Date | null;
}

const NO_HINTS: WriteHints = {since: null, endedAt: null};

function isStripeRenewalPending(user: User, premiumUntil: Date, now: Date): boolean {
	return (
		user.premiumType === UserPremiumTypes.SUBSCRIPTION &&
		!user.premiumWillCancel &&
		user.premiumGraceEndsAt === null &&
		now.getTime() < premiumUntil.getTime() + PREMIUM_GRACE_PERIOD_MS
	);
}

export function isStripeSubscriptionActive(user: User, now: Date): boolean {
	if (!user.stripeSubscriptionId || user.premiumBillingCycle === null || user.premiumUntil === null) return false;
	return user.premiumUntil > now || isStripeRenewalPending(user, user.premiumUntil, now);
}

export async function listPremiumSources(userId: UserID): Promise<Array<PremiumSourceRow>> {
	return fetchMany<PremiumSourceRow>(LIST_PREMIUM_SOURCES.bind({user_id: userId}));
}

function accessEnd(row: PremiumSourceRow): Date | null {
	if (row.premium_type === null || row.until === null) return null;
	if (row.grace_ends_at && row.grace_ends_at.getTime() > row.until.getTime()) return row.grace_ends_at;
	return row.until;
}

function isActive(row: PremiumSourceRow, now: Date): boolean {
	if (row.premium_type === UserPremiumTypes.LIFETIME) return true;
	const end = accessEnd(row);
	return end !== null && end.getTime() > now.getTime();
}

export function selectActivePremiumSource(rows: ReadonlyArray<PremiumSourceRow>, now: Date): PremiumSourceRow | null {
	let best: PremiumSourceRow | null = null;
	for (const row of rows) {
		if (!isActive(row, now)) continue;
		if (row.premium_type === UserPremiumTypes.LIFETIME) return row;
		if (!best || (accessEnd(row)?.getTime() ?? 0) > (accessEnd(best)?.getTime() ?? 0)) best = row;
	}
	return best;
}

export async function findActiveSubscriptionSource(userId: UserID, now = new Date()): Promise<PremiumSourceRow | null> {
	const rows = (await listPremiumSources(userId)).filter((row) => row.premium_type === UserPremiumTypes.SUBSCRIPTION);
	return selectActivePremiumSource(rows, now);
}

export async function hasActivePremiumSource(userId: UserID, now = new Date()): Promise<boolean> {
	return selectActivePremiumSource(await listPremiumSources(userId), now) !== null;
}

function sameTime(left: Date | null | undefined, right: Date | null | undefined): boolean {
	return (left?.getTime() ?? null) === (right?.getTime() ?? null);
}

function setIfChanged<K extends keyof UserRow>(
	patch: Partial<UserRow>,
	key: K,
	current: UserRow[K],
	next: UserRow[K],
): void {
	if (current instanceof Date || next instanceof Date) {
		if (!sameTime(current as Date | null, next as Date | null)) patch[key] = next;
		return;
	}
	if ((current ?? null) !== (next ?? null)) patch[key] = next;
}

function buildLifetimePatch(user: User, now: Date): Partial<UserRow> {
	const patch: Partial<UserRow> = {};
	setIfChanged(patch, 'premium_type', user.premiumType, UserPremiumTypes.LIFETIME);
	setIfChanged(patch, 'premium_since', user.premiumSince, user.premiumSince ?? now);
	setIfChanged(patch, 'premium_until', user.premiumUntil, null);
	setIfChanged(patch, 'premium_will_cancel', user.premiumWillCancel, false);
	setIfChanged(patch, 'premium_billing_cycle', user.premiumBillingCycle, null);
	setIfChanged(patch, 'premium_grace_ends_at', user.premiumGraceEndsAt, null);
	setIfChanged(patch, 'has_ever_purchased', user.hasEverPurchased, true);
	setIfChanged(patch, 'premium_flags', user.premiumFlags, clearPerksSanitizedFlag(user.premiumFlags));
	return patch;
}

function resolvePremiumSince(user: User, since: Date | null, now: Date): Date {
	if (!since) return user.premiumSince ?? now;
	return user.premiumSince && user.premiumSince <= since ? user.premiumSince : since;
}

function buildGrantPatch(user: User, row: PremiumSourceRow, now: Date, since: Date | null): Partial<UserRow> {
	const patch: Partial<UserRow> = {};
	const until = row.until;
	if (!until) return patch;
	const oldUntil = user.premiumUntil;
	if (isStripeSubscriptionActive(user, now)) {
		if (oldUntil && oldUntil.getTime() >= until.getTime()) return patch;
		setIfChanged(patch, 'premium_type', user.premiumType, UserPremiumTypes.SUBSCRIPTION);
		setIfChanged(patch, 'premium_until', oldUntil, until);
		setIfChanged(patch, 'has_ever_purchased', user.hasEverPurchased, true);
		return patch;
	}
	const inGrace =
		oldUntil !== null &&
		user.premiumGraceEndsAt !== null &&
		user.premiumGraceEndsAt.getTime() > oldUntil.getTime() &&
		user.premiumGraceEndsAt.getTime() > now.getTime();
	const anchorMs = inGrace ? oldUntil.getTime() : Math.max(now.getTime(), oldUntil?.getTime() ?? 0);
	const giftEnd = user.premiumGiftExtensionEndsAt;
	setIfChanged(patch, 'premium_type', user.premiumType, UserPremiumTypes.SUBSCRIPTION);
	setIfChanged(patch, 'premium_since', user.premiumSince, resolvePremiumSince(user, since, now));
	setIfChanged(patch, 'premium_until', oldUntil, until);
	setIfChanged(patch, 'premium_gift_extension_ends_at', giftEnd, shiftGiftExtensionEnd(giftEnd, anchorMs, until));
	setIfChanged(patch, 'premium_grace_ends_at', user.premiumGraceEndsAt, row.grace_ends_at ?? null);
	setIfChanged(patch, 'premium_will_cancel', user.premiumWillCancel, row.will_cancel === true);
	setIfChanged(patch, 'premium_billing_cycle', user.premiumBillingCycle, row.billing_cycle ?? null);
	setIfChanged(patch, 'has_ever_purchased', user.hasEverPurchased, true);
	setIfChanged(patch, 'premium_flags', user.premiumFlags, clearPerksSanitizedFlag(user.premiumFlags));
	return patch;
}

function buildCutPatch(
	user: User,
	endedRows: ReadonlyArray<PremiumSourceRow>,
	now: Date,
	endedAt: Date | null,
): Partial<UserRow> {
	const patch: Partial<UserRow> = {};
	const premiumUntil = user.premiumUntil;
	if (user.premiumType !== UserPremiumTypes.SUBSCRIPTION || !premiumUntil || isStripeSubscriptionActive(user, now)) {
		return patch;
	}
	const untilMs = premiumUntil.getTime();
	const owner = endedRows.find((row) => [row.until, row.grace_ends_at].some((value) => value?.getTime() === untilMs));
	if (!owner) return patch;
	const cutMs = Math.min(untilMs, endedAt?.getTime() ?? now.getTime());
	const cutAt = new Date(cutMs);
	setIfChanged(patch, 'premium_until', premiumUntil, cutAt);
	setIfChanged(patch, 'premium_grace_ends_at', user.premiumGraceEndsAt, cutAt);
	const giftEnd = user.premiumGiftExtensionEndsAt;
	if (giftEnd && giftEnd.getTime() > untilMs && cutMs < untilMs) {
		setIfChanged(patch, 'premium_gift_extension_ends_at', giftEnd, new Date(giftEnd.getTime() - (untilMs - cutMs)));
	}
	return patch;
}

async function applyToUser(
	userId: UserID,
	endedRows: ReadonlyArray<PremiumSourceRow>,
	hints: WriteHints,
): Promise<void> {
	const users = getUserRepository();
	const user = await users.findUnique(userId);
	if (!user || user.isBot || (user.flags & UserFlags.DELETED) !== 0n) return;
	const now = new Date();
	const rows = await listPremiumSources(userId);
	const best = selectActivePremiumSource(rows, now);
	let patch: Partial<UserRow>;
	if (best?.premium_type === UserPremiumTypes.LIFETIME) {
		patch = buildLifetimePatch(user, now);
	} else if (user.premiumType === UserPremiumTypes.LIFETIME) {
		return;
	} else if (best) {
		patch = buildGrantPatch(user, best, now, hints.since);
	} else {
		patch = buildCutPatch(user, [...endedRows, ...rows.filter((row) => !isActive(row, now))], now, hints.endedAt);
	}
	if (Object.keys(patch).length === 0) return;
	const updated = await users.patchUpsert(user.id, patch, user.toRow());
	getUserCacheService().setUserPartialResponseFromUserInBackground(updated);
	await dispatchUserUpdate(getGatewayService(), updated);
	Logger.debug({userId: userId.toString(), fields: Object.keys(patch)}, 'Applied premium sources to user');
}

async function applyWithRetry(
	userId: UserID,
	endedRows: ReadonlyArray<PremiumSourceRow>,
	hints: WriteHints = NO_HINTS,
): Promise<void> {
	for (let attempt = 1; attempt <= USER_WRITE_ATTEMPTS; attempt++) {
		try {
			await applyToUser(userId, endedRows, hints);
			return;
		} catch (error) {
			if (attempt === USER_WRITE_ATTEMPTS) throw error;
			Logger.warn({error, userId: userId.toString(), attempt}, 'Retrying a premium source write');
		}
	}
}

export async function writePremiumSource(update: PremiumSourceUpdate): Promise<void> {
	const previous = (await listPremiumSources(update.userId)).find((row) => row.source === update.source) ?? null;
	if (update.premiumType === null) {
		await deleteOneOrMany(PremiumSources.deleteByPk({user_id: update.userId, source: update.source}));
	} else {
		await upsertOne(
			PremiumSources.insert({
				user_id: update.userId,
				source: update.source,
				premium_type: update.premiumType,
				until: update.until,
				billing_cycle: update.billingCycle,
				will_cancel: update.willCancel,
				grace_ends_at: update.graceEndsAt,
				provider: update.provider,
				updated_at: new Date(),
			}),
		);
	}
	await applyWithRetry(update.userId, previous ? [previous] : [], {
		since: update.since ?? null,
		endedAt: update.endedAt ?? null,
	});
}

export async function reapplyPremiumSources(userId: UserID): Promise<boolean> {
	try {
		if ((await listPremiumSources(userId)).length === 0) return false;
		await applyWithRetry(userId, []);
		return true;
	} catch (error) {
		Logger.warn({error, userId: userId.toString()}, 'Failed to reapply premium sources after a Stripe change');
		return false;
	}
}

export async function deletePremiumSources(userId: UserID): Promise<void> {
	await deleteOneOrMany(PremiumSources.deletePartition({user_id: userId}));
}
