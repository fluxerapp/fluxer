// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import {getGatewayService} from '@app/api/middleware/ServiceRegistry';
import {
	getPremiumStateReconciliationQueueService,
	getUserCacheService,
	getUserRepository,
} from '@app/api/middleware/ServiceSingletons';
import {createGiftCodeRow, mapGiftDurationMonthsToFields} from '@app/api/models/GiftCode';
import {hasActivePremiumSource, reapplyPremiumSources} from '@app/api/premium/PremiumSources';
import {StripeGiftReversalHandler} from '@app/api/stripe/services/StripeGiftReversalHandler';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';

function reversalHandler(): StripeGiftReversalHandler {
	return new StripeGiftReversalHandler(
		getUserRepository(),
		getGatewayService(),
		getPremiumStateReconciliationQueueService(),
	);
}

export async function issueExtensionGiftCode(params: {
	code: string;
	purchaserId: UserID;
	durationMonths: number;
	linkOnly: boolean;
	source: string;
}): Promise<void> {
	const users = getUserRepository();
	if (await users.findGiftCode(params.code)) return;
	const duration = mapGiftDurationMonthsToFields(params.durationMonths);
	await users.createGiftCode(
		createGiftCodeRow({
			code: params.code,
			durationType: duration.durationType,
			durationQuantity: duration.durationQuantity,
			createdAt: new Date(),
			createdByUserId: params.purchaserId,
			linkOnly: params.linkOnly,
		}),
	);
	const purchaser = await users.findUnique(params.purchaserId);
	if (!purchaser) return;
	const updated = await users.patchUpsert(
		purchaser.id,
		{
			gift_inventory_server_seq: (purchaser.giftInventoryServerSeq ?? 0) + 1,
			...(purchaser.hasEverPurchased ? {} : {has_ever_purchased: true}),
		},
		purchaser.toRow(),
	);
	getUserCacheService().setUserPartialResponseFromUserInBackground(updated);
	await dispatchUserUpdate(getGatewayService(), updated);
	Logger.info({purchaserId: params.purchaserId.toString(), source: params.source}, 'Issued a gift code for a hook');
}

export async function reverseExtensionGiftCode(code: string, reason: string): Promise<void> {
	const users = getUserRepository();
	const gift = await users.findGiftCode(code);
	if (!gift || gift.revokedAt) return;
	const redeemerId = gift.redeemedByUserId;
	if (redeemerId !== null) {
		if (await hasActivePremiumSource(redeemerId)) {
			const redeemer = await users.findUnique(redeemerId);
			if (redeemer) {
				await reversalHandler().reverseStackedGift(redeemer, gift);
				await reapplyPremiumSources(redeemerId);
			}
		} else {
			await reversalHandler().handleGiftPremiumReversal(gift, {reason});
		}
	}
	await users.revokeGiftCode(code);
	Logger.info({redeemerId: redeemerId?.toString() ?? null, reason}, 'Reversed a gift code for a hook');
}

export async function restoreExtensionGiftCode(code: string): Promise<void> {
	const users = getUserRepository();
	const gift = await users.findGiftCode(code);
	if (!gift?.revokedAt) return;
	const redeemerId = gift.redeemedByUserId;
	if (redeemerId !== null) {
		await reversalHandler().restoreReversedGift(gift);
		await reapplyPremiumSources(redeemerId);
	}
	await users.unrevokeGiftCode(gift.code);
	Logger.info({redeemerId: redeemerId?.toString() ?? null}, 'Restored a gift code for a hook');
}
