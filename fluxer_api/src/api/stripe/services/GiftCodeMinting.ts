// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import {
	createGiftCodeRow,
	type GiftCode,
	generateUniqueGiftCode,
	mapGiftDurationMonthsToFields,
} from '@app/api/models/GiftCode';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';
import {GIFT_CHECKOUT_MAX_QUANTITY} from '@fluxer/schema/src/domains/premium/GiftCodeSchemas';
import type Stripe from 'stripe';

export const GIFT_QUANTITY_METADATA_KEY = 'gift_quantity';

export const GIFT_LINKS_METADATA_KEY = 'gift_links';

const GIFT_MINT_CONCURRENCY = 8;

export interface GiftMintLine {
	durationMonths: number;
	quantity: number;
}

export function readGiftQuantity(metadata: Stripe.Metadata | null | undefined): number {
	const raw = metadata?.[GIFT_QUANTITY_METADATA_KEY];
	if (!raw || !/^\d+$/.test(raw)) {
		return 1;
	}
	const quantity = Number.parseInt(raw, 10);
	return quantity >= 1 && quantity <= GIFT_CHECKOUT_MAX_QUANTITY ? quantity : 1;
}

export function readGiftLinks(metadata: Stripe.Metadata | null | undefined): boolean {
	return metadata?.[GIFT_LINKS_METADATA_KEY] === 'true';
}

export function splitGiftOrderAmount(amountMinor: number, count: number): Array<number> {
	const base = Math.floor(amountMinor / count);
	const remainder = amountMinor - base * count;
	return Array.from({length: count}, (_, index) => base + (index < remainder ? 1 : 0));
}

export function sortGiftCodesByCreation(codes: Array<GiftCode>): Array<GiftCode> {
	return [...codes].sort(
		(left, right) => left.createdAt.getTime() - right.createdAt.getTime() || left.code.localeCompare(right.code),
	);
}

export async function mintMissingGiftCodes({
	userRepository,
	paymentIntentId,
	checkoutSessionId,
	buyerId,
	lines,
	linkOnly,
}: {
	userRepository: UserRepository;
	paymentIntentId: string;
	checkoutSessionId: string;
	buyerId: UserID;
	lines: Array<GiftMintLine>;
	linkOnly: boolean;
}): Promise<Array<GiftCode>> {
	const existing = await userRepository.findGiftCodesByPaymentIntent(paymentIntentId);
	const missing: Array<number> = [];
	for (const months of new Set(lines.map((line) => line.durationMonths))) {
		const wanted = lines.filter((line) => line.durationMonths === months).reduce((sum, line) => sum + line.quantity, 0);
		const have = existing.filter((code) => code.durationMonths === months).length;
		for (let count = have; count < wanted; count++) {
			missing.push(months);
		}
	}
	await mapWithConcurrency(missing, GIFT_MINT_CONCURRENCY, async (months) => {
		const duration = mapGiftDurationMonthsToFields(months);
		await userRepository.createGiftCode(
			createGiftCodeRow({
				code: await generateUniqueGiftCode((code) => userRepository.isGiftCodeTaken(code)),
				durationType: duration.durationType,
				durationQuantity: duration.durationQuantity,
				createdAt: new Date(),
				createdByUserId: buyerId,
				paymentIntentId,
				checkoutSessionId,
				linkOnly,
			}),
		);
	});
	const codes = missing.length > 0 ? await userRepository.findGiftCodesByPaymentIntent(paymentIntentId) : existing;
	return sortGiftCodesByCreation(codes);
}
