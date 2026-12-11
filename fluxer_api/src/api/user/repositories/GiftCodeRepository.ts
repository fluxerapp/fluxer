// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID, UserID} from '@app/api/BrandedTypes';
import {
	BatchBuilder,
	executeConditional,
	fetchMany,
	fetchOne,
	upsertOne,
} from '@app/api/database/CassandraQueryExecution';
import {Db} from '@app/api/database/CassandraTypes';
import {
	type GiftCodeByLinkCodeRow,
	type GiftCodeRow,
	type GiftRedemptionCountries,
	NO_GIFT_REDEMPTION_COUNTRIES,
} from '@app/api/database/types/PaymentTypes';
import {emitProductEvent} from '@app/api/infrastructure/events/ProductEvents';
import {GiftCode, mapGiftCodeDurationToMonths, mapGiftDurationMonthsToFields} from '@app/api/models/GiftCode';
import {
	GiftCodes,
	GiftCodesByCreator,
	GiftCodesByLinkCode,
	GiftCodesByPaymentIntent,
	GiftCodesByRedeemer,
} from '@app/api/Tables';
import {mapWithConcurrency} from '@app/api/utils/ConcurrencyUtils';

const GIFT_CODE_READ_CONCURRENCY = 16;

const FETCH_GIFT_CODES_BY_CREATOR_QUERY = GiftCodesByCreator.selectCql({
	where: GiftCodesByCreator.where.eq('created_by_user_id'),
});
const FETCH_GIFT_CODES_BY_REDEEMER_QUERY = GiftCodesByRedeemer.selectCql({
	where: GiftCodesByRedeemer.where.eq('redeemed_by_user_id'),
});
const FETCH_GIFT_CODE_BY_PAYMENT_INTENT_QUERY = GiftCodesByPaymentIntent.selectCql({
	columns: ['code'],
	where: GiftCodesByPaymentIntent.where.eq('stripe_payment_intent_id'),
	limit: 1,
});
const FETCH_GIFT_CODES_BY_PAYMENT_INTENT_QUERY = GiftCodesByPaymentIntent.selectCql({
	columns: ['code'],
	where: GiftCodesByPaymentIntent.where.eq('stripe_payment_intent_id'),
});
const FETCH_GIFT_CODE_QUERY = GiftCodes.selectCql({
	where: GiftCodes.where.eq('code'),
	limit: 1,
});
const FETCH_GIFT_CODE_BY_LINK_CODE_QUERY = GiftCodesByLinkCode.selectCql({
	where: GiftCodesByLinkCode.where.eq('link_code'),
	limit: 1,
});

export interface GiftClaimRules {
	recipientUserId: UserID | null;
	recipientGuildId: GuildID | null;
	nonPremiumOnly: boolean;
}

export interface GiftLink {
	linkCode: string;
	createdAt: Date;
	expiresAt: Date | null;
}

function normaliseGiftCodeRowForWrite(data: GiftCodeRow): GiftCodeRow {
	let durationType = data.duration_type ?? null;
	let durationQuantity = data.duration_quantity ?? null;
	let durationMonths = data.duration_months ?? null;
	if (durationType === null || durationQuantity === null) {
		if (durationType !== null || durationQuantity !== null) {
			throw new Error('Gift code duration_type and duration_quantity must both be set when either is present');
		}
		if (durationMonths === null) {
			throw new Error('Gift code duration is missing from both duration_type/duration_quantity and duration_months');
		}
		const derivedDuration = mapGiftDurationMonthsToFields(durationMonths);
		durationType = derivedDuration.durationType;
		durationQuantity = derivedDuration.durationQuantity;
	}
	const normalisedDurationMonths = mapGiftCodeDurationToMonths(durationType, durationQuantity);
	if (normalisedDurationMonths !== null) {
		durationMonths = normalisedDurationMonths;
	}
	return {
		...data,
		duration_type: durationType,
		duration_quantity: durationQuantity,
		duration_months: durationMonths,
		revoked_at: data.revoked_at ?? null,
		premium_reversed_seconds: data.premium_reversed_seconds ?? null,
		redeemed_geoip_country_code: data.redeemed_geoip_country_code ?? null,
		redeemed_billing_country_code: data.redeemed_billing_country_code ?? null,
		link_only: data.link_only ?? false,
		link_code: data.link_code ?? null,
		link_created_at: data.link_created_at ?? null,
		link_expires_at: data.link_expires_at ?? null,
		recipient_user_id: data.recipient_user_id ?? null,
		recipient_guild_id: data.recipient_guild_id ?? null,
		non_premium_only: data.non_premium_only ?? false,
	};
}

export class GiftCodeRepository {
	async createGiftCode(data: GiftCodeRow): Promise<void> {
		const normalisedData = normaliseGiftCodeRowForWrite(data);
		const batch = new BatchBuilder();
		batch.addPrepared(GiftCodes.insert(normalisedData));
		batch.addPrepared(
			GiftCodesByCreator.upsertAll({
				created_by_user_id: normalisedData.created_by_user_id,
				code: normalisedData.code,
			}),
		);
		if (normalisedData.stripe_payment_intent_id) {
			batch.addPrepared(
				GiftCodesByPaymentIntent.upsertAll({
					stripe_payment_intent_id: normalisedData.stripe_payment_intent_id,
					code: normalisedData.code,
				}),
			);
		}
		if (normalisedData.redeemed_by_user_id) {
			batch.addPrepared(
				GiftCodesByRedeemer.upsertAll({
					redeemed_by_user_id: normalisedData.redeemed_by_user_id,
					code: normalisedData.code,
				}),
			);
		}
		if (normalisedData.link_code) {
			batch.addPrepared(
				GiftCodesByLinkCode.upsertAll({link_code: normalisedData.link_code, code: normalisedData.code}),
			);
		}
		await batch.execute();
	}

	async findGiftCodeByLinkCode(linkCode: string): Promise<GiftCode | null> {
		const row = await fetchOne<GiftCodeByLinkCodeRow>(FETCH_GIFT_CODE_BY_LINK_CODE_QUERY, {link_code: linkCode});
		if (!row) {
			return null;
		}
		return this.findGiftCode(row.code);
	}

	async isGiftCodeTaken(code: string): Promise<boolean> {
		const [gift, link] = await Promise.all([
			fetchOne<GiftCodeRow>(FETCH_GIFT_CODE_QUERY, {code}),
			fetchOne<GiftCodeByLinkCodeRow>(FETCH_GIFT_CODE_BY_LINK_CODE_QUERY, {link_code: code}),
		]);
		return gift !== null || link !== null;
	}

	async setGiftClaimRules(code: string, rules: GiftClaimRules): Promise<void> {
		await upsertOne(
			GiftCodes.patchByPk(
				{code},
				{
					recipient_user_id: Db.set(rules.recipientUserId),
					recipient_guild_id: Db.set(rules.recipientGuildId),
					non_premium_only: Db.set(rules.nonPremiumOnly),
				},
			),
		);
	}

	async replaceGiftLink(code: string, previousLinkCode: string | null, link: GiftLink | null): Promise<void> {
		const batch = new BatchBuilder();
		batch.addPrepared(
			GiftCodes.patchByPk(
				{code},
				{
					link_only: Db.set(true),
					link_code: Db.set(link?.linkCode ?? null),
					link_created_at: Db.set(link?.createdAt ?? null),
					link_expires_at: Db.set(link?.expiresAt ?? null),
				},
			),
		);
		if (previousLinkCode !== null) {
			batch.addPrepared(GiftCodesByLinkCode.deleteByPk({link_code: previousLinkCode}));
		}
		if (link !== null) {
			batch.addPrepared(GiftCodesByLinkCode.upsertAll({link_code: link.linkCode, code}));
		}
		await batch.execute();
	}

	async findGiftCode(code: string): Promise<GiftCode | null> {
		const row = await fetchOne<GiftCodeRow>(FETCH_GIFT_CODE_QUERY, {code});
		if (!row) {
			return null;
		}
		return new GiftCode(row);
	}

	async findGiftCodeByPaymentIntent(paymentIntentId: string): Promise<GiftCode | null> {
		const row = await fetchOne<{
			code: string;
		}>(FETCH_GIFT_CODE_BY_PAYMENT_INTENT_QUERY, {
			stripe_payment_intent_id: paymentIntentId,
		});
		if (!row) {
			return null;
		}
		return this.findGiftCode(row.code);
	}

	async findGiftCodesByPaymentIntent(paymentIntentId: string): Promise<Array<GiftCode>> {
		const codes = await fetchMany<{code: string}>(FETCH_GIFT_CODES_BY_PAYMENT_INTENT_QUERY, {
			stripe_payment_intent_id: paymentIntentId,
		});
		return this.loadGiftCodes(codes);
	}

	async findGiftCodesByCreator(userId: UserID): Promise<Array<GiftCode>> {
		const codes = await fetchMany<{code: string}>(FETCH_GIFT_CODES_BY_CREATOR_QUERY, {created_by_user_id: userId});
		return this.loadGiftCodes(codes);
	}

	async findGiftCodesByRedeemer(userId: UserID): Promise<Array<GiftCode>> {
		const codes = await fetchMany<{code: string}>(FETCH_GIFT_CODES_BY_REDEEMER_QUERY, {redeemed_by_user_id: userId});
		return this.loadGiftCodes(codes);
	}

	private async loadGiftCodes(codes: Array<{code: string}>): Promise<Array<GiftCode>> {
		const gifts = await mapWithConcurrency(codes, GIFT_CODE_READ_CONCURRENCY, ({code}) => this.findGiftCode(code));
		return gifts.filter((gift): gift is GiftCode => gift !== null);
	}

	async redeemGiftCode(
		code: string,
		userId: UserID,
		countries: GiftRedemptionCountries = NO_GIFT_REDEMPTION_COUNTRIES,
	): Promise<void> {
		const batch = new BatchBuilder();
		batch.addPrepared(
			GiftCodes.patchByPk(
				{code},
				{
					redeemed_by_user_id: Db.set(userId),
					redeemed_at: Db.set(new Date()),
					redeemed_geoip_country_code: Db.set(countries.geoipCountryCode),
					redeemed_billing_country_code: Db.set(countries.billingCountryCode),
				},
			),
		);
		batch.addPrepared(
			GiftCodesByRedeemer.upsertAll({
				redeemed_by_user_id: userId,
				code,
			}),
		);
		await batch.execute();
	}

	async unredeemGiftCode(code: string, userId: UserID): Promise<void> {
		const batch = new BatchBuilder();
		batch.addPrepared(
			GiftCodes.patchByPk(
				{code},
				{
					redeemed_by_user_id: Db.set(null),
					redeemed_at: Db.set(null),
					redeemed_geoip_country_code: Db.set(null),
					redeemed_billing_country_code: Db.set(null),
				},
			),
		);
		batch.addPrepared(GiftCodesByRedeemer.deleteByPk({redeemed_by_user_id: userId, code}));
		await batch.execute();
	}

	async revokeGiftCode(code: string): Promise<void> {
		await upsertOne(GiftCodes.patchByPk({code}, {revoked_at: Db.set(new Date())}));
		emitProductEvent('gift_code.revoked', {code});
	}

	async unrevokeGiftCode(code: string): Promise<void> {
		await upsertOne(GiftCodes.patchByPk({code}, {revoked_at: Db.set(null)}));
	}

	async markGiftPremiumReversed(gift: GiftCode, seconds: number): Promise<boolean> {
		return executeConditional(
			GiftCodes.conditionalPatchByPk(
				{code: gift.code},
				{premium_reversed_seconds: Db.set(seconds)},
				{created_by_user_id: gift.createdByUserId, premium_reversed_seconds: null},
			),
		);
	}

	async clearGiftPremiumReversed(code: string, seconds: number): Promise<boolean> {
		return executeConditional(
			GiftCodes.conditionalPatchByPk(
				{code},
				{premium_reversed_seconds: Db.set(null)},
				{premium_reversed_seconds: seconds},
			),
		);
	}

	async linkGiftCodeToCheckoutSession(code: string, checkoutSessionId: string): Promise<void> {
		await upsertOne(
			GiftCodes.patchByPk(
				{code},
				{
					checkout_session_id: Db.set(checkoutSessionId),
				},
			),
		);
	}
}
