// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID, UserID} from '@app/api/BrandedTypes';
import type {GiftCodeDurationType, GiftCodeRow} from '@app/api/database/types/PaymentTypes';
import {addMonthsClamp} from '@app/api/stripe/StripeUtils';
import * as RandomUtils from '@app/api/utils/RandomUtils';

interface GiftCodeDuration {
	durationType: GiftCodeDurationType;
	durationQuantity: number;
}

const DURATION_TYPES = new Set<GiftCodeDurationType>(['days', 'weeks', 'months', 'years']);
const MILLISECONDS_PER_DAY = 24 * 60 * 60 * 1000;
const DAYS_PER_WEEK = 7;

function ensureDurationQuantity(value: number): number {
	if (!Number.isInteger(value) || value < 0) {
		throw new Error(`Gift code duration quantity must be a non-negative integer. Received: ${value}`);
	}
	return value;
}

function isGiftCodeDurationType(value: string): value is GiftCodeDurationType {
	return DURATION_TYPES.has(value as GiftCodeDurationType);
}

export function mapGiftDurationMonthsToFields(durationMonths: number): GiftCodeDuration {
	const normalisedDurationMonths = ensureDurationQuantity(durationMonths);
	if (normalisedDurationMonths !== 0 && normalisedDurationMonths % 12 === 0) {
		return {
			durationType: 'years',
			durationQuantity: normalisedDurationMonths / 12,
		};
	}
	return {
		durationType: 'months',
		durationQuantity: normalisedDurationMonths,
	};
}

function normaliseGiftCodeDuration(row: GiftCodeRow): GiftCodeDuration {
	const durationType = row.duration_type ?? null;
	const durationQuantity = row.duration_quantity ?? null;
	if (durationType !== null || durationQuantity !== null) {
		if (durationType === null || durationQuantity === null) {
			throw new Error('Gift code duration_type and duration_quantity must both be set when either is present');
		}
		if (!isGiftCodeDurationType(durationType)) {
			throw new Error(`Gift code duration_type is invalid: ${durationType}`);
		}
		return {
			durationType,
			durationQuantity: ensureDurationQuantity(durationQuantity),
		};
	}
	const durationMonths = row.duration_months;
	if (durationMonths === null || durationMonths === undefined) {
		throw new Error('Gift code duration is missing from both duration_type/duration_quantity and duration_months');
	}
	return mapGiftDurationMonthsToFields(durationMonths);
}

export function mapGiftCodeDurationToMonths(
	durationType: GiftCodeDurationType,
	durationQuantity: number,
): number | null {
	const normalisedDurationQuantity = ensureDurationQuantity(durationQuantity);
	switch (durationType) {
		case 'months':
			return normalisedDurationQuantity;
		case 'years':
			return normalisedDurationQuantity * 12;
		case 'days':
		case 'weeks':
			return null;
		default:
			throw new Error('Unsupported gift code duration type');
	}
}

export function addGiftCodeDuration(
	baseDate: Date,
	durationType: GiftCodeDurationType,
	durationQuantity: number,
): Date | null {
	const normalisedDurationQuantity = ensureDurationQuantity(durationQuantity);
	if (normalisedDurationQuantity === 0) {
		return null;
	}
	switch (durationType) {
		case 'days':
			return new Date(baseDate.getTime() + normalisedDurationQuantity * MILLISECONDS_PER_DAY);
		case 'weeks':
			return new Date(baseDate.getTime() + normalisedDurationQuantity * DAYS_PER_WEEK * MILLISECONDS_PER_DAY);
		case 'months':
			return addMonthsClamp(baseDate, normalisedDurationQuantity);
		case 'years':
			return addMonthsClamp(baseDate, normalisedDurationQuantity * 12);
		default:
			throw new Error('Unsupported gift code duration type');
	}
}

export class GiftCode {
	readonly code: string;
	readonly durationType: GiftCodeDurationType;
	readonly durationQuantity: number;
	readonly durationMonths: number | null;
	readonly createdAt: Date;
	readonly createdByUserId: UserID;
	readonly redeemedAt: Date | null;
	readonly redeemedByUserId: UserID | null;
	readonly stripePaymentIntentId: string | null;
	readonly visionarySequenceNumber: number | null;
	readonly checkoutSessionId: string | null;
	readonly revokedAt: Date | null;
	readonly premiumReversedSeconds: number | null;
	readonly redeemedGeoipCountryCode: string | null;
	readonly redeemedBillingCountryCode: string | null;
	readonly linkOnly: boolean;
	readonly linkCode: string | null;
	readonly linkCreatedAt: Date | null;
	readonly linkExpiresAt: Date | null;
	readonly recipientUserId: UserID | null;
	readonly recipientGuildId: GuildID | null;
	readonly nonPremiumOnly: boolean;
	readonly version: number;

	constructor(row: GiftCodeRow) {
		const duration = normaliseGiftCodeDuration(row);
		this.code = row.code;
		this.durationType = duration.durationType;
		this.durationQuantity = duration.durationQuantity;
		this.durationMonths = mapGiftCodeDurationToMonths(duration.durationType, duration.durationQuantity);
		this.createdAt = row.created_at;
		this.createdByUserId = row.created_by_user_id as UserID;
		this.redeemedAt = row.redeemed_at ?? null;
		this.redeemedByUserId = row.redeemed_by_user_id ? (row.redeemed_by_user_id as UserID) : null;
		this.stripePaymentIntentId = row.stripe_payment_intent_id ?? null;
		this.visionarySequenceNumber = row.visionary_sequence_number ?? null;
		this.checkoutSessionId = row.checkout_session_id ?? null;
		this.revokedAt = row.revoked_at ?? null;
		this.premiumReversedSeconds = row.premium_reversed_seconds ?? null;
		this.redeemedGeoipCountryCode = row.redeemed_geoip_country_code ?? null;
		this.redeemedBillingCountryCode = row.redeemed_billing_country_code ?? null;
		this.linkOnly = row.link_only ?? false;
		this.linkCode = row.link_code ?? null;
		this.linkCreatedAt = row.link_created_at ?? null;
		this.linkExpiresAt = row.link_expires_at ?? null;
		this.recipientUserId = row.recipient_user_id ? (row.recipient_user_id as UserID) : null;
		this.recipientGuildId = row.recipient_guild_id ? (row.recipient_guild_id as GuildID) : null;
		this.nonPremiumOnly = row.non_premium_only ?? false;
		this.version = row.version;
	}

	toRow(): GiftCodeRow {
		return {
			code: this.code,
			duration_months: this.durationMonths,
			duration_type: this.durationType,
			duration_quantity: this.durationQuantity,
			created_at: this.createdAt,
			created_by_user_id: this.createdByUserId,
			redeemed_at: this.redeemedAt,
			redeemed_by_user_id: this.redeemedByUserId,
			stripe_payment_intent_id: this.stripePaymentIntentId,
			visionary_sequence_number: this.visionarySequenceNumber,
			checkout_session_id: this.checkoutSessionId,
			revoked_at: this.revokedAt,
			premium_reversed_seconds: this.premiumReversedSeconds,
			redeemed_geoip_country_code: this.redeemedGeoipCountryCode,
			redeemed_billing_country_code: this.redeemedBillingCountryCode,
			link_only: this.linkOnly,
			link_code: this.linkCode,
			link_created_at: this.linkCreatedAt,
			link_expires_at: this.linkExpiresAt,
			recipient_user_id: this.recipientUserId,
			recipient_guild_id: this.recipientGuildId,
			non_premium_only: this.nonPremiumOnly,
			version: this.version,
		};
	}
}

export type GiftShareState = 'held' | 'shared' | 'expired' | 'redeemed';

export function isGiftLinkExpired(gift: GiftCode, now: Date = new Date()): boolean {
	return gift.linkCode !== null && gift.linkExpiresAt !== null && gift.linkExpiresAt.getTime() <= now.getTime();
}

export function getGiftShareState(gift: GiftCode, now: Date = new Date()): GiftShareState {
	if (gift.redeemedAt !== null) {
		return 'redeemed';
	}
	if (gift.linkOnly && gift.linkCode === null) {
		return 'held';
	}
	if (isGiftLinkExpired(gift, now)) {
		return 'expired';
	}
	return 'shared';
}

export function getGiftShareCode(gift: GiftCode): string | null {
	if (gift.linkOnly) {
		return gift.linkCode;
	}
	return gift.code;
}

const CODE_LENGTH = 32;

const MAX_GENERATION_ATTEMPTS = 100;

export async function generateUniqueGiftCode(isTaken: (code: string) => Promise<unknown>): Promise<string> {
	for (let attempt = 0; attempt < MAX_GENERATION_ATTEMPTS; attempt++) {
		const candidate = RandomUtils.randomString(CODE_LENGTH);
		const exists = await isTaken(candidate);
		if (!exists) {
			return candidate;
		}
	}
	throw new Error(
		`Failed to generate unique gift code after ${MAX_GENERATION_ATTEMPTS} attempts. ` +
			'This may indicate a high collision rate or database issues.',
	);
}

export function createGiftCodeRow({
	code,
	durationType,
	durationQuantity,
	createdByUserId,
	createdAt,
	durationMonths = null,
	paymentIntentId = null,
	checkoutSessionId = null,
	linkOnly = false,
}: {
	code: string;
	durationType: GiftCodeDurationType;
	durationQuantity: number;
	createdByUserId: UserID;
	createdAt: Date;
	durationMonths?: number | null;
	paymentIntentId?: string | null;
	checkoutSessionId?: string | null;
	linkOnly?: boolean;
}): GiftCodeRow {
	return {
		code,
		duration_type: durationType,
		duration_quantity: durationQuantity,
		duration_months: durationMonths,
		created_at: createdAt,
		created_by_user_id: createdByUserId,
		redeemed_at: null,
		redeemed_by_user_id: null,
		stripe_payment_intent_id: paymentIntentId,
		visionary_sequence_number: null,
		checkout_session_id: checkoutSessionId,
		redeemed_geoip_country_code: null,
		redeemed_billing_country_code: null,
		link_only: linkOnly,
		link_code: null,
		link_created_at: null,
		link_expires_at: null,
		recipient_user_id: null,
		recipient_guild_id: null,
		non_premium_only: false,
		version: 1,
	};
}
