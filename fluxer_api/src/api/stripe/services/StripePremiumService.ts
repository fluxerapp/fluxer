// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {GiftCodeDurationType} from '@app/api/database/types/PaymentTypes';
import type {UserRow} from '@app/api/database/types/UserTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {addGiftCodeDuration} from '@app/api/models/GiftCode';
import type {User} from '@app/api/models/User';
import {
	getSubscriptionCurrentPeriodStart,
	getSubscriptionPremiumPeriodEnd,
} from '@app/api/stripe/StripeSubscriptionPeriod';
import {shiftGiftExtensionPastPremiumUntil} from '@app/api/user/GiftExtensionShift';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {clearPerksSanitizedFlag, createPremiumClearPatch, getEffectivePremiumUntil} from '@app/api/user/UserHelpers';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';
import {UserPremiumTypes} from '@fluxer/constants/src/UserConstants';
import {StripeError} from '@fluxer/errors/src/domains/payment/StripeError';
import type Stripe from 'stripe';

export class StripePremiumService {
	constructor(
		private userRepository: UserRepository,
		private gatewayService: IGatewayService,
	) {}

	async setPremiumFromSubscriptionPeriod(
		userId: UserID,

		periodEnd: Date,
		billingCycle: string | null = null,
		hasEverPurchased: boolean = false,
		premiumSinceAnchor: Date | null = null,
		periodStart: Date | null = null,
	): Promise<void> {
		const user = await this.userRepository.findUnique(userId);
		if (!user) {
			throw new StripeError('User not found for premium grant');
		}
		const now = new Date();
		const adjustedGiftEnd = shiftGiftExtensionPastPremiumUntil(
			{premiumUntil: user.premiumUntil, giftEnd: user.premiumGiftExtensionEndsAt},
			periodEnd,
			now,
			periodStart,
		);
		const updatedUser = await this.userRepository.patchUpsert(
			userId,
			{
				premium_type: UserPremiumTypes.SUBSCRIPTION,
				premium_since: this.resolvePremiumSince(user.premiumSince, premiumSinceAnchor, now),
				premium_until: periodEnd,
				premium_gift_extension_ends_at: adjustedGiftEnd,
				has_ever_purchased: hasEverPurchased,
				premium_will_cancel: false,
				premium_billing_cycle: billingCycle,
				premium_grace_ends_at: null,
				premium_flags: clearPerksSanitizedFlag(user.premiumFlags),
			},
			user.toRow(),
		);
		await dispatchUserUpdate(this.gatewayService, updatedUser);
		Logger.debug(
			{userId, premiumType: UserPremiumTypes.SUBSCRIPTION, periodEnd, adjustedGiftEnd, billingCycle},
			'Premium set from subscription period',
		);
	}

	private async setPremiumLifetime(
		userId: UserID,
		hasEverPurchased: boolean = false,
		premiumSinceAnchor: Date | null = null,
	): Promise<void> {
		const user = await this.userRepository.findUnique(userId);
		if (!user) {
			throw new StripeError('User not found for premium grant');
		}
		const now = new Date();
		const updatedUser = await this.userRepository.patchUpsert(
			userId,
			{
				premium_type: UserPremiumTypes.LIFETIME,
				premium_since: this.resolvePremiumSince(user.premiumSince, premiumSinceAnchor, now),
				premium_until: null,
				premium_flags: clearPerksSanitizedFlag(user.premiumFlags),
				has_ever_purchased: hasEverPurchased,
				premium_will_cancel: false,
				premium_billing_cycle: null,
				premium_grace_ends_at: null,
			},
			user.toRow(),
		);
		await dispatchUserUpdate(this.gatewayService, updatedUser);
		Logger.debug({userId}, 'Lifetime premium granted');
	}

	async extendPremiumByGift(
		userId: UserID,
		premiumType: 1 | 2,
		durationType: GiftCodeDurationType,
		durationQuantity: number,
		hasEverPurchased: boolean = false,
	): Promise<void> {
		if (premiumType === UserPremiumTypes.LIFETIME) {
			await this.setPremiumLifetime(userId, hasEverPurchased);
			return;
		}
		const user = await this.userRepository.findUnique(userId);
		if (!user) {
			throw new StripeError('User not found for premium grant');
		}
		if (durationQuantity <= 0) {
			return;
		}
		const now = new Date();
		const newGiftEnd = this.resolveGiftExtensionEnd(user, now, durationType, durationQuantity);
		const patch: Partial<UserRow> = {
			premium_gift_extension_ends_at: newGiftEnd,
			premium_grace_ends_at: null,
		};
		if ((user.premiumType ?? 0) <= 0) {
			patch.premium_type = premiumType;
			patch.premium_flags = clearPerksSanitizedFlag(user.premiumFlags);
			patch.premium_since = this.resolvePremiumSince(user.premiumSince, null, now);
		}
		if (hasEverPurchased && !user.hasEverPurchased) {
			patch.has_ever_purchased = true;
		}
		const updatedUser = await this.userRepository.patchUpsert(userId, patch, user.toRow());
		await dispatchUserUpdate(this.gatewayService, updatedUser);
		Logger.debug({userId, premiumType, durationType, durationQuantity, newGiftEnd}, 'Premium extended by gift');
	}

	async recordGiftTrialExtension(userId: UserID, subscription: Stripe.Subscription): Promise<void> {
		const user = await this.userRepository.findUnique(userId);
		if (!user) {
			throw new StripeError('User not found for premium grant');
		}
		const now = new Date();
		const periodEnd = getSubscriptionPremiumPeriodEnd(subscription);
		const premiumUntil =
			periodEnd && (!user.premiumUntil || periodEnd > user.premiumUntil) ? periodEnd : user.premiumUntil;
		const shiftedGiftEnd = premiumUntil
			? shiftGiftExtensionPastPremiumUntil(
					{premiumUntil: user.premiumUntil, giftEnd: user.premiumGiftExtensionEndsAt},
					premiumUntil,
					now,
					getSubscriptionCurrentPeriodStart(subscription),
				)
			: user.premiumGiftExtensionEndsAt;
		const trialEnd = subscription.trial_end ? new Date(subscription.trial_end * 1000) : null;
		const giftEnd = trialEnd && (!shiftedGiftEnd || trialEnd > shiftedGiftEnd) ? trialEnd : shiftedGiftEnd;
		const updatedUser = await this.userRepository.patchUpsert(
			userId,
			{
				premium_until: premiumUntil,
				premium_gift_extension_ends_at: giftEnd,
				premium_grace_ends_at: null,
				has_ever_purchased: true,
			},
			user.toRow(),
		);
		await dispatchUserUpdate(this.gatewayService, updatedUser);
		Logger.debug({userId, premiumUntil, giftEnd}, 'Premium extended by gift stacked onto Stripe trial');
	}

	async endGracePeriod(userId: UserID): Promise<boolean> {
		const user = await this.userRepository.findUniqueAssert(userId);
		if (user.premiumGraceEndsAt == null) {
			return false;
		}
		if (user.premiumType === UserPremiumTypes.LIFETIME) {
			return false;
		}
		const effective = getEffectivePremiumUntil(user);
		if (effective != null && Date.now() <= effective.getTime()) {
			return false;
		}
		const updatedUser = await this.userRepository.patchUpsert(userId, createPremiumClearPatch(), user.toRow());
		await dispatchUserUpdate(this.gatewayService, updatedUser);
		Logger.debug({userId}, 'Premium grace period ended early');
		return true;
	}

	private resolvePremiumSince(currentPremiumSince: Date | null, premiumSinceAnchor: Date | null, fallback: Date): Date {
		if (premiumSinceAnchor && (!currentPremiumSince || currentPremiumSince > premiumSinceAnchor)) {
			return premiumSinceAnchor;
		}
		return currentPremiumSince ?? fallback;
	}

	private resolveGiftExtensionEnd(
		user: User,
		now: Date,
		durationType: GiftCodeDurationType,
		durationQuantity: number,
	): Date | null {
		const anchorMs = Math.max(
			now.getTime(),
			user.premiumUntil?.getTime() ?? 0,
			user.premiumGiftExtensionEndsAt?.getTime() ?? 0,
		);
		return addGiftCodeDuration(new Date(anchorMs), durationType, durationQuantity);
	}
}
