// SPDX-License-Identifier: AGPL-3.0-or-later

import type {UserID} from '@app/api/BrandedTypes';
import type {UserRow} from '@app/api/database/types/UserTypes';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {
	createGiftCodeRow,
	type GiftCode,
	generateUniqueGiftCode,
	isGiftLinkExpired,
	mapGiftDurationMonthsToFields,
} from '@app/api/models/GiftCode';
import type {User} from '@app/api/models/User';
import type {StoreEntitlementService} from '@app/api/store_billing/StoreEntitlementService';
import {getBillingBranding} from '@app/api/stripe/BillingBranding';
import type {ProductInfo} from '@app/api/stripe/ProductRegistry';
import {isPastStripeTrialLimit} from '@app/api/stripe/StripeGiftTrialMetadata';
import {mirrorSubscription} from '@app/api/stripe/StripeMirror';
import {mintMissingGiftCodes} from '@app/api/stripe/services/GiftCodeMinting';
import {giftRedeemLockKey} from '@app/api/stripe/services/GiftSharingService';
import type {StripePremiumService} from '@app/api/stripe/services/StripePremiumService';
import type {GiftTrialExtension, StripeSubscriptionService} from '@app/api/stripe/services/StripeSubscriptionService';
import {bumpGiftInventory} from '@app/api/user/GiftInventory';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {GIFT_PARKED_SLOT_HOLDER} from '@app/api/user/repositories/VisionarySlotRepository';
import {checkHasActivePaidPremium, getEffectivePremiumUntil} from '@app/api/user/UserHelpers';
import {dispatchUserUpdate} from '@app/api/user/UserMappers';
import {PremiumFlags, UserPremiumTypes} from '@fluxer/constants/src/UserConstants';
import {CannotRedeemPlutoniumWithVisionaryError} from '@fluxer/errors/src/domains/payment/CannotRedeemPlutoniumWithVisionaryError';
import {GiftCodeAlreadyRedeemedError} from '@fluxer/errors/src/domains/payment/GiftCodeAlreadyRedeemedError';
import {GiftCodeCommunityMembersOnlyError} from '@fluxer/errors/src/domains/payment/GiftCodeCommunityMembersOnlyError';
import {GiftCodeNonPremiumOnlyError} from '@fluxer/errors/src/domains/payment/GiftCodeNonPremiumOnlyError';
import {GiftCodeRecipientOnlyError} from '@fluxer/errors/src/domains/payment/GiftCodeRecipientOnlyError';
import {GiftLinkExpiredError} from '@fluxer/errors/src/domains/payment/GiftLinkExpiredError';
import {NoActiveSubscriptionError} from '@fluxer/errors/src/domains/payment/NoActiveSubscriptionError';
import {StripeError} from '@fluxer/errors/src/domains/payment/StripeError';
import {StripeGiftRedemptionInProgressError} from '@fluxer/errors/src/domains/payment/StripeGiftRedemptionInProgressError';
import {UnknownGiftCodeError} from '@fluxer/errors/src/domains/payment/UnknownGiftCodeError';
import {UnknownUserError} from '@fluxer/errors/src/domains/user/UnknownUserError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import {seconds} from 'itty-time';
import type Stripe from 'stripe';

type GiftCodeResolution = 'link' | 'code';

function hasPremiumEntitlement(user: User): boolean {
	return (user.premiumFlags & PremiumFlags.ENABLED_OVERRIDE) !== 0 || checkHasActivePaidPremium(user);
}

interface ResolvedGiftCode {
	gift: GiftCode;
	via: GiftCodeResolution;
}

export class StripeGiftService {
	constructor(
		private stripe: Stripe | null,
		private userRepository: UserRepository,
		private guildRepository: GuildRepository,
		private cacheService: ICacheService,
		private gatewayService: IGatewayService,
		private premiumService: StripePremiumService,
		private subscriptionService: StripeSubscriptionService,
		private storeEntitlementService: StoreEntitlementService | null = null,
	) {}

	async getGiftCode(input: string): Promise<GiftCode> {
		const resolved = await this.resolveGiftCode(input);
		if (!resolved || (resolved.via === 'code' && resolved.gift.linkOnly)) {
			throw new UnknownGiftCodeError();
		}
		return resolved.gift;
	}

	private async resolveGiftCode(input: string): Promise<ResolvedGiftCode | null> {
		const linkedGift = await this.userRepository.findGiftCodeByLinkCode(input);
		if (linkedGift && linkedGift.linkCode === input && !linkedGift.revokedAt) {
			return {gift: linkedGift, via: 'link'};
		}
		const gift = await this.userRepository.findGiftCode(input);
		if (!gift || gift.revokedAt) {
			return null;
		}
		return {gift, via: 'code'};
	}

	private isResolutionStillValid(gift: GiftCode, input: string, via: GiftCodeResolution, userId: UserID): boolean {
		if (via === 'link') {
			return gift.linkCode === input;
		}
		return !gift.linkOnly || gift.createdByUserId === userId;
	}

	private async findRedeemerBillingCountry(userId: UserID): Promise<string | null> {
		try {
			return await this.userRepository.findLatestBillingCountry(userId);
		} catch (error) {
			Logger.warn({userId, error}, 'Could not read the redeemer billing country');
			return null;
		}
	}

	private async assertClaimRulesAllow(gift: GiftCode, user: User): Promise<void> {
		if (gift.createdByUserId === user.id) {
			return;
		}
		if (isGiftLinkExpired(gift)) {
			throw new GiftLinkExpiredError();
		}
		if (gift.recipientUserId !== null && gift.recipientUserId !== user.id) {
			throw new GiftCodeRecipientOnlyError();
		}
		if (gift.recipientGuildId !== null && !(await this.guildRepository.getMember(gift.recipientGuildId, user.id))) {
			throw new GiftCodeCommunityMembersOnlyError();
		}
		if (gift.nonPremiumOnly && hasPremiumEntitlement(user)) {
			throw new GiftCodeNonPremiumOnlyError((await getBillingBranding()).premiumName);
		}
	}

	async redeemGiftCode(userId: UserID, input: string, geoipCountryCode: string | null = null): Promise<void> {
		const resolved = await this.resolveGiftCode(input);
		if (!resolved || !this.isResolutionStillValid(resolved.gift, input, resolved.via, userId)) {
			Logger.debug({userId}, 'Gift code not found before redemption');
			throw new UnknownGiftCodeError();
		}
		const code = resolved.gift.code;
		const lockKey = giftRedeemLockKey(code);
		const appliedKey = `gift_redeem_applied:${code}`;
		Logger.debug({userId, giftCode: code, lockKey, appliedKey}, 'Starting gift code redemption');
		const hasAppliedSentinel = await this.cacheService.get<boolean>(appliedKey);
		if (hasAppliedSentinel) {
			Logger.debug({userId, giftCode: code, appliedKey}, 'Gift redemption blocked by applied sentinel');
			throw new GiftCodeAlreadyRedeemedError();
		}
		const lockToken = await this.cacheService.acquireLock(lockKey, seconds('2 minutes'));
		if (!lockToken) {
			Logger.debug({userId, giftCode: code, lockKey}, 'Gift redemption blocked by concurrent redemption lock');
			throw new StripeGiftRedemptionInProgressError();
		}
		try {
			const giftCode = await this.userRepository.findGiftCode(code);
			if (!giftCode || giftCode.revokedAt) {
				Logger.debug({userId, giftCode: code}, 'Gift code not found during redemption');
				throw new UnknownGiftCodeError();
			}
			Logger.debug(
				{
					userId,
					giftCode: code,
					durationType: giftCode.durationType,
					durationQuantity: giftCode.durationQuantity,
					redeemedByUserId: giftCode.redeemedByUserId,
				},
				'Loaded gift code for redemption',
			);
			if (giftCode.redeemedByUserId) {
				await this.cacheService.set(appliedKey, true, seconds('365 days'));
				Logger.debug(
					{
						userId,
						giftCode: code,
						appliedKey,
						redeemedByUserId: giftCode.redeemedByUserId,
					},
					'Gift code already redeemed in database; applied sentinel written',
				);
				throw new GiftCodeAlreadyRedeemedError();
			}
			if (!this.isResolutionStillValid(giftCode, input, resolved.via, userId)) {
				Logger.debug({userId, giftCode: code}, 'Gift link changed before redemption');
				throw new UnknownGiftCodeError();
			}
			const redeemedGiftCacheKey = `redeemed_gift_codes:${code}`;
			if (await this.cacheService.get<boolean>(redeemedGiftCacheKey)) {
				await this.cacheService.set(appliedKey, true, seconds('365 days'));
				Logger.debug(
					{userId, giftCode: code, redeemedGiftCacheKey, appliedKey},
					'Gift code already redeemed in cache; applied sentinel written',
				);
				throw new GiftCodeAlreadyRedeemedError();
			}
			const user = await this.userRepository.findUnique(userId);
			if (!user) {
				Logger.error({userId, giftCode: code}, 'Redeemer user not found during gift redemption');
				throw new UnknownUserError();
			}
			Logger.debug(
				{
					userId,
					giftCode: code,
					premiumType: user.premiumType,
					premiumUntil: user.premiumUntil,
					stripeSubscriptionId: user.stripeSubscriptionId,
					stripeCustomerId: user.stripeCustomerId,
					premiumBillingCycle: user.premiumBillingCycle,
				},
				'Loaded redeemer state for gift redemption',
			);
			await this.assertClaimRulesAllow(giftCode, user);
			if (user.premiumType === UserPremiumTypes.LIFETIME) {
				Logger.debug({userId, giftCode: code}, 'Rejecting redemption for lifetime user');
				throw new CannotRedeemPlutoniumWithVisionaryError((await getBillingBranding()).premiumName);
			}
			await this.userRepository.redeemGiftCode(code, userId, {
				geoipCountryCode,
				billingCountryCode: await this.findRedeemerBillingCountry(userId),
			});
			Logger.debug({userId, giftCode: code}, 'Applied gift redemption row update');
			let stackedOntoStripe = false;
			let claimedVisionarySlot: number | null = null;
			try {
				const premiumType = giftCode.durationQuantity === 0 ? UserPremiumTypes.LIFETIME : UserPremiumTypes.SUBSCRIPTION;
				Logger.debug({userId, giftCode: code, premiumType}, 'Computed premium type from gift duration');
				if (premiumType === UserPremiumTypes.LIFETIME && user.stripeSubscriptionId && this.stripe) {
					Logger.debug(
						{
							userId,
							giftCode: code,
							stripeSubscriptionId: user.stripeSubscriptionId,
						},
						'Cancelling active Stripe subscription before lifetime grant',
					);
					await this.cancelStripeSubscriptionImmediately(user);
				}
				const stackedSubscription =
					premiumType === UserPremiumTypes.SUBSCRIPTION
						? await this.tryStackSubscriptionGiftOntoStripeSubscription(user, giftCode, code)
						: null;
				Logger.debug(
					{
						userId,
						giftCode: code,
						stackedOntoStripeSubscription: stackedSubscription !== null,
					},
					'Gift redemption stacking decision completed',
				);
				if (stackedSubscription) {
					stackedOntoStripe = true;
					Logger.debug(
						{
							userId,
							giftCode: code,
							durationType: giftCode.durationType,
							durationQuantity: giftCode.durationQuantity,
						},
						'Recording gift extension in gift bucket alongside Stripe trial stacking',
					);
					if (stackedSubscription.subscription) {
						await this.premiumService.recordGiftTrialExtension(userId, stackedSubscription.subscription);
					}
				} else if (premiumType === UserPremiumTypes.LIFETIME && giftCode.visionarySequenceNumber != null) {
					const visionarySequenceNumber = giftCode.visionarySequenceNumber;
					if (await this.userRepository.reserveVisionarySlot(visionarySequenceNumber, userId)) {
						claimedVisionarySlot = visionarySequenceNumber;
						await this.premiumService.grantPremiumFromGiftWithDuration(
							userId,
							premiumType,
							giftCode.durationType,
							giftCode.durationQuantity,
							visionarySequenceNumber,
						);
					} else {
						Logger.error(
							{userId, giftCode: code, visionarySequenceNumber},
							'Gift visionary number belongs to another account; granting the next free number instead',
						);
						await this.premiumService.extendPremiumByGift(
							userId,
							premiumType,
							giftCode.durationType,
							giftCode.durationQuantity,
							false,
						);
					}
				} else {
					Logger.debug(
						{
							userId,
							giftCode: code,
							durationType: giftCode.durationType,
							durationQuantity: giftCode.durationQuantity,
							premiumType,
						},
						'Applying gift premium via user premium field grant',
					);
					await this.premiumService.extendPremiumByGift(
						userId,
						premiumType,
						giftCode.durationType,
						giftCode.durationQuantity,
						false,
					);
					await this.stopStoreRenewalsPastTrialLimit(userId);
				}
				Logger.debug({userId, giftCode: code}, 'Completed entitlement grant path for redeemed gift');
			} catch (entitlementError: unknown) {
				if (stackedOntoStripe || (await this.didGiftGrantPersist(user))) {
					await this.cacheService.set(`redeemed_gift_codes:${code}`, true, seconds('5 minutes'));
					await this.cacheService.set(appliedKey, true, seconds('365 days'));
					Logger.warn(
						{userId, giftCode: code, error: entitlementError},
						'Gift entitlement grant threw after premium state was saved; keeping redemption',
					);
					throw entitlementError;
				}
				try {
					await this.userRepository.unredeemGiftCode(code, userId);
					if (claimedVisionarySlot !== null) {
						await this.userRepository.unreserveVisionarySlot(claimedVisionarySlot, userId);
						await this.userRepository.reserveVisionarySlot(claimedVisionarySlot, GIFT_PARKED_SLOT_HOLDER);
					}
					await this.cacheService.delete(appliedKey);
					Logger.warn(
						{userId, giftCode: code, error: entitlementError},
						'Rolled back gift code redemption after entitlement grant failure',
					);
				} catch (rollbackError: unknown) {
					Logger.error(
						{userId, giftCode: code, entitlementError, rollbackError},
						'Failed to roll back gift code redemption after entitlement grant failure',
					);
				}
				throw entitlementError;
			}
			await this.cacheService.set(`redeemed_gift_codes:${code}`, true, seconds('5 minutes'));
			await this.cacheService.set(appliedKey, true, seconds('365 days'));
			Logger.debug(
				{
					userId,
					giftCode: code,
					redeemedGiftCacheKey: `redeemed_gift_codes:${code}`,
					appliedKey,
				},
				'Gift redemption cache sentinels written',
			);
			Logger.debug(
				{
					userId,
					giftCode: code,
					durationType: giftCode.durationType,
					durationQuantity: giftCode.durationQuantity,
				},
				'Gift code redeemed',
			);
			await this.bumpOwnerInventory(giftCode.createdByUserId);
		} finally {
			await this.cacheService.releaseLock(lockKey, lockToken);
			Logger.debug({userId, giftCode: code, lockKey}, 'Gift redemption lock released');
		}
	}

	async getUserGifts(userId: UserID): Promise<Array<GiftCode>> {
		const gifts = await this.userRepository.findGiftCodesByCreator(userId);
		const redeemedGracePeriodMs = 7 * 24 * 60 * 60 * 1000;
		const cutoff = Date.now() - redeemedGracePeriodMs;
		return gifts
			.filter((gift) => gift.revokedAt === null)
			.filter((gift) => gift.redeemedAt === null || gift.redeemedAt.getTime() > cutoff)
			.sort((a, b) => b.createdAt.getTime() - a.createdAt.getTime());
	}

	async prepareGiftCode(
		checkoutSessionId: string,
		purchaser: User,
		productInfo: ProductInfo,
		paymentIntentId: string | null,
		giftQuantity: number,
		linkOnly: boolean,
	): Promise<string> {
		const payment = await this.userRepository.getPaymentByCheckoutSession(checkoutSessionId);
		if (!payment) {
			Logger.error({checkoutSessionId}, 'Payment not found for gift code creation');
			throw new StripeError('Payment not found for gift code creation');
		}
		if (giftQuantity > 1) {
			return this.prepareGiftCodes(checkoutSessionId, purchaser, productInfo, paymentIntentId, giftQuantity, linkOnly);
		}
		if (payment.giftCode) {
			Logger.debug({checkoutSessionId, code: payment.giftCode}, 'Gift code already exists for checkout session');
			return payment.giftCode;
		}
		if (paymentIntentId) {
			const existingGift = await this.userRepository.findGiftCodeByPaymentIntent(paymentIntentId);
			if (existingGift) {
				await this.userRepository.linkGiftCodeToCheckoutSession(existingGift.code, checkoutSessionId);
				Logger.warn(
					{checkoutSessionId, paymentIntentId, code: existingGift.code},
					'Reused existing gift code for checkout session',
				);
				return existingGift.code;
			}
		}
		return this.withGiftPrepareLock(checkoutSessionId, async () => {
			const freshPayment = await this.userRepository.getPaymentByCheckoutSession(checkoutSessionId);
			if (freshPayment?.giftCode) {
				return freshPayment.giftCode;
			}
			const sessionGift = (await this.userRepository.findGiftCodesByCreator(purchaser.id)).find(
				(gift) => gift.checkoutSessionId === checkoutSessionId,
			);
			if (sessionGift) {
				Logger.warn(
					{checkoutSessionId, code: sessionGift.code},
					'Reused gift code already created for checkout session',
				);
				return sessionGift.code;
			}
			const code = await generateUniqueGiftCode((code) => this.userRepository.isGiftCodeTaken(code));
			const duration = mapGiftDurationMonthsToFields(productInfo.durationMonths);
			await this.userRepository.createGiftCode(
				createGiftCodeRow({
					code: code,
					durationType: duration.durationType,
					durationQuantity: duration.durationQuantity,
					createdAt: new Date(),
					createdByUserId: purchaser.id,
					paymentIntentId: paymentIntentId,
					checkoutSessionId: checkoutSessionId,
					linkOnly,
				}),
			);
			await this.userRepository.linkGiftCodeToCheckoutSession(code, checkoutSessionId);
			Logger.debug(
				{code, purchaserId: purchaser.id, durationMonths: productInfo.durationMonths, productType: productInfo.type},
				'Gift code prepared',
			);
			return code;
		});
	}

	private async prepareGiftCodes(
		checkoutSessionId: string,
		purchaser: User,
		productInfo: ProductInfo,
		paymentIntentId: string | null,
		giftQuantity: number,
		linkOnly: boolean,
	): Promise<string> {
		if (!paymentIntentId) {
			throw new StripeError('A gift order with a quantity has no payment intent');
		}
		const quantity = await this.readChargedGiftQuantity(checkoutSessionId, giftQuantity);
		return this.withGiftPrepareLock(checkoutSessionId, async () => {
			const codes = await mintMissingGiftCodes({
				userRepository: this.userRepository,
				paymentIntentId,
				checkoutSessionId,
				buyerId: purchaser.id,
				lines: [{durationMonths: productInfo.durationMonths, quantity}],
				linkOnly,
			});
			const first = codes[0];
			if (!first) {
				throw new StripeError('No gift codes were created for the gift order');
			}
			Logger.debug(
				{checkoutSessionId, purchaserId: purchaser.id, quantity, durationMonths: productInfo.durationMonths},
				'Gift codes prepared',
			);
			return first.code;
		});
	}

	private async readChargedGiftQuantity(checkoutSessionId: string, requested: number): Promise<number> {
		if (!this.stripe) {
			return requested;
		}
		const items = await this.stripe.checkout.sessions.listLineItems(checkoutSessionId, {limit: 1});
		const charged = items.data[0]?.quantity ?? null;
		if (charged === null || charged !== requested) {
			Logger.error({checkoutSessionId, requested, charged}, 'Gift order quantity differs from the charged line item');
		}
		return charged ?? requested;
	}

	private async withGiftPrepareLock(checkoutSessionId: string, prepare: () => Promise<string>): Promise<string> {
		const lockKey = `gift_prepare_lock:${checkoutSessionId}`;
		const lockToken = await this.cacheService.acquireLock(lockKey, seconds('30 seconds'));
		if (!lockToken) {
			const freshPayment = await this.userRepository.getPaymentByCheckoutSession(checkoutSessionId);
			if (freshPayment?.giftCode) {
				return freshPayment.giftCode;
			}
			throw new StripeError('Failed to acquire gift code preparation lock');
		}
		try {
			return await prepare();
		} finally {
			try {
				await this.cacheService.releaseLock(lockKey, lockToken);
			} catch (error) {
				Logger.error({error, checkoutSessionId, lockKey}, 'Failed to release gift code preparation lock');
			}
		}
	}

	private async bumpOwnerInventory(ownerId: UserID): Promise<void> {
		try {
			await bumpGiftInventory(this.userRepository, this.gatewayService, ownerId);
		} catch (error) {
			Logger.warn({error, userId: ownerId}, 'Could not bump the gift inventory after a redemption');
		}
	}

	async finaliseGiftCode(purchaserId: UserID): Promise<void> {
		if (!(await bumpGiftInventory(this.userRepository, this.gatewayService, purchaserId))) {
			Logger.error({userId: purchaserId}, 'Purchaser not found for gift finalisation');
		}
	}

	private async tryStackSubscriptionGiftOntoStripeSubscription(
		user: User,
		giftCode: GiftCode,
		code: string,
	): Promise<{subscription: Stripe.Subscription | null} | null> {
		const hasCurrentSubscriptionState = this.hasCurrentSubscriptionState(user);
		if (!hasCurrentSubscriptionState || !user.stripeSubscriptionId || !this.stripe) {
			Logger.debug(
				{
					userId: user.id,
					giftCode: code,
					hasCurrentSubscriptionState,
					hasStripeSubscriptionId: Boolean(user.stripeSubscriptionId),
					hasStripeClient: Boolean(this.stripe),
				},
				'Skipping Stripe subscription stacking for gift redemption',
			);
			return null;
		}
		Logger.debug(
			{
				userId: user.id,
				giftCode: code,
				stripeSubscriptionId: user.stripeSubscriptionId,
				durationType: giftCode.durationType,
				durationQuantity: giftCode.durationQuantity,
			},
			'Attempting to stack gift duration onto active Stripe subscription',
		);
		let extension: GiftTrialExtension;
		try {
			extension = await this.subscriptionService.extendSubscriptionWithGiftTrialDuration(
				user,
				giftCode.durationType,
				giftCode.durationQuantity,
				code,
			);
		} catch (error: unknown) {
			if (!this.shouldFallbackToPremiumFieldGrant(error)) {
				Logger.error(
					{
						userId: user.id,
						giftCode: code,
						error,
					},
					'Stripe stacking failed and is not eligible for fallback',
				);
				throw error;
			}
			Logger.warn(
				{
					userId: user.id,
					giftCode: code,
					error,
				},
				'Stripe stacking failed; falling back to premium field grant',
			);
			await this.clearStripeSubscriptionIdentity(user);
			Logger.warn(
				{
					userId: user.id,
					giftCode: code,
					stripeSubscriptionId: user.stripeSubscriptionId,
				},
				'Falling back to premium-field gift grant after missing or inactive Stripe subscription',
			);
			return null;
		}
		if (extension.kind === 'past_trial_limit') {
			if (!user.premiumWillCancel) {
				await this.subscriptionService.cancelSubscriptionAtPeriodEnd(user.id, 'gift_past_trial_limit');
			}
			Logger.info(
				{userId: user.id, giftCode: code, stripeSubscriptionId: user.stripeSubscriptionId},
				'Gift is past the Stripe trial limit; subscription ends at period end and the gift follows it',
			);
			return null;
		}
		Logger.debug({userId: user.id, giftCode: code}, 'Stacked gift duration onto Stripe subscription');
		return {subscription: extension.kind === 'extended' ? extension.subscription : null};
	}

	private async didGiftGrantPersist(before: User): Promise<boolean> {
		let latest: User | null;
		try {
			latest = await this.userRepository.findUnique(before.id);
		} catch (error: unknown) {
			Logger.error({userId: before.id, error}, 'Failed to reload user after gift entitlement grant failure');
			return false;
		}
		if (!latest) {
			return false;
		}
		return (
			latest.premiumType !== before.premiumType ||
			latest.premiumUntil?.getTime() !== before.premiumUntil?.getTime() ||
			latest.premiumGiftExtensionEndsAt?.getTime() !== before.premiumGiftExtensionEndsAt?.getTime() ||
			latest.premiumLifetimeSequence !== before.premiumLifetimeSequence
		);
	}

	private async stopStoreRenewalsPastTrialLimit(userId: UserID): Promise<void> {
		const user = await this.userRepository.findUnique(userId);
		const giftedUntil = user ? getEffectivePremiumUntil(user) : null;
		if (
			!user ||
			user.stripeSubscriptionId ||
			!giftedUntil ||
			!isPastStripeTrialLimit(giftedUntil.getTime(), Date.now())
		) {
			return;
		}
		await this.storeEntitlementService?.stopGooglePlayRenewals(userId);
	}

	private hasCurrentSubscriptionState(user: User): boolean {
		if (user.premiumType !== UserPremiumTypes.SUBSCRIPTION) {
			return false;
		}
		const nowMs = Date.now();
		return (
			user.premiumUntil === null ||
			user.premiumUntil.getTime() > nowMs ||
			(user.premiumGraceEndsAt !== null && user.premiumGraceEndsAt.getTime() > nowMs)
		);
	}

	private shouldFallbackToPremiumFieldGrant(error: unknown): boolean {
		if (error instanceof NoActiveSubscriptionError) {
			return true;
		}
		if (!(error instanceof StripeError)) {
			return false;
		}
		const detail = error.messageVariables?.detail;
		if (typeof detail !== 'string') {
			return false;
		}
		const normalisedDetail = detail.toLowerCase();
		return (
			normalisedDetail.includes('no such subscription') ||
			normalisedDetail.includes('no active subscription') ||
			normalisedDetail.includes('cannot update a canceled subscription') ||
			normalisedDetail.includes('cannot update a cancelled subscription') ||
			normalisedDetail.includes('canceled subscription') ||
			normalisedDetail.includes('cancelled subscription') ||
			normalisedDetail.includes('has no trial_end or current_period_end')
		);
	}

	private async clearStripeSubscriptionIdentity(user: User): Promise<void> {
		const patch: Partial<UserRow> = {};
		if (user.stripeSubscriptionId !== null) {
			patch.stripe_subscription_id = null;
		}
		if (user.premiumBillingCycle !== null) {
			patch.premium_billing_cycle = null;
		}
		if (user.premiumWillCancel) {
			patch.premium_will_cancel = false;
		}
		if (Object.keys(patch).length === 0) {
			Logger.debug({userId: user.id}, 'Stripe identity already clear; no patch required');
			return;
		}
		Logger.debug({userId: user.id, patch}, 'Clearing stale Stripe identity before premium field fallback');
		const updatedUser = await this.userRepository.patchUpsert(user.id, patch, user.toRow());
		await dispatchUserUpdate(this.gatewayService, updatedUser);
		await this.storeEntitlementService?.reapplyAfterStripeChange(user.id);
	}

	private async cancelStripeSubscriptionImmediately(user: User): Promise<void> {
		if (!this.stripe) {
			throw new StripeError('Stripe client not available for immediate cancellation');
		}
		if (!user.stripeSubscriptionId) {
			throw new StripeError('User missing subscription id for immediate cancellation');
		}
		const canceledSubscription = await this.stripe.subscriptions.cancel(user.stripeSubscriptionId, {
			invoice_now: false,
			prorate: false,
		});
		await mirrorSubscription(
			canceledSubscription,
			user.id,
			'Mirror upsert failed after Stripe write; reconciler will heal',
		);
		const updatedUser = await this.userRepository.patchUpsert(user.id, {
			stripe_subscription_id: null,
			premium_billing_cycle: null,
			premium_will_cancel: false,
		});
		await dispatchUserUpdate(this.gatewayService, updatedUser);
		Logger.debug({userId: user.id}, 'Canceled active subscription due to lifetime grant');
	}
}
