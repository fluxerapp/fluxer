// SPDX-License-Identifier: AGPL-3.0-or-later

import type {BillingRepository} from '@app/api/billing/repositories/BillingRepository';
import {Config} from '@app/api/Config';
import type {GuildRepository} from '@app/api/guild/repositories/GuildRepository';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {getInstanceConfigRepository} from '@app/api/middleware/ServiceSingletons';
import {DistributionPriceSync} from '@app/api/stripe/DistributionPriceSync';
import {getProductRegistry, type ProductRegistry} from '@app/api/stripe/ProductRegistry';
import {getStripeClient} from '@app/api/stripe/StripeClient';
import {GiftSharingService} from '@app/api/stripe/services/GiftSharingService';
import {PremiumStateService} from '@app/api/stripe/services/PremiumStateService';
import type {CreateCheckoutSessionParams} from '@app/api/stripe/services/StripeCheckoutService';
import {StripeCheckoutService} from '@app/api/stripe/services/StripeCheckoutService';
import {StripeGiftService} from '@app/api/stripe/services/StripeGiftService';
import {StripePremiumService} from '@app/api/stripe/services/StripePremiumService';
import {StripeSubscriptionService} from '@app/api/stripe/services/StripeSubscriptionService';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {PremiumPurchaseBlockedError} from '@fluxer/errors/src/domains/payment/PremiumPurchaseBlockedError';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import type Stripe from 'stripe';

export class StripeService {
	private stripe: Stripe | null;
	private productRegistry: ProductRegistry;
	private readonly distributionPriceSync: DistributionPriceSync | null;
	readonly checkout: StripeCheckoutService;
	readonly subscriptions: StripeSubscriptionService;
	readonly gifts: StripeGiftService;
	readonly giftSharing: GiftSharingService;
	readonly premium: StripePremiumService;
	readonly premiumState: PremiumStateService;

	constructor(
		private userRepository: UserRepository,
		private gatewayService: IGatewayService,
		private guildRepository: GuildRepository,
		private cacheService: ICacheService,
		private billingRepository: BillingRepository,
	) {
		this.productRegistry = getProductRegistry();
		this.stripe = getStripeClient();
		this.premium = new StripePremiumService(this.userRepository, this.gatewayService);
		this.premiumState = new PremiumStateService(
			this.userRepository,
			this.gatewayService,
			this.billingRepository,
			this.stripe,
			this.cacheService,
		);
		this.distributionPriceSync = this.stripe
			? new DistributionPriceSync(this.stripe, getInstanceConfigRepository())
			: null;
		this.checkout = new StripeCheckoutService(
			this.stripe,
			this.userRepository,
			this.productRegistry,
			this.cacheService,
			this.distributionPriceSync,
		);
		this.subscriptions = new StripeSubscriptionService(
			this.stripe,
			this.userRepository,
			this.productRegistry,
			this.cacheService,
			this.gatewayService,
			this.distributionPriceSync,
		);
		this.gifts = new StripeGiftService(
			this.stripe,
			this.userRepository,
			this.guildRepository,
			this.cacheService,
			this.gatewayService,
			this.premium,
			this.subscriptions,
		);
		this.giftSharing = new GiftSharingService(
			this.userRepository,
			this.guildRepository,
			this.cacheService,
			this.gatewayService,
		);
	}

	getStripe(): Stripe | null {
		return this.stripe;
	}

	async createCheckoutSession(params: CreateCheckoutSessionParams): Promise<string> {
		try {
			return await this.checkout.createCheckoutSession(params);
		} catch (error) {
			const periodEndSwapUrl = await this.tryScheduleBlockedRecurringCheckoutCycleSwap(params, error);
			if (periodEndSwapUrl) {
				return periodEndSwapUrl;
			}
			throw error;
		}
	}

	private async tryScheduleBlockedRecurringCheckoutCycleSwap(
		params: CreateCheckoutSessionParams,
		error: unknown,
	): Promise<string | null> {
		if (!(error instanceof PremiumPurchaseBlockedError) || error.data?.reason !== 'existing_subscription') {
			return null;
		}
		const subscriptionStatus = error.data.subscription_status;
		if (subscriptionStatus !== 'active' && subscriptionStatus !== 'trialing') {
			return null;
		}
		const productInfo = this.productRegistry.getProduct(params.priceId);
		if (!productInfo?.billingCycle || !this.productRegistry.isRecurringSubscription(productInfo) || params.isGift) {
			return null;
		}
		const user = await this.userRepository.findUnique(params.userId);
		if (!user?.premiumBillingCycle || user.premiumBillingCycle === productInfo.billingCycle) {
			return null;
		}
		await this.subscriptions.changeBillingCycle(params.userId, productInfo.billingCycle, 'period_end');
		return `${Config.endpoints.webApp}/premium-callback?status=success`;
	}
}
