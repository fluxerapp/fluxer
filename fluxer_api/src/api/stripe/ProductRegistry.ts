// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {
	BILLING_PRICE_SLOTS,
	type BillingPriceSet,
	type EffectiveBillingConfig,
	getEffectiveBillingConfig,
} from '@app/api/stripe/BillingConfigCache';
import {findChannelPrice, type ProductDistribution} from '@app/api/stripe/DistributionPricing';
import {type Currency, getCurrencyPreferences, getGiftCurrencyPreferences} from '@app/api/utils/CurrencyUtils';
import type Stripe from 'stripe';

export enum ProductType {
	MONTHLY_SUBSCRIPTION = 'monthly_subscription',
	YEARLY_SUBSCRIPTION = 'yearly_subscription',
	GIFT_1_MONTH = 'gift_1_month',
	GIFT_6_MONTH = 'gift_6_month',
	GIFT_1_YEAR = 'gift_1_year',
}

export type RecurringBillingCycle = 'monthly' | 'yearly';

export interface ProductInfo {
	type: ProductType;
	durationMonths: number;
	isGift: boolean;
	currency: Currency;
	billingCycle?: RecurringBillingCycle;
	distribution?: ProductDistribution;
}

const SLOT_PRODUCTS: Record<string, Omit<ProductInfo, 'currency'> | undefined> = {
	monthly: {
		type: ProductType.MONTHLY_SUBSCRIPTION,
		durationMonths: 1,
		isGift: false,
		billingCycle: 'monthly',
	},
	yearly: {
		type: ProductType.YEARLY_SUBSCRIPTION,
		durationMonths: 12,
		isGift: false,
		billingCycle: 'yearly',
	},
	gift_1_month: {
		type: ProductType.GIFT_1_MONTH,
		durationMonths: 1,
		isGift: true,
	},
	gift_6_month: {
		type: ProductType.GIFT_6_MONTH,
		durationMonths: 6,
		isGift: true,
	},
	gift_1_year: {
		type: ProductType.GIFT_1_YEAR,
		durationMonths: 12,
		isGift: true,
	},
};

const CURRENCY_PATTERN = /^[A-Z]{3}$/;

export type GiftPriceSlot = 'gift_1_month' | 'gift_6_month' | 'gift_1_year';

function parseLegacySlot(slot: string): ProductInfo | null {
	const separatorIndex = slot.lastIndexOf('_');
	if (separatorIndex <= 0) {
		return null;
	}
	const slotProduct = SLOT_PRODUCTS[slot.slice(0, separatorIndex)];
	const currency = slot.slice(separatorIndex + 1).toUpperCase();
	if (!slotProduct || !CURRENCY_PATTERN.test(currency)) {
		return null;
	}
	return {...slotProduct, currency};
}

export interface ResolvedPriceIds {
	monthly: string | null;
	yearly: string | null;
	gift_1_month: string | null;
	gift_6_month: string | null;
	gift_1_year: string | null;
	currency: Currency;
	gift_currency: Currency | null;
}

export class ProductRegistry {
	private products = new Map<string, ProductInfo>();
	private readonly config: EffectiveBillingConfig;

	constructor(config: EffectiveBillingConfig = getEffectiveBillingConfig()) {
		this.config = config;
		this.registerConfiguredProducts();
		this.registerLegacyProducts();
	}

	get version(): string {
		return this.config.version;
	}

	private registerConfiguredProducts(): void {
		for (const [currency, set] of Object.entries(this.config.prices)) {
			for (const slot of BILLING_PRICE_SLOTS) {
				const slotProduct = SLOT_PRODUCTS[slot];
				if (slotProduct) {
					this.registerProduct(set[slot] ?? undefined, {...slotProduct, currency});
				}
			}
		}
	}

	private registerLegacyProducts(): void {
		for (const [slot, priceIds] of Object.entries(this.config.legacyPrices)) {
			const info = parseLegacySlot(slot);
			if (!info) {
				Logger.warn({slot}, 'Ignoring legacy Stripe price slot with an unrecognised name or currency');
				continue;
			}
			for (const priceId of priceIds) {
				if (!priceId || this.products.has(priceId)) continue;
				this.products.set(priceId, info);
			}
		}
	}

	private registerProduct(priceId: string | undefined, info: ProductInfo): void {
		if (priceId) {
			this.products.set(priceId, info);
		}
	}

	private getPriceSet(currency: string): BillingPriceSet | null {
		return this.config.prices[currency.trim().toUpperCase()] ?? null;
	}

	getProduct(priceId: string): ProductInfo | null {
		return this.products.get(priceId) ?? this.getChannelProduct(priceId);
	}

	getGiftProductForPrice(price: Pick<Stripe.Price, 'id' | 'lookup_key' | 'type'>): ProductInfo | null {
		const product = this.getProduct(price.id);
		if (product) {
			return product.isGift ? product : null;
		}
		if (price.type !== 'one_time' || !price.lookup_key) {
			return null;
		}
		const info = parseLegacySlot(price.lookup_key);
		return info?.isGift ? info : null;
	}

	private getChannelProduct(priceId: string): ProductInfo | null {
		const distribution = findChannelPrice(priceId);
		const base = distribution ? this.products.get(distribution.basePriceId) : undefined;
		return distribution && base ? {...base, distribution} : null;
	}

	getBasePriceId(priceId: string): string {
		return findChannelPrice(priceId)?.basePriceId ?? priceId;
	}

	isRecurringSubscription(info: ProductInfo): boolean {
		return !info.isGift;
	}

	getRecurringSubscriptionPriceId(billingCycle: RecurringBillingCycle, currency: string): string | null {
		const set = this.getPriceSet(currency);
		if (!set) {
			return null;
		}
		return billingCycle === 'monthly' ? set.monthly : set.yearly;
	}

	getGiftPriceId(duration: GiftPriceSlot, currency: string): string | null {
		return this.getPriceSet(currency)?.[duration] ?? null;
	}

	resolveLocalizedPriceIds(countryCode?: string | null, customerCurrency?: Currency | null): ResolvedPriceIds | null {
		const countryCurrencyPreferences = getCurrencyPreferences(countryCode);
		const recurringCurrencyPreferences = customerCurrency
			? [customerCurrency, ...countryCurrencyPreferences]
			: countryCurrencyPreferences;
		const giftCurrencyPreferences = getGiftCurrencyPreferences(countryCode);
		const recurringPrices = this.resolveRecurringPriceIds(recurringCurrencyPreferences);
		const giftPrices = this.resolveGiftPriceIds(giftCurrencyPreferences);
		if (!recurringPrices) return null;
		return {
			monthly: recurringPrices.monthly,
			yearly: recurringPrices.yearly,
			gift_1_month: giftPrices?.gift_1_month ?? null,
			gift_6_month: giftPrices?.gift_6_month ?? null,
			gift_1_year: giftPrices?.gift_1_year ?? null,
			currency: recurringPrices.currency,
			gift_currency: giftPrices?.gift_currency ?? null,
		};
	}

	private resolveRecurringPriceIds(
		preferredCurrencies: Array<Currency>,
	): Pick<ResolvedPriceIds, 'monthly' | 'yearly' | 'currency'> | null {
		for (const currency of preferredCurrencies) {
			const monthly = this.getRecurringSubscriptionPriceId('monthly', currency);
			const yearly = this.getRecurringSubscriptionPriceId('yearly', currency);
			if (monthly && yearly) {
				return {monthly, yearly, currency};
			}
		}
		return null;
	}

	private resolveGiftPriceIds(
		preferredCurrencies: Array<Currency>,
	): Pick<ResolvedPriceIds, 'gift_1_month' | 'gift_6_month' | 'gift_1_year' | 'gift_currency'> | null {
		for (const currency of preferredCurrencies) {
			const gift1Month = this.getGiftPriceId('gift_1_month', currency);
			const gift1Year = this.getGiftPriceId('gift_1_year', currency);
			if (gift1Month && gift1Year) {
				return {
					gift_1_month: gift1Month,
					gift_6_month: this.getGiftPriceId('gift_6_month', currency),
					gift_1_year: gift1Year,
					gift_currency: currency,
				};
			}
		}
		return null;
	}
}

let cachedRegistry: ProductRegistry | null = null;

export function getProductRegistry(config: EffectiveBillingConfig = getEffectiveBillingConfig()): ProductRegistry {
	if (cachedRegistry === null || cachedRegistry.version !== config.version) {
		cachedRegistry = new ProductRegistry(config);
	}
	return cachedRegistry;
}
