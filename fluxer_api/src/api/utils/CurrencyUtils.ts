// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	type EffectiveBillingConfig,
	getCurrencyPreferences as getConfiguredCurrencyPreferences,
	getEffectiveBillingConfig,
} from '@app/api/stripe/BillingConfigCache';
import type {PremiumCurrency} from '@fluxer/schema/src/domains/premium/PremiumSchemas';

export type Currency = PremiumCurrency;

const CURRENCY_PATTERN = /^[A-Z]{3}$/;

export function getCurrencyPreferences(
	countryCode: string | null | undefined,
	config: EffectiveBillingConfig = getEffectiveBillingConfig(),
): Array<Currency> {
	return getConfiguredCurrencyPreferences(countryCode, config);
}

export function getGiftCurrencyPreferences(
	countryCode: string | null | undefined,
	config: EffectiveBillingConfig = getEffectiveBillingConfig(),
): Array<Currency> {
	return getConfiguredCurrencyPreferences(countryCode, config).filter((currency) => {
		const set = config.prices[currency];
		return set?.gift_1_month != null && set.gift_1_year != null;
	});
}

export function getAdaptivePricingParams(config: EffectiveBillingConfig = getEffectiveBillingConfig()): {
	adaptive_pricing?: {enabled: boolean};
} {
	return config.adaptivePricing === null ? {} : {adaptive_pricing: {enabled: config.adaptivePricing}};
}

export function isDefaultCurrency(
	currency: Currency,
	config: EffectiveBillingConfig = getEffectiveBillingConfig(),
): boolean {
	return getConfiguredCurrencyPreferences(null, config)[0] === currency;
}

export function normalizeCatalogCurrency(value: string | null | undefined): Currency | null {
	const currency = value?.trim().toUpperCase();
	return currency && CURRENCY_PATTERN.test(currency) ? currency : null;
}
