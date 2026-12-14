// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHash} from 'node:crypto';
import {Config} from '@app/api/Config';
import {getCachedInstancePremiumMode} from '@app/api/limits/InstancePremiumModeCache';
import type {StoredBillingConfig} from '@fluxer/schema/src/domains/admin/InstanceBillingSchemas';
import {GIFT_CHECKOUT_MAX_QUANTITY} from '@fluxer/schema/src/domains/premium/GiftCodeSchemas';

export type {StoredBillingConfig} from '@fluxer/schema/src/domains/admin/InstanceBillingSchemas';

export interface BillingPriceSet {
	monthly: string | null;
	yearly: string | null;
	gift_1_month: string | null;
	gift_6_month: string | null;
	gift_1_year: string | null;
}

const DEFAULT_GIFT_MAX_QUANTITY = 1;

export interface EffectiveBillingConfig {
	enabled: boolean;
	secretKey: string | null;
	webhookSecret: string | null;
	automaticTax: boolean;
	taxIdCollection: boolean;
	termsConsentRequired: boolean;
	billingEmails: boolean;
	adaptivePricing: boolean | null;
	defaultCurrency: string | null;
	prices: Record<string, BillingPriceSet>;
	countryCurrencies: Record<string, string>;
	legacyPrices: Record<string, Array<string>>;
	paymentMethods: Record<string, Array<string>>;
	checkoutNotices: Record<string, string>;
	sellerLine: Readonly<Record<string, string>> | null;
	sellerAddress: Readonly<Record<string, string>> | null;
	sellerDetails: Readonly<Record<string, string>> | null;
	sellerEmail: string | null;
	lifetimeGiftCodes: boolean;
	giftMaxQuantity: number;
	version: string;
}

export const BILLING_PRICE_SLOTS: ReadonlyArray<keyof BillingPriceSet> = [
	'monthly',
	'yearly',
	'gift_1_month',
	'gift_6_month',
	'gift_1_year',
];

const PRICE_KEY_PATTERN = /^(monthly|yearly|gift_1_month|gift_6_month|gift_1_year)_([A-Za-z]{3})$/;
const CURRENCY_PATTERN = /^[A-Z]{3}$/;
const COUNTRY_PATTERN = /^[A-Z]{2}$/;

const PREVIOUS_WEBHOOK_SECRET_TTL_MS = 24 * 60 * 60 * 1000;

let storedBillingConfig: StoredBillingConfig | null = null;
let memoizedSource: string | null = null;
let memoizedConfig: EffectiveBillingConfig | null = null;
let lastEffectiveWebhookSecret: string | null | undefined;
let previousWebhookSecrets: Array<{secret: string; expiresAt: number}> = [];

export function setStoredBillingConfig(stored: StoredBillingConfig | null): void {
	storedBillingConfig = stored;
	trackWebhookSecret();
}

export function getStoredBillingConfig(): StoredBillingConfig | null {
	return storedBillingConfig;
}

function trackWebhookSecret(): void {
	const current = computeEffectiveBillingConfig().webhookSecret;
	const now = Date.now();
	previousWebhookSecrets = previousWebhookSecrets.filter((entry) => entry.expiresAt > now && entry.secret !== current);
	if (lastEffectiveWebhookSecret && lastEffectiveWebhookSecret !== current) {
		const replaced = lastEffectiveWebhookSecret;
		previousWebhookSecrets = [
			{secret: replaced, expiresAt: now + PREVIOUS_WEBHOOK_SECRET_TTL_MS},
			...previousWebhookSecrets.filter((entry) => entry.secret !== replaced),
		];
	}
	lastEffectiveWebhookSecret = current;
}

export function getAcceptedWebhookSecrets(config: EffectiveBillingConfig = getEffectiveBillingConfig()): Array<string> {
	trackWebhookSecret();
	const now = Date.now();
	const secrets = config.webhookSecret ? [config.webhookSecret] : [];
	for (const entry of previousWebhookSecrets) {
		if (entry.expiresAt > now && !secrets.includes(entry.secret)) {
			secrets.push(entry.secret);
		}
	}
	return secrets;
}

function normalizeId(value: string | null | undefined): string | null {
	return typeof value === 'string' && value.trim().length > 0 ? value.trim() : null;
}

function localizedText(
	value: string | Record<string, string | undefined> | null | undefined,
): Record<string, string> | null {
	if (typeof value === 'string') {
		const text = normalizeId(value);
		return text ? {'*': text} : null;
	}
	const entries = Object.entries(value ?? {}).flatMap(([key, text]) => {
		const trimmed = normalizeId(text);
		return trimmed ? [[key.trim(), trimmed] as const] : [];
	});
	return entries.length > 0 ? Object.fromEntries(entries) : null;
}

function emptyPriceSet(): BillingPriceSet {
	return {monthly: null, yearly: null, gift_1_month: null, gift_6_month: null, gift_1_year: null};
}

function buildEnvPrices(): Record<string, BillingPriceSet> {
	const prices: Record<string, BillingPriceSet> = {};
	for (const [key, value] of Object.entries(Config.stripe.prices ?? {})) {
		const match = PRICE_KEY_PATTERN.exec(key);
		const priceId = normalizeId(value);
		if (!match || !priceId) continue;
		const slot = match[1] as keyof BillingPriceSet;
		const currency = match[2].toUpperCase();
		const set = prices[currency] ?? emptyPriceSet();
		set[slot] = priceId;
		prices[currency] = set;
	}
	return prices;
}

function buildEnvLegacyPrices(): Record<string, Array<string>> {
	const legacy: Record<string, Array<string>> = {};
	for (const [key, ids] of Object.entries(Config.stripe.legacyPrices ?? {})) {
		const match = PRICE_KEY_PATTERN.exec(key);
		if (!match || !Array.isArray(ids)) continue;
		const slot = `${match[1]}_${match[2].toUpperCase()}`;
		legacy[slot] = [...(legacy[slot] ?? []), ...ids.filter((id): id is string => typeof id === 'string')];
	}
	return legacy;
}

function buildStoredPrices(stored: NonNullable<StoredBillingConfig['prices']>): Record<string, BillingPriceSet> {
	const prices: Record<string, BillingPriceSet> = {};
	for (const [currency, set] of Object.entries(stored)) {
		prices[currency] = {
			monthly: normalizeId(set.monthly),
			yearly: normalizeId(set.yearly),
			gift_1_month: normalizeId(set.gift_1_month),
			gift_6_month: normalizeId(set.gift_6_month),
			gift_1_year: normalizeId(set.gift_1_year),
		};
	}
	return prices;
}

function normalizeCurrency(value: string | null | undefined): string | null {
	const currency = value?.trim().toUpperCase();
	return currency && CURRENCY_PATTERN.test(currency) ? currency : null;
}

function buildEnvCountryCurrencies(): Record<string, string> {
	const mapping: Record<string, string> = {};
	for (const [country, currency] of Object.entries(Config.stripe.countryCurrencies ?? {})) {
		const code = country.trim().toUpperCase();
		const normalized = normalizeCurrency(currency);
		if (COUNTRY_PATTERN.test(code) && normalized) mapping[code] = normalized;
	}
	return mapping;
}

function buildEnvPaymentMethods(): Record<string, Array<string>> {
	const methods: Record<string, Array<string>> = {};
	for (const [currency, types] of Object.entries(Config.stripe.paymentMethods ?? {})) {
		const normalized = normalizeCurrency(currency);
		if (!normalized || !Array.isArray(types)) continue;
		const list = types.filter((type): type is string => typeof type === 'string' && type.trim().length > 0);
		if (list.length > 0) methods[normalized] = list.map((type) => type.trim());
	}
	return methods;
}

function buildEnvCheckoutNotices(): Record<string, string> {
	const notices: Record<string, string> = {};
	for (const [key, text] of Object.entries(Config.stripe.checkoutNotices ?? {})) {
		const trimmed = typeof text === 'string' ? text.trim() : '';
		if (trimmed) notices[key.trim()] = trimmed;
	}
	return notices;
}

function copyLists(value: Record<string, Array<string>>): Record<string, Array<string>> {
	return Object.fromEntries(Object.entries(value).map(([key, list]) => [key, [...list]]));
}

function clampGiftMaxQuantity(value: number | null | undefined): number {
	if (value == null || !Number.isInteger(value)) {
		return DEFAULT_GIFT_MAX_QUANTITY;
	}
	return Math.min(GIFT_CHECKOUT_MAX_QUANTITY, Math.max(DEFAULT_GIFT_MAX_QUANTITY, value));
}

function computeEffectiveBillingConfig(): Omit<EffectiveBillingConfig, 'version'> {
	const stored = Config.instance.selfHosted ? storedBillingConfig : null;
	return {
		enabled: stored?.enabled ?? Config.stripe.enabled,
		secretKey: normalizeId(stored?.stripe_secret_key) ?? normalizeId(Config.stripe.secretKey),
		webhookSecret: normalizeId(stored?.stripe_webhook_secret) ?? normalizeId(Config.stripe.webhookSecret),
		automaticTax: stored?.automatic_tax ?? Config.stripe.automaticTax ?? false,
		taxIdCollection: stored?.tax_id_collection ?? Config.stripe.taxIdCollection ?? false,
		termsConsentRequired: stored?.terms_consent_required ?? Config.stripe.termsConsentRequired ?? false,
		billingEmails: stored?.billing_emails ?? Config.stripe.billingEmails ?? false,
		adaptivePricing: stored?.adaptive_pricing ?? Config.stripe.adaptivePricing ?? null,
		defaultCurrency: stored?.default_currency ?? normalizeCurrency(Config.stripe.defaultCurrency),
		prices: stored?.prices != null ? buildStoredPrices(stored.prices) : buildEnvPrices(),
		countryCurrencies:
			stored?.country_currencies != null ? {...stored.country_currencies} : buildEnvCountryCurrencies(),
		legacyPrices: stored?.legacy_prices != null ? copyLists(stored.legacy_prices) : buildEnvLegacyPrices(),
		paymentMethods: stored?.payment_methods != null ? copyLists(stored.payment_methods) : buildEnvPaymentMethods(),
		checkoutNotices: stored?.checkout_notices != null ? {...stored.checkout_notices} : buildEnvCheckoutNotices(),
		sellerLine: localizedText(normalizeId(stored?.seller_line) ?? Config.stripe.sellerLine),
		sellerAddress: localizedText(Config.stripe.sellerAddress),
		sellerDetails: localizedText(Config.stripe.sellerDetails),
		sellerEmail: normalizeId(Config.stripe.sellerEmail),
		lifetimeGiftCodes: stored?.lifetime_gift_codes ?? Config.stripe.lifetimeGiftCodes ?? true,
		giftMaxQuantity: clampGiftMaxQuantity(stored?.gift_max_quantity ?? Config.stripe.giftMaxQuantity),
	};
}

export function getEffectiveBillingConfig(): EffectiveBillingConfig {
	const effective = computeEffectiveBillingConfig();
	const source = JSON.stringify(effective);
	if (memoizedConfig !== null && memoizedSource === source) {
		return memoizedConfig;
	}
	const config: EffectiveBillingConfig = {
		...effective,
		version: createHash('sha256').update(source).digest('hex').slice(0, 32),
	};
	memoizedSource = source;
	memoizedConfig = config;
	return config;
}

function hasRecurringPricePair(config: EffectiveBillingConfig = getEffectiveBillingConfig()): boolean {
	return Object.values(config.prices).some((set) => set.monthly !== null && set.yearly !== null);
}

export function getCurrencyPreferences(
	countryCode: string | null | undefined,
	config: EffectiveBillingConfig = getEffectiveBillingConfig(),
): Array<string> {
	const configured = Object.keys(config.prices);
	const country = countryCode ? countryCode.toUpperCase() : null;
	const candidates = [
		country ? config.countryCurrencies[country] : undefined,
		config.defaultCurrency ?? undefined,
		...configured,
	];
	const preferences: Array<string> = [];
	for (const currency of candidates) {
		if (currency && configured.includes(currency) && !preferences.includes(currency)) {
			preferences.push(currency);
		}
	}
	return preferences;
}

export function isPremiumTieringActive(): boolean {
	return !Config.instance.selfHosted || getCachedInstancePremiumMode() === 'mirror';
}

export function isBillingActive(config: EffectiveBillingConfig = getEffectiveBillingConfig()): boolean {
	return config.enabled && config.secretKey !== null && hasRecurringPricePair(config) && isPremiumTieringActive();
}

export function isStripeServiceable(config: EffectiveBillingConfig = getEffectiveBillingConfig()): boolean {
	return config.secretKey !== null && isPremiumTieringActive();
}

export function isCurrentCatalogPriceId(
	priceId: string,
	config: EffectiveBillingConfig = getEffectiveBillingConfig(),
): boolean {
	return Object.values(config.prices).some((set) => BILLING_PRICE_SLOTS.some((slot) => set[slot] === priceId));
}
