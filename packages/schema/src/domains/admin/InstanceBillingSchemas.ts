// SPDX-License-Identifier: AGPL-3.0-or-later

import {GIFT_CHECKOUT_MAX_QUANTITY} from '@fluxer/schema/src/domains/premium/GiftCodeSchemas';
import {PremiumCurrency} from '@fluxer/schema/src/domains/premium/PremiumSchemas';
import {schemaMetadata} from '@fluxer/schema/src/SchemaMetadata';
import {z} from 'zod';

const BILLING_MAX_CURRENCIES = 64;
const BILLING_MAX_COUNTRY_CURRENCIES = 300;
const BILLING_MAX_LEGACY_SLOTS = 256;
const BILLING_MAX_LEGACY_PRICES_PER_SLOT = 32;

const BillingCountryCodeSchema = z.string().regex(/^[A-Z]{2}$/);
export const StripePriceIdSchema = z
	.string()
	.max(255)
	.regex(/^price_[A-Za-z0-9]+$/);
const BillingLegacyPriceSlotSchema = z
	.string()
	.regex(/^(monthly|yearly|gift_1_month|gift_6_month|gift_1_year)_[A-Z]{3}$/);
const GiftMaxQuantitySchema = z.number().int().min(1).max(GIFT_CHECKOUT_MAX_QUANTITY);
const BILLING_MAX_CHECKOUT_NOTICES = 300;
const BILLING_MAX_CHECKOUT_NOTICE_LENGTH = 1000;
const BILLING_MAX_SELLER_LINE_LENGTH = 300;
const StripePaymentMethodTypeSchema = z.string().regex(/^[a-z][a-z0-9_]{1,63}$/);
const BillingCheckoutNoticeKeySchema = z.string().regex(/^([A-Z]{2}|\*)(\.(subscription|payment))?$/);

function maxKeys(max: number) {
	return (value: Record<string, unknown>) => Object.keys(value).length <= max;
}

export const BillingPriceSetResponse = z.object({
	monthly: StripePriceIdSchema.nullable(),
	yearly: StripePriceIdSchema.nullable(),
	gift_1_month: StripePriceIdSchema.nullable(),
	gift_6_month: StripePriceIdSchema.nullable(),
	gift_1_year: StripePriceIdSchema.nullable(),
});
export type BillingPriceSetResponse = z.infer<typeof BillingPriceSetResponse>;

export const BillingPriceSetUpdateRequest = z.object({
	monthly: StripePriceIdSchema.nullish(),
	yearly: StripePriceIdSchema.nullish(),
	gift_1_month: StripePriceIdSchema.nullish(),
	gift_6_month: StripePriceIdSchema.nullish(),
	gift_1_year: StripePriceIdSchema.nullish(),
});
export type BillingPriceSetUpdateRequest = z.infer<typeof BillingPriceSetUpdateRequest>;

const BillingPricesSchema = <T extends z.ZodType>(entry: T) =>
	z
		.record(PremiumCurrency, entry)
		.refine(maxKeys(BILLING_MAX_CURRENCIES), {message: `At most ${BILLING_MAX_CURRENCIES} currencies`});

export const BillingCountryCurrenciesSchema = z
	.record(BillingCountryCodeSchema, PremiumCurrency)
	.refine(maxKeys(BILLING_MAX_COUNTRY_CURRENCIES), {
		message: `At most ${BILLING_MAX_COUNTRY_CURRENCIES} country mappings`,
	});

export const BillingPaymentMethodsSchema = z
	.record(PremiumCurrency, z.array(StripePaymentMethodTypeSchema).min(1).max(16))
	.refine(maxKeys(BILLING_MAX_CURRENCIES), {message: `At most ${BILLING_MAX_CURRENCIES} currencies`});

export const BillingCheckoutNoticesSchema = z
	.record(BillingCheckoutNoticeKeySchema, z.string().trim().min(1).max(BILLING_MAX_CHECKOUT_NOTICE_LENGTH))
	.refine(maxKeys(BILLING_MAX_CHECKOUT_NOTICES), {message: `At most ${BILLING_MAX_CHECKOUT_NOTICES} notices`});

const BillingSellerLineSchema = z.string().trim().min(1).max(BILLING_MAX_SELLER_LINE_LENGTH);

export const BillingLegacyPricesSchema = z
	.record(BillingLegacyPriceSlotSchema, z.array(StripePriceIdSchema).max(BILLING_MAX_LEGACY_PRICES_PER_SLOT))
	.refine(maxKeys(BILLING_MAX_LEGACY_SLOTS), {message: `At most ${BILLING_MAX_LEGACY_SLOTS} legacy price slots`});

export const InstanceBillingResponse = z.object({
	enabled: z.boolean().nullable(),
	effective_enabled: z.boolean(),
	stripe_secret_key_set: z.boolean(),
	stripe_webhook_secret_set: z.boolean(),
	stripe_secret_key_stored: z.boolean(),
	stripe_webhook_secret_stored: z.boolean(),
	automatic_tax: z.boolean().nullable(),
	tax_id_collection: z.boolean().nullable(),
	terms_consent_required: z.boolean().nullable(),
	billing_emails: z.boolean().nullable(),
	effective_automatic_tax: z.boolean(),
	effective_tax_id_collection: z.boolean(),
	effective_terms_consent_required: z.boolean(),
	effective_billing_emails: z.boolean(),
	default_currency: PremiumCurrency.nullable(),
	prices: z.record(z.string(), BillingPriceSetResponse).nullable(),
	country_currencies: z.record(z.string(), z.string()).nullable(),
	legacy_prices: z.record(z.string(), z.array(z.string())).nullable(),
	gift_max_quantity: z.number().int().nullable(),
	effective_gift_max_quantity: z.number().int(),
	payment_methods: z.record(z.string(), z.array(z.string())).nullable(),
	checkout_notices: z.record(z.string(), z.string()).nullable(),
	adaptive_pricing: z.boolean().nullable(),
	seller_line: z.string().nullable(),
	lifetime_gift_codes: z.boolean().nullable(),
	effective_default_currency: z.string().nullable(),
	effective_adaptive_pricing: z.boolean().nullable(),
	effective_seller_line: z.string().nullable(),
	effective_lifetime_gift_codes: z.boolean(),
	billing_active: z.boolean(),
	stripe_serviceable: z.boolean(),
	webhook_url: z.string(),
});
export type InstanceBillingResponse = z.infer<typeof InstanceBillingResponse>;

export const InstanceBillingUpdateRequest = z
	.object({
		enabled: z
			.boolean()
			.nullish()
			.describe(
				'Whether people can buy the paid tier through Stripe, which also needs a secret key, prices and the mirror premium mode',
			),
		stripe_secret_key: z.string().trim().min(1).max(4096).nullish().describe('Secret key of your Stripe account'),
		stripe_webhook_secret: z
			.string()
			.trim()
			.min(1)
			.max(4096)
			.nullish()
			.describe('Signing secret of the Stripe webhook that sends payment events to your instance'),
		automatic_tax: z.boolean().nullish().describe('Whether Stripe works out and adds tax at checkout'),
		tax_id_collection: z
			.boolean()
			.nullish()
			.describe('Whether checkout asks buyers for a tax ID, such as a VAT number'),
		terms_consent_required: z.boolean().nullish().describe('Whether buyers have to agree to your terms at checkout'),
		billing_emails: z
			.boolean()
			.nullish()
			.describe(
				'Whether your instance sends its own billing emails, such as receipts, renewal reminders and refund notices',
			),
		default_currency: PremiumCurrency.nullish().describe(
			'Currency for buyers whose country has no currency in country_currencies',
		),
		prices: BillingPricesSchema(BillingPriceSetUpdateRequest)
			.nullish()
			.describe(
				'Stripe price IDs by currency for the monthly and yearly plans and the one-month, six-month and one-year gifts',
			),
		country_currencies: BillingCountryCurrenciesSchema.nullish().describe(
			'Currency that buyers in each country pay in, by two-letter country code',
		),
		legacy_prices: BillingLegacyPricesSchema.nullish().describe(
			'Older Stripe price IDs whose subscriptions keep renewing, by slot such as monthly_GBP',
		),
		gift_max_quantity: GiftMaxQuantitySchema.nullish().describe(
			'Most gifts of one length a buyer can get in one checkout, from 1 to 99. 1 hides the quantity choice.',
		),
		payment_methods: BillingPaymentMethodsSchema.nullish().describe(
			'Stripe payment method types for subscription checkout by currency, such as {"BRL":["pix"]}. Currencies without an entry use the methods Stripe picks.',
		),
		checkout_notices: BillingCheckoutNoticesSchema.nullish().describe(
			'Short text shown above the pay button, by two-letter country code or * for every country. Add .subscription or .payment to a key to show it only for subscriptions or one-time purchases.',
		),
		adaptive_pricing: z
			.boolean()
			.nullish()
			.describe(
				"Whether Stripe may show prices converted to the buyer's local currency. When unset, your Stripe account setting applies.",
			),
		seller_line: BillingSellerLineSchema.nullish().describe(
			'Seller details shown in billing emails and next to the purchase button, such as your company name and number',
		),
		lifetime_gift_codes: z
			.boolean()
			.nullish()
			.describe('Whether staff can create gift codes that give the paid tier for life'),
	})
	.register(schemaMetadata, {preserveNullFields: true});
export type InstanceBillingUpdateRequest = z.infer<typeof InstanceBillingUpdateRequest>;

export const StoredBillingConfigSchema = z.object({
	enabled: z.boolean().nullable().default(null),
	stripe_secret_key: z
		.string()
		.trim()
		.nullable()
		.default(null)
		.transform((value) => value || null),
	stripe_webhook_secret: z
		.string()
		.trim()
		.nullable()
		.default(null)
		.transform((value) => value || null),
	automatic_tax: z.boolean().nullable().default(null),
	tax_id_collection: z.boolean().nullable().default(null),
	terms_consent_required: z.boolean().nullable().default(null),
	billing_emails: z.boolean().nullable().default(null),
	default_currency: PremiumCurrency.nullable().default(null),
	prices: BillingPricesSchema(
		z.object({
			monthly: StripePriceIdSchema.nullable().default(null),
			yearly: StripePriceIdSchema.nullable().default(null),
			gift_1_month: StripePriceIdSchema.nullable().default(null),
			gift_6_month: StripePriceIdSchema.nullable().default(null),
			gift_1_year: StripePriceIdSchema.nullable().default(null),
		}),
	)
		.nullable()
		.default(null),
	country_currencies: BillingCountryCurrenciesSchema.nullable().default(null),
	legacy_prices: BillingLegacyPricesSchema.nullable().default(null),
	gift_max_quantity: GiftMaxQuantitySchema.nullable().default(null),
	payment_methods: BillingPaymentMethodsSchema.nullable().default(null),
	checkout_notices: BillingCheckoutNoticesSchema.nullable().default(null),
	adaptive_pricing: z.boolean().nullable().default(null),
	seller_line: BillingSellerLineSchema.nullable().default(null),
	lifetime_gift_codes: z.boolean().nullable().default(null),
});
export type StoredBillingConfig = z.output<typeof StoredBillingConfigSchema>;
