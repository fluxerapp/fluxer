// SPDX-License-Identifier: AGPL-3.0-or-later

import {createTestAccount} from '@app/api/auth/tests/AuthTestUtils';
import {Config} from '@app/api/Config';
import {getBillingRepository} from '@app/api/middleware/ServiceRegistry';
import {STRIPE_API_VERSION} from '@app/api/stripe/StripeApiVersion';
import {type ApiTestHarness, createApiTestHarness} from '@app/api/test/ApiTestHarness';
import {createStripeApiHandlers, type StripeApiHandlers} from '@app/api/test/msw/handlers/StripeApiHandlers';
import {server} from '@app/api/test/msw/server';
import {HTTP_STATUS} from '@app/api/test/TestConstants';
import {createBuilder} from '@app/api/test/TestRequestBuilder';
import type {PremiumStateResponse} from '@fluxer/schema/src/domains/premium/PremiumSchemas';
import Stripe from 'stripe';
import {afterAll, beforeAll, beforeEach, describe, expect, test} from 'vitest';

const MOCK_PRICES = {
	monthly_usd: 'price_state_pricing_monthly_usd',
	yearly_usd: 'price_state_pricing_yearly_usd',
	monthly_brl: 'price_state_pricing_monthly_brl',
	yearly_brl: 'price_state_pricing_yearly_brl',
	gift_1_month_usd: 'price_state_pricing_gift_1_month_usd',
	gift_1_year_usd: 'price_state_pricing_gift_1_year_usd',
	gift_1_month_brl: 'price_state_pricing_gift_1_month_brl',
	gift_1_year_brl: 'price_state_pricing_gift_1_year_brl',
};

const MOCK_PRICE_SEEDS = {
	[MOCK_PRICES.monthly_usd]: {unit_amount: 499, currency: 'usd', interval: 'month' as const},
	[MOCK_PRICES.yearly_usd]: {unit_amount: 4999, currency: 'usd', interval: 'year' as const},
	[MOCK_PRICES.monthly_brl]: {unit_amount: 1890, currency: 'brl', interval: 'month' as const},
	[MOCK_PRICES.yearly_brl]: {unit_amount: 18900, currency: 'brl', interval: 'year' as const},
	[MOCK_PRICES.gift_1_month_usd]: {unit_amount: 499, currency: 'usd', interval: 'month' as const},
	[MOCK_PRICES.gift_1_year_usd]: {unit_amount: 4999, currency: 'usd', interval: 'year' as const},
	[MOCK_PRICES.gift_1_month_brl]: {unit_amount: 1890, currency: 'brl', interval: 'month' as const},
	[MOCK_PRICES.gift_1_year_brl]: {unit_amount: 18900, currency: 'brl', interval: 'year' as const},
};

describe('PremiumStatePricing', () => {
	let harness: ApiTestHarness;
	let stripeHandlers: StripeApiHandlers;
	let originalPrices: typeof Config.stripe.prices | undefined;

	async function mirrorPrices(): Promise<void> {
		const stripe = new Stripe(Config.stripe.secretKey ?? 'sk_test_fluxer', {
			apiVersion: STRIPE_API_VERSION,
			httpClient: Stripe.createFetchHttpClient(),
		});
		for (const priceId of Object.keys(MOCK_PRICE_SEEDS)) {
			const price = await stripe.prices.retrieve(priceId);
			await getBillingRepository().prices.upsertFromStripe(price);
		}
	}

	beforeAll(async () => {
		originalPrices = Config.stripe.prices;
		Config.stripe.prices = MOCK_PRICES;
		harness = await createApiTestHarness();
	});
	afterAll(async () => {
		await harness.shutdown();
		Config.stripe.prices = originalPrices;
	});
	beforeEach(async () => {
		await harness.resetData();
		Config.stripe.prices = MOCK_PRICES;
		stripeHandlers = createStripeApiHandlers({prices: MOCK_PRICE_SEEDS, subscriptionsListEmpty: true});
		server.use(...stripeHandlers.handlers);
		await mirrorPrices();
	});

	test('resolves the localized BRL catalog for a Brazilian request', async () => {
		const account = await createTestAccount(harness);
		const state = await createBuilder<PremiumStateResponse>(harness, account.token)
			.get('/premium/state?country_code=BR')
			.expect(HTTP_STATUS.OK)
			.execute();
		expect(state.pricing.country_code).toBe('BR');
		expect(state.pricing.localized?.currency).toBe('BRL');
		expect(state.pricing.localized?.monthly_amount_minor).toBe(1890);
		expect(state.pricing.localized?.yearly_amount_minor).toBe(18900);
		expect(state.pricing.localized?.monthly).toBe(MOCK_PRICES.monthly_brl);
		expect(state.pricing.localized?.yearly).toBe(MOCK_PRICES.yearly_brl);
	});

	test('resolves the USD catalog when the request declares no country', async () => {
		const account = await createTestAccount(harness);
		const state = await createBuilder<PremiumStateResponse>(harness, account.token)
			.get('/premium/state')
			.expect(HTTP_STATUS.OK)
			.execute();
		expect(state.pricing.country_code).toBeNull();
		expect(state.pricing.localized?.currency).toBe('USD');
		expect(state.pricing.localized?.monthly_amount_minor).toBe(499);
	});
});
