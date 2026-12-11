// SPDX-License-Identifier: AGPL-3.0-or-later

import type {BillingDocumentIssuer} from '@app/api/extension/ExtensionBillingDocuments';
import type {User} from '@app/api/models/User';
import {getProductRegistry} from '@app/api/stripe/ProductRegistry';
import {BillingEmailService} from '@app/api/stripe/services/BillingEmailService';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import type {ICacheService} from '@pkgs/cache/src/ICacheService';
import type {IEmailService} from '@pkgs/email/src/IEmailService';
import type Stripe from 'stripe';
import {expect, test, vi} from 'vitest';

test('asks for a credit note for a refund of a sale no billing email covers', async () => {
	const refund = {
		id: 're_other',
		object: 'refund',
		status: 'succeeded',
		amount: 29900,
		currency: 'usd',
		created: 1_790_000_000,
		charge: 'ch_other',
		metadata: {},
		payment_intent: {id: 'pi_other', object: 'payment_intent', customer: 'cus_other', metadata: {}},
	};
	const stripe = {
		refunds: {retrieve: vi.fn(async () => refund)},
		invoicePayments: {list: () => (async function* () {})()},
		checkout: {sessions: {list: vi.fn(async () => ({data: [{id: 'cs_other', mode: 'payment', metadata: {}}]}))}},
	} as unknown as Stripe;
	const buyer = {id: 42n, locale: 'sv-SE'} as unknown as User;
	const userRepository = {findByStripeCustomerId: vi.fn(async () => buyer)} as unknown as UserRepository;
	const issue = vi.fn(async () => null);
	const documents = {issue} as unknown as BillingDocumentIssuer;
	const service = new BillingEmailService(
		stripe,
		userRepository,
		{} as IEmailService,
		{} as ICacheService,
		getProductRegistry(),
		vi.fn(),
		documents,
	);

	await service.deliver({kind: 'refund', id: 're_other'});

	expect(issue).toHaveBeenCalledWith('re:re_other', {userId: 42n, locale: 'sv-SE'});
});
