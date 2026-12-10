// SPDX-License-Identifier: AGPL-3.0-or-later

import {z} from 'zod';

const DonorEmail = z.string().trim().toLowerCase().check(z.email()).max(254);

export const DonationRequestLinkRequest = z.object({
	email: DonorEmail,
});

export const DonationManageQuery = z.object({
	token: z.string().length(64),
});

export const DonationCancelRequest = z.object({
	token: z.string().min(1).max(512),
});

export const DonationCurrency = z.enum(['usd', 'eur', 'brl', 'inr', 'pln', 'try', 'sek', 'dkk', 'nok']);

export const DonationCheckoutRequest = z.object({
	email: DonorEmail.optional(),
	amount_cents: z.number().int(),
	currency: DonationCurrency,
	interval: z.enum(['month', 'year']).nullable(),
});

export const DonationCheckoutResponse = z.object({
	url: z.url(),
});
