// SPDX-License-Identifier: AGPL-3.0-or-later

import {ValidationErrorCodes} from '@fluxer/constants/src/ValidationErrorCodes';
import {
	DONATION_CURRENCIES,
	getDonationAmountConstraints,
} from '@fluxer/schema/src/domains/donation/DonationAmountUtils';
import {z} from 'zod';

const DonorEmail = z.string().trim().toLowerCase().check(z.email()).max(254);

export const DonationRequestLinkRequest = z.object({
	email: DonorEmail.describe('Email address to send the magic link to'),
});

export type DonationRequestLinkRequest = z.infer<typeof DonationRequestLinkRequest>;

export const DonationManageQuery = z.object({
	token: z.string().length(64).describe('Magic link token for donor authentication'),
});

export type DonationManageQuery = z.infer<typeof DonationManageQuery>;

export const DonationCancelRequest = z.object({
	token: z.string().min(1).max(512).describe('Signed cancel link token from a recurring donation receipt'),
});

export type DonationCancelRequest = z.infer<typeof DonationCancelRequest>;

export const DonationCurrency = z.enum(DONATION_CURRENCIES);

export type DonationCurrency = z.infer<typeof DonationCurrency>;

export const DonationCheckoutRequest = z
	.object({
		email: DonorEmail.optional().describe(
			'Donor email address. Required for a recurring donation. A one-time donation ignores it and Stripe Checkout asks for the email.',
		),
		amount_cents: z.number().int().describe('Donation amount in minor units for the selected currency'),
		currency: DonationCurrency.describe('Currency for the donation'),
		interval: z.enum(['month', 'year']).nullable().describe('Billing interval (null for one-time donation)'),
	})
	.superRefine((value, ctx) => {
		if (value.interval !== null && !value.email) {
			ctx.addIssue({
				code: 'custom',
				path: ['email'],
				message: ValidationErrorCodes.EMAIL_IS_REQUIRED,
			});
		}
		const constraints = getDonationAmountConstraints(value.currency);
		if (value.amount_cents < constraints.minimumAmountMinor || value.amount_cents > constraints.maximumAmountMinor) {
			ctx.addIssue({
				code: 'custom',
				path: ['amount_cents'],
				message: 'Donation amount is outside the allowed range for the selected currency',
			});
		}
	});

export type DonationCheckoutRequest = z.infer<typeof DonationCheckoutRequest>;

export const DonationCheckoutResponse = z.object({
	url: z.url().describe('Stripe checkout URL to redirect the user to'),
});

export type DonationCheckoutResponse = z.infer<typeof DonationCheckoutResponse>;
