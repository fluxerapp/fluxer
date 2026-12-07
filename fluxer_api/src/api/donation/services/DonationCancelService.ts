// SPDX-License-Identifier: AGPL-3.0-or-later

import {readDonationCancelToken} from '@app/api/donation/DonationCancelLink';
import {Logger} from '@app/api/Logger';
import {getWorkerService} from '@app/api/middleware/ServiceRegistry';
import {enqueueBillingEmail} from '@app/api/stripe/services/BillingEmailService';
import {isDonationSubscription} from '@app/api/stripe/services/BillingInvoiceDetails';
import {DonationMagicLinkExpiredError} from '@fluxer/errors/src/domains/donation/DonationMagicLinkExpiredError';
import {DonationMagicLinkInvalidError} from '@fluxer/errors/src/domains/donation/DonationMagicLinkInvalidError';
import {StripePaymentNotAvailableError} from '@fluxer/errors/src/domains/payment/StripePaymentNotAvailableError';
import type Stripe from 'stripe';

const ENDED_SUBSCRIPTION_STATUSES: ReadonlySet<string> = new Set(['canceled', 'incomplete_expired']);

export class DonationCancelService {
	constructor(private readonly stripe: Stripe | null) {}

	async cancelWithLink(token: string): Promise<void> {
		if (!this.stripe) {
			throw new StripePaymentNotAvailableError();
		}
		const result = readDonationCancelToken(token);
		if (result.status === 'expired') {
			throw new DonationMagicLinkExpiredError();
		}
		if (result.status === 'invalid') {
			throw new DonationMagicLinkInvalidError();
		}
		const {subscriptionId} = result.payload;
		const subscription = await this.stripe.subscriptions.retrieve(subscriptionId);
		if (!isDonationSubscription(subscription)) {
			throw new DonationMagicLinkInvalidError();
		}
		if (ENDED_SUBSCRIPTION_STATUSES.has(subscription.status) || subscription.cancel_at_period_end) {
			Logger.info(
				{subscriptionId, status: subscription.status},
				'Donation cancel link opened for a donation that already ends',
			);
			return;
		}
		const requestedAt = Math.floor(Date.now() / 1000);
		await this.stripe.subscriptions.update(subscriptionId, {
			cancel_at_period_end: true,
			metadata: {
				fluxer_cancel_source: 'customer_request',
				fluxer_cancel_requested_at: String(requestedAt),
				fluxer_cancel_channel: 'receipt_link',
			},
		});
		Logger.info(
			{donationAudit: true, subscriptionId, requestedAt},
			'Donor cancelled a recurring donation with the receipt link',
		);
		try {
			await enqueueBillingEmail(getWorkerService(), {
				kind: 'subscription_cancel_scheduled',
				id: subscriptionId,
				requestedAt,
			});
		} catch (error) {
			Logger.error({error, subscriptionId}, 'Cancelled a donation but could not queue the confirmation email');
		}
	}
}
