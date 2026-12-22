// SPDX-License-Identifier: AGPL-3.0-or-later

import {createTestAccount, type TestAccount} from '@app/api/auth/tests/AuthTestUtils';
import {createUserID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {getGatewayService} from '@app/api/middleware/ServiceRegistry';
import {
	getCacheService,
	getPremiumStateReconciliationQueueService,
	getUserRepository,
} from '@app/api/middleware/ServiceSingletons';
import {createGiftCodeRow} from '@app/api/models/GiftCode';
import {getProductRegistry, ProductType} from '@app/api/stripe/ProductRegistry';
import {type BillingCancelSource, enqueueBillingEmail} from '@app/api/stripe/services/BillingEmailService';
import {StripeGiftReversalHandler} from '@app/api/stripe/services/StripeGiftReversalHandler';
import {StripeSubscriptionService} from '@app/api/stripe/services/StripeSubscriptionService';
import {
	BILLING_EMAIL_PRICES,
	billingEmailTestContext,
	DAY_SECONDS,
	type InvoiceOptions,
	invoiceLine,
	objectEvent,
	plutoniumSubscription,
	type SubscriptionPatch,
	stripeInvoice,
	stripeRefund,
	unixNow,
} from '@app/api/stripe/tests/BillingEmailTestUtils';
import {sendStripeWebhook} from '@app/api/stripe/tests/StripeWebhookTestUtils';
import type {ApiTestHarness} from '@app/api/test/ApiTestHarness';
import type {StripeApiHandlers, StripeWebhookEventData} from '@app/api/test/msw/handlers/StripeApiHandlers';
import {createTestWorkerHelpers} from '@app/api/test/SyncTaskWorkerService';
import {createBuilder} from '@app/api/test/TestRequestBuilder';
import {PaymentRepository} from '@app/api/user/repositories/PaymentRepository';
import reconcileUserPayments from '@app/api/worker/tasks/ReconcileUserPayments';
import sendBillingEmail from '@app/api/worker/tasks/SendBillingEmail';
import {getWorkerDependencies} from '@app/api/worker/WorkerContext';
import type {IEmailService} from '@pkgs/email/src/IEmailService';
import type Stripe from 'stripe';
import {beforeEach, describe, expect, test, vi} from 'vitest';

const DAY_MS = 24 * 60 * 60 * 1000;

describe('Stripe Webhook - billing emails', () => {
	const context = billingEmailTestContext();
	const {createBuyer, createSubscriber, emailsOfType} = context;
	let harness: ApiTestHarness;
	let stripe: StripeApiHandlers;
	beforeEach(() => {
		harness = context.harness;
		stripe = context.stripe;
	});

	const {webhook} = context;

	async function retrieveSubscription(id: string) {
		return getWorkerDependencies().stripe!.subscriptions.retrieve(id);
	}

	function subscriptionUpdated(
		subscription: Stripe.Subscription,
		previousAttributes: Record<string, unknown>,
		created?: number,
	): StripeWebhookEventData {
		return {
			type: 'customer.subscription.updated',
			created,
			data: {object: {...subscription}, previous_attributes: previousAttributes},
		};
	}

	function renewal(customerId: string, options: Partial<InvoiceOptions> = {}): InvoiceOptions {
		return {id: `in_${customerId}`, customerId, subscriptionId: `sub_${customerId}`, ...options};
	}

	async function invoiceWebhook(type: string, options: InvoiceOptions) {
		const invoice = stripeInvoice(options);
		stripe.put.invoice(invoice);
		await sendStripeWebhook(harness, objectEvent(type, invoice));
		return invoice;
	}

	async function refundWebhook(type: string, refund: ReturnType<typeof stripeRefund>) {
		stripe.put.refund(refund);
		await sendStripeWebhook(harness, objectEvent(type, refund));
	}

	describe('Plutonium receipts', () => {
		test('sends one receipt for a paid invoice across retries and the sibling event', async () => {
			const account = await createSubscriber('cus_paid');
			await invoiceWebhook('invoice.paid', renewal('cus_paid'));
			await invoiceWebhook('invoice.paid', renewal('cus_paid'));
			await invoiceWebhook('invoice.payment_succeeded', renewal('cus_paid'));
			const receipts = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipts).toHaveLength(1);
			expect(receipts[0]!.metadata).toMatchObject({
				plan: 'monthly',
				total_minor: '499',
				renewal: '',
			});
		});

		test('adds the purchase terms and withdrawal deadline to the first receipt of an EU consumer', async () => {
			const account = await createBuyer('cus_first');
			const acceptedAt = new Date(Date.now() - 60_000).toISOString();
			await invoiceWebhook('invoice.paid', {
				id: 'in_first',
				customerId: 'cus_first',
				billingReason: 'subscription_create',
				subscriptionMetadata: {
					eu_withdrawal_waiver_required: 'true',
					eu_withdrawal_waiver_accepted: 'true',
					eu_withdrawal_waiver_accepted_at: acceptedAt,
				},
			});
			const [receipt] = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipt!.metadata).toMatchObject({renewal: 'month', consent_at: acceptedAt});
			const withdrawalEndsOn = new Date(`${receipt!.metadata.withdrawal_ends_on!}T23:59:59Z`).getTime();
			expect(withdrawalEndsOn - Date.now()).toBeGreaterThan(13 * DAY_MS);
		});

		test('gives a Brazilian Pix subscriber the 7-day withdrawal deadline and no EU consent paragraph', async () => {
			const account = await createBuyer('cus_brl');
			await invoiceWebhook('invoice.paid', {
				id: 'in_brl',
				customerId: 'cus_brl',
				billingReason: 'subscription_create',
				subscriptionMetadata: {
					eu_withdrawal_waiver_required: 'false',
					withdrawal_country: 'BR',
					payment_method: 'pix',
				},
			});
			const [receipt] = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipt!.metadata).toMatchObject({renewal: 'month', consent_at: ''});
			const withdrawalEndsOn = new Date(`${receipt!.metadata.withdrawal_ends_on!}T23:59:59Z`).getTime();
			expect(withdrawalEndsOn - Date.now()).toBeGreaterThan(6 * DAY_MS);
			expect(withdrawalEndsOn - Date.now()).toBeLessThan(9 * DAY_MS);
		});

		test('names the new plan on an immediate switch from monthly to yearly', async () => {
			const account = await createBuyer('cus_switch');
			await invoiceWebhook('invoice.paid', {
				id: 'in_switch',
				customerId: 'cus_switch',
				billingReason: 'subscription_update',
				total: 4500,
				lines: [
					invoiceLine(BILLING_EMAIL_PRICES.monthly_usd, {amount: -350, days: 18, proration: true}),
					invoiceLine(BILLING_EMAIL_PRICES.yearly_usd, {amount: 4850, days: 365}),
				],
			});
			const [receipt] = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipt!.metadata.plan).toBe('yearly');
			const periodDays =
				(Date.parse(receipt!.metadata.period_end!) - Date.parse(receipt!.metadata.period_start!)) / DAY_MS;
			expect(periodDays).toBe(365);
		});

		test('shows the invoice total and the amount paid when credit covers part of it', async () => {
			const account = await createSubscriber('cus_credit');
			await invoiceWebhook(
				'invoice.paid',
				renewal('cus_credit', {total: 999, amountPaid: 499, tax: {amount: 200, behavior: 'inclusive'}}),
			);
			const [receipt] = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipt!.metadata).toMatchObject({
				total_minor: '999',
				paid_minor: '499',
				tax_minor: '200',
				tax_behavior: 'inclusive',
			});
		});

		test('sends a receipt when account credit pays the whole invoice', async () => {
			const account = await createSubscriber('cus_all_credit');
			await invoiceWebhook('invoice.paid', renewal('cus_all_credit', {amountPaid: 0}));
			expect(await emailsOfType(account.email, 'plutonium_payment_receipt')).toHaveLength(1);
		});

		test('marks a reverse-charged invoice', async () => {
			const account = await createSubscriber('cus_b2b');
			await invoiceWebhook('invoice.paid', renewal('cus_b2b', {reverseCharge: true}));
			const [receipt] = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipt!.metadata).toMatchObject({reverse_charge: 'true', tax_minor: ''});
		});

		test('sends a gift receipt without a service period', async () => {
			const account = await createBuyer('cus_gift');
			await invoiceWebhook('invoice.paid', {
				id: 'in_gift',
				customerId: 'cus_gift',
				billingReason: 'manual',
				subscriptionId: null,
				lines: [invoiceLine(BILLING_EMAIL_PRICES.gift_1_year_usd, {amount: 4999})],
			});
			const [receipt] = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipt!.metadata).toMatchObject({plan: 'gift_1_year', period_start: ''});
		});

		test('sends no gift receipt for a checkout that a promotion code made free', async () => {
			const account = await createBuyer('cus_free_gift');
			stripe.put.checkoutSession({
				id: 'cs_free_gift',
				mode: 'payment',
				subscription: null,
				invoice: null,
				payment_intent: null,
				payment_status: 'paid',
				amount_total: 0,
				metadata: {price_id: BILLING_EMAIL_PRICES.gift_1_year_usd, user_id: account.userId},
			});
			await sendBillingEmail({kind: 'gift_paid', id: 'cs_free_gift'}, createTestWorkerHelpers());
			expect(await emailsOfType(account.email, 'plutonium_payment_receipt')).toHaveLength(0);
		});

		test('sends the gift receipt when reconciliation completes a gift whose webhook never came', async () => {
			const account = await createBuyer('cus_stuck_gift');
			stripe.put.checkoutSession({
				id: 'cs_stuck_gift',
				mode: 'payment',
				subscription: null,
				invoice: null,
				payment_intent: 'pi_stuck_gift',
				payment_status: 'paid',
				amount_total: 4999,
				metadata: {price_id: BILLING_EMAIL_PRICES.gift_1_year_usd, user_id: account.userId},
			});
			const paymentRepository = new PaymentRepository();
			await paymentRepository.createPayment({
				checkout_session_id: 'cs_stuck_gift',
				user_id: createUserID(BigInt(account.userId)),
				price_id: BILLING_EMAIL_PRICES.gift_1_year_usd,
				product_type: ProductType.GIFT_1_YEAR,
				status: 'pending',
				is_gift: true,
				created_at: new Date(Date.now() - 11 * 60 * 1000),
			});
			const dependencies = getWorkerDependencies();
			Object.assign(dependencies, {paymentRepository});
			try {
				await reconcileUserPayments({userId: account.userId}, createTestWorkerHelpers());
			} finally {
				Reflect.deleteProperty(dependencies, 'paymentRepository');
			}
			expect((await paymentRepository.getPaymentByCheckoutSession('cs_stuck_gift'))?.status).toBe('completed');
			const [receipt] = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipt!.metadata).toMatchObject({plan: 'gift_1_year'});
		});

		test('reuses the gift code already created for a checkout session when reconciliation completes it', async () => {
			const account = await createBuyer('cus_partial_gift');
			const userId = createUserID(BigInt(account.userId));
			stripe.put.checkoutSession({
				id: 'cs_partial_gift',
				mode: 'payment',
				subscription: null,
				invoice: null,
				payment_intent: null,
				payment_status: 'paid',
				amount_total: 0,
				metadata: {price_id: BILLING_EMAIL_PRICES.gift_1_month_usd, user_id: account.userId, is_gift: 'true'},
			});
			const paymentRepository = new PaymentRepository();
			await paymentRepository.createPayment({
				checkout_session_id: 'cs_partial_gift',
				user_id: userId,
				price_id: BILLING_EMAIL_PRICES.gift_1_month_usd,
				product_type: ProductType.GIFT_1_MONTH,
				status: 'pending',
				is_gift: true,
				created_at: new Date(Date.now() - 11 * 60 * 1000),
			});
			await getUserRepository().createGiftCode(
				createGiftCodeRow({
					code: 'partialgiftcode0000000000000000000',
					durationType: 'months',
					durationQuantity: 1,
					createdAt: new Date(),
					createdByUserId: userId,
					checkoutSessionId: 'cs_partial_gift',
				}),
			);
			const dependencies = getWorkerDependencies();
			Object.assign(dependencies, {paymentRepository});
			try {
				await reconcileUserPayments({userId: account.userId}, createTestWorkerHelpers());
			} finally {
				Reflect.deleteProperty(dependencies, 'paymentRepository');
			}
			const payment = await paymentRepository.getPaymentByCheckoutSession('cs_partial_gift');
			expect(payment?.status).toBe('completed');
			expect(payment?.giftCode).toBe('partialgiftcode0000000000000000000');
			const gifts = await getUserRepository().findGiftCodesByCreator(userId);
			expect(gifts.map((gift) => gift.code)).toEqual(['partialgiftcode0000000000000000000']);
		});

		test('sends the receipt in the buyer locale', async () => {
			const account = await createSubscriber('cus_swedish', {locale: 'sv-SE'});
			await invoiceWebhook('invoice.paid', renewal('cus_swedish'));
			const receipts = await emailsOfType(account.email, 'plutonium_payment_receipt');
			expect(receipts.map((receipt) => receipt.metadata.locale)).toEqual(['sv-SE']);
		});

		test('sends nothing to a hard-bounced address', async () => {
			const account = await createSubscriber('cus_bounced', {email_bounced: true});
			await invoiceWebhook('invoice.paid', renewal('cus_bounced'));
			expect(await emailsOfType(account.email, 'plutonium_payment_receipt')).toHaveLength(0);
		});

		test('sends nothing for a $0 invoice or an invoice without a Plutonium price', async () => {
			const account = await createSubscriber('cus_zero');
			await invoiceWebhook('invoice.paid', renewal('cus_zero', {total: 0}));
			await invoiceWebhook('invoice.paid', {
				id: 'in_other',
				customerId: 'cus_zero',
				billingReason: 'manual',
				subscriptionId: null,
				lines: [invoiceLine('price_unknown')],
			});
			expect(await emailsOfType(account.email, 'plutonium_payment_receipt')).toHaveLength(0);
		});
	});

	describe('payment problems', () => {
		function openRenewal(customerId: string, attemptCount: number, options: Partial<InvoiceOptions> = {}) {
			return renewal(customerId, {status: 'open', attemptCount, ...options});
		}

		async function deliverPaymentProblem(invoice: InvoiceOptions, reminder?: 1 | 2) {
			stripe.put.invoice(stripeInvoice(invoice));
			const addJob = vi.fn(async () => 1n);
			await sendBillingEmail(
				{
					kind: 'invoice_payment_problem',
					id: invoice.id,
					paymentAttempt: invoice.attemptCount ?? 1,
					actionRequired: true,
					...(reminder ? {reminder} : {}),
				},
				createTestWorkerHelpers({addJob}),
			);
			return addJob;
		}

		async function failureReasons(email: string) {
			return (await emailsOfType(email, 'plutonium_payment_failed')).map((notice) => notice.metadata.reason);
		}

		test('tells the customer when the first attempt is declined', async () => {
			const account = await createSubscriber('cus_failing');
			await invoiceWebhook('invoice.payment_failed', openRenewal('cus_failing', 1));
			await invoiceWebhook('invoice.payment_failed', openRenewal('cus_failing', 1));
			expect(await failureReasons(account.email)).toEqual(['declined']);
		});

		test('says nothing about a declined retry after telling the customer about the first decline', async () => {
			const account = await createSubscriber('cus_retrying');
			await invoiceWebhook('invoice.payment_failed', openRenewal('cus_retrying', 1));
			await invoiceWebhook('invoice.payment_failed', openRenewal('cus_retrying', 2));
			expect(await failureReasons(account.email)).toEqual(['declined']);
		});

		test('tells the customer about a declined retry after a confirmation they did not finish', async () => {
			const account = await createSubscriber('cus_sca_then_declined');
			await invoiceWebhook('invoice.payment_action_required', openRenewal('cus_sca_then_declined', 1));
			await invoiceWebhook('invoice.payment_failed', openRenewal('cus_sca_then_declined', 2));
			expect(await failureReasons(account.email)).toEqual(['action_required', 'declined']);
		});

		test('leaves the last declined retry to the ended email when the subscription has ended', async () => {
			const account = await createSubscriber('cus_last_retry_ended');
			stripe.put.subscription(
				'sub_cus_last_retry_ended',
				plutoniumSubscription('cus_last_retry_ended', {status: 'canceled'}),
			);
			await invoiceWebhook(
				'invoice.payment_failed',
				openRenewal('cus_last_retry_ended', 4, {nextPaymentAttempt: null}),
			);
			expect(await failureReasons(account.email)).toEqual([]);
		});

		test('tells the customer when the last retry is declined', async () => {
			const account = await createSubscriber('cus_last_retry');
			await invoiceWebhook('invoice.payment_failed', openRenewal('cus_last_retry', 4, {nextPaymentAttempt: null}));
			expect(await failureReasons(account.email)).toEqual(['declined']);
		});

		test('asks the customer to confirm the payment when the bank wants it', async () => {
			const account = await createSubscriber('cus_sca');
			await invoiceWebhook('invoice.payment_action_required', openRenewal('cus_sca', 1));
			expect(await failureReasons(account.email)).toEqual(['action_required']);
		});

		test('asks the customer to confirm the payment for a plan change', async () => {
			const account = await createSubscriber('cus_sca_switch');
			await invoiceWebhook(
				'invoice.payment_action_required',
				openRenewal('cus_sca_switch', 1, {billingReason: 'subscription_update'}),
			);
			expect(await failureReasons(account.email)).toEqual(['action_required']);
		});

		test('marks a plan change payment as a plan change', async () => {
			const account = await createSubscriber('cus_sca_plan_change');
			await invoiceWebhook(
				'invoice.payment_action_required',
				openRenewal('cus_sca_plan_change', 1, {billingReason: 'subscription_update'}),
			);
			const [notice] = await emailsOfType(account.email, 'plutonium_payment_failed');
			expect(notice!.metadata.plan_change).toBe('true');
		});

		test('queues the reminders on a retry when queueing them failed after the email was sent', async () => {
			await createSubscriber('cus_reminder_retry');
			const invoice = openRenewal('cus_reminder_retry', 1);
			stripe.put.invoice(stripeInvoice(invoice));
			const failing = vi.fn(async () => 1n).mockRejectedValueOnce(new Error('queue unavailable'));
			const job = {kind: 'invoice_payment_problem', id: invoice.id, paymentAttempt: 1, actionRequired: true};
			await sendBillingEmail(job, createTestWorkerHelpers({addJob: failing}));
			const addJob = await deliverPaymentProblem(invoice);
			expect(addJob).toHaveBeenCalledTimes(2);
		});

		test('queues two reminders after asking the customer to confirm a payment', async () => {
			await createSubscriber('cus_reminders');
			const addJob = await deliverPaymentProblem(openRenewal('cus_reminders', 1));
			const delays = addJob.mock.calls.map((call) => {
				const [, payload, options] = call as unknown as [string, {reminder: number}, {runAt: Date}];
				return [payload.reminder, Math.round((options.runAt.getTime() - Date.now()) / DAY_MS)];
			});
			expect(delays).toEqual([
				[1, 3],
				[2, 6],
			]);
		});

		test('queues no reminders for a second confirmation request on the same invoice', async () => {
			const account = await createSubscriber('cus_second_sca');
			await deliverPaymentProblem(openRenewal('cus_second_sca', 1));
			const addJob = await deliverPaymentProblem(openRenewal('cus_second_sca', 2));
			expect(addJob).not.toHaveBeenCalled();
			expect(await failureReasons(account.email)).toEqual(['action_required']);
		});

		test('sends no reminder once the payment is confirmed', async () => {
			const account = await createSubscriber('cus_confirmed');
			await deliverPaymentProblem({...openRenewal('cus_confirmed', 1), status: 'paid'}, 1);
			expect(await failureReasons(account.email)).toEqual([]);
		});

		test('sends a reminder while the payment still needs confirming', async () => {
			const account = await createSubscriber('cus_still_sca');
			await deliverPaymentProblem(openRenewal('cus_still_sca', 1, {intentStatus: 'requires_action'}), 1);
			const [notice] = await emailsOfType(account.email, 'plutonium_payment_failed');
			expect(notice!.metadata).toMatchObject({reason: 'action_required', reminder: 'true'});
		});

		test('sends nothing when the invoice is paid by the time the notice goes out', async () => {
			const account = await createSubscriber('cus_paid_later');
			const failed = stripeInvoice(openRenewal('cus_paid_later', 1));
			stripe.put.invoice(stripeInvoice({...openRenewal('cus_paid_later', 1), status: 'paid'}));
			await sendStripeWebhook(harness, objectEvent('invoice.payment_failed', failed));
			expect(await emailsOfType(account.email, 'plutonium_payment_failed')).toHaveLength(0);
		});

		test('gives the access date of a gift extension that outlasts the subscription', async () => {
			const giftEndsAt = new Date(Date.now() + 40 * DAY_MS);
			const account = await createSubscriber('cus_gift_ext', {premium_gift_extension_ends_at: giftEndsAt});
			await invoiceWebhook('invoice.payment_failed', openRenewal('cus_gift_ext', 1));
			const [notice] = await emailsOfType(account.email, 'plutonium_payment_failed');
			expect(Date.parse(notice!.metadata.access_ends_at!)).toBeGreaterThanOrEqual(giftEndsAt.getTime());
		});
	});

	describe('cancellations', () => {
		async function subscriberWithPlan(customerId: string, patch: SubscriptionPatch = {}) {
			const account = await createSubscriber(customerId, {timezone: 'Europe/Stockholm'});
			stripe.put.subscription(`sub_${customerId}`, plutoniumSubscription(customerId, patch));
			return account;
		}

		async function cancelInApp(account: TestAccount) {
			await createBuilder(harness, account.token).post('/premium/cancel-subscription').expect(204).execute();
		}

		async function resumeInApp(account: TestAccount) {
			await createBuilder(harness, account.token).post('/premium/reactivate-subscription').expect(204).execute();
		}

		async function cancelFor(account: TestAccount, source: BillingCancelSource) {
			const service = new StripeSubscriptionService(
				getWorkerDependencies().stripe,
				getUserRepository(),
				getProductRegistry(),
				getCacheService(),
				getGatewayService(),
			);
			await service.cancelSubscriptionAtPeriodEnd(createUserID(BigInt(account.userId)), source);
		}

		async function confirmations(email: string) {
			return emailsOfType(email, 'plutonium_cancellation_confirmation');
		}

		test('confirms an in-app cancellation with the time it was received and the end date', async () => {
			const periodEnd = unixNow() + 20 * DAY_SECONDS;
			const account = await subscriberWithPlan('cus_cancel', {current_period_end: periodEnd});
			await cancelInApp(account);
			const [confirmation] = await confirmations(account.email);
			expect(Math.abs(Date.parse(confirmation!.metadata.received_at!) - Date.now())).toBeLessThan(60_000);
			expect(confirmation!.metadata).toMatchObject({
				time_zone: 'Europe/Stockholm',
				ends_at: new Date(periodEnd * 1000).toISOString(),
				reference: 'sub_cus_cancel',
			});
		});

		test('sends no second confirmation for the webhook that follows an in-app cancellation', async () => {
			const account = await subscriberWithPlan('cus_cancel_echo');
			await cancelInApp(account);
			await webhook(
				subscriptionUpdated(
					await retrieveSubscription('sub_cus_cancel_echo'),
					{cancel_at_period_end: false},
					unixNow() + 60,
				),
			);
			expect(await confirmations(account.email)).toHaveLength(1);
		});

		test('confirms a cancellation made in the customer portal at the time Stripe received it', async () => {
			const account = await subscriberWithPlan('cus_portal', {cancel_at_period_end: true});
			const created = unixNow() - 120;
			await webhook(
				subscriptionUpdated(await retrieveSubscription('sub_cus_portal'), {cancel_at_period_end: false}, created),
			);
			const [confirmation] = await confirmations(account.email);
			expect(confirmation!.metadata.received_at).toBe(new Date(created * 1000).toISOString());
		});

		test('confirms a cancellation of a plan with a pending change using the end of its last phase', async () => {
			const periodEnd = unixNow() + 12 * DAY_SECONDS;
			const account = await subscriberWithPlan('cus_scheduled', {current_period_end: periodEnd});
			await getWorkerDependencies().stripe!.subscriptionSchedules.create({from_subscription: 'sub_cus_scheduled'});
			await cancelInApp(account);
			const [confirmation] = await confirmations(account.email);
			expect(confirmation!.metadata.ends_at).toBe(new Date(periodEnd * 1000).toISOString());
		});

		test('sends nothing when a gift past the trial limit ends the plan', async () => {
			const account = await subscriberWithPlan('cus_gift_limit');
			await cancelFor(account, 'gift_past_trial_limit');
			expect(await confirmations(account.email)).toHaveLength(0);
		});

		test('sends nothing when a payment dispute ends the plan', async () => {
			const account = await subscriberWithPlan('cus_disputed');
			await cancelFor(account, 'payment_dispute');
			expect(await confirmations(account.email)).toHaveLength(0);
		});

		test('confirms again after the customer resumes and cancels a second time', async () => {
			const account = await subscriberWithPlan('cus_twice');
			await cancelInApp(account);
			await resumeInApp(account);
			const later = Date.now() + 5_000;
			const clock = vi.spyOn(Date, 'now').mockReturnValue(later);
			try {
				await cancelInApp(account);
			} finally {
				clock.mockRestore();
			}
			expect(await confirmations(account.email)).toHaveLength(2);
		});

		test('confirms a portal cancellation after an in-app cancellation was resumed in the portal', async () => {
			const account = await subscriberWithPlan('cus_portal_after_app');
			await cancelInApp(account);
			stripe.put.subscription('sub_cus_portal_after_app', {cancel_at_period_end: false});
			await webhook(
				subscriptionUpdated(await retrieveSubscription('sub_cus_portal_after_app'), {cancel_at_period_end: true}),
			);
			stripe.put.subscription('sub_cus_portal_after_app', {cancel_at_period_end: true});
			await webhook(
				subscriptionUpdated(
					await retrieveSubscription('sub_cus_portal_after_app'),
					{cancel_at_period_end: false},
					unixNow() + 120,
				),
			);
			expect(await confirmations(account.email)).toHaveLength(2);
		});

		test('clears the cancellation source when the customer resumes in the portal', async () => {
			const account = await subscriberWithPlan('cus_portal_resume');
			await cancelInApp(account);
			stripe.put.subscription('sub_cus_portal_resume', {cancel_at_period_end: false});
			await webhook(
				subscriptionUpdated(await retrieveSubscription('sub_cus_portal_resume'), {cancel_at_period_end: true}),
			);
			expect((await retrieveSubscription('sub_cus_portal_resume')).metadata.fluxer_cancel_source).toBeFalsy();
		});

		test('confirms a portal cancellation long after an earlier in-app cancellation', async () => {
			const account = await subscriberWithPlan('cus_portal_stale');
			await cancelInApp(account);
			stripe.put.subscription('sub_cus_portal_stale', {cancel_at_period_end: true});
			await webhook(
				subscriptionUpdated(
					await retrieveSubscription('sub_cus_portal_stale'),
					{cancel_at_period_end: false},
					unixNow() + 3600,
				),
			);
			expect(await confirmations(account.email)).toHaveLength(2);
		});

		test('mentions an unpaid invoice that canceling does not remove', async () => {
			const account = await subscriberWithPlan('cus_cancel_unpaid', {latest_invoice: 'in_cus_cancel_unpaid'});
			stripe.put.invoice(stripeInvoice(renewal('cus_cancel_unpaid', {status: 'open', total: 4999})));
			await cancelInApp(account);
			const [confirmation] = await confirmations(account.email);
			expect(confirmation!.metadata.unpaid_minor).toBe('4999');
		});

		test('sends nothing for an update that does not change the cancellation', async () => {
			const account = await subscriberWithPlan('cus_unrelated', {cancel_at_period_end: true});
			await webhook(subscriptionUpdated(await retrieveSubscription('sub_cus_unrelated'), {metadata: {}}));
			expect(await confirmations(account.email)).toHaveLength(0);
		});
	});

	describe('plans that end unpaid', () => {
		async function endedSubscriber(customerId: string, reason: string, invoiceStatus: string) {
			const account = await createSubscriber(customerId);
			stripe.put.invoice(stripeInvoice(renewal(customerId, {status: invoiceStatus})));
			stripe.put.subscription(
				`sub_${customerId}`,
				plutoniumSubscription(customerId, {
					status: 'canceled',
					latest_invoice: `in_${customerId}`,
					cancellation_details: {reason},
				}),
			);
			await webhook(
				objectEvent('customer.subscription.deleted', {...(await retrieveSubscription(`sub_${customerId}`))}),
			);
			return emailsOfType(account.email, 'plutonium_ended_unpaid');
		}

		test('tells the customer they owe nothing when the invoice was voided', async () => {
			const [email] = await endedSubscriber('cus_ended_void', 'payment_failed', 'void');
			expect(email!.metadata.invoice_status).toBe('void');
		});

		test('tells the customer when the invoice was marked uncollectible', async () => {
			const [email] = await endedSubscriber('cus_ended_uncollectible', 'payment_failed', 'uncollectible');
			expect(email!.metadata.invoice_status).toBe('uncollectible');
		});

		test('tells the customer the invoice is still open', async () => {
			const [email] = await endedSubscriber('cus_ended_open', 'payment_failed', 'open');
			expect(email!.metadata).toMatchObject({invoice_status: 'open', amount_minor: '499'});
		});

		test('sends nothing when the customer asked to cancel', async () => {
			expect(await endedSubscriber('cus_ended_asked', 'cancellation_requested', 'paid')).toHaveLength(0);
		});
	});

	describe('refunds', () => {
		async function refundedPlutoniumBuyer() {
			const account = await createBuyer('cus_refund', {locale: 'de'});
			stripe.put.invoice(stripeInvoice({id: 'in_refunded', customerId: 'cus_refund', total: 4999}));
			return account;
		}

		test('sends one refund receipt per refund across refund and charge events', async () => {
			const account = await refundedPlutoniumBuyer();
			const refund = stripeRefund({id: 're_full', paymentIntentId: 'pi_in_refunded', amount: 4999});
			await refundWebhook('refund.created', refund);
			await refundWebhook('refund.updated', refund);
			await sendStripeWebhook(
				harness,
				objectEvent('charge.refunded', {
					id: 'ch_pi_in_refunded',
					object: 'charge',
					amount: 4999,
					amount_refunded: 4999,
					currency: 'usd',
					customer: 'cus_refund',
					payment_intent: 'pi_in_refunded',
					refunded: true,
					refunds: {object: 'list', data: [refund], has_more: false},
				}),
			);
			const receipts = await emailsOfType(account.email, 'plutonium_refund_receipt');
			expect(receipts).toHaveLength(1);
			expect(receipts[0]!.metadata).toMatchObject({
				invoice_number: 'NUM-in_refunded',
				amount_minor: '4999',
				paid_minor: '4999',
				locale: 'de',
			});
		});

		function selfServeRefund(id: string) {
			return stripeRefund({
				id,
				paymentIntentId: 'pi_in_refunded',
				amount: 4999,
				metadata: {refund_kind: 'self_serve', subscription_id: 'sub_cus_refund'},
			});
		}

		async function deliverRefund(refund: ReturnType<typeof stripeRefund>, retry?: number) {
			stripe.put.refund(refund);
			const addJob = vi.fn(async () => 1n);
			await sendBillingEmail(
				{kind: 'refund', id: refund.id, ...(retry === undefined ? {} : {retry})},
				createTestWorkerHelpers({addJob}),
			);
			return addJob;
		}

		test('waits for the subscription to be canceled before confirming that a refund ended it', async () => {
			const account = await refundedPlutoniumBuyer();
			stripe.put.subscription('sub_cus_refund', plutoniumSubscription('cus_refund'));
			const addJob = await deliverRefund(selfServeRefund('re_cancel_pending'));
			expect(addJob).toHaveBeenCalledWith('sendBillingEmail', expect.objectContaining({retry: 1}), expect.anything());
			expect(await emailsOfType(account.email, 'plutonium_refund_receipt')).toHaveLength(0);
		});

		test('sends the refund receipt without the ended subscription once waiting runs out', async () => {
			const account = await refundedPlutoniumBuyer();
			stripe.put.subscription('sub_cus_refund', plutoniumSubscription('cus_refund'));
			await deliverRefund(selfServeRefund('re_cancel_failed'), 4);
			const [receipt] = await emailsOfType(account.email, 'plutonium_refund_receipt');
			expect(receipt!.metadata.subscription_reference).toBe('');
		});

		test('confirms that a self-serve refund also ended the subscription', async () => {
			const account = await refundedPlutoniumBuyer();
			stripe.put.subscription('sub_cus_refund', plutoniumSubscription('cus_refund', {status: 'canceled'}));
			await refundWebhook(
				'refund.created',
				stripeRefund({
					id: 're_self_serve',
					paymentIntentId: 'pi_in_refunded',
					amount: 4999,
					metadata: {refund_kind: 'self_serve', subscription_id: 'sub_cus_refund'},
				}),
			);
			const [receipt] = await emailsOfType(account.email, 'plutonium_refund_receipt');
			expect(receipt!.metadata.subscription_reference).toBe('sub_cus_refund');
		});

		test('retries a pending refund until it succeeds and sends one receipt', async () => {
			const account = await refundedPlutoniumBuyer();
			stripe.put.refund(stripeRefund({id: 're_slow', paymentIntentId: 'pi_in_refunded', status: 'pending'}));
			const retries: Array<Record<string, unknown>> = [];
			const addJob = vi.fn(async (_task: string, payload: Record<string, unknown>) => {
				retries.push(payload);
				return 1n;
			});
			await sendBillingEmail({kind: 'refund', id: 're_slow'}, createTestWorkerHelpers({addJob}));
			expect(retries).toEqual([{kind: 'refund', id: 're_slow', retry: 1}]);
			expect(await emailsOfType(account.email, 'plutonium_refund_receipt')).toHaveLength(0);
			stripe.put.refund(stripeRefund({id: 're_slow', paymentIntentId: 'pi_in_refunded'}));
			await sendBillingEmail(retries[0]!, createTestWorkerHelpers({addJob}));
			expect(retries).toHaveLength(1);
			expect(await emailsOfType(account.email, 'plutonium_refund_receipt')).toHaveLength(1);
		});

		test('does not email old refunds listed on a newly refunded charge', async () => {
			const account = await refundedPlutoniumBuyer();
			const old = stripeRefund({id: 're_old', paymentIntentId: 'pi_in_refunded', amount: 100, createdDaysAgo: 30});
			const fresh = stripeRefund({id: 're_new', paymentIntentId: 'pi_in_refunded', amount: 200});
			stripe.put.refund(old);
			stripe.put.refund(fresh);
			await sendStripeWebhook(
				harness,
				objectEvent('charge.refunded', {
					id: 'ch_pi_in_refunded',
					object: 'charge',
					amount: 4999,
					amount_refunded: 300,
					currency: 'usd',
					customer: 'cus_refund',
					payment_intent: 'pi_in_refunded',
					refunded: false,
					refunds: {object: 'list', data: [old, fresh], has_more: false},
				}),
			);
			const receipts = await emailsOfType(account.email, 'plutonium_refund_receipt');
			expect(receipts.map((receipt) => receipt.metadata.amount_minor)).toEqual(['200']);
		});
	});

	describe('gifts', () => {
		const MONTHLY: SubscriptionPatch = {
			price_id: BILLING_EMAIL_PRICES.monthly_usd,
			unit_amount: 499,
			interval: 'month',
		};
		const YEARLY: SubscriptionPatch = {price_id: BILLING_EMAIL_PRICES.yearly_usd, unit_amount: 4999, interval: 'year'};

		async function giftTrialSubscriber(
			customerId: string,
			trialDays: number,
			giftDays: number,
			plan: SubscriptionPatch = MONTHLY,
		) {
			const account = await createSubscriber(customerId);
			const gifter = await createTestAccount(harness);
			const code = `gift${customerId.replaceAll('_', '')}`;
			await getUserRepository().createGiftCode({
				code,
				duration_months: null,
				duration_type: 'months',
				duration_quantity: 1,
				created_at: new Date(),
				created_by_user_id: createUserID(BigInt(gifter.userId)),
				redeemed_at: new Date(),
				redeemed_by_user_id: createUserID(BigInt(account.userId)),
				stripe_payment_intent_id: `pi_${code}`,
				visionary_sequence_number: null,
				checkout_session_id: null,
				version: 1,
			});
			const trialEnd = unixNow() + Math.round(trialDays * DAY_SECONDS);
			stripe.put.subscription(
				`sub_${customerId}`,
				plutoniumSubscription(customerId, {
					...plan,
					trial_end: trialEnd,
					current_period_end: trialEnd,
					metadata: {[`gtrial_${code}`]: String(giftDays * DAY_SECONDS)},
				}),
			);
			return {account, code};
		}

		async function reverseGift(code: string) {
			const handler = new StripeGiftReversalHandler(
				getUserRepository(),
				getGatewayService(),
				getPremiumStateReconciliationQueueService(),
			);
			return handler.handleGiftPremiumReversal((await getUserRepository().findGiftCode(code))!, {
				reason: 'gift_chargeback',
			});
		}

		test('confirms a redeemed gift with the date billing starts again', async () => {
			const account = await createSubscriber('cus_redeem');
			stripe.put.subscription('sub_cus_redeem', plutoniumSubscription('cus_redeem', MONTHLY));
			await createBuilder(harness, account.token)
				.post(`/test/users/${account.userId}/extend-subscription-trial`)
				.body({duration_type: 'months', duration_quantity: 1, idempotency_key: 'gift_redeem'})
				.expect(204)
				.execute();
			const [confirmation] = await emailsOfType(account.email, 'plutonium_gift_applied');
			expect(confirmation!.metadata).toMatchObject({plan: 'monthly', amount_total_minor: '499'});
		});

		test('reports that billing starts again today when a reversed gift ends the trial', async () => {
			const {code} = await giftTrialSubscriber('cus_gift_now', 10, 10);
			expect(await reverseGift(code)).toEqual({billingResumed: 'monthly'});
		});

		test('reports that billing starts again when a reversed gift leaves less than an hour', async () => {
			const {code} = await giftTrialSubscriber('cus_gift_hour', 10 + 1800 / DAY_SECONDS, 10);
			expect(await reverseGift(code)).toEqual({billingResumed: 'monthly'});
		});

		test('tells the redeemer when a refunded gift restarts billing', async () => {
			const {account, code} = await giftTrialSubscriber('cus_gift_refunded', 10, 10);
			await webhook(
				objectEvent('charge.refunded', {
					id: `ch_${code}`,
					object: 'charge',
					amount: 499,
					amount_refunded: 499,
					currency: 'usd',
					customer: 'cus_gifter',
					payment_intent: `pi_${code}`,
					refunded: true,
					refunds: {object: 'list', data: [], has_more: false},
				}),
			);
			const [notice] = await emailsOfType(account.email, 'gift_chargeback_notification');
			expect(notice!.metadata.billing_resumed).toBe('true');
		});

		test('sends the gift notice when a reversed gift shortens the trial of a yearly plan', async () => {
			const {account, code} = await giftTrialSubscriber('cus_gift_short_yearly', 20, 15, YEARLY);
			await reverseGift(code);
			const [notice] = await emailsOfType(account.email, 'plutonium_renewal_notice');
			expect(notice!.metadata).toMatchObject({variant: 'gift', plan: 'yearly'});
		});

		test('sends the gift notice when a reversed gift shortens the trial', async () => {
			const {account, code} = await giftTrialSubscriber('cus_gift_short', 20, 15);
			await reverseGift(code);
			const [notice] = await emailsOfType(account.email, 'plutonium_renewal_notice');
			expect(notice!.metadata.variant).toBe('gift');
		});
	});

	describe('delivery', () => {
		test('sends one receipt when the paid and succeeded events arrive together', async () => {
			const account = await createSubscriber('cus_together');
			const invoice = stripeInvoice(renewal('cus_together'));
			stripe.put.invoice(invoice);
			await Promise.all([
				sendStripeWebhook(harness, objectEvent('invoice.paid', invoice)),
				sendStripeWebhook(harness, objectEvent('invoice.payment_succeeded', invoice)),
			]);
			expect(await emailsOfType(account.email, 'plutonium_payment_receipt')).toHaveLength(1);
		});

		test('queues nothing when billing emails are off', async () => {
			const addJob = vi.fn(async () => 1n);
			Config.stripe.billingEmails = false;
			try {
				await enqueueBillingEmail({addJob, cancelJob: async () => false}, {kind: 'invoice_paid', id: 'in_any'});
			} finally {
				Config.stripe.billingEmails = true;
			}
			expect(addJob).not.toHaveBeenCalled();
		});

		test('sends nothing from a queued job after billing emails are turned off', async () => {
			const account = await createBuyer('cus_turned_off');
			stripe.put.invoice(stripeInvoice({id: 'in_turned_off', customerId: 'cus_turned_off'}));
			Config.stripe.billingEmails = false;
			try {
				await sendBillingEmail({kind: 'invoice_paid', id: 'in_turned_off'}, createTestWorkerHelpers());
			} finally {
				Config.stripe.billingEmails = true;
			}
			expect(await emailsOfType(account.email, 'plutonium_payment_receipt')).toHaveLength(0);
		});

		test('schedules a later retry instead of failing when the email provider is down', async () => {
			await createBuyer('cus_outage');
			stripe.put.invoice(stripeInvoice({id: 'in_outage', customerId: 'cus_outage'}));
			const deps = getWorkerDependencies();
			const working = deps.emailService;
			deps.emailService = {...working, send: async () => false, isEmailBounced: async () => false} as IEmailService;
			const addJob = vi.fn(async () => 1n);
			try {
				await sendBillingEmail({kind: 'invoice_paid', id: 'in_outage'}, createTestWorkerHelpers({addJob}));
			} finally {
				deps.emailService = working;
			}
			expect(addJob).toHaveBeenCalledWith(
				'sendBillingEmail',
				{kind: 'invoice_paid', id: 'in_outage', retry: 1},
				expect.objectContaining({jobKey: 'billing-email:invoice_paid:in_outage:retry:1'}),
			);
		});
	});
});
