// SPDX-License-Identifier: AGPL-3.0-or-later

import {createUserID, type UserID} from '@app/api/BrandedTypes';
import {getWithdrawalPeriodEndsAt} from '@app/api/billing/WithdrawalPeriod';
import {SYSTEM_USER_ID} from '@app/api/constants/Core';
import type {BillingChargeRow} from '@app/api/database/types/BillingTypes';
import type {PaymentDisputeReviewRow} from '@app/api/database/types/PaymentDisputeTypes';
import type {EnforcementDecisionService} from '@app/api/enforcement/EnforcementDecisionService';
import {getBillingDocumentIssuer} from '@app/api/extension/ExtensionBillingDocuments';
import {extensionOwnsBillingCustomer} from '@app/api/extension/ExtensionLifecycle';
import {extensionHandlesPaymentDisputes, isExtensionBillingObject} from '@app/api/extension/Extensions';
import {emitProductEvent, productEventsActive} from '@app/api/infrastructure/events/ProductEvents';
import type {KVAccountDeletionQueueService} from '@app/api/infrastructure/KVAccountDeletionQueueService';
import type {UserCacheService} from '@app/api/infrastructure/UserCacheService';
import {Logger} from '@app/api/Logger';
import {getBillingRepository} from '@app/api/middleware/ServiceRegistry';
import type {GiftCode} from '@app/api/models/GiftCode';
import type {Payment} from '@app/api/models/Payment';
import {
	type PaymentDisputeEnforcementService,
	shouldCloseAfterPaymentDispute,
} from '@app/api/payment_disputes/PaymentDisputeEnforcement';
import type {PaymentDisputeReviewService, PaymentDisputeSubject} from '@app/api/payment_disputes/PaymentDisputeReviews';
import {getBillingBranding} from '@app/api/stripe/BillingBranding';
import {getProductRegistry} from '@app/api/stripe/ProductRegistry';
import {getStripeClient} from '@app/api/stripe/StripeClient';
import {extractId} from '@app/api/stripe/StripeUtils';
import type {StripeGiftReversalHandler} from '@app/api/stripe/services/StripeGiftReversalHandler';
import {
	MANUAL_GIFT_ORDER_PRODUCT_TYPE,
	pickGiftCodesCoveringRefund,
	readManualGiftOrderLines,
} from '@app/api/stripe/services/StripeManualGiftOrderHandler';
import type {StripePaymentFraudService} from '@app/api/stripe/services/StripePaymentFraudService';
import type {StripeSubscriptionService} from '@app/api/stripe/services/StripeSubscriptionService';
import type {UserRepository} from '@app/api/user/repositories/UserRepository';
import {clearPendingDeletion, resetTiedBulkMessageDeletion} from '@app/api/user/services/PendingDeletionCoordinator';
import {DeletionReasons} from '@fluxer/constants/src/Core';
import {UserFlags} from '@fluxer/constants/src/UserConstants';
import {StripeError} from '@fluxer/errors/src/domains/payment/StripeError';
import type {BillingRecurringPlan, IEmailService} from '@pkgs/email/src/IEmailService';
import type Stripe from 'stripe';

type PlutoniumDisputeTarget =
	| {kind: 'gift'; purchaserId: UserID; giftCode: GiftCode; payment: Payment | null}
	| {kind: 'purchase'; purchaserId: UserID; payment: Payment | null};

function revokesEntitlement(refund: Stripe.Refund): boolean {
	return refund.status === 'succeeded' && refund.metadata?.revoke_entitlement === 'true';
}

export class StripeDisputeWebhookHandler {
	constructor(
		private userRepository: UserRepository,
		private userCacheService: UserCacheService,
		private emailService: IEmailService,
		private kvDeletionQueue: KVAccountDeletionQueueService,
		private giftReversalHandler: StripeGiftReversalHandler,
		private paymentFraudService: StripePaymentFraudService,
		private enforcement: EnforcementDecisionService,
		private subscriptionService: Pick<
			StripeSubscriptionService,
			'cancelSubscriptionAtPeriodEnd' | 'cancelSubscriptionImmediately'
		>,
		private disputeReviews: PaymentDisputeReviewService,
		private disputeEnforcement: PaymentDisputeEnforcementService,
	) {}

	async handleChargebackCreated(dispute: Stripe.Dispute): Promise<void> {
		const paymentIntentId = extractId(dispute.payment_intent);
		await this.paymentFraudService.handleFraudulentDispute(dispute);
		if (!paymentIntentId) {
			Logger.error({dispute}, 'Chargeback missing payment intent');
			throw new StripeError('Chargeback missing payment intent');
		}
		if (productEventsActive()) {
			const payment = await this.userRepository.getPaymentByPaymentIntent(paymentIntentId);
			emitProductEvent('payment.disputed', {
				payment_intent_id: paymentIntentId,
				user_id: payment?.userId.toString() ?? null,
			});
		}
		const target = await this.resolvePlutoniumTarget(dispute, paymentIntentId);
		if (!target) {
			return;
		}
		if (extensionHandlesPaymentDisputes()) {
			return;
		}
		await this.disputeReviews.openReview(await this.buildPlutoniumSubject(target, dispute, paymentIntentId), dispute);
		Logger.info(
			{disputeId: dispute.id, paymentIntentId, purchaserId: target.purchaserId, kind: target.kind},
			'Plutonium payment dispute opened; purchases are blocked until it closes',
		);
	}

	async handleChargebackClosed(dispute: Stripe.Dispute): Promise<void> {
		const paymentIntentId = extractId(dispute.payment_intent);
		if (!paymentIntentId) {
			throw new StripeError('Chargeback withdrawal missing payment intent');
		}
		const target = await this.resolvePlutoniumTarget(dispute, paymentIntentId);
		if (!target) {
			return;
		}
		if (dispute.status === 'lost') {
			await this.endWhatTheDisputedPaymentBought(target, dispute);
		} else {
			await this.cancelAutomaticDisputeDeletion(target.purchaserId);
			if (target.payment) {
				await this.enforcement.reverseAutomatedPurchaseLimits(
					target.purchaserId,
					target.payment.createdAt,
					`Stripe dispute ${dispute.id} was won`,
				);
			}
			Logger.info(
				{disputeId: dispute.id, paymentIntentId, status: dispute.status},
				'Plutonium payment dispute closed without the money being returned',
			);
		}
		if (extensionHandlesPaymentDisputes()) {
			return;
		}
		const review = await this.disputeReviews.closeReview(
			await this.buildPlutoniumSubject(target, dispute, paymentIntentId),
			dispute,
		);
		await this.enforceAfterClose(review);
	}

	async handleDisputeUpdated(dispute: Stripe.Dispute): Promise<void> {
		if (extensionHandlesPaymentDisputes()) {
			return;
		}
		await this.disputeReviews.refreshReview(dispute);
	}

	private async enforceAfterClose(review: PaymentDisputeReviewRow): Promise<void> {
		if (!shouldCloseAfterPaymentDispute(review)) {
			return;
		}
		const user = await this.userRepository.findUnique(review.purchaser_id);
		if (user?.stripeSubscriptionId && !user.premiumWillCancel) {
			try {
				await this.subscriptionService.cancelSubscriptionAtPeriodEnd(user.id, 'payment_dispute');
			} catch (error) {
				Logger.error(
					{error, disputeId: review.dispute_id, userId: user.id},
					'Failed to stop the subscription of an account closed after a dispute',
				);
			}
		}
		await this.disputeEnforcement.closeAccount(review);
	}

	private async resolvePlutoniumTarget(
		dispute: Stripe.Dispute,
		paymentIntentId: string,
	): Promise<PlutoniumDisputeTarget | null> {
		const payment = await this.userRepository.getPaymentByPaymentIntent(paymentIntentId);
		const giftCode =
			(await this.userRepository.findGiftCodeByPaymentIntent(paymentIntentId)) ??
			(payment?.giftCode ? await this.userRepository.findGiftCode(payment.giftCode) : null);
		if (giftCode) {
			return {kind: 'gift', purchaserId: giftCode.createdByUserId, giftCode, payment};
		}
		if (payment) {
			return {kind: 'purchase', purchaserId: payment.userId, payment};
		}
		if (isExtensionBillingObject(await this.resolveDisputedChargeMetadata(dispute))) {
			Logger.info({paymentIntentId, disputeId: dispute.id}, 'Dispute on a payment a hook owns - no account action');
			return null;
		}
		const customerId = await this.resolveDisputeCustomerId(dispute);
		if (customerId) {
			const user = await this.userRepository.findByStripeCustomerId(customerId);
			if (user) {
				return {kind: 'purchase', purchaserId: user.id, payment: null};
			}
			if (await extensionOwnsBillingCustomer({customerId, subscriptionId: null})) {
				Logger.info(
					{paymentIntentId, disputeId: dispute.id, customerId},
					'Dispute on a payment a hook owns - no account action',
				);
				return null;
			}
		}
		Logger.error({paymentIntentId, disputeId: dispute.id}, 'No payment found for chargeback');
		throw new StripeError('No payment found for chargeback');
	}

	private async findPlutoniumInvoiceNumber(
		invoiceId: string | null,
		charge: BillingChargeRow | null,
		paymentIntentId: string,
	): Promise<string | null> {
		const documents = getBillingDocumentIssuer();
		const document = documents
			? ((await documents.find(`pi:${paymentIntentId}`)) ??
				(invoiceId ? await documents.find(`in:${invoiceId}`) : null))
			: null;
		if (document) {
			return document.number;
		}
		const invoice = invoiceId ? await getBillingRepository().invoices.findById(invoiceId) : null;
		return invoice?.number ?? charge?.receipt_number ?? null;
	}

	private async buildPlutoniumSubject(
		target: PlutoniumDisputeTarget,
		dispute: Stripe.Dispute,
		paymentIntentId: string,
	): Promise<PaymentDisputeSubject> {
		const chargeId = extractId(dispute.charge);
		const charge = chargeId ? await getBillingRepository().charges.findById(chargeId) : null;
		const payment = target.payment;
		const purchasedAt =
			charge?.stripe_created_at ??
			payment?.completedAt ??
			payment?.createdAt ??
			(target.kind === 'gift' ? target.giftCode.createdAt : null);
		const disputedAt = new Date(dispute.created * 1000);
		return {
			product: 'plutonium',
			orderId:
				payment?.checkoutSessionId ??
				(target.kind === 'gift' ? target.giftCode.checkoutSessionId : null) ??
				payment?.invoiceId ??
				paymentIntentId,
			invoiceNumber: await this.findPlutoniumInvoiceNumber(
				charge?.invoice_id ?? payment?.invoiceId ?? null,
				charge,
				paymentIntentId,
			),
			purchaserId: target.purchaserId,
			isGift: target.kind === 'gift' || payment?.isGift === true,
			paymentIntentId,
			amountMinor: dispute.amount ?? payment?.amountCents ?? 0,
			currency: dispute.currency ?? payment?.currency ?? 'usd',
			disputedAt,
			purchasedAt,
			perksStartedAt: this.plutoniumProvidedAt(target, purchasedAt),
			withdrawalEndsAt: purchasedAt ? getWithdrawalPeriodEndsAt(purchasedAt) : null,
			withdrawnAt: null,
			refundedAt: await this.findFirstRefundAt(paymentIntentId, payment, disputedAt),
			perksRemovedAt: null,
		};
	}

	private plutoniumProvidedAt(target: PlutoniumDisputeTarget, purchasedAt: Date | null): Date | null {
		if (target.kind === 'gift') {
			return target.giftCode.createdAt;
		}
		return target.payment?.isGift ? null : purchasedAt;
	}

	private async findFirstRefundAt(
		paymentIntentId: string,
		payment: Payment | null,
		disputedAt: Date,
	): Promise<Date | null> {
		const refunds = await getBillingRepository().refunds.listByPaymentIntent(paymentIntentId);
		const times = refunds
			.filter((refund) => refund.status === 'succeeded' || refund.status === 'pending')
			.map((refund) => refund.stripe_created_at?.getTime() ?? disputedAt.getTime());
		if (times.length > 0) {
			return new Date(Math.min(...times));
		}
		return payment?.status === 'refunded' ? disputedAt : null;
	}

	private async endWhatTheDisputedPaymentBought(
		target: PlutoniumDisputeTarget,
		dispute: Stripe.Dispute,
	): Promise<void> {
		if (target.kind === 'gift') {
			const paymentIntentId = extractId(dispute.payment_intent);
			const giftCodes = paymentIntentId ? await this.userRepository.findGiftCodesByPaymentIntent(paymentIntentId) : [];
			for (const giftCode of giftCodes.length > 0 ? giftCodes : [target.giftCode]) {
				await this.takeBackGift(giftCode, dispute);
			}
			return;
		}
		const payment = target.payment;
		if (payment && !payment.subscriptionId && !payment.productType?.includes('subscription')) {
			return;
		}
		const user = await this.userRepository.findUnique(target.purchaserId);
		if (!user?.stripeSubscriptionId) {
			return;
		}
		if (payment?.subscriptionId && payment.subscriptionId !== user.stripeSubscriptionId) {
			return;
		}
		await this.subscriptionService.cancelSubscriptionImmediately(
			user.id,
			'payment_dispute_lost',
			user.stripeSubscriptionId,
		);
		Logger.info(
			{disputeId: dispute.id, userId: user.id, subscriptionId: user.stripeSubscriptionId},
			'Plutonium ended right away after a dispute returned the money',
		);
	}

	private async sendGiftRemoved(redeemerId: UserID, plan: BillingRecurringPlan | null): Promise<void> {
		const redeemer = await this.userRepository.findUnique(redeemerId);
		if (!redeemer?.email) {
			return;
		}
		const billingResumed = plan ? {premiumName: (await getBillingBranding()).premiumName, plan} : null;
		await this.emailService.send('gift_chargeback_notification', redeemer.email, {billingResumed}, redeemer.locale);
	}

	private async takeBackGift(giftCode: GiftCode, dispute: Stripe.Dispute): Promise<void> {
		if (giftCode.redeemedByUserId) {
			const outcome = await this.giftReversalHandler.handleGiftPremiumReversal(giftCode, {reason: 'gift_chargeback'});
			await this.sendGiftRemoved(giftCode.redeemedByUserId, outcome.billingResumed);
			Logger.debug(
				{giftCode: giftCode.code, redeemerId: giftCode.redeemedByUserId},
				'Premium taken back after a lost gift dispute',
			);
		} else if (!giftCode.revokedAt) {
			await this.userRepository.revokeGiftCode(giftCode.code);
			Logger.debug(
				{giftCode: giftCode.code, chargeId: extractId(dispute.charge)},
				'Revoked unredeemed gift code after a lost dispute',
			);
		}
	}

	private async cancelAutomaticDisputeDeletion(userId: UserID): Promise<void> {
		const user = await this.userRepository.findUnique(userId);
		if (
			!user ||
			!(user.flags & UserFlags.DELETED) ||
			user.deletionReasonCode !== DeletionReasons.BILLING_DISPUTE_OR_ABUSE ||
			(user.deletionScheduledBy !== null && user.deletionScheduledBy !== SYSTEM_USER_ID) ||
			user.enforcementDecisionId !== null
		) {
			return;
		}
		const updatedUser = await this.userRepository.updateDeletionSchedule(user, {
			flags: user.flags & ~UserFlags.DELETED,
			pending_deletion_at: null,
			deletion_reason_code: null,
			deletion_public_reason: null,
			deletion_audit_log_reason: null,
			...resetTiedBulkMessageDeletion(user),
		});
		await clearPendingDeletion({userId, deletionQueue: this.kvDeletionQueue});
		await this.userCacheService.setUserPartialResponseFromUser(updatedUser);
		if (updatedUser.email) {
			await this.emailService.send('account_deletion_cancelled', updatedUser.email, {}, updatedUser.locale);
		}
		Logger.info({userId}, 'Cancelled an automatic deletion scheduled for a payment dispute');
	}

	private async resolveDisputedChargeMetadata(dispute: Stripe.Dispute): Promise<Record<string, string> | null> {
		if (typeof dispute.charge === 'object' && dispute.charge !== null) {
			return dispute.charge.metadata;
		}
		const chargeId = extractId(dispute.charge);
		if (!chargeId) {
			return null;
		}
		const mirroredCharge = await getBillingRepository().charges.findById(chargeId);
		if (mirroredCharge) {
			return mirroredCharge.metadata ? Object.fromEntries(mirroredCharge.metadata) : null;
		}
		const stripe = getStripeClient();
		return stripe ? (await stripe.charges.retrieve(chargeId)).metadata : null;
	}

	private async resolveDisputeCustomerId(dispute: Stripe.Dispute): Promise<string | null> {
		const expandedCharge = typeof dispute.charge === 'object' ? dispute.charge : null;
		if (expandedCharge) {
			const expandedCustomerId = extractId(expandedCharge.customer);
			if (expandedCustomerId) {
				return expandedCustomerId;
			}
		}
		const chargeId = extractId(dispute.charge);
		if (!chargeId) {
			return null;
		}
		const mirroredCharge = await getBillingRepository().charges.findById(chargeId);
		return mirroredCharge?.customer_id ?? null;
	}

	async handleRefund(charge: Stripe.Charge, refunds: ReadonlyArray<Stripe.Refund> = []): Promise<void> {
		const paymentIntentId = extractId(charge.payment_intent);
		if (!paymentIntentId) {
			Logger.error({chargeId: charge.id}, 'Refund missing payment intent');
			throw new StripeError('Refund missing payment intent');
		}
		if (isExtensionBillingObject(charge.metadata)) {
			return;
		}
		const payment = await this.userRepository.getPaymentByPaymentIntent(paymentIntentId);
		emitProductEvent('payment.refunded', {
			payment_intent_id: paymentIntentId,
			user_id: payment?.userId.toString() ?? null,
		});
		const revoking = refunds.find(revokesEntitlement);
		if (revoking) {
			await this.endWhatTheRefundedPaymentBought(charge, paymentIntentId, payment, revoking);
			return;
		}
		if (payment?.productType === MANUAL_GIFT_ORDER_PRODUCT_TYPE && !charge.refunded) {
			await this.refundPartOfManualGiftOrder(payment, paymentIntentId, charge);
			return;
		}
		if (payment?.isGift && !charge.refunded) {
			const giftCodes = await this.userRepository.findGiftCodesByPaymentIntent(paymentIntentId);
			if (giftCodes.length > 1) {
				await this.refundPartOfGiftOrder(giftCodes, payment.amountCents, paymentIntentId, charge);
				return;
			}
		}
		if (!charge.refunded) {
			Logger.info(
				{chargeId: charge.id, paymentIntentId, amountRefunded: charge.amount_refunded, amount: charge.amount},
				'Partial refund leaves the purchase in place',
			);
			return;
		}
		const giftCodes = await this.userRepository.findGiftCodesByPaymentIntent(paymentIntentId);
		if (giftCodes.length > 0) {
			for (const giftCode of giftCodes) {
				await this.reverseRefundedGift(giftCode, charge);
			}
			return;
		}
		if (payment) {
			await this.userRepository.updatePayment({
				...payment.toRow(),
				status: 'refunded',
			});
		}
	}

	private async endWhatTheRefundedPaymentBought(
		charge: Stripe.Charge,
		paymentIntentId: string,
		payment: Payment | null,
		refund: Stripe.Refund,
	): Promise<void> {
		const giftCodes = await this.userRepository.findGiftCodesByPaymentIntent(paymentIntentId);
		if (giftCodes.length > 0) {
			for (const giftCode of giftCodes) {
				await this.reverseRefundedGift(giftCode, charge);
			}
			return;
		}
		const mirroredCharge = await getBillingRepository().charges.findById(charge.id);
		const invoice = mirroredCharge?.invoice_id
			? await getBillingRepository().invoices.findById(mirroredCharge.invoice_id)
			: null;
		const subscriptionId =
			payment?.subscriptionId ?? invoice?.subscription_id ?? (refund.metadata?.subscription_id || null);
		const metadataUserId = refund.metadata?.user_id;
		const userId =
			payment?.userId ??
			(invoice?.user_id != null ? createUserID(invoice.user_id) : null) ??
			(metadataUserId && /^\d+$/.test(metadataUserId) ? createUserID(BigInt(metadataUserId)) : null);
		const user = userId !== null ? await this.userRepository.findUnique(userId) : null;
		if (subscriptionId && user?.stripeSubscriptionId === subscriptionId) {
			try {
				await this.subscriptionService.cancelSubscriptionImmediately(
					user.id,
					refund.metadata?.revoke_reason || 'refund_revoked',
					subscriptionId,
				);
				Logger.info(
					{userId: user.id, subscriptionId, chargeId: charge.id},
					'Subscription ended right away because its refund asked for it',
				);
			} catch (error) {
				Logger.error(
					{error, userId: user.id, subscriptionId, chargeId: charge.id},
					'A refund asked to end a subscription but the cancellation failed; cancel it by hand',
				);
			}
		}
		if (payment) {
			await this.userRepository.updatePayment({...payment.toRow(), status: 'refunded'});
		}
	}

	private async refundPartOfManualGiftOrder(
		payment: Payment,
		paymentIntentId: string,
		charge: Stripe.Charge,
	): Promise<void> {
		const stripe = getStripeClient();
		const lines = stripe
			? await readManualGiftOrderLines(stripe, getProductRegistry(), payment.checkoutSessionId)
			: null;
		if (!lines) {
			throw new StripeError('Could not read the line items of a partly refunded manual gift order');
		}
		const giftCodes = await this.userRepository.findGiftCodesByPaymentIntent(paymentIntentId);
		const reversed = pickGiftCodesCoveringRefund(giftCodes, lines, charge.amount_refunded);
		for (const giftCode of reversed) {
			await this.reverseRefundedGift(giftCode, charge);
		}
		Logger.info(
			{chargeId: charge.id, paymentIntentId, amountRefunded: charge.amount_refunded, reversed: reversed.length},
			'Partial refund took back gift codes of a manual gift order',
		);
	}

	private async refundPartOfGiftOrder(
		giftCodes: Array<GiftCode>,
		amountPaid: number,
		paymentIntentId: string,
		charge: Stripe.Charge,
	): Promise<void> {
		const lines = [
			{
				durationMonths: giftCodes[0]?.durationMonths ?? 0,
				quantity: giftCodes.length,
				amountTotal: amountPaid > 0 ? amountPaid : charge.amount,
			},
		];
		const reversed = pickGiftCodesCoveringRefund(giftCodes, lines, charge.amount_refunded);
		for (const giftCode of reversed) {
			await this.reverseRefundedGift(giftCode, charge);
		}
		Logger.info(
			{chargeId: charge.id, paymentIntentId, amountRefunded: charge.amount_refunded, reversed: reversed.length},
			'Partial refund took back gift codes of a gift order',
		);
	}

	private async reverseRefundedGift(giftCode: GiftCode, charge: Stripe.Charge): Promise<void> {
		if (giftCode.redeemedByUserId) {
			const outcome = await this.giftReversalHandler.handleGiftPremiumReversal(giftCode, {
				reason: 'gift_refund',
				chargeId: charge.id,
			});
			if (outcome.billingResumed) {
				await this.sendGiftRemoved(giftCode.redeemedByUserId, outcome.billingResumed);
			}
		} else if (!giftCode.revokedAt) {
			await this.userRepository.revokeGiftCode(giftCode.code);
			Logger.debug({giftCode: giftCode.code, chargeId: charge.id}, 'Revoked unredeemed gift code after refund');
		}
	}
}
