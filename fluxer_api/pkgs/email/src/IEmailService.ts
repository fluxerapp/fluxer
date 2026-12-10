// SPDX-License-Identifier: AGPL-3.0-or-later

import type {EmailAttachment, EmailFailureScope, EmailRelay} from '@pkgs/email/src/EmailProviderTypes';
import type {
	BillingPaymentProblem,
	EmailTemplateVariables,
	PlutoniumPlan,
	ReporterOutcome,
	ReportReceivedTargetKind,
	ReportReference,
} from '@pkgs/email/src/email_i18n/EmailI18nTypes';

export type {EmailAttachment};

export interface BillingSeller {
	line: Readonly<Record<string, string>>;
	address: Readonly<Record<string, string>>;
	details: Readonly<Record<string, string>>;
	email: string;
}

export interface PaymentDisputeWarningEmail {
	product: 'operator_pass' | 'plutonium';
	invoiceNumber: string | null;
	orderDate: Date;
	amountMinor: number;
	currency: string;
	warningDate: Date;
	note: string | null;
}

interface PaymentDisputeReviewAlertEmail {
	disputeId: string;
	product: 'operator_pass' | 'plutonium';
	invoiceNumber: string | null;
	purchaserId: string;
	reason: string;
	amountMinor: number;
	currency: string;
	evidenceDueBy: Date | null;
	blockers: ReadonlyArray<string>;
	reviewUrl: string;
}

interface BillingSupportAlertEmail {
	subject: string;
	text: string;
}

export interface BillingTax {
	amountMinor: number;
	behavior: 'inclusive' | 'exclusive';
}

export interface BillingTotals {
	totalMinor: number;
	paidMinor: number;
	currency: string;
	tax: BillingTax | null;
	reverseCharge: boolean;
}

export interface BillingDocumentAttachment {
	number: string;
	issuedAt: Date;
	pdf: EmailAttachment;
}

export interface PlutoniumPurchaseTerms {
	renewal: {interval: 'month' | 'year'; amountMinor: number; tax: 'included' | 'added' | 'none'} | null;
	consentAt: Date | null;
	withdrawalEndsOn: string | null;
	withdrawalRule: 'eu' | 'uk' | 'brazil' | null;
	withdrawalProRata: boolean;
	withdrawalTerms: boolean;
	seller: BillingSeller | null;
}

interface PlutoniumPaymentReceiptEmail {
	premiumName: string;
	plan: PlutoniumPlan;
	invoiceNumber: string | null;
	paidAt: Date;
	period: {start: Date; end: Date} | null;
	totals: BillingTotals;
	document: BillingDocumentAttachment | null;
	business: boolean;
	purchase: PlutoniumPurchaseTerms | null;
	giftLinks?: GiftReceiptLinks | null;
	timeZone?: string | null;
}

export interface GiftReceiptLinks {
	count: number;
	held: boolean;
}

interface PlutoniumRefundReceiptEmail {
	premiumName: string;
	plan: PlutoniumPlan;
	invoiceNumber: string | null;
	refundedAt: Date;
	amountMinor: number;
	paidMinor: number;
	paidAt: Date;
	currency: string;
	creditNote: BillingDocumentAttachment | null;
	subscriptionEnded?: {requestedAt: Date; reference: string} | null;
	timeZone?: string | null;
}

interface PlutoniumPaymentFailedEmail {
	premiumName: string;
	reason: BillingPaymentProblem;
	attemptedAt: Date;
	amountMinor: number;
	currency: string;
	accessEndsAt: Date | null;
	reminder?: boolean;
	planChange?: boolean;
	timeZone?: string | null;
}

export type BillingPaymentMethod =
	| {kind: 'card'; brand: string; last4: string}
	| {kind: 'named'; name: string}
	| {kind: 'none'};

export type BillingRecurringPlan = 'monthly' | 'yearly';

type BillingNoticeVariant = 'renewal' | 'annual' | 'gift';

interface UpcomingCharge {
	chargeAt: Date;
	next: BillingTotals | null;
	regular: BillingTotals;
	taxIncluded: boolean;
	paymentMethod: BillingPaymentMethod;
	seller: BillingSeller | null;
	timeZone?: string | null;
}

interface PlutoniumRenewalNoticeEmail extends UpcomingCharge {
	variant: BillingNoticeVariant;
	premiumName: string;
	plan: BillingRecurringPlan;
	giftEndsAt: Date | null;
	yearStartsAt: Date | null;
}

interface CardExpiringEmail {
	brand: string;
	last4: string;
	expMonth: number;
	expYear: number;
	chargeAt: Date;
	amount: BillingTotals;
	taxIncluded: boolean;
	seller: BillingSeller | null;
	timeZone?: string | null;
}

interface PlutoniumCardExpiringEmail extends CardExpiringEmail {
	premiumName: string;
}

interface CancellationConfirmation {
	receivedAt: Date;
	endsAt: Date;
	reference: string;
	seller: BillingSeller | null;
	timeZone?: string | null;
}

interface PlutoniumCancellationConfirmationEmail extends CancellationConfirmation {
	premiumName: string;
	plan: BillingRecurringPlan;
	unpaid: BillingTotals | null;
}

export type BillingEndedInvoiceStatus = 'void' | 'uncollectible' | 'open' | 'paid' | 'other';

interface PlutoniumEndedUnpaidEmail {
	premiumName: string;
	invoiceStatus: BillingEndedInvoiceStatus;
	amountMinor: number;
	currency: string;
	seller: BillingSeller | null;
}

interface PlutoniumGiftAppliedEmail {
	premiumName: string;
	plan: BillingRecurringPlan;
	trialEnd: Date;
	amount: BillingTotals;
	taxIncluded: boolean;
	paymentMethod: BillingPaymentMethod;
	seller: BillingSeller | null;
	timeZone?: string | null;
}

interface GiftChargebackNotificationEmail {
	billingResumed?: {premiumName: string; plan: BillingRecurringPlan} | null;
}

interface EmailCodeRequester {
	location: string;
	device: string;
}

export interface EmailSendParams {
	password_change_verification: {code: string};
	mfa_backup_codes_view: {code: string};
	sign_in_code: {code: string; expiresAt: Date; requester: EmailCodeRequester};
	sign_up_code: {code: string; expiresAt: Date; requester: EmailCodeRequester};
	email_verification_code: {code: string; expiresAt: Date};
	reauth_code: {code: string; expiresAt: Date};
	email_change_original: {code: string};
	email_change_new: {code: string};
	password_reset: {resetToken: string; ipAddress?: string; location?: string};
	email_verification: {verificationToken: string};
	ip_authorization: {authorizationToken: string; ipAddress: string; location: string};
	email_change_revert: {newEmail: string; token: string};
	registration_approved: Record<string, never>;
	registration_pending: {reviewUrl: string};
	self_deletion_scheduled: {deletionDate: Date};
	account_deletion_scheduled_requested: {deletionDate: string};
	account_deletion_scheduled_inactivity: {deletionDate: string};
	account_deletion_cancelled: Record<string, never>;
	account_deletion_completed: Record<string, never>;
	inactivity_warning: {deletionDate: Date; lastActiveDate: Date};
	enforcement_notice: EmailTemplateVariables['enforcement_notice'];
	enforcement_ended: EmailTemplateVariables['enforcement_ended'];
	report_resolved: {reportId: string; publicComment: string; outcome: ReporterOutcome; reference: ReportReference};
	dsa_report_resolved: {reportId: string; publicComment: string; outcome: ReporterOutcome; reference: ReportReference};
	report_received: {reportId: string; targetKind: ReportReceivedTargetKind};
	dsa_report_verification: {code: string; expiresAt: Date};
	harvest_completed: {downloadUrl: string; totalMessages: number; fileSize: number; expiresAt: Date};
	bulk_message_deletion_completed: EmailTemplateVariables['bulk_message_deletion_completed'];
	gift_chargeback_notification: GiftChargebackNotificationEmail;
	payment_dispute_warning: PaymentDisputeWarningEmail;
	payment_dispute_review_alert: PaymentDisputeReviewAlertEmail;
	billing_support_alert: BillingSupportAlertEmail;
	plutonium_payment_receipt: PlutoniumPaymentReceiptEmail;
	plutonium_refund_receipt: PlutoniumRefundReceiptEmail;
	plutonium_payment_failed: PlutoniumPaymentFailedEmail;
	plutonium_renewal_notice: PlutoniumRenewalNoticeEmail;
	plutonium_card_expiring: PlutoniumCardExpiringEmail;
	plutonium_cancellation_confirmation: PlutoniumCancellationConfirmationEmail;
	plutonium_ended_unpaid: PlutoniumEndedUnpaidEmail;
	plutonium_gift_applied: PlutoniumGiftAppliedEmail;
}

export type EmailTemplateName = keyof EmailSendParams;

export type EmailDeliveryOutcome =
	| {status: 'sent'; replyCode: string; relay: EmailRelay}
	| {status: 'disabled'}
	| {status: 'bounced'}
	| {status: 'unrenderable'}
	| {status: 'failed'; replyCode: string; errorCode: string; scope: EmailFailureScope; relay: EmailRelay};

export function isEmailDelivered(outcome: EmailDeliveryOutcome): boolean {
	return outcome.status === 'sent' || outcome.status === 'disabled';
}

export interface IEmailService {
	send<K extends keyof EmailSendParams>(
		templateKey: K,
		email: string,
		params: EmailSendParams[K],
		locale?: string | null,
	): Promise<boolean>;
	sendWithResult<K extends keyof EmailSendParams>(
		templateKey: K,
		email: string,
		params: EmailSendParams[K],
		locale?: string | null,
	): Promise<EmailDeliveryOutcome>;
	isEmailBounced(email: string): Promise<boolean>;
}
