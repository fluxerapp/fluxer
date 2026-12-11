// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	BillingPaymentMethod,
	BillingTotals,
	EmailDeliveryOutcome,
	EmailSendParams,
	IEmailService,
} from '@pkgs/email/src/IEmailService';

export interface SentEmailRecord {
	to: string;
	type: string;
	timestamp: Date;
	metadata: Record<string, string>;
}

function totalsMetadata(totals: BillingTotals): Record<string, string> {
	return {
		total_minor: String(totals.totalMinor),
		paid_minor: String(totals.paidMinor),
		currency: totals.currency,
		tax_minor: totals.tax ? String(totals.tax.amountMinor) : '',
		tax_behavior: totals.tax?.behavior ?? '',
		reverse_charge: totals.reverseCharge ? 'true' : 'false',
	};
}

function paymentMethodMetadata(method: BillingPaymentMethod): Record<string, string> {
	return {
		payment_method: method.kind,
		card_brand: method.kind === 'card' ? method.brand : '',
		card_last4: method.kind === 'card' ? method.last4 : '',
		payment_method_name: method.kind === 'named' ? method.name : '',
	};
}

function prefixed(prefix: string, metadata: Record<string, string>): Record<string, string> {
	return Object.fromEntries(Object.entries(metadata).map(([key, value]) => [`${prefix}_${key}`, value]));
}

function stringMetadata(variables: Record<string, string | null>): Record<string, string> {
	return Object.fromEntries(Object.entries(variables).map(([key, value]) => [key, value ?? '']));
}

export class TestEmailService implements IEmailService {
	private readonly sentEmails: Array<SentEmailRecord> = [];

	readonly bouncedEmails = new Set<string>();

	async isEmailBounced(email: string): Promise<boolean> {
		return this.bouncedEmails.has(email);
	}

	listSentEmails(): Array<SentEmailRecord> {
		return [...this.sentEmails];
	}

	clearSentEmails(): void {
		this.sentEmails.length = 0;
	}

	send<K extends keyof EmailSendParams>(
		templateKey: K,
		email: string,
		params: EmailSendParams[K],
		locale: string | null = null,
	): Promise<boolean> {
		if (this.bouncedEmails.has(email)) {
			return Promise.resolve(false);
		}
		return this.handlers[templateKey](email, params, locale);
	}

	async sendWithResult<K extends keyof EmailSendParams>(
		templateKey: K,
		email: string,
		params: EmailSendParams[K],
		locale: string | null = null,
	): Promise<EmailDeliveryOutcome> {
		return (await this.send(templateKey, email, params, locale))
			? {status: 'sent', replyCode: '250', relay: 'primary'}
			: {status: 'bounced'};
	}

	private readonly handlers: {
		[K in keyof EmailSendParams]: (
			email: string,
			params: EmailSendParams[K],
			locale: string | null,
		) => Promise<boolean>;
	} = {
		password_change_verification: async (email, {code}) => {
			return this.record(email, 'password_change_verification', {code});
		},
		mfa_backup_codes_view: async (email, {code}) => {
			return this.record(email, 'mfa_backup_codes_view', {code});
		},
		sign_in_code: async (email, {code, expiresAt, requester}) => {
			return this.record(email, 'sign_in_code', {code, expires_at: expiresAt.toISOString(), ...requester});
		},
		sign_up_code: async (email, {code, expiresAt, requester}) => {
			return this.record(email, 'sign_up_code', {code, expires_at: expiresAt.toISOString(), ...requester});
		},
		email_verification_code: async (email, {code, expiresAt}) => {
			return this.record(email, 'email_verification_code', {code, expires_at: expiresAt.toISOString()});
		},
		reauth_code: async (email, {code, expiresAt}) => {
			return this.record(email, 'reauth_code', {code, expires_at: expiresAt.toISOString()});
		},
		email_change_original: async (email, {code}) => {
			return this.record(email, 'email_change_original', {code});
		},
		email_change_new: async (email, {code}) => {
			return this.record(email, 'email_change_new', {code});
		},
		password_reset: async (email, {resetToken, ipAddress, location}) => {
			return this.record(email, 'password_reset', {
				token: resetToken,
				...(ipAddress ? {ip: ipAddress} : {}),
				...(location ? {location} : {}),
			});
		},
		email_verification: async (email, {verificationToken}) => {
			return this.record(email, 'email_verification', {token: verificationToken});
		},
		ip_authorization: async (email, {authorizationToken, ipAddress, location}) => {
			return this.record(email, 'ip_authorization', {token: authorizationToken, ip: ipAddress, location});
		},
		email_change_revert: async (email, {newEmail, token}) => {
			return this.record(email, 'email_change_revert', {token, new_email: newEmail});
		},
		registration_approved: async (email, _params) => {
			return this.record(email, 'registration_approved');
		},
		registration_pending: async (email, {reviewUrl}) => {
			return this.record(email, 'registration_pending', {review_url: reviewUrl});
		},
		self_deletion_scheduled: async (email, {deletionDate}) => {
			return this.record(email, 'self_deletion_scheduled', {deletion_date: deletionDate.toISOString()});
		},
		account_deletion_scheduled_requested: async (email, {deletionDate}) => {
			return this.record(email, 'account_deletion_scheduled_requested', {deletion_date: deletionDate});
		},
		account_deletion_scheduled_inactivity: async (email, {deletionDate}) => {
			return this.record(email, 'account_deletion_scheduled_inactivity', {deletion_date: deletionDate});
		},
		account_deletion_cancelled: async (email, _params) => {
			return this.record(email, 'account_deletion_cancelled');
		},
		account_deletion_completed: async (email, _params) => {
			return this.record(email, 'account_deletion_completed');
		},
		inactivity_warning: async (email, {deletionDate, lastActiveDate}) => {
			return this.record(email, 'inactivity_warning', {
				deletion_date: deletionDate.toISOString(),
				last_active_date: lastActiveDate.toISOString(),
			});
		},
		enforcement_notice: async (email, variables) => {
			return this.record(email, 'enforcement_notice', stringMetadata(variables));
		},
		enforcement_ended: async (email, variables) => {
			return this.record(email, 'enforcement_ended', stringMetadata(variables));
		},
		report_resolved: async (email, {reportId, publicComment, outcome}) => {
			return this.record(email, 'report_resolved', {report_id: reportId, public_comment: publicComment, outcome});
		},
		dsa_report_resolved: async (email, {reportId, publicComment, outcome}) => {
			return this.record(email, 'dsa_report_resolved', {report_id: reportId, public_comment: publicComment, outcome});
		},
		report_received: async (email, {reportId, targetKind}) => {
			return this.record(email, 'report_received', {report_id: reportId, target_kind: targetKind});
		},
		dsa_report_verification: async (email, {code, expiresAt}) => {
			return this.record(email, 'dsa_report_verification', {code, expires_at: expiresAt.toISOString()});
		},
		harvest_completed: async (email, {downloadUrl, totalMessages, fileSize, expiresAt}) => {
			return this.record(email, 'harvest_completed', {
				download_url: downloadUrl,
				total_messages: totalMessages.toString(10),
				file_size: fileSize.toString(10),
				expires_at: expiresAt.toISOString(),
			});
		},
		bulk_message_deletion_completed: async (email, totals) => {
			return this.record(email, 'bulk_message_deletion_completed', {
				message_count: totals.message_count.toString(10),
				channel_count: totals.channel_count.toString(10),
			});
		},
		gift_chargeback_notification: async (email, params) => {
			return this.record(email, 'gift_chargeback_notification', {
				billing_resumed: params.billingResumed ? 'true' : 'false',
				plan: params.billingResumed?.plan ?? '',
			});
		},
		payment_dispute_warning: async (email, params) => {
			return this.record(email, 'payment_dispute_warning', {
				premium_name: params.premiumName,
				invoice_number: params.invoiceNumber ?? '',
				amount_minor: String(params.amountMinor),
				currency: params.currency,
				warning_date: params.warningDate.toISOString(),
			});
		},
		payment_dispute_review_alert: async (email, params) => {
			return this.record(email, 'payment_dispute_review_alert', {
				dispute_id: params.disputeId,
				product: params.product,
				purchaser_id: params.purchaserId,
				reason: params.reason,
				blockers: params.blockers.join(','),
			});
		},
		billing_support_alert: async (email, {subject, text}) => {
			return this.record(email, 'billing_support_alert', {subject, text});
		},
		plutonium_payment_receipt: async (email, params, locale) => {
			return this.record(email, 'plutonium_payment_receipt', {
				premium_name: params.premiumName,
				plan: params.plan,
				invoice_number: params.invoiceNumber ?? '',
				paid_at: params.paidAt.toISOString(),
				period_start: params.period?.start.toISOString() ?? '',
				period_end: params.period?.end.toISOString() ?? '',
				...totalsMetadata(params.totals),
				document: params.document?.number ?? '',
				document_pdf: params.document?.pdf.filename ?? '',
				renewal: params.purchase?.renewal?.interval ?? '',
				withdrawal_ends_on: params.purchase?.withdrawalEndsOn ?? '',
				consent_at: params.purchase?.consentAt?.toISOString() ?? '',
				locale: locale ?? '',
			});
		},
		plutonium_refund_receipt: async (email, params, locale) => {
			return this.record(email, 'plutonium_refund_receipt', {
				premium_name: params.premiumName,
				plan: params.plan,
				invoice_number: params.invoiceNumber ?? '',
				refunded_at: params.refundedAt.toISOString(),
				amount_minor: String(params.amountMinor),
				paid_minor: String(params.paidMinor),
				currency: params.currency,
				credit_note: params.creditNote?.number ?? '',
				credit_note_pdf: params.creditNote?.pdf.filename ?? '',
				subscription_ended_at: params.subscriptionEnded?.requestedAt.toISOString() ?? '',
				subscription_reference: params.subscriptionEnded?.reference ?? '',
				locale: locale ?? '',
			});
		},
		plutonium_payment_failed: async (email, params, locale) => {
			return this.record(email, 'plutonium_payment_failed', {
				premium_name: params.premiumName,
				reason: params.reason,
				attempted_at: params.attemptedAt.toISOString(),
				amount_minor: String(params.amountMinor),
				currency: params.currency,
				access_ends_at: params.accessEndsAt?.toISOString() ?? '',
				reminder: params.reminder ? 'true' : 'false',
				plan_change: params.planChange ? 'true' : 'false',
				locale: locale ?? '',
			});
		},
		plutonium_renewal_notice: async (email, params, locale) => {
			return this.record(email, 'plutonium_renewal_notice', {
				variant: params.variant,
				plan: params.plan,
				...this.upcomingChargeMetadata(params),
				gift_ends_at: params.giftEndsAt?.toISOString() ?? '',
				year_starts_at: params.yearStartsAt?.toISOString() ?? '',
				locale: locale ?? '',
			});
		},
		plutonium_card_expiring: async (email, params, locale) => {
			return this.record(email, 'plutonium_card_expiring', {
				...this.cardExpiringMetadata(params),
				locale: locale ?? '',
			});
		},
		plutonium_cancellation_confirmation: async (email, params, locale) => {
			return this.record(email, 'plutonium_cancellation_confirmation', {
				plan: params.plan,
				...this.cancellationMetadata(params),
				unpaid_minor: params.unpaid ? String(params.unpaid.totalMinor) : '',
				locale: locale ?? '',
			});
		},
		plutonium_ended_unpaid: async (email, params, locale) => {
			return this.record(email, 'plutonium_ended_unpaid', {
				invoice_status: params.invoiceStatus,
				amount_minor: String(params.amountMinor),
				locale: locale ?? '',
			});
		},
		plutonium_gift_applied: async (email, params, locale) => {
			return this.record(email, 'plutonium_gift_applied', {
				plan: params.plan,
				trial_end: params.trialEnd.toISOString(),
				...prefixed('amount', totalsMetadata(params.amount)),
				tax_included: params.taxIncluded ? 'true' : 'false',
				...paymentMethodMetadata(params.paymentMethod),
				locale: locale ?? '',
			});
		},
	};

	private upcomingChargeMetadata(params: EmailSendParams['plutonium_renewal_notice']): Record<string, string> {
		return {
			charge_at: params.chargeAt.toISOString(),
			...prefixed('next', params.next ? totalsMetadata(params.next) : {total_minor: ''}),
			...prefixed('regular', totalsMetadata(params.regular)),
			regular_differs: params.next && params.next.totalMinor !== params.regular.totalMinor ? 'true' : 'false',
			tax_included: params.taxIncluded ? 'true' : 'false',
			...paymentMethodMetadata(params.paymentMethod),
		};
	}

	private cardExpiringMetadata(params: EmailSendParams['plutonium_card_expiring']): Record<string, string> {
		return {
			card_brand: params.brand,
			card_last4: params.last4,
			card_expiry: `${params.expMonth}/${params.expYear}`,
			charge_at: params.chargeAt.toISOString(),
			...prefixed('amount', totalsMetadata(params.amount)),
		};
	}

	private cancellationMetadata(params: EmailSendParams['plutonium_cancellation_confirmation']): Record<string, string> {
		return {
			received_at: params.receivedAt.toISOString(),
			ends_at: params.endsAt.toISOString(),
			reference: params.reference,
			time_zone: params.timeZone ?? '',
		};
	}

	private record(to: string, type: string, metadata: Record<string, string> = {}): boolean {
		this.sentEmails.push({to, type, timestamp: new Date(), metadata});
		return true;
	}
}
