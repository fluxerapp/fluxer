// SPDX-License-Identifier: AGPL-3.0-or-later

export type EmailTemplateKey =
	| 'account_deletion_cancelled'
	| 'account_deletion_completed'
	| 'account_deletion_scheduled_inactivity'
	| 'account_deletion_scheduled_requested'
	| 'bulk_message_deletion_completed'
	| 'dsa_report_resolved'
	| 'dsa_report_verification'
	| 'email_change_new'
	| 'email_change_original'
	| 'email_change_revert'
	| 'email_verification'
	| 'email_verification_code'
	| 'enforcement_ended'
	| 'enforcement_notice'
	| 'gift_chargeback_notification'
	| 'harvest_completed'
	| 'inactivity_warning'
	| 'ip_authorization'
	| 'mfa_backup_codes_view'
	| 'password_change_verification'
	| 'password_reset'
	| 'payment_dispute_warning'
	| 'plutonium_cancellation_confirmation'
	| 'plutonium_card_expiring'
	| 'plutonium_ended_unpaid'
	| 'plutonium_gift_applied'
	| 'plutonium_payment_failed'
	| 'plutonium_payment_receipt'
	| 'plutonium_refund_receipt'
	| 'plutonium_renewal_notice'
	| 'reauth_code'
	| 'registration_approved'
	| 'registration_pending'
	| 'report_received'
	| 'report_resolved'
	| 'self_deletion_scheduled'
	| 'sign_in_code'
	| 'sign_up_code'
	| 'support_resources_dm';

export interface EmailTemplate {
	subject: string;
	intro: string;
	[field: string]: string;
}
