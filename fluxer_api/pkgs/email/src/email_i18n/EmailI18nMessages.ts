// SPDX-License-Identifier: AGPL-3.0-or-later

export const EMAIL_I18N_MESSAGES = {
	account_deletion_cancelled: {
		subject: "Your {product_name} account won't be deleted",
		intro: 'We canceled the scheduled deletion of your {product_name} account.',
		note: "{reply, select, yes {If you didn't do this, reply to this email.} other {If you didn't do this, contact the admins of this instance.}}",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because the deletion of your {product_name} account was canceled.',
	},
	account_deletion_completed: {
		subject: 'Your {product_name} account has been deleted',
		intro: "We've deleted your {product_name} account, as you asked.",
		note: 'Your messages were deleted or unlinked from you, depending on what you chose. If you want to use {product_name} again, you can create a new account.',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you asked to delete your {product_name} account.',
	},
	account_deletion_scheduled_inactivity: {
		subject: 'Your inactive {product_name} account will be deleted',
		intro: "Your {product_name} account has been inactive for a long time, so we'll delete it on {deletion_date}.",
		note: '{reply, select, yes {To keep it, sign in before then. Questions? Reply to this email.} other {To keep it, sign in before then. If you have questions, contact the admins of this instance.}}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because your {product_name} account has been inactive for a long time.',
	},
	account_deletion_scheduled_requested: {
		subject: 'Your {product_name} account will be deleted on {deletion_date}',
		intro: "As you asked, we'll delete your {product_name} account on {deletion_date}.",
		note: "{reply, select, yes {To keep it, sign in before then. If you didn't ask for this, reply to this email.} other {To keep it, sign in before then. If you didn't ask for this, contact the admins of this instance.}}",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because the deletion of your {product_name} account was requested.',
	},
	bulk_message_deletion_completed: {
		subject: 'We finished deleting your {product_name} messages',
		intro:
			'We finished deleting your messages. We removed {message_count, plural, =0 {0 messages} one {# message} other {# messages}} from {channel_count, plural, =0 {0 places} one {# place} other {# places}}.',
		note: "{reply, select, yes {If you didn't ask for this, change your password now and reply to this email.} other {If you didn't ask for this, change your password now and contact the admins of this instance.}}",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because a message deletion was requested for your {product_name} account.',
	},
	dsa_report_resolved: {
		subject: 'We reviewed your {product_name} report',
		intro:
			"{outcome, select, removed {We removed it because it broke our rules.} restricted {The account broke our rules, and we took action on it. To protect everyone's privacy, we don't share which action.} action_taken {It broke our rules, and we took action. To protect everyone's privacy, we don't share which action.} no_violation {{concern, select, self_harm {Thanks for looking out for them. Our team reviewed it. Talking about feeling low or unsafe doesn't break our rules, so we didn't remove anything, but we may send the person support resources. We never share who sent a report. If you think someone is in immediate danger, contact your local emergency number.} other {Our team reviewed it and found it doesn't go against our rules, so we didn't take action on it. A report can still lead to other steps, such as sending the person support resources. We never share who sent a report.}}} support_offered {{concern, select, self_harm {Thanks for looking out for them. Our team sent them support resources. We didn't remove anything. We never share who sent a report. If you think someone is in immediate danger, contact your local emergency number.} other {Our team sent the person support resources. We didn't remove anything. We never share who sent a report.}}} other {We closed your report.}}",
		about:
			'{target, select, message_community {You reported a message in #{channelName} in "{communityName}" on {reportedAt, date, long}.} message_dm {You reported a message in a direct message on {reportedAt, date, long}.} message {You reported a message on {reportedAt, date, long}.} user {You reported the account "{username}" on {reportedAt, date, long}.} community {You reported the community "{communityName}" on {reportedAt, date, long}.} other {You sent us a report on {reportedAt, date, long}.}}',
		thanks:
			'{outcome, select, removed {Thanks for reporting it. Reports like yours help keep {product_name} safe for everyone.} restricted {Thanks for reporting it. Reports like yours help keep {product_name} safe for everyone.} action_taken {Thanks for reporting it. Reports like yours help keep {product_name} safe for everyone.} support_offered {Thanks for letting us know. Please keep reporting anything that worries you.} other {Thanks for letting us know. Please keep reporting anything that worries you, even if it turns out to be within our rules.}}',
		report_label: 'Report ID',
		comment_label: 'Note from our team',
		note: '{reply, select, yes {If you disagree, reply to this email within 60 days.} other {{appeals_email, select, null {} other {If you disagree, email <mail>{appeals_email}</mail> within 60 days and include the report ID.}}}}{appeals_email, select, null {} other { In the EU, you can also go to a certified <dsa>out-of-court dispute settlement body</dsa> or complain to the Digital Services Coordinator in your country.}}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you submitted a Digital Services Act report on {product_name}.',
	},
	dsa_report_verification: {
		subject: 'Your {product_name} code for a DSA report',
		intro: 'Use this code to send your Digital Services Act report to {product_name}.',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "If you didn't ask for this, you can ignore this email.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} safety team',
		footer_reason:
			'You received this email because this address was entered on a Digital Services Act report form on {product_name}.',
	},
	email_change_new: {
		subject: 'Confirm your new {product_name} email address',
		intro: 'Enter this code in the app to confirm your new email address.',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "If you didn't ask for this, you can ignore this email.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because this address was entered as the new email for a {product_name} account.',
	},
	email_change_original: {
		subject: 'Confirm your {product_name} email change',
		intro: 'Enter this code in the app to change the email address on your {product_name} account.',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "If you didn't ask for this, change your password now.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because someone asked to change the email address on your {product_name} account.',
	},
	email_change_revert: {
		subject: 'Your {product_name} email address was changed',
		intro: 'The email address on your {product_name} account was changed.',
		new_email_label: 'New email address',
		lead: "If you didn't do this, click the button below to undo the change and secure your account.",
		cta: 'Undo and secure my account',
		note: "This brings back your previous email address, signs you out everywhere, turns off two-factor authentication and asks you to set a new password.\nIf you made this change, you don't need to do anything or reply to this email.",
		signoff: 'The {product_name} safety team',
		footer_reason:
			'You received this email because it was the email address on your {product_name} account before the change.',
	},
	email_verification: {
		subject: 'Confirm your {product_name} email address',
		intro: 'Click the button below to confirm your email address and finish setting up your {product_name} account.',
		cta: 'Confirm email address',
		expiry: 'This link expires in 24 hours.',
		note: "If you didn't create a {product_name} account, you can ignore this email.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because this address was used for a {product_name} account.',
	},
	email_verification_code: {
		subject: 'Your {product_name} email confirmation code',
		intro: 'Enter this code in the app to confirm your email address.',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "Don't share this code with anyone. {product_name} staff will never ask for it. If you didn't add this email address to an account, you can ignore this email.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because this address was added to a {product_name} account.',
	},
	enforcement_ended: {
		subject:
			'{outcome, select, reversed {We reversed a decision about your {product_name} account} other {A restriction on your {product_name} account has ended}}',
		intro:
			"{outcome, select, reversed {{decision_id, select, null {We looked again at a decision about your account and reversed it.} other {We looked again at decision {decision_id} and reversed it.}} We're sorry for the trouble.} other {{decision_id, select, null {We lifted the restriction on your account.} other {We lifted the restriction from decision {decision_id}.}}}}{restores_access, select, yes { You can sign in and use {product_name} again.} other {}}",
		statement: '{statement, select, null {} other {Note from our team: {statement}}}',
		content_removed: "{content_removed, select, yes {Content we removed can't be restored.} other {}}",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because a decision about your {product_name} account changed.',
	},
	enforcement_notice: {
		subject:
			'{neutral, select, yes {An update about your {product_name} account} other {{kind_label, select, warning {A warning about your {product_name} account} suspension {Your {product_name} account is suspended} ban {Your {product_name} account is banned} closure {Your {product_name} account is closed} feature_limit {Some features are limited on your {product_name} account} content_removal {We removed messages you sent on {product_name}} profile_reset {We reset parts of your {product_name} profile} community_removal {We removed your community on {product_name}} bot {An update about your bot on {product_name}} other {An update about your {product_name} account}}}}',
		intro: '{summary}',
		effects: '{effects}',
		rule_label: 'Rule',
		decision_label: 'Decision ID',
		why_title: 'Why',
		why_body: '{facts}',
		statement: '{statement, select, null {} other {Note from our team: {statement}}}',
		how_title: 'How we decided',
		how_body: '{how_we_decided}',
		appeal_title: 'How to appeal',
		appeal_body:
			'{appeals_email, select, null {} other {{reply, select, yes {If you think we got this wrong, reply to this email by {appeal_deadline}.} other {If you think we got this wrong, email <mail>{appeals_email}</mail> by {appeal_deadline} and include the decision ID.}} Appeals are free, and a person reviews each one.}}',
		redress: '{redress, select, null {} other {{redress}}}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because we made a decision about your {product_name} account.',
	},
	gift_chargeback_notification: {
		subject: 'We removed the perks from a {product_name} gift you redeemed',
		intro: 'The payment for a gift code you redeemed was reversed, so we removed the perks it added to your account.',
		note: '{reply, select, yes {If you think this is a mistake, reply to this email and tell us what you know about the gift code.} other {If you think this is a mistake, contact the admins of this instance and tell them what you know about the gift code.}}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because perks were removed from your {product_name} account.',
		billing_resumed:
			'Because the gift was removed, your {plan, select, yearly {yearly} other {monthly}} {premiumName} subscription is billed again from today. You\'ll get a separate receipt for the charge. You can cancel any time under "Manage subscription".',
		manage_cta: 'Manage your subscription',
	},
	harvest_completed: {
		subject: 'Your {product_name} data export is ready',
		intro: 'Your {product_name} data export is ready to download.',
		messages_label: 'Messages',
		messages: '{totalMessages, number}',
		size_label: 'File size',
		size: '{fileSizeMB, number} MB',
		cta: 'Download your data',
		expiry: 'Download it before {expiresAt, date, long}.',
		note: "{reply, select, yes {If you didn't ask for this export, change your password now and reply to this email.} other {If you didn't ask for this export, change your password now and contact the admins of this instance.}}",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because a data export was requested for your {product_name} account.',
	},
	inactivity_warning: {
		subject: 'Sign in to keep your {product_name} account',
		intro:
			"Your {product_name} account has been inactive since {lastActiveDate, date, long}. Sign in before {deletionDate, date, long}, or we'll delete it.",
		cta: 'Sign in to {product_name}',
		note: '{reply, select, yes {If you used {product_name} recently, reply to this email.} other {If you used {product_name} recently, contact the admins of this instance.}}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because your {product_name} account has been inactive for a long time.',
	},
	ip_authorization: {
		subject: 'Authorize a {product_name} sign-in from a new IP address',
		intro: 'Someone tried to sign in to your {product_name} account from a new IP address.',
		ip_label: 'IP address',
		location_label: 'Location',
		lead: 'If it was you, click the button below to authorize this IP address and finish signing in.',
		cta: 'Authorize this IP address',
		expiry: 'This link expires in 30 minutes.',
		note: "If it wasn't you, change your password now.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because someone tried to sign in to your {product_name} account from a new IP address.',
	},
	mfa_backup_codes_view: {
		subject: 'Confirm access to your {product_name} backup codes',
		intro: 'Enter this code in the app to view your {product_name} backup codes.',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "If you didn't ask for this, someone may have access to your account. Change your password now.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because someone asked to view the backup codes on your {product_name} account.',
	},
	password_change_verification: {
		subject: 'Confirm your {product_name} password change',
		intro: 'Enter this code in the app to change your {product_name} password.',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "If you didn't ask for this, someone may have access to your account. Change your password now and turn on two-factor authentication.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because someone asked to change the password on your {product_name} account.',
	},
	password_reset: {
		subject: 'Reset your {product_name} password',
		intro: 'You asked to reset your {product_name} password. Click the button below to set a new one.',
		ip_label: 'IP address',
		location_label: 'Location',
		cta: 'Set a new password',
		expiry: 'This link expires in 1 hour.',
		note: "If you didn't ask for this, you can ignore this email.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because a password reset was requested for your {product_name} account.',
	},
	payment_dispute_warning: {
		subject: 'About your payment dispute on {product_name}',
		intro:
			'You disputed your {premiumName} payment with your bank or card company. A person on our team checked the dispute against our terms and found it unjustified.',
		order_number_label: 'Order number',
		order_date_label: 'Order date',
		order_date_value: '{orderDate, date, long}',
		amount_label: 'Amount disputed',
		currency_label: 'Currency',
		ground_label: 'Ground',
		ground: 'Terms of service',
		deadline_label: 'Withdraw the dispute before',
		deadline_value: '{warningDate, date, long}',
		deadline_body:
			"If the dispute isn't withdrawn before {warningDate, date, long} and it ends with the money returned to you, we'll permanently delete your {product_name} account. A deleted account can't be restored. If we close your account, you also can't create or use other {product_name} accounts.",
		why_title: 'Why we found it unjustified',
		why_body:
			'You or someone you allowed made the payment, we charged the right amount, {premiumName} was provided as described, we had not refunded the payment, and the withdrawal period had ended when you disputed it.',
		next_title: 'What happens now',
		next_body:
			"If you made this payment, you can ask your bank or card company to withdraw the dispute. If the dispute is withdrawn or closes without the money going back to you, nothing happens to your account. Until the dispute closes, you can't buy anything on {product_name}.{privacy_email, select, null {} other { You can ask for a copy of your data anytime by writing to <mail>{privacy_email}</mail>.}}",
		appeal_title: 'If you think we got this wrong',
		appeal_body_v2:
			"{reply, select, yes {Reply to this email within 60 days and tell us why you disagree. It's free, and a person on our team reads and decides your appeal.} other {{appeals_email, select, null {Contact the admins of this instance and tell them why.} other {Write to <mail>{appeals_email}</mail> and tell us why.}}}} If the dispute was justified, we take no action against your account.",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because of a payment dispute about your {product_name} account.',
	},
	plutonium_cancellation_confirmation: {
		subject: "We've received your {product_name} {premiumName} cancellation",
		heading: 'Cancellation received',
		preheader: 'You keep {premiumName} until {endsAt, date, long}',
		intro:
			'We received your request to cancel your {plan, select, yearly {yearly} other {monthly}} {premiumName} subscription on {receivedFormatted}.',
		ends_line: "You keep {premiumName} until {endsAt, date, long}. Your subscription then ends and won't renew.",
		charge_line:
			"{unpaid, select, yes {One invoice for {unpaidFormatted} is still unpaid. Canceling doesn't remove it, and we'll keep trying to collect it.} other {We won't charge you again.}}",
		lead: 'Changed your mind? You can resume your subscription under "Manage subscription" before {endsAt, date, long}.',
		cta: 'Manage your subscription',
		reference_line: 'Reference: {reference}',
		seller: 'Seller: {sellerLine}, {sellerAddress}, <mail>{sellerEmail}</mail>',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you canceled your {premiumName} subscription.',
	},
	plutonium_card_expiring: {
		subject: 'Your card expires before your next {product_name} {premiumName} payment',
		heading: 'Update your card',
		preheader:
			'{branded, select, yes {Your {brand} ending in {last4}} other {Your card ending in {last4}}} expires soon',
		intro:
			'{branded, select, yes {Your {brand} ending in {last4}} other {Your card ending in {last4}}} expires at the end of {expiryFormatted}. Your next payment of {tax, select, yes {{amountFormatted}} other {{amountFormatted}, plus any tax that applies,}} is due on {chargeAt, date, long}.',
		lead: 'Update your card before then so your subscription keeps working.',
		cta: 'Update your payment method',
		seller: 'Seller: {sellerLine}, {sellerAddress}, <mail>{sellerEmail}</mail>',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because a card you use for {premiumName} is about to expire.',
	},
	plutonium_ended_unpaid: {
		subject: 'Your {product_name} {premiumName} subscription has ended',
		heading: 'Your subscription has ended',
		preheader: "We couldn't collect the payment for your {premiumName} subscription",
		intro: "Your {premiumName} subscription has ended because we couldn't collect the renewal payment.",
		owed_line:
			"{owed, select, none {You don't owe anything for this invoice.} stopped {We've stopped trying to collect this invoice.} open {The invoice for {amountFormatted} is still unpaid.} other {}}",
		lead: 'You can subscribe again any time.',
		cta: 'Get {premiumName}',
		seller: 'Seller: {sellerLine}, {sellerAddress}, <mail>{sellerEmail}</mail>',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because your {premiumName} subscription ended.',
	},
	plutonium_gift_applied: {
		subject: 'Your gift has been added to your {product_name} {premiumName} subscription',
		heading: 'Gift added',
		preheader: "You won't be charged until {trialEnd, date, long}",
		intro:
			"Your gifted time has been added. You won't be charged for your {plan, select, yearly {yearly} other {monthly}} {premiumName} subscription until {trialEnd, date, long}.",
		charge_line:
			"{method, select, card {On {trialEnd, date, long} we'll charge {tax, select, yes {{amountFormatted}} other {{amountFormatted}, plus any tax that applies,}} to your {brand} ending in {last4}, and your subscription renews every {plan, select, yearly {year} other {month}} until you cancel.} plain_card {On {trialEnd, date, long} we'll charge {tax, select, yes {{amountFormatted}} other {{amountFormatted}, plus any tax that applies,}} to your card ending in {last4}, and your subscription renews every {plan, select, yearly {year} other {month}} until you cancel.} named {On {trialEnd, date, long} we'll charge {tax, select, yes {{amountFormatted}} other {{amountFormatted}, plus any tax that applies,}} using {methodName}, and your subscription renews every {plan, select, yearly {year} other {month}} until you cancel.} other {On {trialEnd, date, long} we'll charge {tax, select, yes {{amountFormatted}} other {{amountFormatted}, plus any tax that applies,}} to your saved payment method, and your subscription renews every {plan, select, yearly {year} other {month}} until you cancel.}}",
		lead: 'You can cancel any time before then under "Manage subscription".',
		cta: 'Manage your subscription',
		seller: 'Seller: {sellerLine}, {sellerAddress}, <mail>{sellerEmail}</mail>',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you redeemed a {premiumName} gift.',
	},
	plutonium_payment_failed: {
		subject:
			"{reason, select, action_required {Confirm your {product_name} {premiumName} payment} other {Your {product_name} {premiumName} payment didn't go through}}",
		heading:
			"{reason, select, action_required {Your bank needs you to confirm a payment} other {Your {premiumName} payment didn't go through}}",
		preheader:
			"{reason, select, action_required {Confirm {amountFormatted} for {premiumName}} other {We couldn't charge {amountFormatted} for {premiumName}}}",
		intro:
			"{reason, select, action_required {Your bank wants you to confirm the renewal payment for your {premiumName} subscription.} other {We couldn't charge the renewal payment for your {premiumName} subscription.}} {access, select, yes {You keep {premiumName} until {accessEndsAt, date, long}.} other {}}",
		date_label: 'Payment attempted',
		date_value: '{attemptedAt, date, long}',
		amount_label: 'Amount',
		manage_link: 'Update your payment method under "Manage subscription"',
		note: '{reply, select, yes {If you need help, reply to this email.} other {If you need help, contact the admins of this instance.}}',
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because a payment for your {premiumName} subscription on {product_name} needs your attention.',
		reminder_subject: 'Reminder to confirm your payment for {premiumName}',
		intro_change:
			"{reason, select, action_required {Your bank wants you to confirm the payment for the change to your {premiumName} subscription.} other {We couldn't charge the payment for the change to your {premiumName} subscription.}} {access, select, yes {You keep {premiumName} until {accessEndsAt, date, long}.} other {}}",
	},
	plutonium_payment_receipt: {
		subject:
			'{gift, select, yes {Your {product_name} {premiumName} gift receipt} other {Your {product_name} {premiumName} receipt}}',
		heading: '{gift, select, yes {Receipt for your {premiumName} gift} other {Receipt for {premiumName}}}',
		preheader: '{amountFormatted} paid for {premiumName}',
		intro:
			'{document, select, yes {{gift, select, yes {Thank you for buying a {premiumName} gift.} other {Thank you for your payment.}}} other {{gift, select, yes {Thank you for buying a {premiumName} gift. This email is your receipt.} other {Thank you for your payment. This email is your receipt.}}}}',
		document_attached:
			'{business, select, yes {Your invoice {documentNumber} is attached to this email as a PDF.} other {Your receipt {documentNumber} is attached to this email as a PDF.}}',
		invoice_label: 'Invoice number',
		date_label: 'Payment date',
		date_value: '{paidAt, date, long}',
		product_label: 'Product',
		product_value:
			'{plan, select, monthly {{premiumName}, monthly} yearly {{premiumName}, yearly} gift_1_month {{premiumName} gift, 1 month} gift_1_year {{premiumName} gift, 1 year} other {{premiumName}}}',
		six_month_gift_product_value: '{premiumName} gift, 6 months',
		period_label: 'Period',
		period_value: '{periodStart, date, long} to\n{periodEnd, date, long}',
		total_label: 'Total',
		tax_included: 'Includes {taxFormatted} tax',
		tax_added: '{taxFormatted} tax added to the price',
		reverse_charge: 'No VAT was charged because reverse charge applies. The invoice has the details.',
		credit_label: 'Credit applied',
		paid_label: 'Amount paid',
		gift_note:
			'Your gift link is in your settings under "Gifts". Copy it there and send it to the person you want to give {premiumName} to. Anyone with the link can redeem it.',
		held_gift_note:
			'{giftCount, plural, =1 {Your gift is waiting in your settings under "Gifts". Send it to someone from there when you\'re ready.} other {Your # gifts are waiting in your settings under "Gifts". Send them to people from there when you\'re ready.}}',
		quantity_label: 'Quantity',
		quantity_value: '{giftCount, number}',
		plan_title: '{gift, select, yes {Your gift} other {Your subscription}}',
		plan_body:
			'{renewal, select, month {{premiumName} renews every month at {renewalFormatted}{renewalTax, select, included { including tax} added { plus tax} other {}} until you cancel. You can cancel at any time under "Manage subscription" on the {premiumName} page, and you keep {premiumName} until the end of the period you paid for.} year {{premiumName} renews every year at {renewalFormatted}{renewalTax, select, included { including tax} added { plus tax} other {}} until you cancel. You can cancel at any time under "Manage subscription" on the {premiumName} page, and you keep {premiumName} until the end of the period you paid for.} other {This gift is a one-time purchase. It doesn\'t renew, and nothing more is charged.}}',
		consent_title: 'Starting right away',
		consent_body:
			'On {consentAt, date, long} you asked for {premiumName} to start right away. You also confirmed that you can still withdraw for a full refund until your withdrawal period ends.',
		consent_body_pro_rata:
			"{gift, select, yes {On {consentAt, date, long} you asked for this {premiumName} gift to start as soon as it's redeemed. You also confirmed that if you withdraw within 14 days, you get everything back if the code hasn't been redeemed, and otherwise you pay for the days the recipient had {premiumName} and get the rest back.} other {On {consentAt, date, long} you asked for {premiumName} to start right away. You also confirmed that if you withdraw within 14 days, you pay for the days you had {premiumName} and get the rest back, and that you can no longer withdraw once it has been fully provided.}}",
		withdrawal_title: 'Right of withdrawal',
		withdrawal_body:
			"You can withdraw from this purchase until {withdrawalEndsAt, date, long} and get a full refund. To withdraw, reply to this email or write to <mail>{sellerEmail}</mail> and tell us that you withdraw. You can use the form below, but you don't have to.",
		withdrawal_body_pro_rata:
			'You can withdraw from this purchase until {withdrawalEndsAt, date, long}. {gift, select, yes {If the code hasn\'t been redeemed, we refund everything you paid. If it has, we refund what you paid less the share for the days the recipient had {premiumName}.} other {If you do, we refund what you paid less the share for the days you had {premiumName}. An automatic renewal of the same plan doesn\'t start a new withdrawal period.}} To withdraw, use "Withdraw from contract here" on the {premiumName} page in "User settings", or reply to this email or write to <mail>{sellerEmail}</mail> and tell us that you withdraw. You can use the form below, but you don\'t have to.',
		withdrawal_body_brazil:
			"You can withdraw from this purchase until 23:59 Acre time (UTC-5) on {withdrawalEndsAt, date, long} and get back everything you paid. To withdraw, reply to this email or write to <mail>{sellerEmail}</mail> and tell us that you withdraw. You can use the form below, but you don't have to.{gift, select, yes {} other { An automatic renewal of the same plan doesn't start a new withdrawal period.}}",
		withdrawal_note:
			"The refund button in the app works for 3 days after a payment. It's an extra on top of your right of withdrawal and doesn't replace it.",
		form_title: 'Withdrawal form',
		form_body:
			'To Fluxer Platform AB, {sellerAddress}, <mail>{sellerEmail}</mail>:\nI withdraw from my contract for {premiumName}, bought on {paidAt, date, long}.\nInvoice number: {invoiceNumber}\nName:\nAddress:\nDate:\nSignature (only on paper):',
		seller: '{sellerDetails} Write to us at {sellerAddress} or email <mail>{sellerEmail}</mail>.',
		seller_short: 'Seller: {sellerLine}, {sellerAddress}, <mail>{sellerEmail}</mail>',
		manage_link: 'Manage your subscription',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you paid for {premiumName} on {product_name}.',
	},
	plutonium_refund_receipt: {
		subject: 'Your {product_name} {premiumName} refund',
		heading: 'Refund of {amountFormatted}',
		preheader: '{amountFormatted} refunded for {premiumName}',
		intro:
			'{partial, select, yes {We refunded {amountFormatted}, part of your payment, to the card or account you paid with.} other {We refunded {amountFormatted} to the card or account you paid with.}} It usually takes 5 to 10 business days to show up, depending on your bank.',
		invoice_label: 'Invoice number',
		date_label: 'Refund date',
		date_value: '{refundedAt, date, long}',
		product_label: 'Product',
		product_value:
			'{plan, select, monthly {{premiumName}, monthly} yearly {{premiumName}, yearly} gift_1_month {{premiumName} gift, 1 month} gift_1_year {{premiumName} gift, 1 year} other {{premiumName}}}',
		six_month_gift_product_value: '{premiumName} gift, 6 months',
		original_label: 'Original payment',
		original_value: '{paidFormatted} on {paidAt, date, long}',
		refund_label: 'Refunded',
		credit_note_label: 'Credit note number',
		credit_note_attached: 'The credit note for this refund is attached to this email as a PDF.',
		note: '{reply, select, yes {Questions about this refund? Reply to this email.} other {If you have questions about this refund, contact the admins of this instance.}}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because a {premiumName} payment on {product_name} was refunded.',
		ended_line:
			"We received your refund request on {requestedFormatted}. The refund also canceled your {premiumName} subscription. It has ended and won't renew. Reference: {reference}.",
	},
	plutonium_renewal_notice: {
		subject:
			'{gift, select, yes {Your gifted {product_name} {premiumName} time ends on {giftEndsAt, date, long}} other {{annual, select, yes {Your yearly reminder about your {product_name} {premiumName} subscription} other {Your {product_name} {premiumName} subscription renews on {chargeAt, date, long}}}}}',
		heading:
			'{gift, select, yes {Your gifted time ends soon} other {{annual, select, yes {Your yearly renewal reminder} other {Your subscription renews soon}}}}',
		preheader: 'Your {premiumName} subscription renews on {chargeAt, date, long}',
		annual_line:
			'This is your yearly reminder that your monthly {premiumName} subscription renews automatically every month until you cancel.',
		gift_line:
			'Your gifted time ends on {giftEndsAt, date, long}. After that, your {plan, select, yearly {yearly} other {monthly}} {premiumName} subscription renews automatically unless you cancel before then.',
		intro:
			'Your {plan, select, yearly {yearly} other {monthly}} {premiumName} subscription renews automatically on {chargeAt, date, long} unless you cancel before then.',
		charge_line:
			"{method, select, card {On {chargeAt, date, long} we'll charge {tax, select, yes {{nextFormatted}} other {{nextFormatted}, plus any tax that applies,}} to your {brand} ending in {last4}.} plain_card {On {chargeAt, date, long} we'll charge {tax, select, yes {{nextFormatted}} other {{nextFormatted}, plus any tax that applies,}} to your card ending in {last4}.} named {On {chargeAt, date, long} we'll charge {tax, select, yes {{nextFormatted}} other {{nextFormatted}, plus any tax that applies,}} using {methodName}.} other {On {chargeAt, date, long} we'll charge {tax, select, yes {{nextFormatted}} other {{nextFormatted}, plus any tax that applies,}} to your saved payment method.}}",
		year_line: 'The charge on {yearStartsAt, date, long} starts your next year of {premiumName}.',
		after_line:
			'{differs, select, yes {After that, the price is {tax, select, yes {{regularFormatted}} other {{regularFormatted}, plus any tax that applies,}} every {plan, select, yearly {year} other {month}}.} other {After that, you pay {tax, select, yes {{regularFormatted}} other {{regularFormatted}, plus any tax that applies,}} every {plan, select, yearly {year} other {month}} until you cancel.}}',
		box: 'To stop the renewal, cancel before {cancelByFormatted}.',
		cta: 'Manage your subscription',
		keep_line: "If you cancel, you keep {premiumName} until {chargeAt, date, long} and we won't charge you again.",
		seller: 'Seller: {sellerLine}, {sellerAddress}, <mail>{sellerEmail}</mail>',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because your {premiumName} subscription renews automatically.',
	},
	reauth_code: {
		subject: 'Your {product_name} confirmation code',
		intro: "Enter this code in the app to confirm it's you before you change your account.",
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "Don't share this code with anyone. {product_name} staff will never ask for it. If you didn't ask for it, someone may be using your account. Sign out of every session and check your account security.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because a change to your {product_name} account asked for a confirmation code.',
	},
	registration_approved: {
		subject: 'Your {product_name} account is approved',
		intro: 'Your sign-up on {product_name} was approved. You can sign in now.',
		cta: 'Sign in to {product_name}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because this address was used for a {product_name} account.',
	},
	registration_pending: {
		subject: 'New sign-ups are waiting for approval on {product_name}',
		intro: 'New accounts on {product_name} are waiting for approval.',
		cta: 'Review pending registrations',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you can approve new accounts on {product_name}.',
	},
	report_received: {
		subject: 'We received your {product_name} report',
		intro:
			'We received your Digital Services Act report about {targetKind, select, message {a message} user {an account} guild {a community} other {content}} on {product_name}.',
		report_label: 'Report ID',
		next: "We'll email you at this address once we decide.",
		signoff: 'The {product_name} safety team',
		footer_reason: 'You received this email because you submitted a Digital Services Act report on {product_name}.',
	},
	report_resolved: {
		subject: 'We reviewed your {product_name} report',
		intro:
			"{outcome, select, removed {We removed it because it broke our rules.} restricted {The account broke our rules, and we took action on it. To protect everyone's privacy, we don't share which action.} action_taken {It broke our rules, and we took action. To protect everyone's privacy, we don't share which action.} no_violation {{concern, select, self_harm {Thanks for looking out for them. Our team reviewed it. Talking about feeling low or unsafe doesn't break our rules, so we didn't remove anything, but we may send the person support resources. We never share who sent a report. If you think someone is in immediate danger, contact your local emergency number.} other {Our team reviewed it and found it doesn't go against our rules, so we didn't take action on it. A report can still lead to other steps, such as sending the person support resources. We never share who sent a report.}}} support_offered {{concern, select, self_harm {Thanks for looking out for them. Our team sent them support resources. We didn't remove anything. We never share who sent a report. If you think someone is in immediate danger, contact your local emergency number.} other {Our team sent the person support resources. We didn't remove anything. We never share who sent a report.}}} other {We closed your report.}}",
		about:
			'{target, select, message_community {You reported a message in #{channelName} in "{communityName}" on {reportedAt, date, long}.} message_dm {You reported a message in a direct message on {reportedAt, date, long}.} message {You reported a message on {reportedAt, date, long}.} user {You reported the account "{username}" on {reportedAt, date, long}.} community {You reported the community "{communityName}" on {reportedAt, date, long}.} other {You sent us a report on {reportedAt, date, long}.}}',
		thanks:
			'{outcome, select, removed {Thanks for reporting it. Reports like yours help keep {product_name} safe for everyone.} restricted {Thanks for reporting it. Reports like yours help keep {product_name} safe for everyone.} action_taken {Thanks for reporting it. Reports like yours help keep {product_name} safe for everyone.} support_offered {Thanks for letting us know. Please keep reporting anything that worries you.} other {Thanks for letting us know. Please keep reporting anything that worries you, even if it turns out to be within our rules.}}',
		report_label: 'Report ID',
		comment_label: 'Note from our team',
		note: '{reply, select, yes {If you disagree, reply to this email within 60 days.} other {{appeals_email, select, null {} other {If you disagree, email <mail>{appeals_email}</mail> within 60 days and include the report ID.}}}}{appeals_email, select, null {} other { In the EU, you can also go to a certified <dsa>out-of-court dispute settlement body</dsa> or complain to the Digital Services Coordinator in your country.}}',
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you submitted a report on {product_name}.',
	},
	self_deletion_scheduled: {
		subject: 'Your {product_name} account will be deleted on {deletionDate, date, long}',
		intro: "As you asked, we'll delete your {product_name} account on {deletionDate, date, long}.",
		note: "If you didn't ask for this, sign in before then to cancel it, and change your password.\nIf you did, you don't need to do anything or reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because you asked to delete your {product_name} account.',
	},
	sign_in_code: {
		subject: 'Your {product_name} sign-in code',
		intro: 'Use this code to sign in to {product_name}.',
		location_label: 'Requested from',
		device_label: 'Device',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "Don't share this code with anyone. {product_name} staff will never ask for it. If you didn't try to sign in, you can ignore this email.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason: 'You received this email because someone asked to sign in to {product_name} with this address.',
	},
	sign_up_code: {
		subject: 'Your {product_name} sign-up code',
		intro: 'Use this code to finish creating your {product_name} account.',
		location_label: 'Requested from',
		device_label: 'Device',
		expiry: 'This code expires in {minutes, plural, one {# minute} other {# minutes}}.',
		note: "Don't share this code with anyone. {product_name} staff will never ask for it. If you didn't try to create an account, you can ignore this email.\nYou don't need to reply to this email.",
		signoff: 'The {product_name} team',
		footer_reason:
			'You received this email because someone asked to create a {product_name} account with this address.',
	},
	support_resources_dm: {
		subject: 'A message from the {product_name} team',
		intro:
			"{topic, select, suicide_self_harm {Hi {username}. {reason, select, concern {Someone was worried about you and asked us to check in.} other {We wanted to check in with you.}} If things feel hard right now, you don't have to go through it alone.} mental_health {Hi {username}. {reason, select, concern {Someone was worried about you and asked us to check in.} other {We wanted to check in with you.}} If you're having a hard time, talking to someone can help.} eating_disorders {Hi {username}. {reason, select, concern {Someone was worried about you and asked us to check in.} other {We wanted to check in with you.}} If food, eating or how you see your body feels hard right now, there are people who can help.} abuse {Hi {username}. {reason, select, concern {Someone was worried about you and asked us to check in.} other {We wanted to check in with you.}} If someone is hurting you or making you feel unsafe, it's not your fault, and there are people who can help.} child_exploitation {Hi {username}. We wanted to make sure you know where to get help. If someone has pressured you into sending pictures or doing things you didn't want to, it's not your fault. You won't get in trouble for asking for help.} substance_use {Hi {username}. {reason, select, concern {Someone was worried about you and asked us to check in.} other {We wanted to check in with you.}} If drugs or alcohol feel hard to manage, there are people who can help without judging you.} other {Hi {username}. {reason, select, concern {Someone was worried about you and asked us to check in.} other {We wanted to check in with you.}} If things feel hard right now, there are people who can help.}}",
		helplines_intro: 'Here are some places you can get support:',
		helpline_line:
			'**{name}**{phone, select, null {{sms, select, null {} other {: {keyword, select, null {text {sms}} other {text {keyword} to {sms}}}}}} other {: call {phone}{sms, select, null {} other {{keyword, select, null {, or text {sms}} other {, or text {keyword} to {sms}}}}}}}{open, select, always {, 24 hours} null {} other {, {hours}}}. {url}',
		helpline_link: '**{name}**: {url}',
		hours_join: '{first} and {second}',
		hours_every_day: 'every day {time}',
		hours_to_midnight: '{time} to midnight',
		emergency:
			"If you're in immediate danger, call {emergency, select, null {your local emergency number} other {{emergency}}} now.",
		no_reply: "You don't need to reply to this message.",
		signoff: 'The {product_name} team',
	},
} as const;
