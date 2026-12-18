// SPDX-License-Identifier: AGPL-3.0-or-later

import {redactEmailAddresses} from '@pkgs/email/src/SmtpEmailProvider';

export type EmailBounceBucket =
	| 'no_such_user'
	| 'disabled_account'
	| 'inactive_account'
	| 'bad_domain'
	| 'suppressed'
	| 'sender'
	| 'policy'
	| 'mailbox_full'
	| 'temporary'
	| 'other';

const STORED_DETAILS_MAX_LENGTH = 300;

const ADDRESS_ERROR_BUCKETS: ReadonlySet<EmailBounceBucket> = new Set([
	'no_such_user',
	'disabled_account',
	'bad_domain',
]);

const SUPPRESSED = /DROP\[suppressed\]|\bsuppress(ed|ion)\b/i;
const SENDER =
	/unresolvable from header|invalid-from|from header domain|sender (address rejected: )?domain (not found|does not exist)|sender domain|tls (policy|connection)|failed to establish a tls|encryption needed/i;
const INACTIVE_ACCOUNT = /disableduser|(account|mailbox) .{0,40}is inactive|inactive user/i;
const DISABLED_ACCOUNT =
	/account (has been |is )?disabled|mailbox (is )?disabled|account (no longer exists|has been closed|deactivated)/i;
const NO_SUCH_USER =
	/does ?n[o']t exist|dosn.t exist|user unknown|unknown (user|recipient)|address unknown|no such (user|recipient|mailbox|person)|nosuchuser|mailbox not found|user not found|recipient not found|mailbox unavailable|invalid (mailbox|recipient)|recipient not available|no mailbox here|unrouteable/i;
const BAD_DOMAIN =
	/dns error|failed to resolve|domain name not found|nxdomain|no mx|host not found|domain (does not exist|not found)/i;
const PROTON_RECIPIENT_POLICY = /policy reasons related to the recipient/i;
const MAILBOX_FULL = /mailbox (is )?full|quota exceeded|over ?quota|insufficient (system )?storage|out of storage/i;
const POLICY = /spam|polic(y|ies)|block|blacklist|denylist|reputation|dmarc|not allowed|refused|prohibited/i;
const TEMPORARY =
	/try again|temporar|rate limit|at a rate|too many|throttl|greylist|deferred|resend your message later/i;
const ENHANCED_STATUS = /\b([245])\.(\d{1,3})\.(\d{1,3})\b(?!\.\d)/;
const FINAL_REASON = /\(([^()]*(?:\([^()]*\)[^()]*)*)\)\s*$/;

function bounceReason(details: string): string {
	return FINAL_REASON.exec(details)?.[1] ?? details;
}

function enhancedStatus(reason: string): string | null {
	const match = ENHANCED_STATUS.exec(reason);
	return match ? `${match[1]}.${match[2]}.${match[3]}` : null;
}

export function classifyBounce(details: string, responseCode?: number | null): EmailBounceBucket {
	const text = redactEmailAddresses(details);
	if (SUPPRESSED.test(text)) return 'suppressed';
	const reason = bounceReason(text);
	if (SENDER.test(reason)) return 'sender';
	const status = enhancedStatus(reason);
	if (responseCode != null && responseCode >= 400 && responseCode < 500) return 'temporary';
	if (status?.startsWith('4.')) return 'temporary';
	if (BAD_DOMAIN.test(reason)) return 'bad_domain';
	if (INACTIVE_ACCOUNT.test(reason)) return 'inactive_account';
	if (DISABLED_ACCOUNT.test(reason)) return 'disabled_account';
	if (NO_SUCH_USER.test(reason)) return 'no_such_user';
	if (status === '5.2.2' || MAILBOX_FULL.test(reason)) return 'mailbox_full';
	if (status === '5.6.0' && PROTON_RECIPIENT_POLICY.test(reason)) return 'disabled_account';
	if (TEMPORARY.test(reason)) return 'temporary';
	if (status?.startsWith('5.7.') || status === '5.6.0' || POLICY.test(reason)) return 'policy';
	if (status === '5.2.1') return 'inactive_account';
	if (status === '5.1.1' || status === '5.1.0' || status === '5.1.10') return 'no_such_user';
	if (status === '5.1.2' || status === '5.4.4') return 'bad_domain';
	return 'other';
}

export function isPermanentAddressError(bucket: EmailBounceBucket): boolean {
	return ADDRESS_ERROR_BUCKETS.has(bucket);
}

export function bounceDetailsForStorage(details: string): string | null {
	const text = details.replace(/\s+/g, ' ').trim();
	return text.length > 0 ? text.slice(0, STORED_DETAILS_MAX_LENGTH) : null;
}
