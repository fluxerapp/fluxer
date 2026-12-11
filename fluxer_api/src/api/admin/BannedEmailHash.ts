// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHmac} from 'node:crypto';
import {Config} from '@app/api/Config';

const BANNED_EMAIL_HASH_KEY_LABEL = 'banned-email-v1';

export function isEmailDomainBan(email: string): boolean {
	return email.trim().startsWith('@');
}

export function hashBannedEmail(email: string): string {
	const key = createHmac('sha256', Config.auth.addressHashSecret).update(BANNED_EMAIL_HASH_KEY_LABEL).digest();
	return createHmac('sha256', key).update(email.trim().toLowerCase()).digest('base64url').slice(0, 22);
}

export function emailBanAuditMetadata(email: string): Map<string, string> {
	return isEmailDomainBan(email)
		? new Map([['email', email.trim().toLowerCase()]])
		: new Map([['email_hash', hashBannedEmail(email)]]);
}
