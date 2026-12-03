// SPDX-License-Identifier: AGPL-3.0-or-later

import type {APIConfig} from '@app/api/config/APIConfig';
import {DomainRoutedEmailProvider} from '@pkgs/email/src/DomainRoutedEmailProvider';
import type {IEmailProvider} from '@pkgs/email/src/EmailProviderTypes';
import {FailoverEmailProvider} from '@pkgs/email/src/FailoverEmailProvider';
import {SmtpEmailProvider} from '@pkgs/email/src/SmtpEmailProvider';

export function createEmailProvider(emailConfig: APIConfig['email']): IEmailProvider | null {
	if (!emailConfig.enabled) {
		return null;
	}
	switch (emailConfig.provider) {
		case 'smtp': {
			if (!emailConfig.smtp) return null;
			const primary = new SmtpEmailProvider({...emailConfig.smtp, relay: 'primary'});
			const {fallback} = emailConfig;
			if (!fallback) return primary;
			const withFailover = fallback.failover
				? new FailoverEmailProvider(
						primary,
						new SmtpEmailProvider({...fallback.smtp, relay: 'standby'}),
						emailConfig.smtp.host,
					)
				: primary;
			return fallback.domains.length > 0
				? new DomainRoutedEmailProvider(
						withFailover,
						new SmtpEmailProvider({...fallback.smtp, relay: 'fallback_domain'}),
						fallback.domains,
					)
				: withFailover;
		}
		default:
			return null;
	}
}
