// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {readOptionalEnv} from '@app/api/utils/IntegerOptions';

export interface ContactEmails {
	appealsEmail: string | null;
	privacyEmail: string | null;
	safetyEmail: string | null;
	supportEmail: string | null;
}

function readSetting(name: string): string | null {
	if (Config.instance.selfHosted) return null;
	return readOptionalEnv(name)?.trim() || null;
}

export function resolveLegalAddress(): string | null {
	return readSetting('FLUXER_LEGAL_ADDRESS');
}

export function resolveContactEmails(): ContactEmails {
	return {
		appealsEmail: readSetting('FLUXER_CONTACT_APPEALS_EMAIL'),
		privacyEmail: readSetting('FLUXER_CONTACT_PRIVACY_EMAIL'),
		safetyEmail: readSetting('FLUXER_CONTACT_SAFETY_EMAIL'),
		supportEmail: readSetting('FLUXER_CONTACT_SUPPORT_EMAIL'),
	};
}
