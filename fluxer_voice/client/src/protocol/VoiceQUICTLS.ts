// SPDX-License-Identifier: AGPL-3.0-or-later

export const VoiceQUICTLSAuthenticationMode = Object.freeze({
	CERTIFICATE_HASH: 'certificate_hash',
	WEB_PKI: 'web_pki',
} as const);

export type VoiceQUICTLSAuthenticationMode =
	(typeof VoiceQUICTLSAuthenticationMode)[keyof typeof VoiceQUICTLSAuthenticationMode];
