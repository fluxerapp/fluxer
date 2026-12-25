// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceQUICTLSAuthenticationMode} from '../protocol/VoiceQUICTLS';

export type MediaEngineQUICTLSAuthentication =
	| {
			mode: typeof VoiceQUICTLSAuthenticationMode.CERTIFICATE_HASH;
			leafCertificateSHA256s: ReadonlyArray<Uint8Array>;
	  }
	| {mode: typeof VoiceQUICTLSAuthenticationMode.WEB_PKI};

export const VoiceProcessingMode = Object.freeze({
	VOICE: 'voice',
	STUDIO: 'studio',
	CUSTOM: 'custom',
} as const);

export type VoiceProcessingMode = (typeof VoiceProcessingMode)[keyof typeof VoiceProcessingMode];
