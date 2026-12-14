// SPDX-License-Identifier: AGPL-3.0-or-later

import type {X509Certificate} from 'node:crypto';
import net from 'node:net';
import type {TLSSocket} from 'node:tls';
import type {DesktopInstanceCertificateDetails} from '@fluxer/desktop_ipc/src/InstanceCertificateContract';

const MIN_RSA_BITS = 2048;

const PINNED_CERTIFICATE_CHANGED_CODE = 'ERR_FLUXER_CERTIFICATE_CHANGED';
const CERTIFICATE_EXPIRED_CODE = 'CERT_HAS_EXPIRED';
const CERTIFICATE_NAME_MISMATCH_CODE = 'ERR_TLS_CERT_ALTNAME_INVALID';

export const UNTRUSTED_CERTIFICATE_CODES: ReadonlySet<string> = new Set([
	'UNABLE_TO_VERIFY_LEAF_SIGNATURE',
	'UNABLE_TO_GET_ISSUER_CERT',
	'UNABLE_TO_GET_ISSUER_CERT_LOCALLY',
	'SELF_SIGNED_CERT_IN_CHAIN',
	'DEPTH_ZERO_SELF_SIGNED_CERT',
	'CERT_UNTRUSTED',
]);

const CERTIFICATE_FAILURE_CODE =
	/^(?:CERT_|ERR_TLS_CERT_|UNABLE_TO_|SELF_SIGNED_|DEPTH_ZERO_|ERR_FLUXER_CERTIFICATE_)/u;

export function isCertificateFailure(error: unknown): boolean {
	const code = (error as NodeJS.ErrnoException | null)?.code;
	return typeof code === 'string' && CERTIFICATE_FAILURE_CODE.test(code);
}

export class PinnedCertificateError extends Error {
	public readonly code: string;

	public constructor(code: string, hostname: string) {
		super(`The certificate presented by ${hostname} is not the certificate trusted for it (${code})`);
		this.name = 'PinnedCertificateError';
		this.code = code;
	}
}

export function normalizeCertificateHost(hostname: string): string {
	return hostname
		.replace(/^\[(.*)\]$/u, '$1')
		.replace(/\.$/u, '')
		.toLowerCase();
}

export function describeCertificate(certificate: X509Certificate): DesktopInstanceCertificateDetails {
	return {
		fingerprint256: certificate.fingerprint256,
		subject: certificate.subject,
		issuer: certificate.issuer,
		validFrom: Date.parse(certificate.validFrom),
		validTo: Date.parse(certificate.validTo),
	};
}

export function isCertificateCurrentlyValid(certificate: X509Certificate, now: number): boolean {
	const validFrom = Date.parse(certificate.validFrom);
	const validTo = Date.parse(certificate.validTo);
	return Number.isFinite(validFrom) && Number.isFinite(validTo) && validFrom <= now && now <= validTo;
}

export function certificateMatchesHost(certificate: X509Certificate, hostname: string): boolean {
	const host = normalizeCertificateHost(hostname);
	if (net.isIP(host) !== 0) {
		return certificate.checkIP(host) !== undefined;
	}
	return certificate.checkHost(host, {subject: 'never', partialWildcards: false}) !== undefined;
}

export function hasStrongCertificateKey(certificate: X509Certificate): boolean {
	const key = certificate.publicKey;
	if (key.asymmetricKeyType === 'rsa') {
		return (key.asymmetricKeyDetails?.modulusLength ?? 0) >= MIN_RSA_BITS;
	}
	return key.asymmetricKeyType === 'ec' || key.asymmetricKeyType === 'ed25519';
}

export function verifyPinnedPeer(
	socket: TLSSocket,
	fingerprint256: string,
	hostname: string,
	now: number = Date.now(),
): PinnedCertificateError | null {
	if (socket.authorized) {
		return null;
	}
	const peer = socket.getPeerX509Certificate();
	if (peer === undefined || peer.fingerprint256 !== fingerprint256) {
		return new PinnedCertificateError(PINNED_CERTIFICATE_CHANGED_CODE, hostname);
	}
	if (!isCertificateCurrentlyValid(peer, now)) {
		return new PinnedCertificateError(CERTIFICATE_EXPIRED_CODE, hostname);
	}
	if (!certificateMatchesHost(peer, hostname)) {
		return new PinnedCertificateError(CERTIFICATE_NAME_MISMATCH_CODE, hostname);
	}
	return null;
}
