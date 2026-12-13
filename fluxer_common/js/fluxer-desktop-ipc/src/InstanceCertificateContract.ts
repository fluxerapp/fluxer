// SPDX-License-Identifier: AGPL-3.0-or-later

export const DESKTOP_INSTANCE_CERTIFICATE_CHANNELS = Object.freeze({
	inspect: 'desktop-instance-certificate:inspect',
	trust: 'desktop-instance-certificate:trust',
	forget: 'desktop-instance-certificate:forget',
	list: 'desktop-instance-certificate:list',
} as const);

export const DesktopInstanceCertificateProblemKind = Object.freeze({
	UNTRUSTED: 'untrusted',
	CHANGED: 'changed',
	EXPIRED: 'expired',
	NAME_MISMATCH: 'name-mismatch',
	REJECTED: 'rejected',
} as const);

export type DesktopInstanceCertificateProblemKind =
	(typeof DesktopInstanceCertificateProblemKind)[keyof typeof DesktopInstanceCertificateProblemKind];

export interface DesktopInstanceCertificateDetails {
	readonly fingerprint256: string;
	readonly subject: string;
	readonly issuer: string;
	readonly validFrom: number;
	readonly validTo: number;
}

export interface DesktopInstanceCertificateProblem {
	readonly origin: string;
	readonly kind: DesktopInstanceCertificateProblemKind;
	readonly certificate: DesktopInstanceCertificateDetails;
	readonly trustedFingerprint256: string | null;
}

export interface DesktopTrustedInstanceCertificate {
	readonly origin: string;
	readonly certificate: DesktopInstanceCertificateDetails;
	readonly trustedAt: number;
}

export interface DesktopInstanceCertificateInspectRequest {
	readonly input: string;
}

export interface DesktopInstanceCertificateTrustRequest {
	readonly origin: string;
	readonly fingerprint256: string;
}

export interface DesktopInstanceCertificateTrustResult {
	readonly restartRequired: boolean;
}

export interface DesktopInstanceCertificateForgetRequest {
	readonly input: string;
}

export interface DesktopInstanceCertificateAPI {
	inspect: (request: DesktopInstanceCertificateInspectRequest) => Promise<DesktopInstanceCertificateProblem | null>;
	trust: (request: DesktopInstanceCertificateTrustRequest) => Promise<DesktopInstanceCertificateTrustResult>;
	forget: (request: DesktopInstanceCertificateForgetRequest) => Promise<void>;
	list: () => Promise<ReadonlyArray<DesktopTrustedInstanceCertificate>>;
}

export function isTrustableDesktopInstanceCertificateProblem(problem: DesktopInstanceCertificateProblem): boolean {
	return (
		problem.kind === DesktopInstanceCertificateProblemKind.UNTRUSTED ||
		problem.kind === DesktopInstanceCertificateProblemKind.CHANGED
	);
}
