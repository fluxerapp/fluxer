// SPDX-License-Identifier: AGPL-3.0-or-later

import {getDesktopInstanceCertificates} from '@electron/main/DesktopInstanceCertificates';
import {desktopRuntimeAnchorOrigin} from '@electron/main/DesktopRuntimeDiscovery';
import {requirePrivilegedRendererDocumentSender} from '@electron/main/PrivilegedRendererDocuments';
import {
	DESKTOP_INSTANCE_CERTIFICATE_CHANNELS,
	type DesktopInstanceCertificateProblem,
	type DesktopInstanceCertificateTrustResult,
	type DesktopTrustedInstanceCertificate,
} from '@fluxer/desktop_ipc/src/InstanceCertificateContract';
import {isObjectLike} from '@fluxer/record_utils/src/RecordGuards';
import {ipcMain} from 'electron';

const MAX_INPUT_LENGTH = 2048;

class DesktopInstanceCertificateRequestError extends TypeError {
	public constructor(channel: string) {
		super(`Malformed ${channel} request`);
		this.name = 'DesktopInstanceCertificateRequestError';
	}
}

function requireString(request: unknown, field: string, channel: string): string {
	if (!isObjectLike(request)) {
		throw new DesktopInstanceCertificateRequestError(channel);
	}
	const value = request[field];
	if (typeof value !== 'string' || value.length === 0 || value.length > MAX_INPUT_LENGTH) {
		throw new DesktopInstanceCertificateRequestError(channel);
	}
	return value;
}

let registered = false;

export function registerDesktopInstanceCertificateHandlers(): void {
	if (registered) {
		return;
	}
	registered = true;
	const certificates = getDesktopInstanceCertificates();
	ipcMain.handle(
		DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.inspect,
		(event, request: unknown): DesktopInstanceCertificateProblem | null => {
			requirePrivilegedRendererDocumentSender(event, DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.inspect);
			const input = requireString(request, 'input', DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.inspect);
			return certificates.problemFor(desktopRuntimeAnchorOrigin(input));
		},
	);
	ipcMain.handle(
		DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust,
		async (event, request: unknown): Promise<DesktopInstanceCertificateTrustResult> => {
			requirePrivilegedRendererDocumentSender(event, DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust);
			const origin = requireString(request, 'origin', DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust);
			const fingerprint256 = requireString(request, 'fingerprint256', DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust);
			return {restartRequired: await certificates.trustOffered(origin, fingerprint256)};
		},
	);
	ipcMain.handle(DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.forget, async (event, request: unknown): Promise<void> => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.forget);
		const input = requireString(request, 'input', DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.forget);
		await certificates.forget(desktopRuntimeAnchorOrigin(input));
	});
	ipcMain.handle(
		DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.list,
		(event): ReadonlyArray<DesktopTrustedInstanceCertificate> => {
			requirePrivilegedRendererDocumentSender(event, DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.list);
			return certificates.list();
		},
	);
}

export function cleanupDesktopInstanceCertificateHandlers(): void {
	if (!registered) {
		return;
	}
	registered = false;
	for (const channel of Object.values(DESKTOP_INSTANCE_CERTIFICATE_CHANNELS)) {
		ipcMain.removeHandler(channel);
	}
}
