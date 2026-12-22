// SPDX-License-Identifier: AGPL-3.0-or-later

import {getDesktopInstanceCertificates} from '@electron/main/DesktopInstanceCertificates';
import {requireDesktopHTTPOrigin} from '@electron/main/DesktopOutboundHTTP';
import {desktopRuntimeAnchorOrigin} from '@electron/main/DesktopRuntimeDiscovery';
import {getDesktopLocalAppProtocol} from '@electron/main/LocalAppProtocol';
import {runtimePlanTrustedHTTPOrigins} from '@electron/main/LocalAppRuntimePlans';
import {requirePrivilegedRendererDocumentSender} from '@electron/main/PrivilegedRendererDocuments';
import {getTabsViewLookup, isTabsModeActive, tabsBindingFor} from '@electron/main/TabsViewLookup';
import {
	DESKTOP_INSTANCE_CERTIFICATE_CHANNELS,
	type DesktopInstanceCertificateProblem,
	type DesktopInstanceCertificateTrustResult,
	type DesktopTrustedInstanceCertificate,
} from '@fluxer/desktop_ipc/src/InstanceCertificateContract';
import {isOfficialInstanceHost, OFFICIAL_INSTANCE_HOSTS} from '@fluxer/instance_bootstrap/src/OfficialInstance';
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

interface PendingSignInOrigin {
	readonly origin: string;
	readonly generation: number;
	readonly instanceKey: string | null;
	readonly trusted: Set<string>;
}

const pendingSignInOrigins = new WeakMap<Electron.WebContents, PendingSignInOrigin>();

function planHosts(instanceKey: string): ReadonlySet<string> {
	const hosts = new Set<string>();
	const anchor = anchorHostname(instanceKey);
	if (anchor !== null) hosts.add(anchor);
	const plan = getDesktopLocalAppProtocol().findPlanForRoute(instanceKey);
	for (const origin of plan === null ? [] : runtimePlanTrustedHTTPOrigins(plan)) {
		hosts.add(new URL(requireDesktopHTTPOrigin(origin)).hostname);
	}
	return hosts;
}

function isOfficialHostname(hostname: string): boolean {
	return OFFICIAL_INSTANCE_HOSTS.some((host) => hostname === host || hostname.endsWith(`.${host}`));
}

function anchorHostname(instanceKey: string): string | null {
	try {
		return new URL(desktopRuntimeAnchorOrigin(instanceKey)).hostname.toLowerCase();
	} catch {
		return null;
	}
}

function isClaimedHost(origin: string, ownInstanceKey: string | null): boolean {
	const hostname = new URL(origin).hostname.toLowerCase();
	if (isOfficialHostname(hostname)) return ownInstanceKey === null || !isOfficialInstanceHost(ownInstanceKey);
	if (ownInstanceKey !== null && anchorHostname(ownInstanceKey) === hostname) return false;
	const lookup = getTabsViewLookup();
	return (
		lookup
			?.boundInstanceKeys()
			.some((instanceKey) => instanceKey !== ownInstanceKey && planHosts(instanceKey).has(hostname)) ?? false
	);
}

function currentPendingSignInOrigin(sender: Electron.WebContents): PendingSignInOrigin | null {
	const binding = tabsBindingFor(sender);
	const record = pendingSignInOrigins.get(sender) ?? null;
	if (binding === null || binding.state !== 'pending') return null;
	if (record === null || record.generation !== binding.generation || record.instanceKey !== binding.instanceKey) {
		pendingSignInOrigins.delete(sender);
		return null;
	}
	return record;
}

function notePendingSignInOrigin(sender: Electron.WebContents, origin: string): boolean {
	const binding = tabsBindingFor(sender);
	if (binding === null || binding.state !== 'pending') return false;
	if (isClaimedHost(origin, null)) {
		pendingSignInOrigins.delete(sender);
		return false;
	}
	const current = currentPendingSignInOrigin(sender);
	if (current?.origin !== origin) {
		pendingSignInOrigins.set(sender, {
			origin,
			generation: binding.generation,
			instanceKey: binding.instanceKey,
			trusted: current?.trusted ?? new Set(),
		});
	}
	return true;
}

function senderOrigins(sender: Electron.WebContents): ReadonlySet<string> | null {
	if (!isTabsModeActive()) return null;
	const binding = tabsBindingFor(sender);
	if (binding === null) return new Set();
	if (binding.state === 'pending') {
		const record = currentPendingSignInOrigin(sender);
		return new Set(record === null ? [] : [record.origin, ...record.trusted]);
	}
	const instanceKey = binding.instanceKey;
	const anchor = instanceKey === null ? null : anchorHostname(instanceKey);
	const plan = instanceKey === null ? null : getDesktopLocalAppProtocol().findPlanForRoute(instanceKey);
	if (anchor === null || plan === null) return new Set();
	return new Set(
		runtimePlanTrustedHTTPOrigins(plan)
			.map(requireDesktopHTTPOrigin)
			.filter((origin) => isWithinAnchor(origin, anchor) && !isClaimedHost(origin, instanceKey)),
	);
}

function isWithinAnchor(origin: string, anchor: string): boolean {
	const hostname = new URL(origin).hostname.toLowerCase();
	return hostname === anchor || hostname.endsWith(`.${anchor}`);
}

function senderMayTrust(sender: Electron.WebContents, origin: string): boolean {
	const normalized = requireDesktopHTTPOrigin(origin);
	if (!isTabsModeActive()) return true;
	const binding = tabsBindingFor(sender);
	if (binding?.state === 'pending') return currentPendingSignInOrigin(sender)?.origin === normalized;
	return senderOrigins(sender)?.has(normalized) ?? false;
}

function senderMayForget(sender: Electron.WebContents, origin: string): boolean {
	const normalized = requireDesktopHTTPOrigin(origin);
	if (!isTabsModeActive()) return true;
	const binding = tabsBindingFor(sender);
	if (binding?.state === 'pending') return currentPendingSignInOrigin(sender)?.trusted.has(normalized) ?? false;
	return senderOrigins(sender)?.has(normalized) ?? false;
}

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
			const origin = desktopRuntimeAnchorOrigin(input);
			if (tabsBindingFor(event.sender)?.state === 'pending' && !notePendingSignInOrigin(event.sender, origin)) {
				return null;
			}
			return senderMayTrust(event.sender, origin) ? certificates.problemFor(origin) : null;
		},
	);
	ipcMain.handle(
		DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust,
		async (event, request: unknown): Promise<DesktopInstanceCertificateTrustResult> => {
			requirePrivilegedRendererDocumentSender(event, DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust);
			const origin = requireString(request, 'origin', DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust);
			const fingerprint256 = requireString(request, 'fingerprint256', DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust);
			if (!senderMayTrust(event.sender, origin)) {
				throw new DesktopInstanceCertificateRequestError(DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.trust);
			}
			const restartRequired = await certificates.trustOffered(origin, fingerprint256);
			currentPendingSignInOrigin(event.sender)?.trusted.add(requireDesktopHTTPOrigin(origin));
			return {restartRequired};
		},
	);
	ipcMain.handle(DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.forget, async (event, request: unknown): Promise<void> => {
		requirePrivilegedRendererDocumentSender(event, DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.forget);
		const input = requireString(request, 'input', DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.forget);
		const origin = desktopRuntimeAnchorOrigin(input);
		if (!senderMayForget(event.sender, origin)) {
			throw new DesktopInstanceCertificateRequestError(DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.forget);
		}
		await certificates.forget(origin);
		currentPendingSignInOrigin(event.sender)?.trusted.delete(requireDesktopHTTPOrigin(origin));
	});
	ipcMain.handle(
		DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.list,
		(event): ReadonlyArray<DesktopTrustedInstanceCertificate> => {
			requirePrivilegedRendererDocumentSender(event, DESKTOP_INSTANCE_CERTIFICATE_CHANNELS.list);
			const origins = senderOrigins(event.sender);
			const records = certificates.list();
			return origins === null ? records : records.filter((record) => origins.has(record.origin));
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
