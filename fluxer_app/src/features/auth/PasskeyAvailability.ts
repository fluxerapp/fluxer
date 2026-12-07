// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/RuntimeConfig';
import {isDesktop} from '@app/features/ui/utils/NativeUtils';
import {
	isOfficialInstanceHost,
	OFFICIAL_PASSKEY_LEGACY_RP_ID,
	OFFICIAL_PASSKEY_MIGRATION_RP_ID,
} from '@fluxer/instance_bootstrap/src/OfficialInstance';

const DESKTOP_PASSKEY_RELYING_PARTIES: ReadonlyArray<string> = Object.freeze([
	OFFICIAL_PASSKEY_LEGACY_RP_ID,
	OFFICIAL_PASSKEY_MIGRATION_RP_ID,
]);

function hostFromEndpoint(endpoint: string | undefined): string | null {
	if (endpoint == null || endpoint.length === 0) {
		return null;
	}
	try {
		return new URL(endpoint).hostname.toLowerCase();
	} catch {
		return null;
	}
}

export function isIPAddressHost(host: string): boolean {
	return host.includes(':') || /^\d+(\.\d+){3}$/.test(host);
}

export function isPageOnIPAddress(): boolean {
	return globalThis.window != null && isIPAddressHost(window.location.hostname);
}

function resolvePasskeyRelyingPartyId(snapshot: RuntimeConfigSnapshot | null | undefined): string | null {
	const host = hostFromEndpoint(snapshot?.webAppEndpoint);
	if (host == null) {
		return null;
	}
	if (isIPAddressHost(host)) {
		return null;
	}
	const labels = host.split('.');
	if (labels.length < 2) {
		return host;
	}
	return labels.slice(-2).join('.');
}

function isRelyingPartyAssertableFromHost(relyingPartyId: string, host: string): boolean {
	const rp = relyingPartyId.toLowerCase();
	const origin = host.toLowerCase();
	return origin === rp || origin.endsWith(`.${rp}`);
}

interface PasskeyAvailabilityRequest {
	readonly snapshot: RuntimeConfigSnapshot | null | undefined;
	readonly currentHost: string;
	readonly desktop: boolean;
}

function isPasskeyAvailableForInstance({snapshot, currentHost, desktop}: PasskeyAvailabilityRequest): boolean {
	const relyingPartyId = resolvePasskeyRelyingPartyId(snapshot);
	if (relyingPartyId == null) {
		return false;
	}
	if (desktop) {
		return DESKTOP_PASSKEY_RELYING_PARTIES.includes(relyingPartyId);
	}
	return (
		(isOfficialInstanceHost(currentHost) && isOfficialInstanceHost(relyingPartyId)) ||
		isRelyingPartyAssertableFromHost(relyingPartyId, currentHost)
	);
}

export function isPasskeyAvailableForCurrentClient(snapshot: RuntimeConfigSnapshot | null | undefined): boolean {
	let currentHost = '';
	if (globalThis.window != null) {
		currentHost = window.location.hostname;
	}
	return isPasskeyAvailableForInstance({snapshot, currentHost, desktop: isDesktop()});
}
