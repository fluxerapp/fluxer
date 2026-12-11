// SPDX-License-Identifier: AGPL-3.0-or-later

import type {RuntimeConfigSnapshot} from '@app/features/app/state/RuntimeConfig';
import {isDesktop} from '@app/features/ui/utils/NativeUtils';
import {OFFICIAL_DESKTOP_PASSKEY_RP_IDS} from '@fluxer/instance_bootstrap/src/OfficialInstance';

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

function hostOfOrigin(origin: string): string | null {
	try {
		return new URL(origin).hostname.toLowerCase();
	} catch {
		return null;
	}
}

function isMovedHostForRelyingParty(
	snapshot: RuntimeConfigSnapshot | null | undefined,
	relyingPartyId: string,
	host: string,
): boolean {
	const currentHost = host.toLowerCase();
	return (snapshot?.domainMigration?.moved_web_origins ?? []).some(({source, target}) => {
		const hosts = [hostOfOrigin(source), hostOfOrigin(target)];
		return (
			hosts.includes(currentHost) &&
			hosts.some((pairHost) => pairHost !== null && isRelyingPartyAssertableFromHost(relyingPartyId, pairHost))
		);
	});
}

export interface PasskeyMoveRelyingParties {
	readonly migrationRpId: string;
	readonly legacyRpId: string;
}

export function resolvePasskeyMoveRelyingParties(
	snapshot: RuntimeConfigSnapshot | null | undefined,
): PasskeyMoveRelyingParties | null {
	const migration = snapshot?.domainMigration;
	if (migration == null || migration.moved_web_origins.length === 0) {
		return null;
	}
	const migrationRpId = migration.passkey_migration_rp_id.toLowerCase();
	const legacyRpId = migration.passkey_legacy_rp_id.toLowerCase();
	return migrationRpId === legacyRpId ? null : {migrationRpId, legacyRpId};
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
		return OFFICIAL_DESKTOP_PASSKEY_RP_IDS.includes(relyingPartyId);
	}
	return (
		isRelyingPartyAssertableFromHost(relyingPartyId, currentHost) ||
		isMovedHostForRelyingParty(snapshot, relyingPartyId, currentHost)
	);
}

export function isPasskeyAvailableForCurrentClient(snapshot: RuntimeConfigSnapshot | null | undefined): boolean {
	let currentHost = '';
	if (globalThis.window != null) {
		currentHost = window.location.hostname;
	}
	return isPasskeyAvailableForInstance({snapshot, currentHost, desktop: isDesktop()});
}
