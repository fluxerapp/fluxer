// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	DesktopRuntimeDiscoveryFailure,
	readDesktopRuntimeDiscoveryFailure,
} from '@fluxer/desktop_ipc/src/LocalAppRuntimeContract';
import {
	InstanceDiscoveryUnreachableError,
	InstanceRequiresNewerClientError,
} from '@fluxer/instance_bootstrap/src/Discovery';
import {selfSignedRootCertificateURL} from '@fluxer/instance_bootstrap/src/NetworkOrigin';
import type {I18n} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const CONNECTING_TO_INSTANCE_DESCRIPTOR = msg({
	message: 'Connecting to {domain}\u2026',
	comment:
		'Auth status shown while connecting to an instance, when the instance selector resolves it or when sign-in waits for the live connection. Domain is interpolated.',
});
export const INSTANCE_ADDRESS_INVALID_DESCRIPTOR = msg({
	message:
		"That doesn't look like an instance address. Try a domain such as {exampleInstanceDomain} or an IP address such as 192.168.1.20.",
	comment:
		'Instance selector error shown when the typed address cannot be an address at all. Example instance domain is interpolated. Keep the IP address as written.',
});
const INSTANCE_UNREACHABLE_DESCRIPTOR = msg({
	message: "Couldn't connect to a Fluxer instance at {domain}. Check the address and that the instance is online.",
	comment: 'Instance selector error shown when no Fluxer instance answered at the address. Domain is interpolated.',
});
const INSTANCE_UNREACHABLE_SELF_SIGNED_DESCRIPTOR = msg({
	message:
		"Couldn't connect to a Fluxer instance at {domain}. Check the address and that the instance is online. If the instance signs its own certificate, download it from {certificateUrl}, check that its SHA-256 fingerprint matches the one the instance's admin gives you, install it on this device, then try again.",
	comment:
		'Instance selector error shown when no Fluxer instance answered at an IP address or a name that only works on a local network, where the instance often uses a certificate it signed itself. The certificate comes over plain HTTP, so the fingerprint check guards against a swapped file. Domain and certificate URL are interpolated.',
});
const INSTANCE_NEEDS_NEWER_CLIENT_DESCRIPTOR = msg({
	message: '{domain} runs a newer version of Fluxer than this app. Update Fluxer, then try again.',
	comment:
		'Instance selector error shown when the instance speaks a protocol generation this client does not know. Domain is interpolated.',
});
const INSTANCE_REDIRECTED_DESCRIPTOR = msg({
	message: '{domain} redirected the request. Fluxer needs /.well-known/fluxer to respond directly.',
	comment:
		'Instance selector error shown when the address responded to the discovery request with a redirect, which Fluxer never follows. Domain is interpolated. Keep /.well-known/fluxer as written.',
});
const INSTANCE_NOT_JSON_DESCRIPTOR = msg({
	message: "{domain} didn't return JSON for /.well-known/fluxer. Check that the address points to a Fluxer instance.",
	comment:
		'Instance selector error shown when the address responded to the discovery request with something other than JSON, such as a web page. Domain is interpolated. Keep /.well-known/fluxer and JSON as written.',
});
const INSTANCE_NOT_FOUND_DESCRIPTOR = msg({
	message: "{domain} doesn't serve /.well-known/fluxer. Check that the address points to a Fluxer instance.",
	comment:
		'Instance selector error shown when the address responded to the discovery request with an HTTP error such as 404. Domain is interpolated. Keep /.well-known/fluxer as written.',
});
const INSTANCE_API_ELSEWHERE_DESCRIPTOR = msg({
	message:
		"{domain} points to an API at another address that doesn't point back. Check the instance's public origin setting.",
	comment:
		'Instance selector error shown when the discovery document at the address declares an API on a different address that does not point back to it. Domain is interpolated.',
});
const INSTANCE_CERTIFICATE_DESCRIPTOR = msg({
	message: "Fluxer couldn't verify the certificate for {domain}. Check the address and try again.",
	comment:
		'Instance selector error shown when the instance certificate failed verification and no details about it are available. Domain is interpolated.',
});
export const INSTANCE_CONNECT_FAILED_DESCRIPTOR = msg({
	message: "Couldn't connect to {domain}. Try again.",
	comment:
		'Auth error shown when connecting to an instance fails, in the instance selector or when sign-in cannot reach the live connection. Domain is interpolated.',
});

export function isCertificateDiscoveryFailure(error: unknown): boolean {
	return readDesktopRuntimeDiscoveryFailure(error) === DesktopRuntimeDiscoveryFailure.CERTIFICATE;
}

export interface InstanceDiscoveryFailureRequest {
	readonly error: unknown;
	readonly domain: string;
	readonly i18n: I18n;
}

export function describeInstanceDiscoveryFailure({error, domain, i18n}: InstanceDiscoveryFailureRequest): string {
	const desktopFailure = readDesktopRuntimeDiscoveryFailure(error);
	if (
		error instanceof InstanceRequiresNewerClientError ||
		desktopFailure === DesktopRuntimeDiscoveryFailure.NEEDS_NEWER_CLIENT
	) {
		return i18n._(INSTANCE_NEEDS_NEWER_CLIENT_DESCRIPTOR, {domain});
	}
	if (
		error instanceof InstanceDiscoveryUnreachableError ||
		desktopFailure === DesktopRuntimeDiscoveryFailure.UNREACHABLE
	) {
		const certificateUrl = selfSignedRootCertificateURL(domain);
		if (certificateUrl != null) {
			return i18n._(INSTANCE_UNREACHABLE_SELF_SIGNED_DESCRIPTOR, {domain, certificateUrl});
		}
		return i18n._(INSTANCE_UNREACHABLE_DESCRIPTOR, {domain});
	}
	switch (desktopFailure) {
		case DesktopRuntimeDiscoveryFailure.REDIRECTED:
			return i18n._(INSTANCE_REDIRECTED_DESCRIPTOR, {domain});
		case DesktopRuntimeDiscoveryFailure.NOT_JSON:
			return i18n._(INSTANCE_NOT_JSON_DESCRIPTOR, {domain});
		case DesktopRuntimeDiscoveryFailure.NOT_FOUND:
			return i18n._(INSTANCE_NOT_FOUND_DESCRIPTOR, {domain});
		case DesktopRuntimeDiscoveryFailure.API_ELSEWHERE:
			return i18n._(INSTANCE_API_ELSEWHERE_DESCRIPTOR, {domain});
		case DesktopRuntimeDiscoveryFailure.CERTIFICATE:
			return i18n._(INSTANCE_CERTIFICATE_DESCRIPTOR, {domain});
		default:
			return i18n._(INSTANCE_CONNECT_FAILED_DESCRIPTOR, {domain});
	}
}
