// SPDX-License-Identifier: AGPL-3.0-or-later

import assert from 'node:assert/strict';
import dns from 'node:dns';
import type {LookupFunction} from 'node:net';
import {isIP} from 'node:net';
import {isPublicIpAddress} from '@fluxer/ip_utils/src/IpAddress';
import {isFqdnHostname, isSingleLabelHostname} from '@fluxer/schema/src/primitives/UrlValidators';
import {formatUrlForDiagnostics} from '@pkgs/http_client/src/HttpClientDiagnostics';
import type {
	FetchDispatcher,
	RequestUrlPolicy,
	RequestUrlValidationContext,
} from '@pkgs/http_client/src/HttpClientTypes';
import {HttpError, type HttpErrorType} from '@pkgs/http_client/src/HttpError';
import {Dispatcher1Wrapper, EnvHttpProxyAgent} from 'undici';

const DEFAULT_DNS_CACHE_TTL_MS = 60000;
const DNS_CACHE_MAX_ENTRIES = 10000;
const ALLOWED_PROTOCOLS = new Set(['http:', 'https:']);
interface CachedLookupResult {
	addresses: Array<string>;
	expiresAt: number;
}

interface PublicInternetRequestUrlPolicyOptions {
	dnsCacheTtlMs?: number;
	lookupHost?: (hostname: string) => Promise<Array<string>>;
	allowPrivateAddresses?: boolean;
}

function stripIpv6Brackets(value: string): string {
	if (value.startsWith('[') && value.endsWith(']')) {
		return value.slice(1, -1);
	}
	return value;
}

function normalizeHostname(hostname: string): string {
	const trimmed = stripIpv6Brackets(hostname.trim().toLowerCase());
	return trimmed.endsWith('.') ? trimmed.slice(0, -1) : trimmed;
}

function isBlockedIpAddress(address: string): boolean {
	return !isPublicIpAddress(address);
}

export function isPubliclyRoutableUrlShape(url: URL): boolean {
	if (!ALLOWED_PROTOCOLS.has(url.protocol)) {
		return false;
	}
	const normalizedHostname = normalizeHostname(url.hostname);
	if (!normalizedHostname) {
		return false;
	}
	if (isIP(normalizedHostname)) {
		return !isBlockedIpAddress(normalizedHostname);
	}
	return isFqdnHostname(normalizedHostname);
}

function getPolicyErrorContext(context: RequestUrlValidationContext): string {
	if (context.phase === 'redirect') {
		const previous = context.previousUrl === undefined ? 'unknown' : formatUrlForDiagnostics(context.previousUrl);
		return `redirect #${context.redirectCount} from ${previous}`;
	}
	return 'initial request';
}

function createBlockedRequestError(
	url: URL,
	context: RequestUrlValidationContext,
	reason: string,
	errorType: HttpErrorType = 'blocked',
): HttpError {
	const message = `Blocked outbound ${getPolicyErrorContext(context)} to ${formatUrlForDiagnostics(url)}: ${reason}`;
	return new HttpError(message, undefined, undefined, true, errorType);
}

async function defaultLookupHost(hostname: string): Promise<Array<string>> {
	const addresses = await dns.promises.lookup(hostname, {all: true, order: 'verbatim'});
	return addresses.map((addressEntry) => addressEntry.address);
}

function createBlocklistDispatcher(allowPrivateAddresses: boolean): FetchDispatcher {
	const lookup: LookupFunction = (hostname, options, callback) => {
		dns.lookup(hostname, {...options, all: true, order: options.order ?? 'verbatim'}, (error, addresses) => {
			if (error) {
				callback(error, []);
				return;
			}
			if (!allowPrivateAddresses && addresses.some((entry) => isBlockedIpAddress(entry.address))) {
				callback(new Error(`Hostname ${hostname} resolved to a disallowed address`), []);
				return;
			}
			if (options.all) {
				callback(null, addresses);
				return;
			}
			const [primary] = addresses;
			if (!primary) {
				callback(new Error(`Hostname ${hostname} resolved to no IP addresses`), []);
				return;
			}
			callback(null, primary.address, primary.family);
		});
	};
	return new Dispatcher1Wrapper(
		new EnvHttpProxyAgent({
			allowH2: false,
			connect: {
				lookup,
			},
		}),
	) as unknown as FetchDispatcher;
}

interface PublicInternetRequestUrlPolicy extends RequestUrlPolicy {
	readonly dispatcher: FetchDispatcher;
}

export function createPublicInternetRequestUrlPolicy(
	options?: PublicInternetRequestUrlPolicyOptions,
): PublicInternetRequestUrlPolicy {
	const dnsCacheTtlMs = options?.dnsCacheTtlMs ?? DEFAULT_DNS_CACHE_TTL_MS;
	if (!Number.isFinite(dnsCacheTtlMs) || dnsCacheTtlMs <= 0) {
		throw new RangeError('DNS cache TTL must be a positive finite number');
	}
	const lookupHost = options?.lookupHost ?? defaultLookupHost;
	const allowPrivateAddresses = options?.allowPrivateAddresses === true;
	const dnsCache = new Map<string, CachedLookupResult>();
	async function resolveHostname(hostname: string): Promise<Array<string>> {
		const now = performance.now();
		const cached = dnsCache.get(hostname);
		dnsCache.delete(hostname);
		if (cached && cached.expiresAt > now) {
			dnsCache.set(hostname, cached);
			return cached.addresses;
		}
		const expiresAt = now + dnsCacheTtlMs;
		const resolvedAddresses = [...new Set(await lookupHost(hostname))];
		const current = dnsCache.get(hostname);
		if (expiresAt <= performance.now() || (current && current.expiresAt > expiresAt)) {
			return resolvedAddresses;
		}
		dnsCache.delete(hostname);
		if (dnsCache.size >= DNS_CACHE_MAX_ENTRIES) {
			const oldest = dnsCache.keys().next();
			assert(!oldest.done, 'A full DNS cache must contain an eviction candidate');
			dnsCache.delete(oldest.value);
		}
		dnsCache.set(hostname, {
			addresses: resolvedAddresses,
			expiresAt,
		});
		return resolvedAddresses;
	}
	async function validate(url: URL, context: RequestUrlValidationContext): Promise<void> {
		if (!ALLOWED_PROTOCOLS.has(url.protocol)) {
			throw createBlockedRequestError(url, context, 'Only HTTP and HTTPS protocols are allowed');
		}
		const normalizedHostname = normalizeHostname(url.hostname);
		if (!normalizedHostname) {
			throw createBlockedRequestError(url, context, 'Hostname is empty');
		}
		if (isIP(normalizedHostname)) {
			if (!allowPrivateAddresses && isBlockedIpAddress(normalizedHostname)) {
				throw createBlockedRequestError(url, context, 'IP address is in an internal or special-use range');
			}
			return;
		}
		if (!isFqdnHostname(normalizedHostname) && !(allowPrivateAddresses && isSingleLabelHostname(normalizedHostname))) {
			throw createBlockedRequestError(url, context, 'Hostname is not a valid FQDN');
		}
		const resolvedAddresses = await resolveHostname(normalizedHostname).catch((error: unknown) => {
			const reason = error instanceof Error ? error.message : String(error);
			throw createBlockedRequestError(url, context, `Hostname lookup failed: ${reason}`, 'unresolvable_host');
		});
		if (resolvedAddresses.length === 0) {
			throw createBlockedRequestError(url, context, 'Hostname resolved to no IP addresses', 'unresolvable_host');
		}
		if (allowPrivateAddresses) {
			return;
		}
		for (const address of resolvedAddresses) {
			if (isBlockedIpAddress(address)) {
				throw createBlockedRequestError(url, context, `Hostname resolved to disallowed address ${address}`);
			}
		}
	}
	const dispatcher = createBlocklistDispatcher(allowPrivateAddresses);
	return {validate, dispatcher};
}
