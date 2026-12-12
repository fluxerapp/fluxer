// SPDX-License-Identifier: AGPL-3.0-or-later

import {Buffer} from 'node:buffer';
import type {X509Certificate} from 'node:crypto';
import dns from 'node:dns';
import http from 'node:http';
import https from 'node:https';
import net, {type LookupFunction} from 'node:net';
import {Readable, Transform} from 'node:stream';
import type {ReadableStream as NodeReadableStream} from 'node:stream/web';
import tls from 'node:tls';
import {createChildLogger} from '@electron/common/Logger';
import {normalizeCertificateHost, UNTRUSTED_CERTIFICATE_CODES} from '@electron/common/PinnedCertificate';
import {HappyEyeballsHttpAgent, HappyEyeballsHttpsAgent} from '@electron/main/DesktopHappyEyeballs';
import {
	type DesktopInstanceCertificates,
	getDesktopInstanceCertificates,
	PinnedCertificateHttpsAgent,
} from '@electron/main/DesktopInstanceCertificates';
import {
	type DesktopProxyResolver,
	type DesktopSessionHTTPSender,
	isDirectProxyRoute,
	resolveDesktopSessionProxy,
	sendThroughDesktopSession,
} from '@electron/main/DesktopSessionHTTP';
import {
	forgetDesktopTrustedCertificates,
	resolveDesktopTrustedCertificates,
} from '@electron/main/DesktopTrustedCertificates';
import {normalizeHTTPNetworkOrigin} from '@fluxer/instance_bootstrap/src/NetworkOrigin';
import {isPublicIpAddress, parseIpAddress} from '@fluxer/ip_utils/src/IpAddress';

const logger = createChildLogger('DesktopOutboundHTTP');

const DESKTOP_OUTBOUND_HTTP_MAX_IN_FLIGHT = 32;
const DESKTOP_OUTBOUND_HTTP_MAX_SOCKETS = 16;
const DESKTOP_OUTBOUND_HTTP_RESOLUTION_TIMEOUT_MS = 10_000;
const DESKTOP_OUTBOUND_HTTP_MAX_TARGET_URL_BYTES = 16 * 1024;
const DESKTOP_OUTBOUND_HTTP_MAX_REDIRECT_LOCATION_BYTES = 4096;
const DESKTOP_OUTBOUND_HTTP_MAX_ORIGINS = 2048;
const DESKTOP_OUTBOUND_HTTP_MAX_PENDING_RESOLUTIONS = 64;
const DESKTOP_OUTBOUND_HTTP_MAX_REQUEST_BODY_BYTES = 1024 * 1024;
const DESKTOP_OUTBOUND_HTTP_STALE_SOCKET_ATTEMPTS = 1;
const DESKTOP_OUTBOUND_HTTP_CERTIFICATE_INSPECTION_TIMEOUT_MS = 10_000;
const HTTPS_DEFAULT_PORT = 443;

const DESKTOP_OUTBOUND_HTTP_UNREACHABLE_ADDRESS_CODES: ReadonlySet<string> = new Set([
	'ECONNREFUSED',
	'EHOSTUNREACH',
	'ENETUNREACH',
	'ETIMEDOUT',
]);
const DESKTOP_OUTBOUND_HTTP_STALE_SOCKET_CODES: ReadonlySet<string> = new Set(['ECONNRESET', 'EPIPE']);
const DESKTOP_OUTBOUND_HTTP_IDEMPOTENT_METHODS: ReadonlySet<string> = new Set([
	'DELETE',
	'GET',
	'HEAD',
	'OPTIONS',
	'PUT',
	'TRACE',
]);

const DESKTOP_OUTBOUND_HTTP_BLOCKED_MESSAGE = 'The requested address could not be reached';
const DESKTOP_OUTBOUND_HTTP_TRANSPORT_MESSAGE = 'The request could not be completed';
const DESKTOP_OUTBOUND_HTTP_TIMEOUT_MESSAGE = 'The request timed out';
const DESKTOP_OUTBOUND_HTTP_CAPACITY_MESSAGE = 'Too many downloads are already in progress';

const DesktopOutboundBlockReason = Object.freeze({
	INSECURE_TRANSPORT: 'insecure-transport',
	NON_PUBLIC_ADDRESS: 'non-public-address',
	NO_USABLE_ADDRESS: 'no-usable-address',
	RESOLUTION_FAILED: 'resolution-failed',
	RESOLUTION_TIMEOUT: 'resolution-timeout',
} as const);

type DesktopOutboundBlockReason = (typeof DesktopOutboundBlockReason)[keyof typeof DesktopOutboundBlockReason];

export const DesktopAddressRequirement = Object.freeze({
	ANY: 'any',
	PUBLIC: 'public',
} as const);

export type DesktopAddressRequirement = (typeof DesktopAddressRequirement)[keyof typeof DesktopAddressRequirement];

const DesktopOriginAddressScope = Object.freeze({
	NON_PUBLIC: 'non-public',
	PUBLIC: 'public',
} as const);

type DesktopOriginAddressScope = (typeof DesktopOriginAddressScope)[keyof typeof DesktopOriginAddressScope];

export const DesktopOriginTrust = Object.freeze({
	BOUND: 'bound',
	REGISTERED: 'registered',
} as const);

export type DesktopOriginTrust = (typeof DesktopOriginTrust)[keyof typeof DesktopOriginTrust];

interface PinnedAddress {
	readonly address: string;
	readonly family: 4 | 6;
}

type DesktopHostAddressResolver = (hostname: string) => Promise<ReadonlyArray<string>>;

interface DesktopOriginAddressBinding {
	readonly address: PinnedAddress;
	readonly addresses: ReadonlyArray<PinnedAddress>;
	readonly origin: string;
	readonly scope: DesktopOriginAddressScope;
	readonly unreachable: boolean;
}

interface DesktopPendingOriginBinding {
	readonly operation: Promise<DesktopOriginAddressBinding>;
	requirement: DesktopAddressRequirement;
}

export interface DesktopOutboundHTTPRequest {
	readonly body: Uint8Array | ReadableStream<Uint8Array> | null;
	readonly expectedOrigin: string;
	readonly headers: Readonly<Record<string, string>> | null;
	readonly maximumRequestBodyBytes?: number;
	readonly method: string;
	readonly originTrust: DesktopOriginTrust;
	readonly signal: AbortSignal | null;
	readonly timeoutMs: number;
	readonly url: string;
}

interface DesktopAnchoredOriginRegistration {
	readonly anchorOrigin: string;
	readonly origins: ReadonlyArray<string>;
	readonly unresolvedAnchorRequirement?: DesktopAddressRequirement | null;
}

interface DesktopOutboundHTTPOptions {
	readonly resolveHostAddresses?: DesktopHostAddressResolver;
	readonly resolveProxy?: DesktopProxyResolver;
	readonly sendThroughSession?: DesktopSessionHTTPSender;
	readonly trustedCertificates?: ReadonlyArray<string>;
	readonly instanceCertificates?: DesktopInstanceCertificates;
}

export interface DesktopPeerCertificate {
	readonly certificate: X509Certificate;
	readonly authorizationError: string | null;
}

interface DesktopOutboundGETRequest {
	readonly context: string;
	readonly timeoutMs: number;
	readonly url: URL;
	readonly signal?: AbortSignal | null;
}

export interface DesktopOutboundHTTPMessage {
	readonly headers: http.IncomingHttpHeaders;
	readonly message: Readable;
	readonly status: number;
	readonly statusText: string;
	readonly url: URL;
}

interface BoundedMessageRead {
	readonly declaredBytes: number | null;
	readonly description: string;
	readonly maxBytes: number;
	readonly maxChunks: number;
	readonly message: Readable;
}

class DesktopOutboundHTTPBlockedError extends Error {
	public constructor() {
		super(DESKTOP_OUTBOUND_HTTP_BLOCKED_MESSAGE);
		this.name = 'DesktopOutboundHTTPBlockedError';
	}
}

class DesktopOutboundHTTPTransportError extends Error {
	public constructor() {
		super(DESKTOP_OUTBOUND_HTTP_TRANSPORT_MESSAGE);
		this.name = 'DesktopOutboundHTTPTransportError';
	}
}

class DesktopOutboundHTTPTimeoutError extends Error {
	public constructor() {
		super(DESKTOP_OUTBOUND_HTTP_TIMEOUT_MESSAGE);
		this.name = 'DesktopOutboundHTTPTimeoutError';
	}
}

class DesktopOutboundHTTPCapacityError extends Error {
	public constructor(limit?: string) {
		super(limit == null ? DESKTOP_OUTBOUND_HTTP_CAPACITY_MESSAGE : `Desktop outbound HTTP exceeded its ${limit} limit`);
		this.name = 'DesktopOutboundHTTPCapacityError';
	}
}

class DesktopOutboundHTTPClosedError extends Error {
	public constructor() {
		super('Desktop outbound HTTP is closed');
		this.name = 'DesktopOutboundHTTPClosedError';
	}
}

class DesktopOutboundHTTPInvalidOriginError extends TypeError {
	public constructor(origin: string) {
		super(`Desktop outbound HTTP origin is not a canonical http(s) origin: ${origin}`);
		this.name = 'DesktopOutboundHTTPInvalidOriginError';
	}
}

class DesktopOutboundHTTPInvalidTargetError extends TypeError {
	public constructor(url: string) {
		super(`Desktop outbound HTTP target is not a canonical URL under its declared origin: ${url}`);
		this.name = 'DesktopOutboundHTTPInvalidTargetError';
	}
}

class DesktopOutboundHTTPInsecureTransportError extends Error {
	public constructor(origin: string) {
		super(`Desktop outbound HTTP requires https for the publicly routable origin ${origin}`);
		this.name = 'DesktopOutboundHTTPInsecureTransportError';
	}
}

class DesktopOutboundHTTPPublicAddressRequiredError extends Error {
	public constructor(origin: string) {
		super(`A publicly reachable instance cannot authorize the privately resolving origin ${origin}`);
		this.name = 'DesktopOutboundHTTPPublicAddressRequiredError';
	}
}

class DesktopOutboundHTTPOriginNotRegisteredError extends Error {
	public constructor(origin: string) {
		super(`Desktop outbound HTTP origin is not registered to a discovered instance: ${origin}`);
		this.name = 'DesktopOutboundHTTPOriginNotRegisteredError';
	}
}

class DesktopOutboundHTTPEmptyResolutionError extends Error {
	public constructor(origin: string) {
		super(`Desktop outbound HTTP origin ${origin} resolved to no usable address`);
		this.name = 'DesktopOutboundHTTPEmptyResolutionError';
	}
}

class DesktopOutboundHTTPResolutionTimeoutError extends Error {
	public constructor(hostname: string) {
		super(`Desktop outbound HTTP resolution of ${hostname} exceeded ${DESKTOP_OUTBOUND_HTTP_RESOLUTION_TIMEOUT_MS} ms`);
		this.name = 'DesktopOutboundHTTPResolutionTimeoutError';
	}
}

class DesktopOutboundHTTPRequestTimeoutError extends Error {
	public constructor(url: string, timeoutMs: number) {
		super(`Desktop outbound HTTP request to ${url} timed out after ${timeoutMs} ms`);
		this.name = 'DesktopOutboundHTTPRequestTimeoutError';
	}
}

class DesktopOutboundHTTPRequestAbortedError extends Error {
	public constructor(url: string) {
		super(`Desktop outbound HTTP request to ${url} was aborted by its caller`);
		this.name = 'DesktopOutboundHTTPRequestAbortedError';
	}
}

class DesktopOutboundHTTPRequestBodyLimitError extends Error {
	public constructor(maximumBytes: number) {
		super(`Desktop outbound HTTP request body exceeds ${maximumBytes} bytes`);
		this.name = 'DesktopOutboundHTTPRequestBodyLimitError';
	}
}

class BoundedMessageByteLimitError extends RangeError {
	public constructor(description: string, maxBytes: number) {
		super(`${description} exceeds ${maxBytes} bytes`);
		this.name = 'BoundedMessageByteLimitError';
	}
}

class BoundedMessageChunkLimitError extends RangeError {
	public constructor(description: string, maxChunks: number) {
		super(`${description} exceeds ${maxChunks} response chunks`);
		this.name = 'BoundedMessageChunkLimitError';
	}
}

class InvalidContentLengthError extends TypeError {
	public constructor(description: string) {
		super(`${description} has an invalid Content-Length header`);
		this.name = 'InvalidContentLengthError';
	}
}

class PinnedLookupHostnameMismatchError extends Error {
	public constructor() {
		super(DESKTOP_OUTBOUND_HTTP_BLOCKED_MESSAGE);
		this.name = 'PinnedLookupHostnameMismatchError';
	}
}

function blocked(
	reason: DesktopOutboundBlockReason,
	context: string,
	hostname: string,
): DesktopOutboundHTTPBlockedError {
	logger.warn('Blocked outbound request', {context, hostname, reason});
	return new DesktopOutboundHTTPBlockedError();
}

function parseIPAddress(value: string): PinnedAddress | null {
	const parsed = parseIpAddress(value);
	return parsed == null ? null : {address: parsed.normalized, family: parsed.family === 'ipv4' ? 4 : 6};
}

function isPublicPinnedAddress(pinned: PinnedAddress): boolean {
	return isPublicIpAddress(pinned.address);
}

function proxiedHostScope(hostname: string): DesktopOriginAddressScope {
	const literal = parseIPAddress(hostname);
	return literal == null ? DesktopOriginAddressScope.PUBLIC : addressScope(literal);
}

export function requireDesktopHTTPOrigin(value: string): string {
	const normalized = normalizeHTTPNetworkOrigin(value);
	if (normalized == null) {
		throw new DesktopOutboundHTTPInvalidOriginError(value);
	}
	return new URL(normalized).origin;
}

export function parseDesktopHTTPTarget(value: string): URL | null {
	if (Buffer.byteLength(value, 'utf8') > DESKTOP_OUTBOUND_HTTP_MAX_TARGET_URL_BYTES) {
		return null;
	}
	let url: URL;
	try {
		url = new URL(value);
	} catch {
		return null;
	}
	if (url.protocol !== 'http:' && url.protocol !== 'https:') {
		return null;
	}
	if (url.username.length > 0 || url.password.length > 0 || url.hostname.length === 0 || url.port === '0') {
		return null;
	}
	return url;
}

export function parseDesktopRedirectTarget(base: URL, location: string | Array<string> | undefined): URL | null {
	if (typeof location !== 'string' || location.length === 0) {
		return null;
	}
	if (Buffer.byteLength(location, 'utf8') > DESKTOP_OUTBOUND_HTTP_MAX_REDIRECT_LOCATION_BYTES) {
		return null;
	}
	let resolved: string;
	try {
		resolved = new URL(location, base).toString();
	} catch {
		return null;
	}
	return parseDesktopHTTPTarget(resolved);
}

function requireDesktopHTTPTarget(value: string, expectedOrigin: string): URL {
	const url = parseDesktopHTTPTarget(value);
	if (url == null || url.origin !== expectedOrigin) {
		throw new DesktopOutboundHTTPInvalidTargetError(value);
	}
	return url;
}

function normalizeLookupHostname(hostname: string): string {
	let value = hostname.trim().toLowerCase();
	if (value.startsWith('[') && value.endsWith(']')) {
		value = value.slice(1, -1);
	}
	if (value.length > 1 && value.endsWith('.')) {
		value = value.slice(0, -1);
	}
	return value;
}

function absoluteLookupHostname(hostname: string): string {
	if (hostname.includes('.') && !hostname.endsWith('.')) {
		return `${hostname}.`;
	}
	return hostname;
}

function createPinnedHostLookup(hostname: string, pinned: ReadonlyArray<PinnedAddress>): LookupFunction {
	const expected = normalizeLookupHostname(hostname);
	const primary = pinned[0];
	return (requestedHostname, options, callback) => {
		process.nextTick(() => {
			if (normalizeLookupHostname(requestedHostname) !== expected) {
				callback(new PinnedLookupHostnameMismatchError(), '', undefined);
				return;
			}
			if (options.all === true) {
				callback(null, [...pinned]);
				return;
			}
			callback(null, primary.address, primary.family);
		});
	};
}

function parseContentLengthHeader(value: string | undefined, description: string): number | null {
	if (value == null) {
		return null;
	}
	const normalized = value.trim();
	if (!/^\d+$/u.test(normalized)) {
		throw new InvalidContentLengthError(description);
	}
	const parsed = Number.parseInt(normalized, 10);
	if (!Number.isSafeInteger(parsed)) {
		throw new InvalidContentLengthError(description);
	}
	return parsed;
}

export function readMessageContentLength(message: DesktopOutboundHTTPMessage, description: string): number | null {
	const raw = message.headers['content-length'];
	if (Array.isArray(raw)) {
		throw new InvalidContentLengthError(description);
	}
	return parseContentLengthHeader(raw, description);
}

export async function readBoundedMessage({
	declaredBytes,
	description,
	maxBytes,
	maxChunks,
	message,
}: BoundedMessageRead): Promise<Buffer> {
	if (declaredBytes != null && declaredBytes > maxBytes) {
		message.destroy();
		throw new BoundedMessageByteLimitError(description, maxBytes);
	}
	const chunks: Array<Buffer> = [];
	let totalBytes = 0;
	let chunkCount = 0;
	try {
		for await (const chunk of message) {
			const buffer = Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk as Uint8Array);
			chunkCount += 1;
			if (chunkCount > maxChunks) {
				throw new BoundedMessageChunkLimitError(description, maxChunks);
			}
			totalBytes += buffer.byteLength;
			if (totalBytes > maxBytes) {
				throw new BoundedMessageByteLimitError(description, maxBytes);
			}
			chunks.push(buffer);
		}
	} catch (error) {
		message.destroy();
		throw error;
	}
	return Buffer.concat(chunks, totalBytes);
}

async function lookupAllAddresses(hostname: string): Promise<ReadonlyArray<string>> {
	const records = await dns.promises.lookup(hostname, {all: true, order: 'verbatim'});
	return records.map((record) => record.address);
}

function selectPinnedAddresses(candidates: ReadonlyArray<PinnedAddress>): ReadonlyArray<PinnedAddress> {
	const unique = candidates.filter(
		(candidate, index) =>
			candidates.findIndex((other) => other.address === candidate.address && other.family === candidate.family) ===
			index,
	);
	const nonPublic = unique.filter((candidate) => !isPublicPinnedAddress(candidate));
	if (nonPublic.length === 0) {
		return unique;
	}
	return nonPublic;
}

function addressScope(address: PinnedAddress): DesktopOriginAddressScope {
	return isPublicPinnedAddress(address) ? DesktopOriginAddressScope.PUBLIC : DesktopOriginAddressScope.NON_PUBLIC;
}

function strictestRequirement(
	left: DesktopAddressRequirement,
	right: DesktopAddressRequirement,
): DesktopAddressRequirement {
	if (left === DesktopAddressRequirement.PUBLIC || right === DesktopAddressRequirement.PUBLIC) {
		return DesktopAddressRequirement.PUBLIC;
	}
	return DesktopAddressRequirement.ANY;
}

function requireScope(binding: DesktopOriginAddressBinding, requirement: DesktopAddressRequirement): void {
	if (requirement === DesktopAddressRequirement.PUBLIC && binding.scope !== DesktopOriginAddressScope.PUBLIC) {
		throw new DesktopOutboundHTTPPublicAddressRequiredError(binding.origin);
	}
}

function isStaleKeepAliveSocketError(error: unknown): boolean {
	if (error == null || typeof error !== 'object') {
		return false;
	}
	const code = (error as NodeJS.ErrnoException).code;
	return code != null && DESKTOP_OUTBOUND_HTTP_STALE_SOCKET_CODES.has(code);
}

function isReplayableRequest(request: DesktopOutboundHTTPRequest): boolean {
	if (!DESKTOP_OUTBOUND_HTTP_IDEMPOTENT_METHODS.has(request.method.toUpperCase())) {
		return false;
	}
	return request.body == null || request.body instanceof Uint8Array;
}

export function isDesktopHostResolutionFailure(error: unknown): boolean {
	if (error == null || typeof error !== 'object') {
		return false;
	}
	if (error instanceof DesktopOutboundHTTPResolutionTimeoutError) {
		return true;
	}
	return (error as NodeJS.ErrnoException).syscall === 'getaddrinfo';
}

function isUnreachableAddressError(error: unknown): boolean {
	if (error == null || typeof error !== 'object') {
		return false;
	}
	const code = (error as NodeJS.ErrnoException).code;
	if (code != null && DESKTOP_OUTBOUND_HTTP_UNREACHABLE_ADDRESS_CODES.has(code)) {
		return true;
	}
	const causes = (error as AggregateError).errors;
	return Array.isArray(causes) && causes.some((cause) => isUnreachableAddressError(cause));
}

function requestHeaders(headers: Readonly<Record<string, string>> | null): Record<string, string> {
	const normalized: Record<string, string> = {};
	if (headers == null) {
		return normalized;
	}
	for (const [name, value] of Object.entries(headers)) {
		if (name.toLowerCase() === 'host') {
			continue;
		}
		normalized[name] = value;
	}
	return normalized;
}

function createRequestBodyLimit(maximumBytes: number): Transform {
	let totalBytes = 0;
	return new Transform({
		transform(chunk: Buffer, _encoding, callback) {
			totalBytes += chunk.byteLength;
			if (totalBytes > maximumBytes) {
				callback(new DesktopOutboundHTTPRequestBodyLimitError(maximumBytes));
				return;
			}
			callback(null, chunk);
		},
	});
}

interface DesktopProxiedSend {
	readonly body: Uint8Array | Readable | null;
	readonly headers: Readonly<Record<string, string>>;
	readonly method: string;
	readonly release?: () => void;
	readonly signal: AbortSignal | null;
	readonly target: URL;
	readonly timeout: () => Error;
	readonly timeoutMs: number;
}

interface DesktopPinnedAgent {
	readonly fingerprint256: string;
	readonly agent: https.Agent;
}

function trustOptions(
	certificates: ReadonlyArray<string>,
	additionalAnchor: string | null,
): {readonly ca?: Array<string>} {
	if (additionalAnchor === null) {
		return certificates.length > 0 ? {ca: [...certificates]} : {};
	}
	return {ca: [...(certificates.length > 0 ? certificates : tls.rootCertificates), additionalAnchor]};
}

interface DesktopSecureAgents {
	readonly request: https.Agent;
	readonly originRequest: https.Agent;
}

function isUntrustedCertificateError(error: unknown): boolean {
	const code = (error as NodeJS.ErrnoException | null)?.code;
	return typeof code === 'string' && UNTRUSTED_CERTIFICATE_CODES.has(code);
}

export class DesktopOutboundHTTP {
	private readonly httpAgent = new HappyEyeballsHttpAgent({
		keepAlive: true,
		maxSockets: DESKTOP_OUTBOUND_HTTP_MAX_SOCKETS,
	});
	private readonly originRequestHttpAgent = new HappyEyeballsHttpAgent({keepAlive: true});
	private readonly trustedCertificates: ReadonlyArray<string> | undefined;
	private secureAgents: DesktopSecureAgents | null = null;
	private readonly pinnedAgents = new Map<string, DesktopPinnedAgent>();
	private instanceCertificateStore: DesktopInstanceCertificates | null;
	private readonly bindings = new Map<string, DesktopOriginAddressBinding>();
	private readonly pendingBindings = new Map<string, DesktopPendingOriginBinding>();
	private readonly registeredRequirements = new Map<string, DesktopAddressRequirement>();
	private readonly resolveHostAddresses: DesktopHostAddressResolver;
	private readonly resolveProxy: DesktopProxyResolver;
	private readonly sendThroughSession: DesktopSessionHTTPSender;
	private inFlight = 0;
	private activeResolutions = 0;
	private acceptingRequests = true;

	public constructor(options: DesktopOutboundHTTPOptions = {}) {
		this.resolveHostAddresses = options.resolveHostAddresses ?? lookupAllAddresses;
		this.resolveProxy = options.resolveProxy ?? resolveDesktopSessionProxy;
		this.sendThroughSession = options.sendThroughSession ?? sendThroughDesktopSession;
		this.trustedCertificates = options.trustedCertificates;
		this.instanceCertificateStore = options.instanceCertificates ?? null;
		this.instanceCertificateStore?.onChange(() => this.dropPinnedAgents());
	}

	private instanceCertificates(): DesktopInstanceCertificates {
		if (this.instanceCertificateStore === null) {
			this.instanceCertificateStore = getDesktopInstanceCertificates();
			this.instanceCertificateStore.onChange(() => this.dropPinnedAgents());
		}
		return this.instanceCertificateStore;
	}

	private dropPinnedAgents(): void {
		for (const {agent} of this.pinnedAgents.values()) {
			agent.destroy();
		}
		this.pinnedAgents.clear();
	}

	private async secureAgentFor(url: URL, purpose: keyof DesktopSecureAgents): Promise<https.Agent> {
		const trusted = this.instanceCertificates().trustedFor(url.origin);
		if (trusted === null) {
			return (await this.getSecureAgents())[purpose];
		}
		const fingerprint256 = trusted.certificate.fingerprint256;
		const existing = this.pinnedAgents.get(url.origin);
		if (existing?.fingerprint256 === fingerprint256) {
			return existing.agent;
		}
		const certificates = this.trustedCertificates ?? (await resolveDesktopTrustedCertificates());
		this.requireAdmission();
		const current = this.pinnedAgents.get(url.origin);
		if (current?.fingerprint256 === fingerprint256) {
			return current.agent;
		}
		current?.agent.destroy();
		const agent = trusted.authority
			? new HappyEyeballsHttpsAgent({keepAlive: true, ...trustOptions(certificates, trusted.pem)})
			: new PinnedCertificateHttpsAgent(fingerprint256, {keepAlive: true, ...trustOptions(certificates, null)});
		this.pinnedAgents.set(url.origin, {fingerprint256, agent});
		return agent;
	}

	public async inspectCertificate(
		origin: string,
		additionalAnchor: string | null = null,
	): Promise<DesktopPeerCertificate | null> {
		this.requireAdmission();
		const canonical = requireDesktopHTTPOrigin(origin);
		const url = new URL(canonical);
		if (url.protocol !== 'https:' || !(await this.routesDirect(url))) {
			return null;
		}
		const binding = await this.ensureBinding(
			canonical,
			this.registeredRequirements.get(canonical) ?? DesktopAddressRequirement.ANY,
		);
		const certificates = this.trustedCertificates ?? (await resolveDesktopTrustedCertificates());
		this.requireAdmission();
		const host = normalizeCertificateHost(url.hostname);
		return await new Promise<DesktopPeerCertificate | null>((resolve) => {
			const socket = tls.connect({
				host: binding.address.address,
				port: url.port === '' ? HTTPS_DEFAULT_PORT : Number(url.port),
				...(net.isIP(host) === 0 ? {servername: host} : {}),
				rejectUnauthorized: false,
				ALPNProtocols: ['http/1.1'],
				...trustOptions(certificates, additionalAnchor),
			});
			const timer = setTimeout(() => {
				socket.destroy();
				resolve(null);
			}, DESKTOP_OUTBOUND_HTTP_CERTIFICATE_INSPECTION_TIMEOUT_MS);
			timer.unref();
			socket.once('error', (error) => {
				clearTimeout(timer);
				logger.warn('Could not inspect an instance certificate', {origin: canonical, error});
				resolve(null);
			});
			socket.once('secureConnect', () => {
				clearTimeout(timer);
				const certificate = socket.getPeerX509Certificate();
				const authorizationError = socket.authorized ? null : String(socket.authorizationError ?? 'UNKNOWN');
				socket.destroy();
				resolve(certificate === undefined ? null : {certificate, authorizationError});
			});
		});
	}

	public async get(request: DesktopOutboundGETRequest): Promise<DesktopOutboundHTTPMessage> {
		if (this.inFlight >= DESKTOP_OUTBOUND_HTTP_MAX_IN_FLIGHT) {
			throw new DesktopOutboundHTTPCapacityError();
		}
		this.inFlight += 1;
		let released = false;
		const release = (): void => {
			if (released) {
				return;
			}
			released = true;
			this.inFlight -= 1;
		};
		try {
			const requirement = this.registeredRequirements.get(request.url.origin) ?? DesktopAddressRequirement.PUBLIC;
			if (requirement === DesktopAddressRequirement.PUBLIC && request.url.protocol !== 'https:') {
				throw blocked(DesktopOutboundBlockReason.INSECURE_TRANSPORT, request.context, request.url.hostname);
			}
			if (!(await this.routesDirect(request.url))) {
				if (
					requirement === DesktopAddressRequirement.PUBLIC &&
					proxiedHostScope(request.url.hostname) !== DesktopOriginAddressScope.PUBLIC
				) {
					throw blocked(DesktopOutboundBlockReason.NON_PUBLIC_ADDRESS, request.context, request.url.hostname);
				}
				return await this.issueProxied(request, release);
			}
			const pinned = await this.pinAddress(request.url.hostname, requirement, request.context);
			return await this.issue(request, pinned, release);
		} catch (error) {
			release();
			throw error;
		}
	}

	public async registerAnchoredOrigins({
		anchorOrigin,
		origins,
		unresolvedAnchorRequirement = null,
	}: DesktopAnchoredOriginRegistration): Promise<DesktopAddressRequirement> {
		this.requireAdmission();
		const canonicalAnchor = requireDesktopHTTPOrigin(anchorOrigin);
		const requirement = await this.anchorRequirement(canonicalAnchor, unresolvedAnchorRequirement);
		const canonicalOrigins = new Set<string>([canonicalAnchor]);
		for (const origin of origins) {
			canonicalOrigins.add(requireDesktopHTTPOrigin(origin));
		}
		let additions = 0;
		for (const origin of canonicalOrigins) {
			if (!this.registeredRequirements.has(origin)) {
				additions += 1;
			}
			const binding = this.bindings.get(origin);
			if (binding != null) {
				requireScope(binding, requirement);
			}
		}
		if (this.registeredRequirements.size + additions > DESKTOP_OUTBOUND_HTTP_MAX_ORIGINS) {
			throw new DesktopOutboundHTTPCapacityError('registered origin');
		}
		for (const origin of canonicalOrigins) {
			const current = this.registeredRequirements.get(origin);
			const next = current == null ? requirement : strictestRequirement(current, requirement);
			this.registeredRequirements.set(origin, next);
			const pending = this.pendingBindings.get(origin);
			if (pending != null) {
				pending.requirement = strictestRequirement(pending.requirement, next);
			}
		}
		return requirement;
	}

	private async anchorRequirement(
		canonicalAnchor: string,
		unresolvedAnchorRequirement: DesktopAddressRequirement | null,
	): Promise<DesktopAddressRequirement> {
		if (!(await this.routesDirect(new URL(canonicalAnchor)))) {
			return proxiedHostScope(new URL(canonicalAnchor).hostname) === DesktopOriginAddressScope.PUBLIC
				? DesktopAddressRequirement.PUBLIC
				: DesktopAddressRequirement.ANY;
		}
		let anchor: DesktopOriginAddressBinding;
		try {
			anchor = await this.ensureBinding(canonicalAnchor, DesktopAddressRequirement.ANY);
		} catch (error) {
			if (unresolvedAnchorRequirement === null || !isDesktopHostResolutionFailure(error)) {
				throw error;
			}
			return unresolvedAnchorRequirement;
		}
		return anchor.scope === DesktopOriginAddressScope.PUBLIC
			? DesktopAddressRequirement.PUBLIC
			: DesktopAddressRequirement.ANY;
	}

	public isRegisteredOrigin(origin: string): boolean {
		return this.registeredRequirements.has(requireDesktopHTTPOrigin(origin));
	}

	public registeredInstanceOrigins(): Array<string> {
		const origins: Array<string> = [];
		for (const [origin, requirement] of this.registeredRequirements) {
			if (
				origin.startsWith('https://') ||
				(requirement === DesktopAddressRequirement.ANY && origin.startsWith('http://'))
			) {
				origins.push(origin);
			}
		}
		return origins.sort();
	}

	public requireRegisteredOrigins(origins: ReadonlyArray<string>): void {
		for (const origin of origins) {
			const canonical = requireDesktopHTTPOrigin(origin);
			if (!this.registeredRequirements.has(canonical)) {
				throw new DesktopOutboundHTTPOriginNotRegisteredError(canonical);
			}
		}
	}

	public async request(request: DesktopOutboundHTTPRequest): Promise<DesktopOutboundHTTPMessage> {
		this.requireAdmission();
		const origin = requireDesktopHTTPOrigin(request.expectedOrigin);
		const target = requireDesktopHTTPTarget(request.url, origin);
		const maximumRequestBodyBytes = request.maximumRequestBodyBytes ?? DESKTOP_OUTBOUND_HTTP_MAX_REQUEST_BODY_BYTES;
		if (request.body instanceof Uint8Array && request.body.byteLength > maximumRequestBodyBytes) {
			throw new DesktopOutboundHTTPRequestBodyLimitError(maximumRequestBodyBytes);
		}
		const requirement = this.requirementFor(origin, request.originTrust);
		if (!(await this.routesDirect(target))) {
			const scope = proxiedHostScope(target.hostname);
			if (requirement === DesktopAddressRequirement.PUBLIC && scope !== DesktopOriginAddressScope.PUBLIC) {
				throw new DesktopOutboundHTTPPublicAddressRequiredError(origin);
			}
			if (scope === DesktopOriginAddressScope.PUBLIC && target.protocol !== 'https:') {
				throw new DesktopOutboundHTTPInsecureTransportError(origin);
			}
			this.requireAdmission();
			return await this.issueProxiedOriginRequest(request, target);
		}
		const binding = await this.ensureBinding(origin, requirement);
		if (binding.scope === DesktopOriginAddressScope.PUBLIC && target.protocol !== 'https:') {
			throw new DesktopOutboundHTTPInsecureTransportError(origin);
		}
		this.requireAdmission();
		return await this.issueOriginRequest(request, target, binding);
	}

	public async requireCleartextTransportAddress(origin: string): Promise<string> {
		this.requireAdmission();
		const canonical = requireDesktopHTTPOrigin(origin);
		const binding = await this.ensureBinding(
			canonical,
			this.registeredRequirements.get(canonical) ?? DesktopAddressRequirement.ANY,
		);
		if (binding.scope === DesktopOriginAddressScope.PUBLIC) {
			throw new DesktopOutboundHTTPInsecureTransportError(canonical);
		}
		return (binding.addresses.find((address) => address.family === 4) ?? binding.address).address;
	}

	private async getSecureAgents(): Promise<DesktopSecureAgents> {
		if (this.secureAgents !== null) {
			return this.secureAgents;
		}
		this.requireAdmission();
		const certificates = this.trustedCertificates ?? (await resolveDesktopTrustedCertificates());
		this.requireAdmission();
		if (this.secureAgents !== null) return this.secureAgents;
		const trust = certificates.length > 0 ? {ca: [...certificates]} : {};
		this.secureAgents = {
			request: new HappyEyeballsHttpsAgent({
				keepAlive: true,
				maxSockets: DESKTOP_OUTBOUND_HTTP_MAX_SOCKETS,
				...trust,
			}),
			originRequest: new HappyEyeballsHttpsAgent({
				keepAlive: true,
				...trust,
			}),
		};
		return this.secureAgents;
	}

	private forgetTrust(): void {
		if (this.trustedCertificates !== undefined || this.secureAgents === null || !forgetDesktopTrustedCertificates()) {
			return;
		}
		this.secureAgents.request.destroy();
		this.secureAgents.originRequest.destroy();
		this.secureAgents = null;
	}

	public cleanup(): void {
		if (!this.acceptingRequests) {
			return;
		}
		this.acceptingRequests = false;
		this.httpAgent.destroy();
		this.originRequestHttpAgent.destroy();
		this.secureAgents?.request.destroy();
		this.secureAgents?.originRequest.destroy();
		this.secureAgents = null;
		this.dropPinnedAgents();
		this.bindings.clear();
		this.registeredRequirements.clear();
	}

	private async routesDirect(url: URL): Promise<boolean> {
		return isDirectProxyRoute(await this.resolveProxy(url.href));
	}

	private issueProxied(request: DesktopOutboundGETRequest, release: () => void): Promise<DesktopOutboundHTTPMessage> {
		return this.sendProxied({
			body: null,
			headers: {},
			method: 'GET',
			signal: request.signal ?? null,
			target: request.url,
			timeout: () => new DesktopOutboundHTTPTimeoutError(),
			timeoutMs: request.timeoutMs,
			release,
		}).catch((error: unknown) => {
			if (request.signal?.aborted === true) {
				throw new DesktopOutboundHTTPRequestAbortedError(request.url.toString());
			}
			if (error instanceof DesktopOutboundHTTPTimeoutError) {
				throw error;
			}
			logger.warn('Outbound request failed', {context: request.context, hostname: request.url.hostname, error});
			throw new DesktopOutboundHTTPTransportError();
		});
	}

	private issueProxiedOriginRequest(
		request: DesktopOutboundHTTPRequest,
		target: URL,
	): Promise<DesktopOutboundHTTPMessage> {
		return this.sendProxied({
			body: this.proxiedRequestBody(request),
			headers: requestHeaders(request.headers),
			method: request.method,
			signal: request.signal,
			target,
			timeout: () => new DesktopOutboundHTTPRequestTimeoutError(target.toString(), request.timeoutMs),
			timeoutMs: request.timeoutMs,
		}).catch((error: unknown) => {
			if (request.signal?.aborted === true) {
				throw new DesktopOutboundHTTPRequestAbortedError(target.toString());
			}
			throw error;
		});
	}

	private async sendProxied({
		body,
		headers,
		method,
		signal,
		target,
		timeout,
		timeoutMs,
		release,
	}: DesktopProxiedSend): Promise<DesktopOutboundHTTPMessage> {
		const deadline = new AbortController();
		const timer = setTimeout(() => deadline.abort(timeout()), timeoutMs);
		timer.unref();
		const settle = (): void => {
			clearTimeout(timer);
			release?.();
		};
		try {
			const response = await this.sendThroughSession({
				body,
				headers,
				method,
				signal: signal == null ? deadline.signal : AbortSignal.any([deadline.signal, signal]),
				url: target,
			});
			response.message.on('end', settle);
			response.message.on('close', settle);
			response.message.on('error', settle);
			return {...response, url: target};
		} catch (error) {
			settle();
			throw error;
		}
	}

	private proxiedRequestBody(request: DesktopOutboundHTTPRequest): Uint8Array | Readable | null {
		const body = request.body;
		if (body == null || body instanceof Uint8Array) {
			return body;
		}
		const limit = createRequestBodyLimit(
			request.maximumRequestBodyBytes ?? DESKTOP_OUTBOUND_HTTP_MAX_REQUEST_BODY_BYTES,
		);
		const source = Readable.fromWeb(body as unknown as NodeReadableStream<Uint8Array>);
		source.on('error', (error: Error) => limit.destroy(error));
		return source.pipe(limit);
	}

	private async pinAddress(
		hostname: string,
		requirement: DesktopAddressRequirement,
		context: string,
	): Promise<ReadonlyArray<PinnedAddress>> {
		const literal = parseIPAddress(hostname);
		if (literal != null) {
			if (requirement === DesktopAddressRequirement.PUBLIC && !isPublicPinnedAddress(literal)) {
				throw blocked(DesktopOutboundBlockReason.NON_PUBLIC_ADDRESS, context, hostname);
			}
			return [literal];
		}
		let addresses: ReadonlyArray<string>;
		try {
			addresses = await this.resolveHost(hostname);
		} catch (error) {
			const reason =
				error instanceof DesktopOutboundHTTPTimeoutError
					? DesktopOutboundBlockReason.RESOLUTION_TIMEOUT
					: DesktopOutboundBlockReason.RESOLUTION_FAILED;
			throw blocked(reason, context, hostname);
		}
		const candidates = addresses.map((address) => parseIPAddress(address)).filter((value) => value != null);
		const pinned = selectPinnedAddresses(candidates);
		if (pinned.length === 0) {
			throw blocked(DesktopOutboundBlockReason.NO_USABLE_ADDRESS, context, hostname);
		}
		if (requirement === DesktopAddressRequirement.PUBLIC && pinned.some((address) => !isPublicPinnedAddress(address))) {
			throw blocked(DesktopOutboundBlockReason.NON_PUBLIC_ADDRESS, context, hostname);
		}
		return pinned;
	}

	private async resolveHost(hostname: string): Promise<ReadonlyArray<string>> {
		return await Promise.race([
			this.resolveHostAddresses(hostname),
			new Promise<never>((_resolve, reject) => {
				const timer = setTimeout(
					() => reject(new DesktopOutboundHTTPTimeoutError()),
					DESKTOP_OUTBOUND_HTTP_RESOLUTION_TIMEOUT_MS,
				);
				timer.unref();
			}),
		]);
	}

	private async issue(
		request: DesktopOutboundGETRequest,
		pinned: ReadonlyArray<PinnedAddress>,
		release: () => void,
	): Promise<DesktopOutboundHTTPMessage> {
		let agent: http.Agent;
		try {
			agent = request.url.protocol === 'https:' ? await this.secureAgentFor(request.url, 'request') : this.httpAgent;
			this.requireAdmission();
		} catch (error) {
			release();
			throw error;
		}
		return new Promise<DesktopOutboundHTTPMessage>((resolve, reject) => {
			const secure = request.url.protocol === 'https:';
			const transport = secure ? https : http;
			const connection = new AbortController();
			const connectionOptions = {
				agent,
				connectionSignal: connection.signal,
				lookup: createPinnedHostLookup(request.url.hostname, pinned),
				method: 'GET',
			};
			const clientRequest = transport.request(request.url, connectionOptions);
			const deadline = setTimeout(() => {
				const error = new DesktopOutboundHTTPTimeoutError();
				clientRequest.destroy(error);
				connection.abort(error);
			}, request.timeoutMs);
			deadline.unref();
			let settled = false;
			const onAbort = (): void => {
				const error = new DesktopOutboundHTTPRequestAbortedError(request.url.toString());
				clientRequest.destroy(error);
				connection.abort(error);
			};
			const settle = (): void => {
				if (settled) {
					return;
				}
				settled = true;
				clearTimeout(deadline);
				request.signal?.removeEventListener('abort', onAbort);
				release();
			};
			if (request.signal != null) {
				if (request.signal.aborted) {
					settle();
					clientRequest.destroy();
					reject(new DesktopOutboundHTTPRequestAbortedError(request.url.toString()));
					return;
				}
				request.signal.addEventListener('abort', onAbort);
			}
			clientRequest.on('error', (error) => {
				settle();
				if (error instanceof DesktopOutboundHTTPTimeoutError) {
					reject(error);
					return;
				}
				if (request.signal?.aborted === true) {
					reject(new DesktopOutboundHTTPRequestAbortedError(request.url.toString()));
					return;
				}
				logger.warn('Outbound request failed', {context: request.context, hostname: request.url.hostname, error});
				reject(new DesktopOutboundHTTPTransportError());
			});
			clientRequest.on('response', (message) => {
				message.on('end', settle);
				message.on('close', settle);
				message.on('error', settle);
				resolve({
					headers: message.headers,
					message,
					status: message.statusCode ?? 0,
					statusText: message.statusMessage ?? '',
					url: request.url,
				});
			});
			clientRequest.end();
		});
	}

	private requirementFor(origin: string, trust: DesktopOriginTrust): DesktopAddressRequirement {
		const registered = this.registeredRequirements.get(origin);
		if (registered != null) {
			return registered;
		}
		if (trust === DesktopOriginTrust.REGISTERED) {
			throw new DesktopOutboundHTTPOriginNotRegisteredError(origin);
		}
		return DesktopAddressRequirement.ANY;
	}

	private async ensureBinding(
		origin: string,
		requirement: DesktopAddressRequirement,
	): Promise<DesktopOriginAddressBinding> {
		this.requireAdmission();
		const existing = this.bindings.get(origin);
		if (existing != null && !existing.unreachable) {
			requireScope(existing, requirement);
			return existing;
		}
		const pending = this.pendingBindings.get(origin);
		if (pending != null) {
			pending.requirement = strictestRequirement(pending.requirement, requirement);
			const binding = await pending.operation;
			requireScope(binding, pending.requirement);
			return binding;
		}
		if (this.pendingBindings.size >= DESKTOP_OUTBOUND_HTTP_MAX_PENDING_RESOLUTIONS) {
			throw new DesktopOutboundHTTPCapacityError('pending resolution');
		}
		if (existing == null && this.bindings.size + this.pendingBindings.size >= DESKTOP_OUTBOUND_HTTP_MAX_ORIGINS) {
			throw new DesktopOutboundHTTPCapacityError('origin');
		}
		const record: DesktopPendingOriginBinding = {
			operation: this.resolveBinding(origin).then((binding) => {
				this.requireAdmission();
				requireScope(binding, record.requirement);
				this.bindings.set(origin, binding);
				return binding;
			}),
			requirement,
		};
		this.pendingBindings.set(origin, record);
		try {
			const binding = await record.operation;
			requireScope(binding, record.requirement);
			return binding;
		} finally {
			if (this.pendingBindings.get(origin) === record) {
				this.pendingBindings.delete(origin);
			}
		}
	}

	private async resolveBinding(origin: string): Promise<DesktopOriginAddressBinding> {
		const hostname = new URL(origin).hostname;
		const literal = parseIPAddress(hostname);
		if (literal != null) {
			return {address: literal, addresses: [literal], origin, scope: addressScope(literal), unreachable: false};
		}
		const rawAddresses = await this.resolveOriginHost(absoluteLookupHostname(hostname), origin);
		const candidates = rawAddresses.map((address) => parseIPAddress(address)).filter((value) => value != null);
		const addresses = selectPinnedAddresses(candidates);
		const primary = addresses[0];
		if (primary == null) {
			throw new DesktopOutboundHTTPEmptyResolutionError(origin);
		}
		return {address: primary, addresses, origin, scope: addressScope(primary), unreachable: false};
	}

	private markBindingUnreachable(binding: DesktopOriginAddressBinding): void {
		if (this.bindings.get(binding.origin) !== binding) {
			return;
		}
		this.bindings.set(binding.origin, {...binding, unreachable: true});
	}

	private async resolveOriginHost(hostname: string, origin: string): Promise<ReadonlyArray<string>> {
		if (this.activeResolutions >= DESKTOP_OUTBOUND_HTTP_MAX_PENDING_RESOLUTIONS) {
			throw new DesktopOutboundHTTPCapacityError('pending resolution');
		}
		this.activeResolutions += 1;
		try {
			return await Promise.race([
				this.resolveHostAddresses(hostname),
				new Promise<never>((_resolve, reject) => {
					const timeout = setTimeout(
						() => reject(new DesktopOutboundHTTPResolutionTimeoutError(origin)),
						DESKTOP_OUTBOUND_HTTP_RESOLUTION_TIMEOUT_MS,
					);
					timeout.unref();
				}),
			]);
		} finally {
			this.activeResolutions -= 1;
		}
	}

	private async issueOriginRequest(
		request: DesktopOutboundHTTPRequest,
		target: URL,
		binding: DesktopOriginAddressBinding,
	): Promise<DesktopOutboundHTTPMessage> {
		const agent =
			target.protocol === 'https:' ? await this.secureAgentFor(target, 'originRequest') : this.originRequestHttpAgent;
		this.requireAdmission();
		return new Promise<DesktopOutboundHTTPMessage>((resolve, reject) => {
			let attemptsRemaining = isReplayableRequest(request) ? DESKTOP_OUTBOUND_HTTP_STALE_SOCKET_ATTEMPTS : 0;
			let active: http.ClientRequest | null = null;
			let terminated = false;
			const connection = new AbortController();
			const destroyActive = (error: Error): void => {
				active?.destroy(error);
				connection.abort(error);
			};
			const releaseUnconnectedBinding = (): void => {
				const socket = active?.socket;
				if (socket == null || socket.connecting) {
					this.markBindingUnreachable(binding);
				}
			};
			const timeout = setTimeout(() => {
				terminated = true;
				releaseUnconnectedBinding();
				destroyActive(new DesktopOutboundHTTPRequestTimeoutError(target.toString(), request.timeoutMs));
			}, request.timeoutMs);
			timeout.unref();
			const onAbort = (): void => {
				terminated = true;
				releaseUnconnectedBinding();
				destroyActive(new DesktopOutboundHTTPRequestAbortedError(target.toString()));
			};
			request.signal?.addEventListener('abort', onAbort, {once: true});
			const settle = (): void => {
				clearTimeout(timeout);
				request.signal?.removeEventListener('abort', onAbort);
			};
			if (request.signal?.aborted === true) {
				settle();
				reject(new DesktopOutboundHTTPRequestAbortedError(target.toString()));
				return;
			}
			const attempt = (): void => {
				const transport = target.protocol === 'https:' ? https : http;
				const connectionOptions = {
					agent,
					connectionSignal: connection.signal,
					headers: requestHeaders(request.headers),
					lookup: createPinnedHostLookup(target.hostname, binding.addresses),
					method: request.method,
				};
				const clientRequest = transport.request(target, connectionOptions);
				active = clientRequest;
				clientRequest.on('error', (error) => {
					if (
						!terminated &&
						attemptsRemaining > 0 &&
						clientRequest.reusedSocket === true &&
						isStaleKeepAliveSocketError(error)
					) {
						attemptsRemaining -= 1;
						attempt();
						return;
					}
					settle();
					if (isUnreachableAddressError(error)) {
						this.markBindingUnreachable(binding);
					}
					if (isUntrustedCertificateError(error)) {
						this.forgetTrust();
					}
					reject(error);
				});
				clientRequest.on('response', (message) => {
					attemptsRemaining = 0;
					message.on('end', settle);
					message.on('close', settle);
					message.on('error', settle);
					resolve({
						headers: message.headers,
						message,
						status: message.statusCode ?? 0,
						statusText: message.statusMessage ?? '',
						url: target,
					});
				});
				this.sendRequestBody(clientRequest, request);
			};
			try {
				attempt();
			} catch (error) {
				destroyActive(error instanceof Error ? error : new Error(String(error)));
				settle();
				reject(error);
			}
		});
	}

	private sendRequestBody(clientRequest: http.ClientRequest, request: DesktopOutboundHTTPRequest): void {
		const body = request.body;
		if (body == null) {
			clientRequest.end();
			return;
		}
		if (body instanceof Uint8Array) {
			clientRequest.end(Buffer.from(body));
			return;
		}
		if (!clientRequest.hasHeader('content-length') && !clientRequest.hasHeader('transfer-encoding')) {
			clientRequest.setHeader('Transfer-Encoding', 'chunked');
		}
		const source = Readable.fromWeb(body as unknown as NodeReadableStream<Uint8Array>);
		const limit = createRequestBodyLimit(
			request.maximumRequestBodyBytes ?? DESKTOP_OUTBOUND_HTTP_MAX_REQUEST_BODY_BYTES,
		);
		source.on('error', (error: Error) => {
			limit.destroy(error);
			clientRequest.destroy(error);
		});
		limit.on('error', (error: Error) => {
			source.destroy(error);
			clientRequest.destroy(error);
		});
		clientRequest.once('close', () => {
			source.destroy();
			limit.destroy();
		});
		source.pipe(limit).pipe(clientRequest);
	}

	private requireAdmission(): void {
		if (!this.acceptingRequests) {
			throw new DesktopOutboundHTTPClosedError();
		}
	}
}

let sharedOutboundHTTP: DesktopOutboundHTTP | null = null;

export function getDesktopOutboundHTTP(): DesktopOutboundHTTP {
	sharedOutboundHTTP ??= new DesktopOutboundHTTP();
	return sharedOutboundHTTP;
}

export function registeredDesktopInstanceOrigins(): Array<string> {
	return sharedOutboundHTTP?.registeredInstanceOrigins() ?? [];
}

export function cleanupDesktopOutboundHTTP(): void {
	sharedOutboundHTTP?.cleanup();
	sharedOutboundHTTP = null;
}
