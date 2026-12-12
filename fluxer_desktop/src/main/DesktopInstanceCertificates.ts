// SPDX-License-Identifier: AGPL-3.0-or-later

import {X509Certificate} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import type {Duplex} from 'node:stream';
import type {TLSSocket} from 'node:tls';
import {createChildLogger} from '@electron/common/Logger';
import {
	certificateMatchesHost,
	describeCertificate,
	hasStrongCertificateKey,
	isCertificateCurrentlyValid,
	normalizeCertificateHost,
	UNTRUSTED_CERTIFICATE_CODES,
	verifyPinnedPeer,
} from '@electron/common/PinnedCertificate';
import {writeFileAtomically} from '@electron/main/AtomicFile';
import {HappyEyeballsHttpsAgent} from '@electron/main/DesktopHappyEyeballs';
import {
	type DesktopInstanceCertificateDetails,
	type DesktopInstanceCertificateProblem,
	DesktopInstanceCertificateProblemKind,
	type DesktopTrustedInstanceCertificate,
	isTrustableDesktopInstanceCertificateProblem,
} from '@fluxer/desktop_ipc/src/InstanceCertificateContract';
import {isObjectLike} from '@fluxer/record_utils/src/RecordGuards';
import {app} from 'electron';

const logger = createChildLogger('DesktopInstanceCertificates');

const STORE_FILE_NAME = 'trusted-instance-certificates.json';
const STORE_VERSION = 1;
const MAX_TRUSTED_CERTIFICATES = 64;
const PROBLEM_TTL_MS = 15 * 60 * 1000;
const CHROMIUM_VERIFICATION_CACHE_TTL_MS = 30 * 60 * 1000;
const MAX_CHROMIUM_REJECTIONS = 256;
const HANDSHAKE_TIMEOUT_MS = 30_000;
const FINGERPRINT_256 = /^(?:[0-9A-F]{2}:){31}[0-9A-F]{2}$/u;

export interface TrustedInstanceCertificateRecord extends DesktopTrustedInstanceCertificate {
	readonly pem: string;
	readonly authority: boolean;
}

export interface InstanceCertificateFinding {
	readonly problem: DesktopInstanceCertificateProblem;
	readonly pem: string;
	readonly authority: boolean;
}

interface RecordedProblem {
	readonly finding: InstanceCertificateFinding;
	readonly recordedAt: number;
}

class DesktopInstanceCertificateNotOfferedError extends Error {
	public constructor(origin: string) {
		super(`No certificate for ${origin} is waiting to be trusted`);
		this.name = 'DesktopInstanceCertificateNotOfferedError';
	}
}

type ChangeListener = () => void;

class DesktopInstanceCertificateStoreFullError extends Error {
	public constructor() {
		super(`Fluxer trusts at most ${MAX_TRUSTED_CERTIFICATES} instance certificates`);
		this.name = 'DesktopInstanceCertificateStoreFullError';
	}
}

function hostOfOrigin(origin: string): string {
	return normalizeCertificateHost(new URL(origin).hostname);
}

function parseDetails(value: unknown): DesktopInstanceCertificateDetails | null {
	if (!isObjectLike(value)) {
		return null;
	}
	const {fingerprint256, subject, issuer, validFrom, validTo} = value;
	if (
		typeof fingerprint256 !== 'string' ||
		!FINGERPRINT_256.test(fingerprint256) ||
		typeof subject !== 'string' ||
		typeof issuer !== 'string' ||
		typeof validFrom !== 'number' ||
		typeof validTo !== 'number'
	) {
		return null;
	}
	return {fingerprint256, subject, issuer, validFrom, validTo};
}

function parseTrusted(value: unknown): TrustedInstanceCertificateRecord | null {
	if (
		!isObjectLike(value) ||
		typeof value.origin !== 'string' ||
		typeof value.trustedAt !== 'number' ||
		typeof value.pem !== 'string' ||
		typeof value.authority !== 'boolean'
	) {
		return null;
	}
	let origin: string;
	try {
		origin = new URL(value.origin).origin;
	} catch {
		return null;
	}
	if (origin !== value.origin || !origin.startsWith('https://')) {
		return null;
	}
	const certificate = parseDetails(value.certificate);
	if (certificate === null || pemFingerprint(value.pem) !== certificate.fingerprint256) {
		return null;
	}
	return {origin, certificate, trustedAt: value.trustedAt, pem: value.pem, authority: value.authority};
}

function pemFingerprint(pem: string): string | null {
	try {
		return new X509Certificate(pem).fingerprint256;
	} catch {
		return null;
	}
}

export class DesktopInstanceCertificates {
	private readonly file: string;
	private readonly trusted = new Map<string, TrustedInstanceCertificateRecord>();
	private readonly problems = new Map<string, RecordedProblem>();
	private readonly chromiumRejections = new Map<string, number>();
	private readonly listeners = new Set<ChangeListener>();
	private loaded = false;
	private writes: Promise<void> = Promise.resolve();

	public constructor(file: string) {
		this.file = file;
	}

	public load(): void {
		if (this.loaded) {
			return;
		}
		this.loaded = true;
		let raw: string;
		try {
			raw = fs.readFileSync(this.file, 'utf8');
		} catch (error) {
			if ((error as NodeJS.ErrnoException).code !== 'ENOENT') {
				logger.warn('Could not read the trusted instance certificates', error);
			}
			return;
		}
		try {
			const parsed: unknown = JSON.parse(raw);
			if (!isObjectLike(parsed) || parsed.version !== STORE_VERSION || !Array.isArray(parsed.certificates)) {
				logger.warn('Ignoring trusted instance certificates in an unknown format');
				return;
			}
			for (const entry of parsed.certificates.slice(0, MAX_TRUSTED_CERTIFICATES)) {
				const trusted = parseTrusted(entry);
				if (trusted !== null) {
					this.trusted.set(trusted.origin, trusted);
				}
			}
		} catch (error) {
			logger.warn('Could not parse the trusted instance certificates', error);
		}
	}

	public hasTrusted(): boolean {
		return this.trusted.size > 0;
	}

	public trustedFor(origin: string): TrustedInstanceCertificateRecord | null {
		return this.trusted.get(origin) ?? null;
	}

	public trustedForHost(hostname: string): ReadonlyArray<TrustedInstanceCertificateRecord> {
		const host = normalizeCertificateHost(hostname);
		return [...this.trusted.values()].filter((entry) => hostOfOrigin(entry.origin) === host);
	}

	public list(): ReadonlyArray<DesktopTrustedInstanceCertificate> {
		return this.records().map(({origin, certificate, trustedAt}) => ({origin, certificate, trustedAt}));
	}

	private records(): ReadonlyArray<TrustedInstanceCertificateRecord> {
		return [...this.trusted.values()].sort((left, right) => left.origin.localeCompare(right.origin));
	}

	public onChange(listener: ChangeListener): () => void {
		this.listeners.add(listener);
		return () => this.listeners.delete(listener);
	}

	public recordFinding(finding: InstanceCertificateFinding): void {
		this.problems.set(finding.problem.origin, {finding, recordedAt: Date.now()});
	}

	private findingFor(origin: string): InstanceCertificateFinding | null {
		const recorded = this.problems.get(origin);
		if (recorded === undefined) {
			return null;
		}
		if (Date.now() - recorded.recordedAt > PROBLEM_TTL_MS) {
			this.problems.delete(origin);
			return null;
		}
		return recorded.finding;
	}

	public problemFor(origin: string): DesktopInstanceCertificateProblem | null {
		return this.findingFor(origin)?.problem ?? null;
	}

	public recordChromiumRejection(hostname: string): void {
		const key = normalizeCertificateHost(hostname);
		this.chromiumRejections.delete(key);
		this.chromiumRejections.set(key, Date.now());
		if (this.chromiumRejections.size > MAX_CHROMIUM_REJECTIONS) {
			const oldest = this.chromiumRejections.keys().next().value;
			if (oldest !== undefined) {
				this.chromiumRejections.delete(oldest);
			}
		}
	}

	private chromiumRejectedRecently(origin: string): boolean {
		const rejectedAt = this.chromiumRejections.get(hostOfOrigin(origin));
		return rejectedAt !== undefined && Date.now() - rejectedAt < CHROMIUM_VERIFICATION_CACHE_TTL_MS;
	}

	public async trustOffered(origin: string, fingerprint256: string): Promise<boolean> {
		const finding = this.findingFor(origin);
		if (
			finding === null ||
			!isTrustableDesktopInstanceCertificateProblem(finding.problem) ||
			finding.problem.certificate.fingerprint256 !== fingerprint256
		) {
			throw new DesktopInstanceCertificateNotOfferedError(origin);
		}
		if (!this.trusted.has(origin) && this.trusted.size >= MAX_TRUSTED_CERTIFICATES) {
			throw new DesktopInstanceCertificateStoreFullError();
		}
		this.trusted.set(origin, {
			origin,
			certificate: finding.problem.certificate,
			trustedAt: Date.now(),
			pem: finding.pem,
			authority: finding.authority,
		});
		this.problems.delete(origin);
		await this.persist();
		return this.chromiumRejectedRecently(origin);
	}

	public async forget(origin: string): Promise<void> {
		this.problems.delete(origin);
		if (!this.trusted.delete(origin)) {
			return;
		}
		await this.persist();
	}

	private persist(): Promise<void> {
		const contents = `${JSON.stringify({version: STORE_VERSION, certificates: this.records()})}\n`;
		this.notify();
		const write = this.writes.then(() => writeFileAtomically(this.file, contents, 0o600));
		this.writes = write.catch((error: unknown) => {
			logger.warn('Could not save the trusted instance certificates', error);
		});
		return write;
	}

	private notify(): void {
		for (const listener of this.listeners) {
			try {
				listener();
			} catch (error) {
				logger.warn('A trusted instance certificate listener failed', error);
			}
		}
	}
}

interface InstanceCertificateClassification {
	readonly origin: string;
	readonly certificate: X509Certificate;
	readonly anchor: X509Certificate;
	readonly authorizationError: string | null;
	readonly trusted: TrustedInstanceCertificateRecord | null;
	readonly now: number;
}

function problemKind({
	origin,
	certificate,
	anchor,
	authorizationError,
	trusted,
	now,
}: InstanceCertificateClassification): DesktopInstanceCertificateProblemKind | null {
	if (authorizationError === null) {
		return null;
	}
	if (!isCertificateCurrentlyValid(certificate, now)) {
		return DesktopInstanceCertificateProblemKind.EXPIRED;
	}
	if (!certificateMatchesHost(certificate, new URL(origin).hostname)) {
		return DesktopInstanceCertificateProblemKind.NAME_MISMATCH;
	}
	if (!hasStrongCertificateKey(certificate) || !UNTRUSTED_CERTIFICATE_CODES.has(authorizationError)) {
		return DesktopInstanceCertificateProblemKind.REJECTED;
	}
	if (trusted === null) {
		return DesktopInstanceCertificateProblemKind.UNTRUSTED;
	}
	return trusted.certificate.fingerprint256 === anchor.fingerprint256
		? null
		: DesktopInstanceCertificateProblemKind.CHANGED;
}

export function classifyInstanceCertificate(
	request: InstanceCertificateClassification,
): InstanceCertificateFinding | null {
	const kind = problemKind(request);
	if (kind === null) {
		return null;
	}
	return {
		problem: {
			origin: request.origin,
			kind,
			certificate: describeCertificate(request.anchor),
			trustedFingerprint256: request.trusted?.certificate.fingerprint256 ?? null,
		},
		pem: request.anchor.toString(),
		authority: request.anchor.fingerprint256 !== request.certificate.fingerprint256,
	};
}

let sharedInstanceCertificates: DesktopInstanceCertificates | null = null;

export function getDesktopInstanceCertificates(): DesktopInstanceCertificates {
	if (sharedInstanceCertificates === null) {
		sharedInstanceCertificates = new DesktopInstanceCertificates(path.join(app.getPath('userData'), STORE_FILE_NAME));
		sharedInstanceCertificates.load();
	}
	return sharedInstanceCertificates;
}

class PinnedCertificateHandshakeTimeoutError extends Error {
	public readonly code = 'ETIMEDOUT';

	public constructor() {
		super('The TLS handshake with the pinned certificate host timed out');
		this.name = 'PinnedCertificateHandshakeTimeoutError';
	}
}

type CreatedConnectionCallback = (error: Error | null, stream: Duplex) => void;
type ConnectionCompletion = (...args: [error: Error, stream: undefined] | [error: null, stream: Duplex]) => void;

interface PinnedCertificateConnectOptions {
	readonly host?: string | null;
	readonly hostname?: string | null;
	readonly servername?: string | null;
}

export class PinnedCertificateHttpsAgent extends HappyEyeballsHttpsAgent {
	public readonly fingerprint256: string;

	public constructor(fingerprint256: string, options: ConstructorParameters<typeof HappyEyeballsHttpsAgent>[0]) {
		super({...options, rejectUnauthorized: false, maxCachedSessions: 0});
		this.fingerprint256 = fingerprint256;
	}

	public override createConnection(
		options: PinnedCertificateConnectOptions,
		callback?: CreatedConnectionCallback,
	): Duplex | null | undefined {
		if (callback == null) {
			throw new TypeError('Pinned certificate connections need a creation callback');
		}
		const complete = callback as ConnectionCompletion;
		const hostname = options.servername || options.hostname || options.host || '';
		const verify = (socket: TLSSocket): void => {
			const failure = verifyPinnedPeer(socket, this.fingerprint256, hostname);
			if (failure !== null) {
				socket.destroy();
				complete(failure, undefined);
				return;
			}
			complete(null, socket);
		};
		const whenSecure = (error: Error | null, stream: Duplex | undefined): void => {
			if (error != null || stream == null) {
				complete(error ?? new Error('The pinned certificate connection failed'), undefined);
				return;
			}
			const socket = stream as TLSSocket;
			const deadline = setTimeout(
				() => socket.destroy(new PinnedCertificateHandshakeTimeoutError()),
				HANDSHAKE_TIMEOUT_MS,
			);
			deadline.unref();
			const onError = (socketError: Error): void => {
				clearTimeout(deadline);
				complete(socketError, undefined);
			};
			socket.once('error', onError);
			socket.once('secureConnect', () => {
				clearTimeout(deadline);
				socket.removeListener('error', onError);
				verify(socket);
			});
		};
		const created = super.createConnection(options, whenSecure as CreatedConnectionCallback);
		if (created != null) {
			whenSecure(null, created);
		}
		return undefined;
	}
}
