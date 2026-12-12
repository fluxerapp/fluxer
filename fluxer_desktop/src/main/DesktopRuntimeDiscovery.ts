// SPDX-License-Identifier: AGPL-3.0-or-later

import {X509Certificate} from 'node:crypto';
import {getLaunchInstanceEndpointOverride} from '@electron/common/DesktopConfig';
import {errorMessage} from '@electron/common/ErrorMessage';
import {createChildLogger} from '@electron/common/Logger';
import {
	isCertificateCurrentlyValid,
	isCertificateFailure,
	UNTRUSTED_CERTIFICATE_CODES,
} from '@electron/common/PinnedCertificate';
import {getDesktopAppStorage} from '@electron/main/DesktopAppStorage';
import {classifyInstanceCertificate, getDesktopInstanceCertificates} from '@electron/main/DesktopInstanceCertificates';
import {
	DesktopAddressRequirement,
	type DesktopPeerCertificate,
	getDesktopOutboundHTTP,
	isDesktopHostResolutionFailure,
	requireDesktopHTTPOrigin,
} from '@electron/main/DesktopOutboundHTTP';
import {
	type LocalAppRuntimePlan,
	localAppRuntimePlanFromDiscovery,
	runtimePlanTrustedHTTPOrigins,
} from '@electron/main/LocalAppRuntimePlans';
import {getDesktopSelectedInstanceClient, InstanceRedirectRefusedError} from '@electron/main/SelectedInstanceFetch';
import {Headers as HttpHeader} from '@fluxer/constants/src/Headers';
import {HttpStatus, MimeType} from '@fluxer/constants/src/HttpConstants';
import {
	DesktopRuntimeDiscoveryFailure,
	isUnreachableDesktopRuntimeDiscoveryFailure,
} from '@fluxer/desktop_ipc/src/LocalAppRuntimeContract';
import {
	buildInstanceDiscoveryCandidates,
	InstanceDiscoveryOriginMismatchError,
	InstanceRequiresNewerClientError,
	parseInstanceDiscoveryDocument,
	requireDiscoveryDeclaresItsOwnOrigin,
} from '@fluxer/instance_bootstrap/src/Discovery';
import {InstanceEndpointKind, normalizeInstanceEndpoint} from '@fluxer/instance_bootstrap/src/EndpointNormalization';
import {selfSignedRootCertificateURL} from '@fluxer/instance_bootstrap/src/NetworkOrigin';
import {officialClientApiEndpointForAlias} from '@fluxer/instance_bootstrap/src/OfficialInstance';

const log = createChildLogger('DesktopRuntimeDiscovery');

const DISCOVERY_TIMEOUT_MS = 15_000;
const ROOT_CERTIFICATE_TIMEOUT_MS = 10_000;
const LAST_SERVED_DISCOVERY_MARKER_PREFIX = 'runtime_discovery.v1:';

interface ResolveDesktopRuntimeConfigInput {
	readonly input: string;
	readonly signal: AbortSignal | null;
}

interface DiscoveryAttempt {
	readonly url: string;
	readonly reason: string;
	readonly failure: DesktopRuntimeDiscoveryFailure;
}

interface LastServedDiscovery {
	readonly url: string;
	readonly document: unknown;
	readonly anchorRequirement?: DesktopAddressRequirement;
}

interface ResolvedRuntimePlan {
	readonly plan: LocalAppRuntimePlan;
	readonly served: LastServedDiscovery | null;
	readonly rememberedAnchorRequirement: DesktopAddressRequirement | null;
	readonly attempts: ReadonlyArray<DiscoveryAttempt>;
}

class DiscoveryDocumentFetchError extends Error {
	public readonly failure: DesktopRuntimeDiscoveryFailure;

	public constructor(reason: string, failure: DesktopRuntimeDiscoveryFailure) {
		super(reason);
		this.name = 'DiscoveryDocumentFetchError';
		this.failure = failure;
	}
}

const FAILURE_PRIORITY: ReadonlyArray<DesktopRuntimeDiscoveryFailure> = [
	DesktopRuntimeDiscoveryFailure.NEEDS_NEWER_CLIENT,
	DesktopRuntimeDiscoveryFailure.API_ELSEWHERE,
	DesktopRuntimeDiscoveryFailure.FAILED,
	DesktopRuntimeDiscoveryFailure.NOT_FOUND,
	DesktopRuntimeDiscoveryFailure.REDIRECTED,
	DesktopRuntimeDiscoveryFailure.NOT_JSON,
	DesktopRuntimeDiscoveryFailure.UNREACHABLE,
];

class DesktopRuntimeEndpointInputError extends TypeError {
	public constructor(input: string) {
		super(`Desktop runtime endpoint input is not an absolute http(s) API endpoint: ${input}`);
		this.name = 'DesktopRuntimeEndpointInputError';
	}
}

class DesktopRuntimeDiscoveryFailedError extends Error {
	public readonly apiEndpoint: string;
	public readonly attempts: ReadonlyArray<DiscoveryAttempt>;

	public constructor(
		apiEndpoint: string,
		attempts: ReadonlyArray<DiscoveryAttempt>,
		failure: DesktopRuntimeDiscoveryFailure,
	) {
		const described = attempts.map((attempt) => `${attempt.url} (${attempt.reason})`).join('; ');
		super(`No usable instance discovery document was served for ${apiEndpoint}: ${described}`);
		this.name = failure;
		this.apiEndpoint = apiEndpoint;
		this.attempts = attempts;
	}
}

class DesktopRuntimeDiscoveryDeclaredElsewhereError extends DesktopRuntimeDiscoveryFailedError {
	public readonly declaredApiEndpoint: string;

	public constructor(apiEndpoint: string, attempts: ReadonlyArray<DiscoveryAttempt>, declaredApiEndpoint: string) {
		super(apiEndpoint, attempts, DesktopRuntimeDiscoveryFailure.API_ELSEWHERE);
		this.declaredApiEndpoint = declaredApiEndpoint;
	}
}

function fetchFailure(error: unknown): DesktopRuntimeDiscoveryFailure {
	if (error instanceof DiscoveryDocumentFetchError) {
		return error.failure;
	}
	return error instanceof InstanceRedirectRefusedError
		? DesktopRuntimeDiscoveryFailure.REDIRECTED
		: DesktopRuntimeDiscoveryFailure.UNREACHABLE;
}

function documentFailure(error: unknown): DesktopRuntimeDiscoveryFailure {
	if (error instanceof InstanceRequiresNewerClientError) {
		return DesktopRuntimeDiscoveryFailure.NEEDS_NEWER_CLIENT;
	}
	return error instanceof InstanceDiscoveryOriginMismatchError
		? DesktopRuntimeDiscoveryFailure.API_ELSEWHERE
		: DesktopRuntimeDiscoveryFailure.FAILED;
}

function mostSpecificFailure(
	attempts: ReadonlyArray<DiscoveryAttempt>,
	unreachable: boolean,
): DesktopRuntimeDiscoveryFailure {
	const found = FAILURE_PRIORITY.find(
		(failure) =>
			isUnreachableDesktopRuntimeDiscoveryFailure(failure) === unreachable &&
			attempts.some((attempt) => attempt.failure === failure),
	);
	return found ?? (unreachable ? DesktopRuntimeDiscoveryFailure.UNREACHABLE : DesktopRuntimeDiscoveryFailure.FAILED);
}

function requireDesktopRuntimeAPIEndpoint(input: string): string {
	const normalized = normalizeInstanceEndpoint(input, InstanceEndpointKind.API);
	if (normalized == null || !normalized.includes('://')) {
		throw new DesktopRuntimeEndpointInputError(input);
	}
	return officialClientApiEndpointForAlias(normalized) ?? normalized;
}

export function desktopRuntimeAnchorOrigin(input: string): string {
	return requireDesktopHTTPOrigin(new URL(requireDesktopRuntimeAPIEndpoint(input)).origin);
}

async function fetchInstanceRootCertificate(origin: string): Promise<X509Certificate | null> {
	const url = selfSignedRootCertificateURL(origin);
	if (url === null) {
		return null;
	}
	try {
		const response = await getDesktopSelectedInstanceClient().fetch({
			expectedOrigin: new URL(url).origin,
			method: 'GET',
			timeoutMs: ROOT_CERTIFICATE_TIMEOUT_MS,
			url,
		});
		if (!response.ok || response.body === null) {
			return null;
		}
		const root = new X509Certificate(response.body);
		const selfSigned = root.checkIssued(root) && root.verify(root.publicKey);
		return root.ca && selfSigned && isCertificateCurrentlyValid(root, Date.now()) ? root : null;
	} catch (error) {
		log.info('The instance does not serve a usable root certificate', {origin, error});
		return null;
	}
}

async function instanceCertificateAnchor(origin: string, peer: DesktopPeerCertificate): Promise<X509Certificate> {
	const leaf = peer.certificate;
	if (peer.authorizationError === null || !UNTRUSTED_CERTIFICATE_CODES.has(peer.authorizationError)) {
		return leaf;
	}
	const root = await fetchInstanceRootCertificate(origin);
	if (root === null || root.fingerprint256 === leaf.fingerprint256) {
		return leaf;
	}
	const viaRoot = await getDesktopOutboundHTTP().inspectCertificate(origin, root.toString());
	return viaRoot?.authorizationError === null && viaRoot.certificate.fingerprint256 === leaf.fingerprint256
		? root
		: leaf;
}

async function recordCertificateProblem(origin: string): Promise<boolean> {
	let peer: DesktopPeerCertificate | null;
	let anchor: X509Certificate;
	try {
		peer = await getDesktopOutboundHTTP().inspectCertificate(origin);
		if (peer === null) {
			return false;
		}
		anchor = await instanceCertificateAnchor(origin, peer);
	} catch (error) {
		log.warn('Could not inspect the instance certificate', {origin, error});
		return false;
	}
	const certificates = getDesktopInstanceCertificates();
	const finding = classifyInstanceCertificate({
		origin,
		certificate: peer.certificate,
		anchor,
		authorizationError: peer.authorizationError,
		trusted: certificates.trustedFor(origin),
		now: Date.now(),
	});
	if (finding === null) {
		return false;
	}
	log.warn('Instance discovery stopped at a certificate this device does not trust', {
		origin,
		kind: finding.problem.kind,
		fingerprint256: finding.problem.certificate.fingerprint256,
		authority: finding.authority,
	});
	certificates.recordFinding(finding);
	return true;
}

const backgroundRefreshes = new Map<string, Promise<void>>();
const refreshedThisLaunch = new Set<string>();

export function allowRememberedRuntimePlans(): void {
	refreshedThisLaunch.clear();
}

export async function resolveDesktopRuntimePlan({
	input,
	signal,
}: ResolveDesktopRuntimeConfigInput): Promise<LocalAppRuntimePlan> {
	const apiEndpoint = requireDesktopRuntimeAPIEndpoint(input);
	if (refreshedThisLaunch.has(apiEndpoint)) {
		return await resolveFromNetwork(apiEndpoint, signal);
	}
	const remembered = await restoreRememberedRuntimePlanAt(apiEndpoint, apiEndpoint);
	if (remembered === null) {
		refreshedThisLaunch.add(apiEndpoint);
		return await resolveFromNetwork(apiEndpoint, signal);
	}
	if (!backgroundRefreshes.has(apiEndpoint)) {
		const refresh = resolveFromNetwork(apiEndpoint, null)
			.then(
				() => undefined,
				(error: unknown) => {
					log.warn('Background instance discovery refresh failed', {apiEndpoint, error});
				},
			)
			.finally(() => {
				backgroundRefreshes.delete(apiEndpoint);
				refreshedThisLaunch.add(apiEndpoint);
			});
		backgroundRefreshes.set(apiEndpoint, refresh);
	}
	return remembered;
}

async function resolveFromNetwork(apiEndpoint: string, signal: AbortSignal | null): Promise<LocalAppRuntimePlan> {
	try {
		return await resolveDesktopRuntimePlanAt(apiEndpoint, signal);
	} catch (error) {
		if (!(error instanceof DesktopRuntimeDiscoveryDeclaredElsewhereError)) {
			throw error;
		}
		log.info('Instance discovery declared another API origin, resolving that instance', {
			input: apiEndpoint,
			declaredApiEndpoint: error.declaredApiEndpoint,
		});
		return resolveDesktopRuntimePlanAt(error.declaredApiEndpoint, signal, error.apiEndpoint);
	}
}

async function resolveDesktopRuntimePlanAt(
	input: string,
	signal: AbortSignal | null,
	followedFrom: string | null = null,
): Promise<LocalAppRuntimePlan> {
	const apiEndpoint = requireDesktopRuntimeAPIEndpoint(input);
	const anchorOrigin = requireDesktopHTTPOrigin(new URL(apiEndpoint).origin);
	const resolved = await fetchRuntimePlan(apiEndpoint, anchorOrigin, signal, followedFrom !== null);
	let anchorRequirement: DesktopAddressRequirement;
	try {
		anchorRequirement = await getDesktopOutboundHTTP().registerAnchoredOrigins({
			anchorOrigin,
			origins: runtimePlanTrustedHTTPOrigins(resolved.plan),
			unresolvedAnchorRequirement: resolved.rememberedAnchorRequirement,
		});
	} catch (error) {
		if (resolved.served === null && isDesktopHostResolutionFailure(error)) {
			throw new DesktopRuntimeDiscoveryFailedError(
				apiEndpoint,
				resolved.attempts,
				DesktopRuntimeDiscoveryFailure.UNREACHABLE,
			);
		}
		throw error;
	}
	if (resolved.served !== null) {
		for (const endpoint of new Set([apiEndpoint, followedFrom ?? apiEndpoint])) {
			void rememberLastServedDiscovery(endpoint, {...resolved.served, anchorRequirement});
		}
	}
	return resolved.plan;
}

export async function restoreRememberedRuntimePlan(instanceKey: string): Promise<LocalAppRuntimePlan | null> {
	let apiEndpoint: string;
	try {
		apiEndpoint = requireDesktopRuntimeAPIEndpoint(instanceKey);
	} catch {
		return null;
	}
	return await restoreRememberedRuntimePlanAt(apiEndpoint, instanceKey);
}

async function restoreRememberedRuntimePlanAt(
	apiEndpoint: string,
	instanceKey: string,
): Promise<LocalAppRuntimePlan | null> {
	const remembered = await readLastServedDiscovery(apiEndpoint);
	if (remembered === null || remembered.plan.instanceKey !== instanceKey) {
		return null;
	}
	await getDesktopOutboundHTTP().registerAnchoredOrigins({
		anchorOrigin: requireDesktopHTTPOrigin(new URL(apiEndpoint).origin),
		origins: runtimePlanTrustedHTTPOrigins(remembered.plan),
		unresolvedAnchorRequirement: remembered.anchorRequirement,
	});
	return remembered.plan;
}

export function desktopRuntimeInitialInput(): string | null {
	return getLaunchInstanceEndpointOverride();
}

async function fetchRuntimePlan(
	apiEndpoint: string,
	anchorOrigin: string,
	signal: AbortSignal | null,
	followed: boolean,
): Promise<ResolvedRuntimePlan> {
	const candidates = buildInstanceDiscoveryCandidates({input: apiEndpoint});
	const attempts: Array<DiscoveryAttempt> = [];
	let declaredApiEndpoint: string | null = null;
	let instanceUnreachable = candidates.length > 0;
	for (const url of candidates) {
		let document: unknown;
		try {
			document = await fetchDiscoveryDocument(url, anchorOrigin, signal);
		} catch (error) {
			if (signal?.aborted !== true && isCertificateFailure(error) && (await recordCertificateProblem(anchorOrigin))) {
				attempts.push({url, reason: errorMessage(error), failure: DesktopRuntimeDiscoveryFailure.CERTIFICATE});
				throw new DesktopRuntimeDiscoveryFailedError(apiEndpoint, attempts, DesktopRuntimeDiscoveryFailure.CERTIFICATE);
			}
			const failure = fetchFailure(error);
			instanceUnreachable &&= signal?.aborted !== true && isUnreachableDesktopRuntimeDiscoveryFailure(failure);
			attempts.push({url, reason: errorMessage(error), failure});
			continue;
		}
		try {
			const plan = runtimePlanFromServedDiscovery(url, document);
			return {plan, served: {url, document}, rememberedAnchorRequirement: null, attempts};
		} catch (error) {
			instanceUnreachable = false;
			if (error instanceof InstanceDiscoveryOriginMismatchError) {
				declaredApiEndpoint ??= error.declared;
			}
			attempts.push({url, reason: errorMessage(error), failure: documentFailure(error)});
		}
	}
	if (!instanceUnreachable) {
		if (declaredApiEndpoint !== null && !followed) {
			throw new DesktopRuntimeDiscoveryDeclaredElsewhereError(apiEndpoint, attempts, declaredApiEndpoint);
		}
		throw new DesktopRuntimeDiscoveryFailedError(apiEndpoint, attempts, mostSpecificFailure(attempts, false));
	}
	const lastServed = await readLastServedDiscovery(apiEndpoint);
	if (lastServed === null) {
		throw new DesktopRuntimeDiscoveryFailedError(apiEndpoint, attempts, mostSpecificFailure(attempts, true));
	}
	log.warn('Instance discovery is unreachable, using the last served discovery document', {apiEndpoint, attempts});
	return {
		plan: lastServed.plan,
		served: null,
		rememberedAnchorRequirement: lastServed.anchorRequirement,
		attempts,
	};
}

async function rememberLastServedDiscovery(apiEndpoint: string, served: LastServedDiscovery): Promise<void> {
	const storage = getDesktopAppStorage();
	if (storage === null) {
		return;
	}
	try {
		await storage.setMarker(`${LAST_SERVED_DISCOVERY_MARKER_PREFIX}${apiEndpoint}`, JSON.stringify(served));
	} catch (error) {
		log.warn('Failed to remember the served discovery document', {apiEndpoint, error});
	}
}

interface RememberedRuntimePlan {
	readonly plan: LocalAppRuntimePlan;
	readonly anchorRequirement: DesktopAddressRequirement | null;
}

function readAnchorRequirement(value: unknown): DesktopAddressRequirement | null {
	return value === DesktopAddressRequirement.ANY || value === DesktopAddressRequirement.PUBLIC ? value : null;
}

async function readLastServedDiscovery(apiEndpoint: string): Promise<RememberedRuntimePlan | null> {
	const storage = getDesktopAppStorage();
	if (storage === null) {
		return null;
	}
	try {
		const value = await storage.getMarker(`${LAST_SERVED_DISCOVERY_MARKER_PREFIX}${apiEndpoint}`);
		if (value === null) {
			return null;
		}
		const {url, document, anchorRequirement} = JSON.parse(value) as Partial<LastServedDiscovery>;
		if (typeof url !== 'string') {
			return null;
		}
		return {
			plan: runtimePlanFromServedDiscovery(url, document),
			anchorRequirement: readAnchorRequirement(anchorRequirement),
		};
	} catch (error) {
		log.warn('Failed to read the last served discovery document', {apiEndpoint, error});
		return null;
	}
}

function runtimePlanFromServedDiscovery(url: string, document: unknown): LocalAppRuntimePlan {
	requireDiscoveryDeclaresItsOwnOrigin(url, parseInstanceDiscoveryDocument(document));
	return localAppRuntimePlanFromDiscovery(document);
}

async function fetchDiscoveryDocument(
	url: string,
	expectedOrigin: string,
	signal: AbortSignal | null,
): Promise<unknown> {
	const response = await getDesktopSelectedInstanceClient().fetch({
		expectedOrigin,
		headers: {[HttpHeader.ACCEPT]: MimeType.JSON},
		method: 'GET',
		signal,
		timeoutMs: DISCOVERY_TIMEOUT_MS,
		url,
	});
	if (!response.ok) {
		throw new DiscoveryDocumentFetchError(
			`responded HTTP ${response.status.toString()}`,
			response.status >= HttpStatus.INTERNAL_SERVER_ERROR
				? DesktopRuntimeDiscoveryFailure.UNREACHABLE
				: DesktopRuntimeDiscoveryFailure.NOT_FOUND,
		);
	}
	if (!isJSONContentType(response.headers['content-type'])) {
		throw new DiscoveryDocumentFetchError(
			'responded without a JSON content type',
			DesktopRuntimeDiscoveryFailure.NOT_JSON,
		);
	}
	if (response.body == null) {
		throw new DiscoveryDocumentFetchError('responded without a body', DesktopRuntimeDiscoveryFailure.NOT_JSON);
	}
	try {
		return JSON.parse(response.body.toString('utf8'));
	} catch {
		throw new DiscoveryDocumentFetchError(
			'responded with a malformed JSON body',
			DesktopRuntimeDiscoveryFailure.FAILED,
		);
	}
}

function isJSONContentType(value: string | ReadonlyArray<string> | undefined): boolean {
	const header = typeof value === 'string' ? value : value?.[0];
	if (header == null) {
		return false;
	}
	const mediaType = header.split(';')[0]?.trim().toLowerCase() ?? '';
	return mediaType === MimeType.JSON || mediaType.endsWith('+json');
}
