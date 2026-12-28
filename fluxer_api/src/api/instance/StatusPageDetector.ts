// SPDX-License-Identifier: AGPL-3.0-or-later

import {Config} from '@app/api/Config';
import {Logger} from '@app/api/Logger';
import {EXTERNAL_RESPONSE_LIMITS} from '@app/api/utils/ExternalResponseLimits';
import * as FetchUtils from '@app/api/utils/FetchUtils';
import {isJsonRecord, parseJsonOrNull} from '@app/api/utils/JsonBoundaryUtils';
import type {StatusPageFormat} from '@fluxer/schema/src/domains/instance/InstanceSchemas';
import type {RequestUrlPolicy} from '@pkgs/http_client/src/HttpClientTypes';
import {ms} from 'itty-time';

const PROBE_TIMEOUT_MS = ms('5 seconds');
const FIRST_PROBE_WAIT_MS = ms('2 seconds');
const READABLE_RECHECK_MS = ms('6 hours');
const UNREADABLE_RECHECK_MS = ms('24 hours');
const RETRY_DELAYS_MS = [ms('1 minute'), ms('5 minutes'), ms('15 minutes'), ms('30 minutes')];

type ProbeResult = 'match' | 'no_match' | 'transient';

export interface StatusPageDetection {
	readonly format: StatusPageFormat | null;
	readonly instatus: boolean;
}

const UNREADABLE_STATUS_PAGE: StatusPageDetection = {format: null, instatus: false};

interface DetectorEntry {
	readonly url: string;
	detection: StatusPageDetection | null;
	failures: number;
	nextProbeAt: number;
	probe: Promise<void> | null;
}

interface StatusPageDetectorOptions {
	requestUrlPolicy?: RequestUrlPolicy;
	now?: () => number;
}

function isFluxerSummary(value: unknown): boolean {
	return (
		isJsonRecord(value) &&
		isJsonRecord(value['status']) &&
		typeof value['status']['indicator'] === 'string' &&
		Array.isArray(value['events'])
	);
}

function isInstatusSummary(value: unknown): boolean {
	return (
		isJsonRecord(value) &&
		(isJsonRecord(value['page']) ||
			Array.isArray(value['activeIncidents']) ||
			Array.isArray(value['activeMaintenances']))
	);
}

function detectedFormat(fluxer: ProbeResult, instatus: ProbeResult): StatusPageFormat | null {
	if (fluxer === 'match') {
		return 'fluxer';
	}
	return instatus === 'match' ? 'instatus' : null;
}

function isTransientStatus(status: number): boolean {
	return status === 408 || status === 429 || status >= 500;
}

function allowsOrigin(headers: Headers, origin: string): boolean {
	const allowed = headers.get('access-control-allow-origin')?.trim();
	return allowed === '*' || allowed === origin;
}

function webAppOrigin(): string | null {
	try {
		return new URL(Config.endpoints.webApp).origin;
	} catch {
		return null;
	}
}

async function waitAtMost(promise: Promise<void>, timeoutMs: number): Promise<void> {
	let timer: ReturnType<typeof setTimeout> | undefined;
	try {
		await Promise.race([
			promise,
			new Promise<void>((resolve) => {
				timer = setTimeout(resolve, timeoutMs);
			}),
		]);
	} finally {
		clearTimeout(timer);
	}
}

export class StatusPageDetector {
	private entry: DetectorEntry | null = null;
	private readonly requestUrlPolicy: RequestUrlPolicy | undefined;
	private readonly now: () => number;

	constructor(options: StatusPageDetectorOptions = {}) {
		this.requestUrlPolicy = options.requestUrlPolicy;
		this.now = options.now ?? Date.now;
	}

	async detect(statusPageUrl: string | null): Promise<StatusPageDetection> {
		if (!statusPageUrl) {
			this.entry = null;
			return UNREADABLE_STATUS_PAGE;
		}
		if (this.entry?.url !== statusPageUrl) {
			this.entry = {url: statusPageUrl, detection: null, failures: 0, nextProbeAt: 0, probe: null};
		}
		const entry = this.entry;
		if (entry.probe === null && this.now() >= entry.nextProbeAt) {
			entry.probe = this.runProbe(entry);
		}
		if (entry.detection === null && entry.probe !== null) {
			await waitAtMost(entry.probe, FIRST_PROBE_WAIT_MS);
		}
		return entry.detection ?? UNREADABLE_STATUS_PAGE;
	}

	private async runProbe(entry: DetectorEntry): Promise<void> {
		const [fluxer, instatus] = await Promise.all([
			this.probe(entry.url, `${entry.url}/api/summary.json`, isFluxerSummary),
			this.probe(entry.url, `${entry.url}/summary.json`, isInstatusSummary),
		]);
		entry.probe = null;
		const now = this.now();
		if (fluxer === 'transient' || instatus === 'transient') {
			entry.failures += 1;
			entry.nextProbeAt = now + RETRY_DELAYS_MS[Math.min(entry.failures, RETRY_DELAYS_MS.length) - 1]!;
			return;
		}
		const detection: StatusPageDetection = {
			format: detectedFormat(fluxer, instatus),
			instatus: instatus === 'match',
		};
		if (entry.detection?.format !== detection.format || entry.detection.instatus !== detection.instatus) {
			Logger.info(
				{statusPageUrl: entry.url, format: detection.format, instatus: detection.instatus},
				detection.format === null
					? 'Status page has no summary the apps can read, they will only link to it'
					: 'Status page has a summary the apps can read, they will show its incidents',
			);
		}
		entry.detection = detection;
		entry.failures = 0;
		entry.nextProbeAt = now + (detection.format === null ? UNREADABLE_RECHECK_MS : READABLE_RECHECK_MS);
	}

	private async probe(
		statusPageUrl: string,
		summaryUrl: string,
		matches: (value: unknown) => boolean,
	): Promise<ProbeResult> {
		const origin = webAppOrigin();
		if (origin === null) {
			return 'no_match';
		}
		try {
			const response = await FetchUtils.sendRequest(
				{
					url: summaryUrl,
					method: 'GET',
					headers: {Accept: 'application/json', Origin: origin},
					timeout: PROBE_TIMEOUT_MS,
					serviceName: 'status_page_probe',
				},
				{requestUrlPolicy: this.requestUrlPolicy},
			);
			if (response.status < 200 || response.status >= 300) {
				FetchUtils.discardResponseBody(response.stream, response.status);
				return isTransientStatus(response.status) ? 'transient' : 'no_match';
			}
			if (!allowsOrigin(response.headers, origin)) {
				FetchUtils.discardResponseBody(response.stream, response.status);
				return 'no_match';
			}
			const body = await FetchUtils.streamToStringWithLimit(response.stream, {
				maxBytes: EXTERNAL_RESPONSE_LIMITS.statusPageSummaryBytes,
				headers: response.headers,
				url: summaryUrl,
				description: 'Status page summary',
				signal: AbortSignal.timeout(PROBE_TIMEOUT_MS),
			});
			return matches(parseJsonOrNull(body)) ? 'match' : 'no_match';
		} catch (error) {
			if (error instanceof FetchUtils.ResponseBodyTooLargeError) {
				return 'no_match';
			}
			Logger.warn({error, statusPageUrl, summaryUrl}, 'Status page check failed, it will be retried later');
			return 'transient';
		}
	}
}

const detector = new StatusPageDetector();

export function getStatusPageDetector(): StatusPageDetector {
	return detector;
}
