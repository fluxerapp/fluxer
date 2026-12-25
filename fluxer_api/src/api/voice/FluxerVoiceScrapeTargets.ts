// SPDX-License-Identifier: AGPL-3.0-or-later

import type {VoiceServerRecord} from '@app/api/voice/VoiceModel';
import type {Hono} from 'hono';

const FLUXER_VOICE_SCRAPE_TARGETS_PATH = '/_voice/scrape_targets';

interface FluxerVoiceScrapeTarget {
	targets: Array<string>;
	labels: Record<string, string>;
}

type ScrapeServer = Pick<
	VoiceServerRecord,
	'serverId' | 'regionId' | 'endpoint' | 'internalEndpoint' | 'isActive' | 'backend'
>;

const SCHEMES: Record<string, {scheme: string; port: string}> = {
	'wss:': {scheme: 'https', port: '443'},
	'https:': {scheme: 'https', port: '443'},
	'ws:': {scheme: 'http', port: '80'},
	'http:': {scheme: 'http', port: '80'},
};

function scrapeTarget(server: ScrapeServer): FluxerVoiceScrapeTarget | null {
	let url: URL;
	try {
		url = new URL(server.internalEndpoint ?? server.endpoint);
	} catch {
		return null;
	}
	const scheme = SCHEMES[url.protocol];
	if (scheme === undefined || url.hostname === '') return null;
	return {
		targets: [`${url.hostname}:${url.port || scheme.port}`],
		labels: {__scheme__: scheme.scheme, host: server.serverId, region: server.regionId},
	};
}

function fluxerVoiceScrapeTargets(servers: ReadonlyArray<ScrapeServer>): Array<FluxerVoiceScrapeTarget> {
	return servers
		.filter((server) => server.backend === 'fluxer_voice' && server.isActive)
		.map(scrapeTarget)
		.filter((target): target is FluxerVoiceScrapeTarget => target !== null)
		.sort((left, right) => left.labels.host!.localeCompare(right.labels.host!));
}

export function serveFluxerVoiceScrapeTargets(app: Hono, servers: () => ReadonlyArray<ScrapeServer>): Hono {
	app.get(FLUXER_VOICE_SCRAPE_TARGETS_PATH, (ctx) => ctx.json(fluxerVoiceScrapeTargets(servers())));
	return app;
}
