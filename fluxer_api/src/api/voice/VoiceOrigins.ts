// SPDX-License-Identifier: AGPL-3.0-or-later

import {endpointOrigin, mediaOriginOf} from '@app/api/voice/VoiceServerEndpoints';
import type {VoiceTopology} from '@app/api/voice/VoiceTopology';
import {getDomain} from 'tldts';

export function listVoiceOrigins(
	topology: Pick<VoiceTopology, 'getAllRegions' | 'getServersForRegion' | 'listFluxerVoiceServers'> | null,
): Array<string> {
	if (!topology) return [];
	const origins = new Set<string>();
	for (const region of topology.getAllRegions()) {
		for (const server of topology.getServersForRegion(region.id)) {
			const origin = endpointOrigin(server.endpoint);
			if (origin) origins.add(origin);
		}
	}
	for (const server of topology.listFluxerVoiceServers()) {
		for (const origin of [endpointOrigin(server.endpoint), mediaOriginOf(server.mediaOrigin)]) {
			if (origin) origins.add(origin);
		}
	}
	return collapseVoiceOrigins(origins);
}

function collapseVoiceOrigins(origins: Iterable<string>): Array<string> {
	const groups = new Map<string, Array<URL>>();
	const out = new Set<string>();
	for (const origin of origins) {
		const url = new URL(origin);
		const domain = getDomain(url.hostname);
		if (!domain) {
			out.add(origin);
			continue;
		}
		const key = `${url.protocol}//${domain}:${url.port}`;
		groups.set(key, [...(groups.get(key) ?? []), url]);
	}
	for (const urls of groups.values()) {
		if (urls.length === 1) {
			out.add(urls[0].origin);
			continue;
		}
		const labels = urls.map((url) => url.hostname.split('.').reverse());
		let shared = 0;
		while (labels.every((host) => shared < host.length && host[shared] === labels[0][shared])) shared++;
		const parent = labels[0].slice(0, shared).reverse().join('.');
		const port = urls[0].port ? `:${urls[0].port}` : '';
		for (const url of urls) {
			if (url.hostname === parent) out.add(url.origin);
		}
		out.add(`${urls[0].protocol}//*.${parent}${port}`);
	}
	return Array.from(out).sort();
}
