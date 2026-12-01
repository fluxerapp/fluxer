// SPDX-License-Identifier: AGPL-3.0-or-later

import {registerCounter, registerGauge, registerHistogram} from '@fluxer/hono/src/middleware/Metrics';

let usableRelays: () => number = () => 0;

interface StageRelayPassSummary {
	stages: number;
	shards: number;
	listeners: number;
	speakers: number;
	mirrors: number;
	maxShardListeners: number;
}

let lastPass: StageRelayPassSummary = {
	stages: 0,
	shards: 0,
	listeners: 0,
	speakers: 0,
	mirrors: 0,
	maxShardListeners: 0,
};

export function trackUsableStageRelays(count: () => number): void {
	usableRelays = count;
}

export function recordStageRelayPass(summary: StageRelayPassSummary): void {
	lastPass = summary;
}

export const stageRelayRequestsTotal = registerCounter(
	'fluxer_api_stage_relay_requests_total',
	'Requests to stage relays, by route and result',
);
export const stageRelayMovesTotal = registerCounter(
	'fluxer_api_stage_relay_moves_total',
	'Stages moved to another stage relay because theirs stopped or started draining',
);
export const stageRelayRestartsTotal = registerCounter(
	'fluxer_api_stage_relay_restarts_total',
	'Stage relay restarts seen through a changed boot id',
);
export const stageRelaySyncFailuresTotal = registerCounter(
	'fluxer_api_stage_relay_sync_failures_total',
	'Stage relay syncs that did not reach any relay or failed before sending',
);
export const stageRelaySyncSeconds = registerHistogram(
	'fluxer_api_stage_relay_sync_seconds',
	'Time to build and send one stage to its relay',
	[0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10],
);
export const stageShardsReclaimedTotal = registerCounter(
	'fluxer_api_stage_shards_reclaimed_total',
	'Empty stage audience rooms closed by the voice participant sweep',
);
registerGauge('fluxer_api_stage_relays_usable', 'Stage relays this process can send stages to', () => usableRelays());
registerGauge(
	'fluxer_api_stage_relay_stages',
	'Stages with audience rooms in the last relay sync pass',
	() => lastPass.stages,
);
registerGauge('fluxer_api_stage_audience_rooms', 'Audience rooms in the last relay sync pass', () => lastPass.shards);
registerGauge(
	'fluxer_api_stage_audience_listeners',
	'Listeners placed in audience rooms in the last relay sync pass',
	() => lastPass.listeners,
);
registerGauge(
	'fluxer_api_stage_audience_room_max_listeners',
	'Listeners in the fullest audience room in the last relay sync pass',
	() => lastPass.maxShardListeners,
);
registerGauge(
	'fluxer_api_stage_relay_speakers',
	'Speakers sent to relays in the last relay sync pass',
	() => lastPass.speakers,
);
registerGauge(
	'fluxer_api_stage_relay_mirrors',
	'Speaker connections into audience rooms requested in the last relay sync pass',
	() => lastPass.mirrors,
);
