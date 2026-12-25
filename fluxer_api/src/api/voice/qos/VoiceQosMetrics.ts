// SPDX-License-Identifier: AGPL-3.0-or-later

import {DeferredCounter, DeferredGauge, DeferredHistogram} from '@app/api/voice/DeferredMetrics';

const VOICE_QOS_RULES_LOAD_ERRORS_TOTAL = 'fluxer_api_voice_qos_rules_load_errors_total';

const voiceQosRulesLoadErrorsTotal = new DeferredCounter(
	VOICE_QOS_RULES_LOAD_ERRORS_TOTAL,
	'Voice quality rule index loads that failed and kept the last loaded rules',
);

export function countVoiceQosRulesLoadError(): void {
	voiceQosRulesLoadErrorsTotal.inc();
}

const PUSH_TOTAL = 'fluxer_api_voice_qos_push_total';
const PUSH_LATENCY = 'fluxer_api_voice_qos_push_latency_seconds';
const OUTBOX_DEPTH = 'fluxer_api_voice_qos_outbox_depth';
const DRIFT_SESSIONS = 'fluxer_api_voice_qos_drift_sessions';
const RESOLVE_SECONDS = 'fluxer_api_voice_qos_resolve_seconds';
const EVENTS_INGESTED = 'fluxer_api_voice_qos_events_ingested_total';
const STREAM_CLEARS = 'fluxer_api_voice_qos_stream_clears_total';

export type VoiceQosPushMethod = 'qos_apply' | 'qos_set_room' | 'qos_set_node';
export type VoiceQosPushOutcome = 'ok' | 'failed' | 'unsupported' | 'server_missing';
export type VoiceQosStreamClearOutcome = 'cleared' | 'unchanged' | 'failed';

const LATENCY_BUCKETS = [0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10];

let outboxDepth = 0;
let driftSessions = 0;

const pushTotal = new DeferredCounter(
	PUSH_TOTAL,
	'QoS policy pushes from the API to voice nodes, by method and outcome',
);
const pushLatency = new DeferredHistogram(PUSH_LATENCY, 'Time for one QoS push to a voice node', LATENCY_BUCKETS);
const resolveSeconds = new DeferredHistogram(RESOLVE_SECONDS, 'Time to resolve one QoS policy', LATENCY_BUCKETS);
const eventsIngested = new DeferredCounter(
	EVENTS_INGESTED,
	'QoS enforcement events pulled from voice nodes and stored',
);
const streamClears = new DeferredCounter(
	STREAM_CLEARS,
	'Gateway stream flag clears after a QoS deny or revoke, by outcome',
);
const outboxDepthGauge = new DeferredGauge(OUTBOX_DEPTH, 'QoS pushes waiting in the retry outbox', () => outboxDepth);
const driftSessionsGauge = new DeferredGauge(
	DRIFT_SESSIONS,
	'Sessions whose applied QoS digest differed from a fresh resolve in the last reconcile',
	() => driftSessions,
);

export function countVoiceQosPush(method: VoiceQosPushMethod, outcome: VoiceQosPushOutcome, seconds: number): void {
	pushTotal.inc(`method="${method}",outcome="${outcome}"`);
	pushLatency.observe(seconds);
}

export function observeVoiceQosResolve(seconds: number): void {
	resolveSeconds.observe(seconds);
}

export function countVoiceQosEventsIngested(count: number): void {
	if (count > 0) eventsIngested.inc('', count);
}

export function countVoiceQosStreamClear(outcome: VoiceQosStreamClearOutcome): void {
	streamClears.inc(`outcome="${outcome}"`);
}

export function setVoiceQosOutboxDepth(depth: number): void {
	outboxDepth = depth;
	outboxDepthGauge.register();
}

export function setVoiceQosDriftSessions(count: number): void {
	driftSessions = count;
	driftSessionsGauge.register();
}
