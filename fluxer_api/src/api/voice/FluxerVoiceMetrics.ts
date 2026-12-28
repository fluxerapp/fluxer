// SPDX-License-Identifier: AGPL-3.0-or-later

import {Logger} from '@app/api/Logger';
import {DeferredCounter, DeferredLabeledHistogram} from '@app/api/voice/DeferredMetrics';
import type {FluxerVoiceBasis, VoiceRoomLimit} from '@app/api/voice/VoiceEngineDecision';
import {registerMetricsSection} from '@fluxer/hono/src/middleware/Metrics';
import type {FluxerVoiceClientOs} from '@fluxer/schema/src/domains/admin/FluxerVoiceSchemas';
import type {VoiceFluxerVoiceOutcomeReportRequest} from '@fluxer/schema/src/domains/voice/VoiceFluxerVoiceOutcomeReportSchemas';

const GRANTS_TOTAL = 'fluxer_api_fluxer_voice_grants_total';
const REFUSALS_TOTAL = 'fluxer_api_fluxer_voice_refusals_total';
const NATIVE_DESKTOP_GRANTS_TOTAL = 'fluxer_api_fluxer_voice_native_desktop_grants_total';
const OLD_GATEWAY_REQUESTS_TOTAL = 'fluxer_api_fluxer_voice_old_gateway_requests_total';
const SERVER_UP = 'fluxer_api_fluxer_voice_server_up';
const SESSION_OUTCOMES_TOTAL = 'fluxer_api_fluxer_voice_session_outcomes_total';
const SESSION_OUTCOMES_REPLACED_TOTAL = 'fluxer_api_fluxer_voice_session_outcomes_replaced_total';
const NATIVE_HOST_STOPS_TOTAL = 'fluxer_api_fluxer_voice_native_host_stops_total';
const ROOM_NEAR_CEILING_TOTAL = 'fluxer_api_fluxer_voice_room_near_ceiling_total';
const CALL_MOUTH_TO_EAR_P95 = 'fluxer_api_fluxer_voice_call_mouth_to_ear_p95_seconds';
const CALL_CONCEALMENT_RATIO = 'fluxer_api_fluxer_voice_call_concealment_ratio';
const CALL_INTERRUPTIONS_PER_MINUTE = 'fluxer_api_fluxer_voice_call_interruptions_per_minute';
const CALL_FREEZES_PER_MINUTE = 'fluxer_api_fluxer_voice_call_freezes_per_minute';
const CALL_HARMONIC_FPS = 'fluxer_api_fluxer_voice_call_harmonic_fps';
const CALL_AV_OUT_OF_SYNC_RATIO = 'fluxer_api_fluxer_voice_call_av_out_of_sync_ratio';
const P2P_FALLBACKS_TOTAL = 'fluxer_api_fluxer_voice_p2p_fallbacks_total';

export type FluxerVoiceRefusal =
	| {reason: 'not_capable'}
	| {reason: 'unavailable'}
	| {reason: 'native_required'}
	| {reason: 'p2p_unavailable'}
	| {reason: 'consent_required'}
	| {reason: 'room_full'; limit: VoiceRoomLimit | 'node_sessions'};

export type FluxerVoiceRoomKind = 'guild' | 'call';

export type FluxerVoiceRoomCeiling = 'room_hard_max' | 'node_budget' | 'dave_ceiling';

export type FluxerVoiceNearCeilingOutcome = 'spilled' | 'home';

export type OldGatewayOutcome = 'declined' | 'livekit' | 'p2p';

export interface FluxerVoiceServerUpReading {
	regionId: string;
	serverId: string;
	up: boolean;
}

const grantsTotal = new DeferredCounter(
	GRANTS_TOTAL,
	"Grants on Fluxer's new voice system, by enrolment basis and room kind",
);
const refusalsTotal = new DeferredCounter(
	REFUSALS_TOTAL,
	"Joins the API declined on Fluxer's new voice system, by reason and, for room_full, by the limit that bound",
);
const nativeDesktopGrantsTotal = new DeferredCounter(
	NATIVE_DESKTOP_GRANTS_TOTAL,
	"Grants on Fluxer's new voice system that put the joiner in the native desktop cohort, by operating system",
);
const oldGatewayRequestsTotal = new DeferredCounter(
	OLD_GATEWAY_REQUESTS_TOTAL,
	"Voice token requests without engine facts while Fluxer's new voice system is enabled or its room is running",
);

const sessionOutcomesTotal = new DeferredCounter(
	SESSION_OUTCOMES_TOTAL,
	"Outcome reports on Fluxer's new voice system, by engine, native unavailability reason, outcome and operating system. A kept connection reports each refused connect and then its session end, so sessions by how they ended are this minus fluxer_api_fluxer_voice_session_outcomes_replaced_total with the same labels",
);
const sessionOutcomesReplacedTotal = new DeferredCounter(
	SESSION_OUTCOMES_REPLACED_TOTAL,
	"Outcome reports on Fluxer's new voice system that a later report for the same kept connection replaced, by the replaced engine, native unavailability reason, outcome and operating system. Subtract it from fluxer_api_fluxer_voice_session_outcomes_total with the same labels to count sessions by how they ended",
);
const nativeHostStopsTotal = new DeferredCounter(
	NATIVE_HOST_STOPS_TOTAL,
	'Native desktop voice hosts that stopped, by how they stopped, the class of their exit code and operating system',
);
const p2pFallbacksTotal = new DeferredCounter(
	P2P_FALLBACKS_TOTAL,
	"Peer-to-peer joins that were to start on Fluxer's new voice system and went to the older peer-to-peer path because no voice server could take them, by room kind",
);
const roomNearCeilingTotal = new DeferredCounter(
	ROOM_NEAR_CEILING_TOTAL,
	"Joins to a room on Fluxer's new voice system above the soft threshold of a room ceiling, by the ceiling and whether the joiner spilled to a span satellite",
);

const callMouthToEarP95 = new DeferredLabeledHistogram(
	CALL_MOUTH_TO_EAR_P95,
	"Per-call 95th percentile estimated mouth-to-ear delay on Fluxer's new voice system, by engine and operating system",
	[0.05, 0.08, 0.1, 0.12, 0.15, 0.2, 0.3, 0.5, 1],
);
const callConcealmentRatio = new DeferredLabeledHistogram(
	CALL_CONCEALMENT_RATIO,
	"Per-call share of concealed remote audio on Fluxer's new voice system, silence excluded, by engine and operating system",
	[0.0005, 0.001, 0.005, 0.01, 0.02, 0.04, 0.1, 0.25],
);
const callInterruptionsPerMinute = new DeferredLabeledHistogram(
	CALL_INTERRUPTIONS_PER_MINUTE,
	"Per-call remote audio gaps of 150 ms or more per minute on Fluxer's new voice system, by engine and operating system",
	[0, 0.1, 0.25, 0.5, 1, 2, 5],
);
const callFreezesPerMinute = new DeferredLabeledHistogram(
	CALL_FREEZES_PER_MINUTE,
	"Per-call remote video freezes per minute on Fluxer's new voice system, by engine and operating system",
	[0, 0.25, 0.5, 1, 2, 5, 10],
);
const callHarmonicFps = new DeferredLabeledHistogram(
	CALL_HARMONIC_FPS,
	"Per-call harmonic frame rate of remote video on Fluxer's new voice system, by engine and operating system",
	[5, 10, 15, 20, 24, 30, 45, 60, 90, 120],
);
const callAvOutOfSyncRatio = new DeferredLabeledHistogram(
	CALL_AV_OUT_OF_SYNC_RATIO,
	"Per-call share of audio and video offset readings outside ITU-R BT.1359 on Fluxer's new voice system, by engine and operating system",
	[0, 0.01, 0.05, 0.1, 0.25, 0.5, 1],
);

function observeCallQoe(report: VoiceFluxerVoiceOutcomeReportRequest): void {
	const qoe = report.qoe;
	if (qoe == null) return;
	const labels = `engine="${report.engine}",os="${report.os}"`;
	const observe = (histogram: typeof callHarmonicFps, value: number | null, scale = 1): void => {
		if (value !== null) histogram.observe(labels, value * scale);
	};
	observe(callMouthToEarP95, qoe.mouth_to_ear_p95_ms, 1 / 1000);
	observe(callConcealmentRatio, qoe.concealment_ratio);
	observe(callInterruptionsPerMinute, qoe.interruptions_per_minute);
	observe(callFreezesPerMinute, qoe.freezes_per_minute);
	observe(callHarmonicFps, qoe.harmonic_fps);
	observe(callAvOutOfSyncRatio, qoe.av_out_of_sync_ratio);
}

function escapeLabel(value: string): string {
	return value.replace(/\\/g, '\\\\').replace(/\n/g, '\\n').replace(/"/g, '\\"');
}

export function countFluxerVoiceGrant(basis: FluxerVoiceBasis, kind: FluxerVoiceRoomKind): void {
	grantsTotal.inc(`basis="${basis}",kind="${kind}"`);
}

export function countFluxerVoiceNativeDesktopGrant(os: FluxerVoiceClientOs): void {
	nativeDesktopGrantsTotal.inc(`os="${os}"`);
}

export function fluxerVoiceOutcomeSeries(report: VoiceFluxerVoiceOutcomeReportRequest): string {
	return `engine="${report.engine}",reason="${report.native_unavailable ?? 'none'}",outcome="${report.outcome}",os="${report.os}"`;
}

export function countFluxerVoiceOutcomeReport(report: VoiceFluxerVoiceOutcomeReportRequest): void {
	sessionOutcomesTotal.inc(fluxerVoiceOutcomeSeries(report));
	observeCallQoe(report);
	if (report.native_stop === null) return;
	nativeHostStopsTotal.inc(`stop="${report.native_stop}",exit="${report.host_exit ?? 'none'}",os="${report.os}"`);
	Logger.info(
		{
			native_stop: report.native_stop,
			host_exit: report.host_exit,
			engine: report.engine,
			outcome: report.outcome,
			os: report.os,
			app_version: report.app_version,
			desktop_version: report.desktop_version,
		},
		'fluxer_voice native host stopped',
	);
}

export function countFluxerVoiceOutcomeReplaced(series: string): void {
	sessionOutcomesReplacedTotal.inc(series);
}

export function countFluxerVoiceRoomNearCeiling(
	ceiling: FluxerVoiceRoomCeiling,
	outcome: FluxerVoiceNearCeilingOutcome,
): void {
	roomNearCeilingTotal.inc(`ceiling="${ceiling}",outcome="${outcome}"`);
}

export function countFluxerVoiceP2pFallback(kind: FluxerVoiceRoomKind): void {
	p2pFallbacksTotal.inc(`kind="${kind}"`);
}

export function countOldGatewayRequest(outcome: OldGatewayOutcome): void {
	oldGatewayRequestsTotal.inc(`outcome="${outcome}"`);
}

export function countFluxerVoiceRefusal(
	refusal: FluxerVoiceRefusal,
	guildId: string | null,
	kind: FluxerVoiceRoomKind,
): void {
	const labels =
		refusal.reason === 'room_full' ? `reason="room_full",limit="${refusal.limit}"` : `reason="${refusal.reason}"`;
	refusalsTotal.inc(labels);
	Logger.info({guild_id: guildId, kind, ...refusal}, 'fluxer_voice join refused');
}

function renderFluxerVoiceServerUp(readings: ReadonlyArray<FluxerVoiceServerUpReading>): string {
	const lines = [
		`# HELP ${SERVER_UP} Whether the health source reports a fluxer_voice server as up`,
		`# TYPE ${SERVER_UP} gauge`,
	];
	for (const {regionId, serverId, up} of readings) {
		lines.push(`${SERVER_UP}{region="${escapeLabel(regionId)}",server="${escapeLabel(serverId)}"} ${up ? 1 : 0}`);
	}
	return lines.join('\n');
}

export function registerFluxerVoiceServerUp(read: () => ReadonlyArray<FluxerVoiceServerUpReading>): () => void {
	return registerMetricsSection(() => {
		const readings = read();
		return readings.length === 0 ? '' : renderFluxerVoiceServerUp(readings);
	});
}
