// SPDX-License-Identifier: AGPL-3.0-or-later

import {type FluxerVoiceHostExitClass, fluxerVoiceHostExitClass} from '@fluxer/desktop_ipc/src/FluxerVoiceContract';
import {FluxerVoiceOutcome} from '../session/FluxerVoiceOutcome';
import {
	type FluxerVoiceEngineChoice,
	FluxerVoiceEngineKind,
	type FluxerVoiceNativeUnavailable,
	type FluxerVoiceNativeUnavailableReason,
} from './EngineSelection';
import {NativeEngineStopCause} from './NativePumpPort';
import type {CallQoeSummary} from './QoeCounters';

export const FluxerVoiceReportOutcome = Object.freeze({
	ENDED: 'ended',
	MEDIA_UNREACHABLE: 'media_unreachable',
	CSP_BLOCKED: 'csp_blocked',
	DAVE_CONTROL: 'dave_control',
	REMOVED: 'removed',
	OVER_LIMIT: 'over_limit',
	TOKEN_REJECTED: 'token_rejected',
	SERVER_SHUTDOWN: 'server_shutdown',
	CHUNK_LOAD_FAILED: 'chunk_load_failed',
	TRANSPORT_LOST: 'transport_lost',
	CHANNEL_FULL: 'channel_full',
	ENGINE_UNAVAILABLE: 'engine_unavailable',
	VOICE_ENGINE_STOPPED: 'voice_engine_stopped',
	SESSION_EXPIRED: 'session_expired',
	MEDIA_STALLED: 'media_stalled',
} as const);

export type FluxerVoiceReportOutcome = (typeof FluxerVoiceReportOutcome)[keyof typeof FluxerVoiceReportOutcome];

export const FluxerVoiceReportOs = Object.freeze({
	WINDOWS: 'windows',
	MACOS: 'macos',
	LINUX: 'linux',
	OTHER: 'other',
} as const);

export type FluxerVoiceReportOs = (typeof FluxerVoiceReportOs)[keyof typeof FluxerVoiceReportOs];

export interface FluxerVoiceReportClient {
	readonly os: FluxerVoiceReportOs;
	readonly appVersion: string;
	readonly desktopVersion: string | null;
}

export interface FluxerVoiceReportQoe {
	readonly mouth_to_ear_p50_ms: number | null;
	readonly mouth_to_ear_p95_ms: number | null;
	readonly concealment_ratio: number | null;
	readonly interruptions_per_minute: number | null;
	readonly freezes_per_minute: number | null;
	readonly harmonic_fps: number | null;
	readonly av_offset_p50_ms: number | null;
	readonly av_out_of_sync_ratio: number | null;
}

export interface FluxerVoiceOutcomeReport {
	readonly connection_id: string;
	readonly engine: FluxerVoiceEngineKind;
	readonly native_unavailable: FluxerVoiceNativeUnavailableReason | null;
	readonly native_stop: NativeEngineStopCause | null;
	readonly host_exit: FluxerVoiceHostExitClass | null;
	readonly outcome: FluxerVoiceReportOutcome;
	readonly os: FluxerVoiceReportOs;
	readonly app_version: string;
	readonly desktop_version: string | null;
	readonly qoe: FluxerVoiceReportQoe | null;
}

const REPORT_MOUTH_TO_EAR_MS_MAX = 60_000;
const REPORT_RATE_PER_MINUTE_MAX = 100_000;
const REPORT_FPS_MAX = 1_000;
const REPORT_AV_OFFSET_MS_MAX = 500;

function bounded(value: number | null, low: number, high: number, digits: number): number | null {
	if (value === null || !Number.isFinite(value)) {
		return null;
	}
	const scale = 10 ** digits;
	return Math.round(Math.min(high, Math.max(low, value)) * scale) / scale;
}

export function fluxerVoiceReportQoe(summary: CallQoeSummary | null): FluxerVoiceReportQoe | null {
	if (summary === null) {
		return null;
	}
	const qoe: FluxerVoiceReportQoe = {
		mouth_to_ear_p50_ms: bounded(summary.mouthToEarP50Ms, 0, REPORT_MOUTH_TO_EAR_MS_MAX, 0),
		mouth_to_ear_p95_ms: bounded(summary.mouthToEarP95Ms, 0, REPORT_MOUTH_TO_EAR_MS_MAX, 0),
		concealment_ratio: bounded(summary.concealmentRatio, 0, 1, 6),
		interruptions_per_minute: bounded(summary.interruptionsPerMinute, 0, REPORT_RATE_PER_MINUTE_MAX, 3),
		freezes_per_minute: bounded(summary.freezesPerMinute, 0, REPORT_RATE_PER_MINUTE_MAX, 3),
		harmonic_fps: bounded(summary.harmonicFps, 0, REPORT_FPS_MAX, 2),
		av_offset_p50_ms: bounded(summary.avOffsetP50Ms, -REPORT_AV_OFFSET_MS_MAX, REPORT_AV_OFFSET_MS_MAX, 0),
		av_out_of_sync_ratio: bounded(summary.avOutOfSyncRatio, 0, 1, 4),
	};
	return Object.values(qoe).every((value) => value === null) ? null : Object.freeze(qoe);
}

function reportOutcome(outcome: FluxerVoiceOutcome | null): FluxerVoiceReportOutcome {
	switch (outcome) {
		case null:
			return FluxerVoiceReportOutcome.ENDED;
		case FluxerVoiceOutcome.MEDIA_UNREACHABLE:
			return FluxerVoiceReportOutcome.MEDIA_UNREACHABLE;
		case FluxerVoiceOutcome.CSP_BLOCKED:
			return FluxerVoiceReportOutcome.CSP_BLOCKED;
		case FluxerVoiceOutcome.DAVE_CONTROL:
			return FluxerVoiceReportOutcome.DAVE_CONTROL;
		case FluxerVoiceOutcome.REMOVED:
		case FluxerVoiceOutcome.STREAM_INGRESS_FULL:
		case FluxerVoiceOutcome.STREAM_QOS_LIMIT:
		case FluxerVoiceOutcome.DIRECT_UNAVAILABLE:
		case FluxerVoiceOutcome.DIRECT_REQUIRED:
			return FluxerVoiceReportOutcome.REMOVED;
		case FluxerVoiceOutcome.OVER_LIMIT:
			return FluxerVoiceReportOutcome.OVER_LIMIT;
		case FluxerVoiceOutcome.TOKEN_REJECTED:
			return FluxerVoiceReportOutcome.TOKEN_REJECTED;
		case FluxerVoiceOutcome.SERVER_SHUTDOWN:
			return FluxerVoiceReportOutcome.SERVER_SHUTDOWN;
		case FluxerVoiceOutcome.CHUNK_LOAD_FAILED:
			return FluxerVoiceReportOutcome.CHUNK_LOAD_FAILED;
		case FluxerVoiceOutcome.TRANSPORT_LOST:
			return FluxerVoiceReportOutcome.TRANSPORT_LOST;
		case FluxerVoiceOutcome.CHANNEL_FULL:
			return FluxerVoiceReportOutcome.CHANNEL_FULL;
		case FluxerVoiceOutcome.ENGINE_UNAVAILABLE:
			return FluxerVoiceReportOutcome.ENGINE_UNAVAILABLE;
		case FluxerVoiceOutcome.VOICE_ENGINE_STOPPED:
			return FluxerVoiceReportOutcome.VOICE_ENGINE_STOPPED;
		case FluxerVoiceOutcome.SESSION_EXPIRED:
			return FluxerVoiceReportOutcome.SESSION_EXPIRED;
		case FluxerVoiceOutcome.MEDIA_STALLED:
			return FluxerVoiceReportOutcome.MEDIA_STALLED;
	}
}

function hostExit(native: FluxerVoiceNativeUnavailable | null): FluxerVoiceHostExitClass | null {
	const stop = native?.stop ?? null;
	if (stop?.cause !== NativeEngineStopCause.HOST_EXITED || stop.detail === null) {
		return null;
	}
	const code = Number(stop.detail);
	return Number.isInteger(code) ? fluxerVoiceHostExitClass(code) : null;
}

const reportedStops = new WeakSet<FluxerVoiceNativeUnavailable>();

function firstStop(native: FluxerVoiceNativeUnavailable | null): FluxerVoiceNativeUnavailable | null {
	if (native?.stop == null || reportedStops.has(native)) {
		return null;
	}
	reportedStops.add(native);
	return native;
}

export function fluxerVoiceOutcomeReport(
	connectionId: string,
	choice: FluxerVoiceEngineChoice,
	nativeFailure: FluxerVoiceNativeUnavailable | null,
	outcome: FluxerVoiceOutcome | null,
	client: FluxerVoiceReportClient,
	qoe: CallQoeSummary | null = null,
): FluxerVoiceOutcomeReport {
	const native = choice.kind === FluxerVoiceEngineKind.NATIVE ? nativeFailure : choice.native;
	const stopped = firstStop(native);
	return Object.freeze({
		connection_id: connectionId,
		engine: choice.kind,
		native_unavailable: native?.reason ?? null,
		native_stop: stopped?.stop?.cause ?? null,
		host_exit: hostExit(stopped),
		outcome: reportOutcome(outcome),
		os: client.os,
		app_version: client.appVersion,
		desktop_version: client.desktopVersion,
		qoe: fluxerVoiceReportQoe(qoe),
	});
}

export interface FluxerVoiceOutcomeReporterOptions {
	readonly connectionId: string;
	readonly choice: FluxerVoiceEngineChoice;
	readonly nativeFailure: () => FluxerVoiceNativeUnavailable | null;
	readonly outcome: () => FluxerVoiceOutcome | null;
	readonly client: FluxerVoiceReportClient;
	readonly qoe?: () => CallQoeSummary | null;
	readonly send: (report: FluxerVoiceOutcomeReport) => void;
}

export class FluxerVoiceOutcomeReporter {
	private connected = false;
	private ended = false;

	constructor(private readonly options: FluxerVoiceOutcomeReporterOptions) {}

	noteConnected(): void {
		this.connected = true;
	}

	end(): void {
		if (this.ended) {
			return;
		}
		this.ended = true;
		const outcome = this.options.outcome();
		if (!this.connected && outcome === null) {
			return;
		}
		const {connectionId, choice, nativeFailure, client, send, qoe} = this.options;
		send(fluxerVoiceOutcomeReport(connectionId, choice, nativeFailure(), outcome, client, qoe?.() ?? null));
	}
}
